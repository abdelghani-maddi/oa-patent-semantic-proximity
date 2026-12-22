"""Text preparation and pairwise cosine similarities."""

from pathlib import Path
import numpy as np
import pandas as pd

REQUIRED_COLUMNS = ["patent_id", "oaid", "patent_abstract", "pub_abstract"]
SPECTER2_BASE = "allenai/specter2_base"
SPECTER2_ADAPTER = "allenai/specter2"
MINILM = "sentence-transformers/all-MiniLM-L6-v2"


def read_pairs(path):
    path = Path(path)
    if path.suffix.lower() in {".jsonl", ".json"}:
        df = pd.read_json(path, lines=True)
    elif path.suffix.lower() == ".csv":
        df = pd.read_csv(path, dtype={"patent_id": str, "oaid": str})
    elif path.suffix.lower() == ".parquet":
        df = pd.read_parquet(path)
    else:
        raise ValueError(f"Unsupported input format: {path}")
    missing = set(REQUIRED_COLUMNS) - set(df.columns)
    if missing:
        raise ValueError(f"Missing columns: {sorted(missing)}")
    if df[["patent_id", "oaid"]].isna().any().any():
        raise ValueError("Missing patent or publication IDs")
    for col in ("patent_id", "oaid"):
        df[col] = df[col].astype(str)
    for col in ("patent_abstract", "pub_abstract"):
        df[col] = df[col].map(lambda x: "" if pd.isna(x) else " ".join(str(x).split()))
    df = df.loc[df.patent_abstract.str.len().gt(0) & df.pub_abstract.str.len().gt(0)].copy()
    if df.empty:
        raise ValueError("No pairs with both abstracts")
    return df.reset_index(drop=True)


def score_tfidf(df):
    from sklearn.feature_extraction.text import TfidfVectorizer
    from sklearn.metrics.pairwise import paired_cosine_distances
    n = len(df)
    vectorizer = TfidfVectorizer(
        lowercase=True, min_df=2, max_df=0.95, ngram_range=(1, 2),
        max_features=200000, stop_words="english"
    )
    X = vectorizer.fit_transform(df.patent_abstract.tolist() + df.pub_abstract.tolist())
    return (1 - paired_cosine_distances(X[:n], X[n:])).astype(np.float32)


def embed_and_score(df, encode):
    """Reuse the first abstract for each identifier, as in the original scoring code."""
    patents = df[["patent_id", "patent_abstract"]].drop_duplicates("patent_id")
    pubs = df[["oaid", "pub_abstract"]].drop_duplicates("oaid")
    a = encode(patents.patent_abstract.tolist())
    b = encode(pubs.pub_abstract.tolist())
    patent_map = dict(zip(patents.patent_id, a))
    pub_map = dict(zip(pubs.oaid, b))
    return np.array([
        float(np.dot(patent_map[pid], pub_map[oid]))
        for pid, oid in df[["patent_id", "oaid"]].itertuples(index=False)
    ], dtype=np.float32)


def score_minilm(df, batch_size=32, device=None):
    from sentence_transformers import SentenceTransformer
    model = SentenceTransformer(MINILM, device=device)
    def encode(texts):
        return model.encode(texts, batch_size=batch_size, show_progress_bar=True,
                            normalize_embeddings=True, convert_to_numpy=True).astype(np.float32)
    return embed_and_score(df, encode)


def score_specter2(df, batch_size=32, max_len=512, device=None):
    import torch
    import torch.nn.functional as F
    from transformers import AutoTokenizer
    from adapters import AutoAdapterModel
    from tqdm import tqdm
    device = device or ("cuda" if torch.cuda.is_available() else "cpu")
    tokenizer = AutoTokenizer.from_pretrained(SPECTER2_BASE)
    model = AutoAdapterModel.from_pretrained(SPECTER2_BASE)
    model.load_adapter(SPECTER2_ADAPTER, source="hf", load_as="specter2_proximity", set_active=True)
    model.set_active_adapters("specter2_proximity")
    model.to(device)
    model.eval()

    def encode(texts):
        embeddings = []
        with torch.inference_mode():
            for i in tqdm(range(0, len(texts), batch_size), desc="SPECTER2"):
                inputs = tokenizer(texts[i:i + batch_size], padding=True, truncation=True,
                                   max_length=max_len, return_tensors="pt")
                outputs = model(**{k: v.to(device) for k, v in inputs.items()})
                cls = F.normalize(outputs.last_hidden_state[:, 0, :], p=2, dim=1)
                embeddings.append(cls.detach().cpu().float().numpy())
        return np.vstack(embeddings).astype(np.float32)

    return embed_and_score(df, encode)
