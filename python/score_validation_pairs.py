"""Compute TF-IDF, SBERT MiniLM and SPECTER2 similarities for the validation pairs."""
import argparse
import hashlib
import json
from pathlib import Path
import pandas as pd
from semantic_similarity import read_pairs, score_tfidf, score_minilm, score_specter2

IDENTITY = ["validation_pair_id", "patent_id", "oaid", "control_type"]
METHODS = ["tfidf", "sbert_mini", "specter2"]


def sha256(path):
    h = hashlib.sha256()
    with Path(path).open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def resume_scores(out, output, fingerprint):
    sidecar = output.with_suffix(output.suffix + ".input.json")
    if not output.exists():
        return out
    if not sidecar.exists() or json.loads(sidecar.read_text()) != fingerprint:
        raise ValueError("Existing score file has no matching input fingerprint; use --overwrite.")
    old = pd.read_csv(output, dtype={"patent_id": str, "oaid": str})
    if not old[IDENTITY].equals(out[IDENTITY].reset_index(drop=True)):
        raise ValueError("Existing score file has different pair identity or order; use --overwrite.")
    for col in old:
        if col.startswith("sim_"):
            out[col] = old[col]
    return out


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--methods", nargs="+", choices=METHODS, default=METHODS)
    parser.add_argument("--batch-size", type=int, default=32)
    parser.add_argument("--device", default=None)
    parser.add_argument("--overwrite", action="store_true")
    args = parser.parse_args()
    if args.batch_size <= 0:
        parser.error("--batch-size must be positive")
    df = read_pairs(args.input)
    if not set(IDENTITY).issubset(df.columns) or df.validation_pair_id.duplicated().any():
        raise ValueError("Validation pairs require unique validation_pair_id and pair metadata.")
    keep = IDENTITY + [c for c in ("pair_role", "dataset", "oa_status", "domain_name", "subfield_name", "publication_year") if c in df]
    out = df[keep].copy()
    fingerprint = {"sha256": sha256(args.input), "batch_size": args.batch_size,
                   "max_len": 512, "device": args.device}
    if not args.overwrite:
        out = resume_scores(out, args.output, fingerprint)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    for method in dict.fromkeys(args.methods):
        col = "sim_" + method
        if col in out and out[col].notna().all():
            print(f"Using complete cached {col}")
            continue
        if method == "tfidf":
            out[col] = score_tfidf(df)
        elif method == "sbert_mini":
            out[col] = score_minilm(df, args.batch_size, args.device)
        else:
            out[col] = score_specter2(df, args.batch_size, 512, args.device)
        temp = args.output.with_suffix(args.output.suffix + ".tmp")
        out.to_csv(temp, index=False)
        temp.replace(args.output)
        args.output.with_suffix(args.output.suffix + ".input.json").write_text(json.dumps(fingerprint, indent=2))
    print(f"Scores available for {len(out):,} validation pairs in {args.output}")


if __name__ == "__main__":
    main()
