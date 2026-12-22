"""Build the body-only cited sample and two sets of publication controls."""
import argparse
from pathlib import Path
import numpy as np
import pandas as pd
from semantic_similarity import read_pairs

METADATA = ["oa_status", "domain_name", "subfield_name", "publication_year"]


def sample_cited(df, n, seed):
    if "dataset" not in df:
        return df.sample(n=min(len(df), n), random_state=seed)
    rng = np.random.default_rng(seed)
    return pd.concat([
        group.sample(n=min(n, len(group)), random_state=int(rng.integers(1, 999999)))
        for _, group in df.groupby("dataset", dropna=False)
    ], ignore_index=True)


def replace_publication(row, pub, control_type):
    result = row.copy()
    result["original_patent_id"] = row["patent_id"]
    result["original_oaid"] = row["oaid"]
    for column in ["oaid", "pub_abstract"] + METADATA:
        if column in pub.index:
            result[column] = pub[column]
    result["pair_role"] = "control"
    result["control_type"] = control_type
    return result


def random_controls(cited, pool, k, seed):
    rng = np.random.default_rng(seed)
    rows = []
    # Preserve the original unrestricted random draw, including possible matches
    # to the original publication. The overlap is reported by the caller.
    for _, row in cited.iterrows():
        for _ in range(k):
            pub = pool.iloc[int(rng.integers(0, len(pool)))]
            rows.append(replace_publication(row, pub, "random_control"))
    return pd.DataFrame(rows)


def matched_controls(cited, pool, k, seed):
    rng = np.random.default_rng(seed)
    schemes = [["subfield_name", "publication_year"], ["domain_name", "publication_year"],
               ["subfield_name"], ["domain_name"]]
    schemes = [s for s in schemes if all(c in pool and c in cited for c in s)]
    rows = []
    for _, row in cited.iterrows():
        candidates = None
        match_level = None
        for scheme in schemes:
            mask = np.ones(len(pool), dtype=bool)
            for column in scheme:
                value = row[column]
                mask &= pool[column].isna().to_numpy() if pd.isna(value) else (pool[column] == value).to_numpy()
            current = pool[mask & (pool["oaid"] != row["oaid"])]
            if not current.empty:
                candidates = current
                match_level = "+".join(scheme)
                break
        if candidates is None:
            candidates = pool[pool["oaid"] != row["oaid"]]
            match_level = "fallback"
        if candidates.empty:
            raise ValueError("Matched controls require at least two distinct publications")
        for _ in range(k):
            pub = candidates.sample(n=1, random_state=int(rng.integers(1, 999999))).iloc[0]
            control = replace_publication(row, pub, "within_domain_control")
            control["match_level"] = match_level
            rows.append(control)
    return pd.DataFrame(rows)


def build_pairs(df, n=50000, random_k=1, matched_k=1, seed=123):
    if "dataset" in df and not df.dataset.dropna().astype(str).str.lower().eq("body").all():
        raise ValueError("Validation input must contain body-only citations")
    df = df.drop_duplicates(["patent_id", "oaid"]).reset_index(drop=True)
    cited = sample_cited(df, n, seed).copy()
    if cited.empty:
        raise ValueError("No cited pairs")
    cited["pair_role"] = "cited"
    cited["control_type"] = "cited"
    cited["original_patent_id"] = cited["patent_id"]
    cited["original_oaid"] = cited["oaid"]
    pool = df.drop_duplicates("oaid").reset_index(drop=True)
    parts = [cited]
    if random_k:
        parts.append(random_controls(cited, pool, random_k, seed + 1))
    if matched_k:
        parts.append(matched_controls(cited, pool, matched_k, seed + 2))
    out = pd.concat(parts, ignore_index=True)
    out["validation_pair_id"] = np.arange(len(out)) + 1
    return out


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--n-cited", type=int, default=50000)
    parser.add_argument("--random-controls", type=int, default=1)
    parser.add_argument("--matched-controls", type=int, default=1)
    parser.add_argument("--seed", type=int, default=123)
    args = parser.parse_args()
    if args.n_cited < 1 or min(args.random_controls, args.matched_controls) < 0:
        parser.error("Invalid sample sizes")
    df = read_pairs(args.input)
    out = build_pairs(df, args.n_cited, args.random_controls, args.matched_controls, args.seed)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    out.to_json(args.output, orient="records", lines=True, force_ascii=False)
    print(out.control_type.value_counts().to_string())
    controls = out[out.control_type.ne("cited")]
    observed_pairs = pd.MultiIndex.from_frame(df[["patent_id", "oaid"]])
    control_pairs = pd.MultiIndex.from_frame(controls[["patent_id", "oaid"]])
    print("Controls overlapping input cited pairs:", int(control_pairs.isin(observed_pairs).sum()))
    if "match_level" in out:
        print(out.loc[out.control_type.eq("within_domain_control"), "match_level"].value_counts().to_string())


if __name__ == "__main__":
    main()
