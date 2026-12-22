"""Compute SPECTER2 scores for an existing patent-publication abstract-pair file."""
import argparse
from pathlib import Path
from semantic_similarity import read_pairs, score_specter2


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--batch-size", type=int, default=32)
    parser.add_argument("--device", default=None, help="cpu or cuda; default is automatic")
    args = parser.parse_args()
    if args.batch_size <= 0:
        parser.error("--batch-size must be positive")
    df = read_pairs(args.input)
    result = df[["patent_id", "oaid"]].copy()
    # Float32 cosine scores stored in the original main-score CSV as Python floats.
    result["semantic_similarity"] = score_specter2(df, args.batch_size, 512, args.device).astype(float)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    result.to_csv(args.output, index=False)
    print(f"Saved {len(result):,} scores to {args.output}")


if __name__ == "__main__":
    main()
