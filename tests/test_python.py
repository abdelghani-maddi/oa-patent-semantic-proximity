"""Small input tests; no pretrained model downloads."""
import sys
import tempfile
import unittest
from pathlib import Path
import json
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "python"))
from build_validation_pairs import build_pairs
from semantic_similarity import read_pairs, score_tfidf, embed_and_score
from score_validation_pairs import resume_scores


def sample_data():
    return pd.DataFrame({
        "patent_id": ["1", "2", "3", "4"],
        "oaid": ["W1", "W2", "W3", "W4"],
        "patent_abstract": ["polymer membrane", "laser optics", "polymer membrane", "laser optics"],
        "pub_abstract": ["polymer membrane", "laser optics", "polymer membrane", "laser optics"],
        "dataset": ["Body"] * 4,
        "domain_name": ["A", "B", "A", "B"],
        "subfield_name": ["a", "b", "a", "b"],
        "publication_year": [2020] * 4,
    })


class Tests(unittest.TestCase):
    def test_controls(self):
        df = sample_data()
        a = build_pairs(df, n=4)
        b = build_pairs(df, n=4)
        pd.testing.assert_frame_equal(a, b)
        self.assertEqual(len(a), 12)
        self.assertEqual(a.control_type.value_counts().to_dict(),
                         {"cited": 4, "random_control": 4, "within_domain_control": 4})
        matched = a[a.control_type.eq("within_domain_control")]
        self.assertTrue(matched.oaid.ne(matched.original_oaid).all())
        self.assertTrue(matched.match_level.eq("subfield_name+publication_year").all())
        self.assertEqual(a.validation_pair_id.nunique(), 12)

    def test_tfidf(self):
        sim = score_tfidf(sample_data())
        np.testing.assert_allclose(sim, np.ones(4), atol=1e-6)

    def test_embeddings(self):
        def encode(texts):
            return np.array([[1., 0.] if "polymer" in t else [0., 1.] for t in texts])
        np.testing.assert_allclose(embed_and_score(sample_data(), encode), np.ones(4))

    def test_input_and_resume(self):
        with tempfile.TemporaryDirectory() as d:
            base = Path(d)
            path = base / "pairs.jsonl"
            sample_data().to_json(path, lines=True, orient="records")
            df = read_pairs(path)
            a = build_pairs(df, n=4)
            out = base / "scores.csv"
            a.assign(sim_tfidf=0.5).to_csv(out, index=False)
            fingerprint = {"sha256": "test"}
            out.with_suffix(".csv.input.json").write_text(json.dumps(fingerprint))
            resumed = resume_scores(a.copy(), out, fingerprint)
            self.assertTrue(resumed.sim_tfidf.eq(0.5).all())
            with self.assertRaises(ValueError):
                resume_scores(a.iloc[::-1].reset_index(drop=True), out, fingerprint)
            with self.assertRaises(ValueError):
                resume_scores(a, out, {"sha256": "different"})


if __name__ == "__main__":
    unittest.main()
