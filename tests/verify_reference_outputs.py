"""Check internal consistency of the archived article outputs (not model reproduction)."""
from pathlib import Path
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[1] / "reference_outputs"


def load(name):
    return pd.read_csv(ROOT / (name + ".csv"))


h1 = load("figure_1_H1_by_domain")
assert len(h1) == 72
assert not h1.duplicated(["dataset", "domain_name", "oa_status"]).any()
np.testing.assert_allclose(h1.share_dataset, h1.n_dataset / h1.total_dataset_domain)
np.testing.assert_allclose(h1.share_openalex, h1.n_openalex / h1.total_openalex_domain)
np.testing.assert_allclose(h1.log2_enrichment, np.log2(h1.share_dataset / h1.share_openalex))
s = load("figure_2_H1_summary").set_index(["dataset", "oa_status"])
assert len(s) == 18
for key, group in h1.groupby(["dataset", "oa_status"]):
    weights = group.total_dataset_domain
    observed = np.average(group.share_dataset, weights=weights)
    baseline = np.average(group.share_openalex, weights=weights)
    np.testing.assert_allclose(s.loc[key, "log2_enrichment_weighted"], np.log2(observed / baseline))

cov = load("table_S5_coverage").set_index("dataset")
assert cov.n_full_links.sum() == 32696577
assert cov.n_scored_all.sum() == 2272444
assert cov.n_scored_with_OA.sum() == 2271269
assert cov.n_missing_OA.sum() == 1175
np.testing.assert_array_equal(cov.n_scored_all, cov.n_scored_with_OA + cov.n_missing_OA)
np.testing.assert_allclose(cov.scored_share_of_full_links, cov.n_scored_all / cov.n_full_links)

tail = load("table_S8_tail_concentration")
assert len(tail) == 18
np.testing.assert_array_equal(tail.groupby("dataset").n.sum().sort_index(), cov.n_scored_with_OA.sort_index())
assert tail.rate_top5_global.ge(tail.rate_top1_global).all()
assert tail.rate_top5_within_position.ge(tail.rate_top1_within_position).all()
thr = load("tail_thresholds")
assert round(thr.global_p95.iloc[0], 3) == 0.928
assert round(thr.global_p99.iloc[0], 3) == 0.942
assert thr.global_p95.nunique() == thr.global_p99.nunique() == 1

val = load("table_2_S1A_validation").set_index("method")
assert val.n_cited.eq(50000).all() and val.n_controls.eq(100000).all()
assert round(val.loc["sim_sbert_mini", "auc"], 3) == 0.906
assert round(val.loc["sim_specter2", "auc"], 3) == 0.894
assert round(val.loc["sim_tfidf", "auc"], 3) == 0.807
m = load("table_3_S3_model_specifications")
assert len(m) == 5
contrasts = load("table_4_S4_OA_contrasts")
m2 = contrasts[contrasts.model_id.eq("M2_closed_ref_subfield_year_FE")]
assert len(m2) == 15
assert m2.conf_low.le(m2.estimate).all() and m2.conf_high.ge(m2.estimate).all()
assert set(m2.oa_status) == {"bronze", "green", "hybrid", "gold", "diamond"}
print("PASS: H1 cell values and weighted summary, coverage and tail counts, thresholds, validation AUCs and M2 contrasts.")
