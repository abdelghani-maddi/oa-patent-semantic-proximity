# Verification before archival release

- Python unit tests: four passed on small synthetic inputs (deterministic control-pair construction, TF-IDF, cosine scoring with mock normalized embeddings, and resume identity/fingerprint checks).
- Reference-output assertions: passed (72 H1 enrichment cells, 18 weighted summary cells, coverage and upper-tail counts, global thresholds, validation sample sizes/AUCs, and 15 M2 contrasts).
- Python sources: compiled successfully.
- R files: lexical bracket/quote balance inspected; an actual R runtime was unavailable in the archival environment. Run `Rscript tests/check_R.R` locally.
- Full SPECTER2 and MiniLM inference, R model re-estimation, and model-based figure regeneration have not been executed in this archival environment. The released plotting script is based on the recovered plotting code.
- The complete upstream dataset assembly and exact package/model snapshot versions have not been recovered.

These checks do not certify end-to-end computational reproduction of the article.
