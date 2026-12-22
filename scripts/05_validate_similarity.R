# 05_validate_similarity.R — validation / diagnostics for SPECTER2 scores
# This script does not create artificial controls. It first checks the scored
# cited pairs and produces publication diagnostics. Random or matched
# non-cited controls should be added later if embeddings/text pairs are available.

library(tidyverse)
source("00_config.R")
source(file.path(CODE_ROOT, "R/functions_io.R"))
source(file.path(CODE_ROOT, "R/functions_similarity.R"))

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) {
  stop("Missing scores_enriched.rds. Run scripts/05_join_openalex_metadata.R first.")
}

scores <- readRDS(scores_path) |>
  ensure_similarity_column() |>
  filter(!is.na(similarity)) |>
  mutate(
    dataset = factor(dataset, levels = DATASET_LEVELS),
    oa_status = factor(as.character(oa_status), levels = OA_LEVELS)
  )

# Save corrected enriched table with canonical `similarity` column.
saveRDS(scores, file.path(DIR_INTER, "scores_enriched.rds"))

basic <- similarity_basic_summary(scores)
oa_sum <- similarity_oa_summary(scores)

write_csv(basic, file.path(DIR_TABLES, "table_S1_similarity_basic_summary.csv"))
write_csv(oa_sum, file.path(DIR_TABLES, "table_S2_similarity_by_oa_and_position.csv"))

# Non-parametric global test across citation positions.
kw_position <- broom::tidy(kruskal.test(similarity ~ dataset, data = scores))
write_csv(kw_position, file.path(DIR_TABLES, "table_S3_similarity_kruskal_by_position.csv"))

# Pairwise Wilcoxon. For speed, use at most 100k per position if needed.
set.seed(SEED)
scores_for_tests <- scores |>
  group_by(dataset) |>
  slice_sample(n = min(n(), 100000)) |>
  ungroup()

pw <- pairwise.wilcox.test(
  scores_for_tests$similarity,
  scores_for_tests$dataset,
  p.adjust.method = "BH"
)

pw_tbl <- as.data.frame(as.table(pw$p.value)) |>
  as_tibble() |>
  rename(group1 = Var1, group2 = Var2, p_adj = Freq) |>
  filter(!is.na(p_adj))
write_csv(pw_tbl, file.path(DIR_TABLES, "table_S4_pairwise_wilcox_by_position.csv"))

# Diagnostic: sample sizes by OA and citation position, crucial for Diamond OA.
oa_n <- scores |>
  count(dataset, oa_status, name = "n_pairs") |>
  group_by(dataset) |>
  mutate(share = n_pairs / sum(n_pairs)) |>
  ungroup()
write_csv(oa_n, file.path(DIR_TABLES, "table_S5_sample_size_by_oa_position.csv"))

print(basic)
print(oa_sum)
print(oa_n)
