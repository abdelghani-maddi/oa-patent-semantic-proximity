# 06_sampling_design.R — sample scored pairs for sensitivity analyses
# Main analyses should use the full scored table when feasible.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("00_config.R")
source(file.path(CODE_ROOT, "R/functions_sampling.R"))

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) stop("Missing scores_enriched.rds. Run scripts/05_join_openalex_metadata.R first.")

scores_enriched <- readRDS(scores_path) %>%
  mutate(
    similarity = dplyr::coalesce(
      if ("similarity" %in% names(.)) .data$similarity else NA_real_,
      if ("semantic_similarity" %in% names(.)) .data$semantic_similarity else NA_real_
    ),
    dataset = factor(dataset, levels = DATASET_LEVELS),
    oa_status = factor(as.character(oa_status), levels = OA_LEVELS)
  ) %>%
  filter(!is.na(oa_status), is.finite(similarity))

if (nrow(scores_enriched) == 0) {
  stop("No scored pairs with OA status and finite similarity. Inspect openalex_matching_diagnostics.csv.")
}

# Full scored pairs remain the preferred analytical data when feasible.
saveRDS(scores_enriched, file.path(DIR_INTER, "semantic_full_scored_pairs.rds"))

# A single stratified sample for quick exploration.
sample_strat <- stratified_sample(
  scores_enriched,
  n_per_dataset = N_SAMPLE_PER_POSITION,
  seed = SEED,
  strata = c("oa_status", "domain_name")
)

# Replicated samples for robustness checks.
sample_reps <- stratified_samples_replicated(
  scores_enriched,
  n_per_dataset = N_SAMPLE_PER_POSITION,
  n_replicates = N_SAMPLE_REPLICATES,
  seed = SEED,
  strata = c("oa_status", "domain_name")
)

saveRDS(sample_strat, file.path(DIR_INTER, "semantic_stratified_sample.rds"))
saveRDS(sample_reps, file.path(DIR_INTER, "semantic_stratified_samples_replicated.rds"))

# Diagnostic propre de l'échantillonnage
sample_diag_full <- scores_enriched %>%
  count(dataset, name = "n") %>%
  mutate(
    type = "full",
    n_min = n,
    n_max = n,
    n_label = as.character(n)
  ) %>%
  select(type, dataset, n_min, n_max, n_label)

sample_diag_once <- sample_strat %>%
  count(dataset, name = "n") %>%
  mutate(
    type = "sample_once",
    n_min = n,
    n_max = n,
    n_label = as.character(n)
  ) %>%
  select(type, dataset, n_min, n_max, n_label)

sample_diag_reps <- sample_reps %>%
  count(sample_replicate, dataset, name = "n") %>%
  group_by(dataset) %>%
  summarise(
    n_min = min(n, na.rm = TRUE),
    n_max = max(n, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    type = "replicate_range",
    n_label = paste0(n_min, "–", n_max)
  ) %>%
  select(type, dataset, n_min, n_max, n_label)

sample_diag <- bind_rows(
  sample_diag_full,
  sample_diag_once,
  sample_diag_reps
) %>%
  arrange(dataset, type)

write_csv(sample_diag, file.path(DIR_CHECKS, "sampling_diagnostics.csv"))

print(sample_diag)

sample_strata_diag <- sample_strat %>%
  count(dataset, oa_status, domain_name, name = "n_sample") %>%
  arrange(dataset, oa_status, domain_name)

write_csv(
  sample_strata_diag,
  file.path(DIR_CHECKS, "sampling_strata_diagnostics.csv")
)

print(sample_strat %>% count(dataset))
