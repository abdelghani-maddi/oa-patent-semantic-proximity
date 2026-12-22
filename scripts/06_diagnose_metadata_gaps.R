# 06_diagnose_metadata_gaps.R — what is missing for fully adjusted models?

library(tidyverse)
source("00_config.R")

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) stop("Run scripts/05_join_openalex_metadata.R first.")
scores <- readRDS(scores_path)

needed_for_models <- c(
  "publication_year", "fwci", "source_display_name", "publisher",
  "subfield_id", "subfield_name", "domain_name", "oa_status",
  "patent_id", "work_id", "dataset", "similarity"
)

availability <- tibble(variable = needed_for_models) |>
  mutate(
    present = variable %in% names(scores),
    n_missing = map_int(variable, ~ if (.x %in% names(scores)) sum(is.na(scores[[.x]])) else NA_integer_),
    pct_missing = map_dbl(variable, ~ if (.x %in% names(scores)) mean(is.na(scores[[.x]])) else NA_real_)
  )

write_csv(availability, file.path(DIR_CHECKS, "model_variable_availability.csv"))
print(availability)

message("Interpretation: if publication_year/source/publisher/FWCI are 100% missing, the current enriched score table only supports OA/domain/position models. For fully adjusted models, import richer OpenAlex metadata or rebuild it from OpenAlex IDs.")
