# 06_diagnose_score_columns.R — inspect score_enriched column names

library(tidyverse)
source("00_config.R")

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) stop("Run scripts/05_join_openalex_metadata.R first.")

scores <- readRDS(scores_path)

col_diag <- tibble(
  column = names(scores),
  class = map_chr(scores, ~ paste(class(.x), collapse = "/")),
  n_missing = map_int(scores, ~ sum(is.na(.x))),
  pct_missing = map_dbl(scores, ~ mean(is.na(.x))),
  example = map_chr(scores, ~ {
    y <- .x[!is.na(.x)]
    if (length(y) == 0) return(NA_character_)
    as.character(y[1])
  })
)

write_csv(col_diag, file.path(DIR_CHECKS, "scores_enriched_column_diagnostics.csv"))
print(col_diag, n = Inf)
