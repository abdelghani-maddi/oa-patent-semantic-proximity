# 00_paths_and_helpers.R
# Shared helpers for remaining QSS revision scripts

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
})

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

safe_dir <- function(x) {
  dir.create(x, recursive = TRUE, showWarnings = FALSE)
  invisible(x)
}

safe_write_csv <- function(x, path, ...) {
  safe_dir(dirname(path))
  readr::write_csv(x, path, ...)
  message("Saved: ", path)
  invisible(path)
}

find_first_existing <- function(paths) {
  paths <- paths[!is.na(paths)]
  out <- paths[file.exists(paths)]
  if (length(out) == 0) NA_character_ else out[[1]]
}

normalize_openalex_id <- function(x) {
  x <- as.character(x)
  x <- str_remove(x, "^https?://openalex\\.org/")
  x <- str_remove(x, "^W")
  na_if(str_trim(x), "")
}

normalize_id <- function(x) na_if(str_trim(as.character(x)), "")

pluck_chr <- function(x, path, default = NA_character_) {
  tryCatch({
    y <- purrr::pluck(x, !!!path)
    if (is.null(y) || length(y) == 0) default else as.character(y[[1]])
  }, error = function(e) default)
}

read_rds_flexible <- function(path) {
  obj <- readRDS(path)
  if (is.data.frame(obj)) return(obj)
  if (is.list(obj)) {
    dfs <- purrr::keep(obj, is.data.frame)
    if (length(dfs) > 0) return(bind_rows(dfs))
  }
  stop("Unsupported RDS object: ", path)
}

read_scores <- function(DIR_INTER) {
  p <- find_first_existing(c(
    file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds"),
    file.path(DIR_INTER, "semantic_full_scored_pairs.rds"),
    file.path(DIR_INTER, "scores_enriched_rich.rds"),
    file.path(DIR_INTER, "scores_enriched.rds")
  ))
  if (is.na(p)) stop("No semantic scored dataset found in ", DIR_INTER)
  message("Reading scores: ", p)
  x <- readRDS(p)
  if (!"similarity" %in% names(x) && "semantic_similarity" %in% names(x)) {
    x <- mutate(x, similarity = semantic_similarity)
  }
  if (!"work_id" %in% names(x) && "oaid" %in% names(x)) {
    x <- mutate(x, work_id = oaid)
  }
  x
}

prepare_vars <- function(x) {
  needed <- list(
    domain_name = NA_character_, subfield_name = NA_character_,
    source_display_name = NA_character_, source_id = NA_character_,
    publisher = NA_character_, publication_year = NA_integer_, fwci = NA_real_
  )
  for (nm in names(needed)) if (!nm %in% names(x)) x[[nm]] <- needed[[nm]]

  x %>%
    mutate(
      patent_id = normalize_id(patent_id),
      work_id = normalize_id(work_id),
      dataset = factor(as.character(dataset), levels = c("Front", "Body", "Both")),
      oa_status = factor(str_to_lower(as.character(oa_status)), levels = c("closed","bronze","green","hybrid","gold","diamond")),
      domain_name = normalize_id(domain_name),
      subfield_name = normalize_id(subfield_name),
      source_display_name = normalize_id(source_display_name),
      source_id = normalize_id(source_id),
      publisher = normalize_id(publisher),
      publication_year = suppressWarnings(as.integer(publication_year)),
      fwci = suppressWarnings(as.numeric(fwci)),
      log1p_fwci = log1p(pmax(fwci, 0))
    ) %>%
    filter(!is.na(patent_id), !is.na(work_id), !is.na(dataset), !is.na(oa_status), is.finite(similarity))
}

availability <- function(x, vars) {
  tibble(variable = vars) %>%
    mutate(
      present = variable %in% names(x),
      n_missing = map_int(variable, ~ if (.x %in% names(x)) sum(is.na(x[[.x]])) else NA_integer_),
      pct_missing = map_dbl(variable, ~ if (.x %in% names(x)) mean(is.na(x[[.x]])) else NA_real_),
      n_distinct_non_missing = map_int(variable, ~ if (.x %in% names(x)) n_distinct(x[[.x]], na.rm = TRUE) else NA_integer_)
    )
}

fmt_p <- function(p) case_when(is.na(p) ~ "", p < .001 ~ "<0.001", TRUE ~ sprintf("%.3f", p))
