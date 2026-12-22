# scripts/06_selection_H1.R — OA enrichment vs OpenAlex baseline
# Purpose: answer H1 on selection into patent citations.

library(tidyverse)
source("00_config.R")
source(file.path(CODE_ROOT, "R/functions_io.R"))
source(file.path(CODE_ROOT, "R/functions_cleaning.R"))

inventory_path <- file.path(DIR_CHECKS, "input_file_inventory_chosen.csv")
if (!file.exists(inventory_path)) stop("Run scripts/01_inventory.R first.")
inventory <- readr::read_csv(inventory_path, show_col_types = FALSE)

get_path <- function(obj) inventory$path[inventory$object == obj][1]

# ---- Robust fallback for standardizing domain tables ----
if (!exists("standardize_domain_table")) {
  standardize_domain_table <- function(x, dataset_name = NA_character_) {
    nm <- names(x)
    work_col <- dplyr::case_when(
      "work_id" %in% nm ~ "work_id",
      "id" %in% nm ~ "id",
      TRUE ~ NA_character_
    )
    oa_col <- dplyr::case_when(
      "oa_status" %in% nm ~ "oa_status",
      TRUE ~ NA_character_
    )
    domain_id_col <- dplyr::case_when(
      "domain_id" %in% nm ~ "domain_id",
      "primary_topic.domain.id" %in% nm ~ "primary_topic.domain.id",
      TRUE ~ NA_character_
    )
    domain_name_col <- dplyr::case_when(
      "domain_name" %in% nm ~ "domain_name",
      "domain" %in% nm ~ "domain",
      TRUE ~ NA_character_
    )
    if (is.na(work_col) || is.na(oa_col)) {
      stop("Cannot standardize domain table. Columns are: ", paste(nm, collapse = ", "))
    }
    x |>
      transmute(
        dataset = if ("dataset" %in% nm) as.character(.data$dataset) else as.character(dataset_name),
        work_id = normalize_openalex_work_id(.data[[work_col]]),
        oa_status = str_to_lower(as.character(.data[[oa_col]])),
        domain_id = if (!is.na(domain_id_col)) as.character(.data[[domain_id_col]]) else NA_character_,
        domain_name = if (!is.na(domain_name_col)) as.character(.data[[domain_name_col]]) else NA_character_
      )
  }
}

domain_paths <- list(
  Front = get_path("front_domains"),
  Body  = get_path("body_domains"),
  Both  = get_path("both_domains")
)

dataset_domains <- purrr::imap_dfr(domain_paths, function(path, dataset) {
  if (is.na(path) || !file.exists(path)) {
    warning("Missing domain table for ", dataset)
    return(tibble())
  }
  message("Reading ", dataset, " domain table: ", path)
  readRDS(path) |> standardize_domain_table(dataset_name = dataset)
}) |>
  filter(!is.na(work_id), !is.na(oa_status), !is.na(domain_name)) |>
  mutate(
    dataset = factor(dataset, levels = DATASET_LEVELS),
    oa_status = factor(oa_status, levels = OA_LEVELS),
    domain_name = as.character(domain_name)
  )

if (nrow(dataset_domains) == 0) stop("No domain/OA data found for H1.")

# Count each work once within dataset × domain × OA status.
dataset_counts <- dataset_domains |>
  distinct(dataset, work_id, domain_name, oa_status) |>
  count(dataset, domain_name, oa_status, name = "n_dataset") |>
  group_by(dataset, domain_name) |>
  mutate(
    total_dataset_domain = sum(n_dataset),
    share_dataset = n_dataset / total_dataset_domain
  ) |>
  ungroup()

baseline_path <- get_path("oa_baseline_domains")
if (is.na(baseline_path) || !file.exists(baseline_path)) {
  stop("Missing oa_baseline_domains.rds.")
}
baseline_raw <- readRDS(baseline_path)

# Baseline is expected to contain domain/domain_name + oa_status + count.
baseline_names <- names(baseline_raw)
domain_name_col <- dplyr::case_when(
  "domain_name" %in% baseline_names ~ "domain_name",
  "domain" %in% baseline_names ~ "domain",
  TRUE ~ NA_character_
)
count_col <- dplyr::case_when(
  "count" %in% baseline_names ~ "count",
  "n" %in% baseline_names ~ "n",
  "baseline_count" %in% baseline_names ~ "baseline_count",
  TRUE ~ NA_character_
)
if (is.na(domain_name_col) || !"oa_status" %in% baseline_names || is.na(count_col)) {
  stop("Cannot identify baseline columns. Columns are: ", paste(baseline_names, collapse = ", "))
}

baseline <- baseline_raw |>
  transmute(
    domain_name = as.character(.data[[domain_name_col]]),
    oa_status = str_to_lower(as.character(oa_status)),
    n_openalex = as.numeric(.data[[count_col]])
  ) |>
  filter(!is.na(domain_name), !is.na(oa_status), !is.na(n_openalex)) |>
  mutate(oa_status = factor(oa_status, levels = OA_LEVELS)) |>
  group_by(domain_name) |>
  mutate(
    total_openalex_domain = sum(n_openalex, na.rm = TRUE),
    share_openalex = n_openalex / total_openalex_domain
  ) |>
  ungroup()

h1_enrichment <- dataset_counts |>
  left_join(baseline, by = c("domain_name", "oa_status")) |>
  mutate(
    enrichment_ratio = share_dataset / share_openalex,
    log2_enrichment = log2(enrichment_ratio),
    pp_diff = 100 * (share_dataset - share_openalex)
  ) |>
  arrange(dataset, domain_name, oa_status)

h1_summary <- h1_enrichment |>
  group_by(dataset, oa_status) |>
  summarise(
    n_dataset = sum(n_dataset, na.rm = TRUE),
    share_dataset_weighted = weighted.mean(share_dataset, total_dataset_domain, na.rm = TRUE),
    share_openalex_weighted = weighted.mean(share_openalex, total_dataset_domain, na.rm = TRUE),
    enrichment_ratio_weighted = share_dataset_weighted / share_openalex_weighted,
    log2_enrichment_weighted = log2(enrichment_ratio_weighted),
    pp_diff_weighted = 100 * (share_dataset_weighted - share_openalex_weighted),
    .groups = "drop"
  ) |>
  arrange(dataset, desc(enrichment_ratio_weighted))

write_csv(h1_enrichment, file.path(DIR_TABLES, "table_H1_enrichment_by_domain.csv"))
write_csv(h1_summary, file.path(DIR_TABLES, "table_H1_enrichment_summary.csv"))

print(h1_summary)

# Simple figure for quick checking
p <- h1_summary |>
  filter(!is.na(enrichment_ratio_weighted)) |>
  ggplot(aes(x = oa_status, y = enrichment_ratio_weighted)) +
  geom_col() +
  geom_hline(yintercept = 1, linetype = "dashed") +
  facet_wrap(~ dataset) +
  labs(
    title = "Relative representation of OA models in USPTO patent-publication links",
    subtitle = "Within-domain comparison to OpenAlex baseline",
    x = "OA status",
    y = "Relative ratio: patent-linked publications / OpenAlex baseline"
  ) +
  theme_minimal(base_size = 12)

ggsave(file.path(DIR_FIGURES, "fig_H1_enrichment_summary.png"), p, width = 10, height = 6, dpi = 300)
