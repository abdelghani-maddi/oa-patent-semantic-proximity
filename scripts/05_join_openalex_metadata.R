source("00_config.R")
source("R/functions_io.R")
source("R/functions_cleaning.R")

inventory <- read_csv(file.path(DIR_CHECKS, "input_file_inventory_chosen.csv"), show_col_types = FALSE)
get_path <- function(obj) inventory$path[inventory$object == obj][1]

scores_master <- readRDS(file.path(DIR_INTER, "scores_master.rds"))
if (nrow(scores_master) == 0) stop("scores_master.rds is empty.")

# 1) OA/domain metadata from domain files. These are often the cleanest objects in your folder.
domain_paths <- list(
  Front = get_path("front_domains"),
  Body  = get_path("body_domains"),
  Both  = get_path("both_domains")
)

domain_meta <- imap_dfr(domain_paths, function(path, dataset) {
  if (is.na(path) || !file.exists(path)) return(tibble())
  message("Reading domain table for ", dataset, ": ", path)
  readRDS(path) |> standardize_domain_table(dataset_name = dataset)
})

# 2) Fallback / complement from works_domains_long.
wd_path <- get_path("works_domains_long")
wd_meta <- tibble()
if (!is.na(wd_path) && file.exists(wd_path)) {
  message("Reading works_domains_long: ", wd_path)
  wd <- readRDS(wd_path)
  wd_meta <- standardize_domain_table(wd, dataset_name = NA_character_)
}

oa_meta <- bind_rows(domain_meta, wd_meta) |>
  filter(!is.na(work_id)) |>
  group_by(work_id) |>
  summarise(
    oa_status = first_non_missing(oa_status),
    domain_id = first_non_missing(domain_id),
    domain_name = first_non_missing(domain_name),
    .groups = "drop"
  )

if (nrow(oa_meta) == 0) {
  warning("No OA/domain metadata found from domain files or works_domains_long.")
  oa_meta <- tibble(work_id = character(), oa_status = character(), domain_id = character(), domain_name = character())
}

# 3) Richer OpenAlex metadata from oax_* files, if present.
oax_paths <- c(get_path("oax_front"), get_path("oax_body"), get_path("oax_both"), get_path("oax_all"))
oax_paths <- oax_paths[!is.na(oax_paths) & file.exists(oax_paths)]

rich_meta <- empty_openalex_metadata()
if (length(oax_paths) > 0) {
  rich_meta <- map_dfr(oax_paths, ~ {
    message("Reading OpenAlex rich metadata: ", .x)
    obj <- readRDS(.x)
    if (is.list(obj) && !is.data.frame(obj)) obj <- bind_rows(obj)
    extract_openalex_metadata(obj)
  }) |>
    group_by(work_id) |>
    summarise(across(everything(), first_non_missing), .groups = "drop")
} else {
  message("No oax_* files found. Continuing with OA/domain metadata only.")
}

meta <- full_join(oa_meta, rich_meta, by = "work_id", suffix = c("", ".rich")) |>
  mutate(
    oa_status = coalesce(oa_status, oa_status.rich),
    domain_name = coalesce(domain_name, domain_name.rich),
    domain_id = coalesce(as.character(domain_id), as.character(domain_id.rich)),
    publication_year = publication_year,
    fwci = fwci,
    source_display_name = source_display_name,
    publisher = publisher,
    subfield_id = subfield_id,
    subfield_name = subfield_name
  ) |>
  select(-matches("\\.rich$")) |>
  distinct(work_id, .keep_all = TRUE)

scores_enriched <- scores_master |>
  left_join(meta, by = "work_id") |>
  mutate(
    oa_status = str_to_lower(as.character(oa_status)),
    oa_status = factor(oa_status, levels = OA_LEVELS),
    dataset = factor(dataset, levels = DATASET_LEVELS)
  )

match_diag <- scores_enriched |>
  group_by(dataset) |>
  summarise(
    n_pairs = n(),
    n_missing_oa = sum(is.na(oa_status)),
    pct_missing_oa = mean(is.na(oa_status)),
    n_missing_domain = sum(is.na(domain_name)),
    pct_missing_domain = mean(is.na(domain_name)),
    n_missing_year = sum(is.na(publication_year)),
    pct_missing_year = mean(is.na(publication_year)),
    n_missing_source = sum(is.na(source_display_name)),
    pct_missing_source = mean(is.na(source_display_name)),
    .groups = "drop"
  )

saveRDS(meta, file.path(DIR_INTER, "openalex_metadata_harmonized.rds"))
saveRDS(scores_enriched, file.path(DIR_INTER, "scores_enriched.rds"))
write_csv(match_diag, file.path(DIR_CHECKS, "openalex_matching_diagnostics.csv"))
print(match_diag)
