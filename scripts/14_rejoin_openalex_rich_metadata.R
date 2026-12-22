# Join publication metadata to the scored patent-publication links.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
})

# Load your existing configuration and helpers
source("00_config.R")
source("scripts/00_paths_and_helpers.R")

message("==== 14. Rejoin OpenAlex rich metadata ====")

# 0. Output folders

DIR_FINAL <- file.path(OUTPUT_ROOT, "final_revision")
DIR_FINAL_TABLES <- file.path(DIR_FINAL, "tables")
DIR_FINAL_LOGS <- file.path(DIR_FINAL, "logs")

safe_dir(DIR_FINAL)
safe_dir(DIR_FINAL_TABLES)
safe_dir(DIR_FINAL_LOGS)

# 1. Small robust helpers

get_col <- function(df, col, default = NA) {
  # Safely return a column if it exists; otherwise return a vector of default values.
  if (col %in% names(df)) {
    df[[col]]
  } else {
    rep(default, nrow(df))
  }
}

get_first_existing_col <- function(df, cols, default = NA) {
  # Return the first existing column among several possible column names.
  hit <- cols[cols %in% names(df)]
  if (length(hit) == 0) {
    rep(default, nrow(df))
  } else {
    df[[hit[[1]]]]
  }
}

is_nested_list_col <- function(df, col) {
  col %in% names(df) && is.list(df[[col]]) && !is.data.frame(df[[col]])
}

pluck_chr_local <- function(x, path, default = NA_character_) {
  tryCatch({
    y <- purrr::pluck(x, !!!path)
    if (is.null(y) || length(y) == 0) default else as.character(y[[1]])
  }, error = function(e) default)
}

# 2. Read semantic-scored data

scores <- read_scores(DIR_INTER)

if (!"work_id" %in% names(scores) && "oaid" %in% names(scores)) {
  scores <- scores |> mutate(work_id = oaid)
}

scores <- scores |>
  mutate(
    oaid_norm = normalize_openalex_id(work_id)
  )

message("Semantic scored rows: ", nrow(scores))
message("Semantic scored unique works: ", n_distinct(scores$oaid_norm, na.rm = TRUE))

# 3. Read OpenAlex rich metadata

metadata_candidates <- c(
  file.path(DIR_INTER, "openalex_rich_metadata_light.rds"),
  file.path(DIR_INTER, "openalex_rich_metadata_light_batches.rds"),
  file.path(DIR_INTER, "openalex_rich_metadata.rds"),
  file.path(DIR_INTER, "openalex_rich_metadata_batches.rds"),
  file.path(DIR_INTER, "openalex_metadata.rds")
)

metadata_path <- find_first_existing(metadata_candidates)

if (is.na(metadata_path)) {
  warning("No OpenAlex rich metadata found. Saving current semantic scores without additional metadata.")
  rich <- prepare_vars(scores)

} else {

  message("Reading metadata: ", metadata_path)
  meta_raw <- read_rds_flexible(metadata_path)

  message("Metadata rows before cleaning: ", nrow(meta_raw))
  message("Metadata columns: ", paste(names(meta_raw), collapse = ", "))

  # OpenAlex ID column can have several names depending on the fetch script.
  id_col <- intersect(c("id", "work_id", "oaid", "openalex_id"), names(meta_raw))[1]

  if (is.na(id_col)) {
    stop(
      "Cannot identify OpenAlex ID column in metadata.\n",
      "Available columns are:\n",
      paste(names(meta_raw), collapse = ", ")
    )
  }

  meta <- meta_raw |>
    mutate(
      oaid_norm = normalize_openalex_id(.data[[id_col]]),

      publication_year_meta = suppressWarnings(as.integer(
        get_first_existing_col(cur_data_all(), c("publication_year", "year"), NA_integer_)
      )),

      fwci_meta = suppressWarnings(as.numeric(
        get_first_existing_col(cur_data_all(), c("fwci"), NA_real_)
      )),

      cited_by_count_meta = suppressWarnings(as.numeric(
        get_first_existing_col(cur_data_all(), c("cited_by_count"), NA_real_)
      ))
    )

  # 3a. Source / journal / publisher metadata

  if (is_nested_list_col(meta, "primary_location")) {
    meta <- meta |>
      mutate(
        source_display_name_meta = map_chr(primary_location, ~ pluck_chr_local(.x, list("source", "display_name"))),
        source_id_meta = map_chr(primary_location, ~ pluck_chr_local(.x, list("source", "id"))),
        publisher_meta = map_chr(primary_location, ~ pluck_chr_local(.x, list("source", "host_organization_name")))
      )
  } else {
    meta <- meta |>
      mutate(
        source_display_name_meta = as.character(get_first_existing_col(cur_data_all(), c("source_display_name", "source", "journal"), NA_character_)),
        source_id_meta = as.character(get_first_existing_col(cur_data_all(), c("source_id"), NA_character_)),
        publisher_meta = as.character(get_first_existing_col(cur_data_all(), c("publisher", "host_organization_name"), NA_character_))
      )
  }

  # 3b. Topic / domain / field / subfield metadata

  if (is_nested_list_col(meta, "primary_topic")) {
    meta <- meta |>
      mutate(
        domain_name_meta = map_chr(primary_topic, ~ pluck_chr_local(.x, list("domain", "display_name"))),
        field_name_meta = map_chr(primary_topic, ~ pluck_chr_local(.x, list("field", "display_name"))),
        subfield_name_meta = map_chr(primary_topic, ~ pluck_chr_local(.x, list("subfield", "display_name")))
      )
  } else {
    meta <- meta |>
      mutate(
        domain_name_meta = as.character(get_first_existing_col(cur_data_all(), c("domain_name", "domain"), NA_character_)),
        field_name_meta = as.character(get_first_existing_col(cur_data_all(), c("field_name", "field"), NA_character_)),
        subfield_name_meta = as.character(get_first_existing_col(cur_data_all(), c("subfield_name", "subfield"), NA_character_))
      )
  }

  # 3c. Keep one row per OpenAlex work

  meta_clean <- meta |>
    transmute(
      oaid_norm,
      publication_year_meta,
      fwci_meta,
      cited_by_count_meta,
      source_display_name_meta = normalize_id(source_display_name_meta),
      source_id_meta = normalize_openalex_id(source_id_meta),
      publisher_meta = normalize_id(publisher_meta),
      domain_name_meta = normalize_id(domain_name_meta),
      field_name_meta = normalize_id(field_name_meta),
      subfield_name_meta = normalize_id(subfield_name_meta)
    ) |>
    filter(!is.na(oaid_norm)) |>
    distinct(oaid_norm, .keep_all = TRUE)

  message("Metadata rows after cleaning: ", nrow(meta_clean))
  message("Metadata unique works: ", n_distinct(meta_clean$oaid_norm, na.rm = TRUE))

  safe_write_csv(
    availability(meta_clean, names(meta_clean)),
    file.path(DIR_FINAL_TABLES, "openalex_metadata_variable_availability.csv")
  )

  # 4. Rejoin metadata to scored data

  # Ensure optional columns exist in scores before coalescing.
  for (nm in c("publication_year", "fwci", "source_display_name", "source_id",
               "publisher", "domain_name", "field_name", "subfield_name")) {
    if (!nm %in% names(scores)) {
      scores[[nm]] <- NA
    }
  }

  rich <- scores |>
    left_join(meta_clean, by = "oaid_norm") |>
    mutate(
      publication_year = coalesce(
        suppressWarnings(as.integer(publication_year)),
        publication_year_meta
      ),
      fwci = coalesce(
        suppressWarnings(as.numeric(fwci)),
        fwci_meta
      ),
      source_display_name = coalesce(
        normalize_id(source_display_name),
        source_display_name_meta
      ),
      source_id = coalesce(
        normalize_id(source_id),
        source_id_meta
      ),
      publisher = coalesce(
        normalize_id(publisher),
        publisher_meta
      ),
      domain_name = coalesce(
        normalize_id(domain_name),
        domain_name_meta
      ),
      field_name = coalesce(
        normalize_id(field_name),
        field_name_meta
      ),
      subfield_name = coalesce(
        normalize_id(subfield_name),
        subfield_name_meta
      )
    ) |>
    select(-ends_with("_meta")) |>
    prepare_vars()
}

# 5. Diagnostics

vars_to_check <- c(
  "publication_year", "fwci", "source_display_name", "source_id",
  "publisher", "domain_name", "field_name", "subfield_name",
  "oa_status", "dataset", "patent_id", "work_id", "similarity"
)

coverage <- availability(rich, vars_to_check)

safe_write_csv(
  coverage,
  file.path(DIR_FINAL_TABLES, "rich_dataset_variable_availability.csv")
)

sample_sizes <- rich |>
  count(dataset, oa_status, name = "n_pairs") |>
  group_by(dataset) |>
  mutate(share = n_pairs / sum(n_pairs)) |>
  ungroup()

safe_write_csv(
  sample_sizes,
  file.path(DIR_FINAL_TABLES, "rich_dataset_sample_sizes_by_OA_position.csv")
)

unit_diag <- tibble(
  n_pairs = nrow(rich),
  n_patents = n_distinct(rich$patent_id),
  n_works = n_distinct(rich$work_id),
  mean_pairs_per_patent = nrow(rich) / n_distinct(rich$patent_id),
  mean_pairs_per_work = nrow(rich) / n_distinct(rich$work_id)
)

safe_write_csv(
  unit_diag,
  file.path(DIR_FINAL_TABLES, "rich_dataset_unit_of_analysis_diagnostics.csv")
)

# 6. Save

saveRDS(rich, file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds"))
saveRDS(rich, file.path(DIR_FINAL, "semantic_full_scored_pairs_rich.rds"))

message("Saved rich dataset:")
message(file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds"))
message(file.path(DIR_FINAL, "semantic_full_scored_pairs_rich.rds"))

message("==== 14 completed ====")
