# scripts/08_rejoin_with_rich_metadata.R
# Rejoin lightweight/rich OpenAlex metadata to scored patent-publication pairs.

library(tidyverse)
source("00_config.R")
source(file.path(CODE_ROOT, "R/functions_io.R"))

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) stop("Missing scores_enriched.rds. Run scripts/05_join_openalex_metadata.R first.")

scores <- readRDS(scores_path)
if (!"similarity" %in% names(scores) && "semantic_similarity" %in% names(scores)) {
  scores <- scores |> mutate(similarity = semantic_similarity)
}

light_path <- file.path(DIR_INTER, "openalex_rich_metadata_light.rds")
raw_path   <- file.path(DIR_INTER, "openalex_rich_metadata_raw.rds")
batch_light_path <- file.path(DIR_INTER, "openalex_rich_metadata_light_batches.rds")

if (file.exists(light_path)) {
  message("Reading lightweight rich metadata: ", light_path)
  rich_meta <- readRDS(light_path)
} else if (file.exists(batch_light_path)) {
  message("Building lightweight rich metadata from batches: ", batch_light_path)
  raw <- readRDS(batch_light_path)
  rich_meta <- raw |> purrr::compact() |> bind_rows() |> distinct(work_id, .keep_all = TRUE)
  saveRDS(rich_meta, light_path)
} else if (file.exists(raw_path)) {
  message("Reading raw openalexR rich metadata: ", raw_path)
  raw <- readRDS(raw_path)
  nm <- names(raw)
  rich_meta <- raw |>
    transmute(
      work_id = if ("id" %in% nm) as.character(id) else NA_character_,
      doi = if ("doi" %in% nm) as.character(doi) else NA_character_,
      title = if ("display_name" %in% nm) as.character(display_name) else NA_character_,
      publication_year = if ("publication_year" %in% nm) as.integer(publication_year) else NA_integer_,
      publication_date = if ("publication_date" %in% nm) as.character(publication_date) else NA_character_,
      cited_by_count = if ("cited_by_count" %in% nm) as.numeric(cited_by_count) else NA_real_,
      fwci = if ("fwci" %in% nm) as.numeric(fwci) else NA_real_,
      source_display_name = if ("primary_location.source.display_name" %in% nm) as.character(`primary_location.source.display_name`) else NA_character_,
      source_id = if ("primary_location.source.id" %in% nm) as.character(`primary_location.source.id`) else NA_character_,
      source_type = if ("primary_location.source.type" %in% nm) as.character(`primary_location.source.type`) else NA_character_,
      publisher = if ("primary_location.source.host_organization_name" %in% nm) as.character(`primary_location.source.host_organization_name`) else NA_character_,
      subfield_id = if ("primary_topic.subfield.id" %in% nm) as.character(`primary_topic.subfield.id`) else NA_character_,
      subfield_name = if ("primary_topic.subfield.display_name" %in% nm) as.character(`primary_topic.subfield.display_name`) else NA_character_,
      field_id = if ("primary_topic.field.id" %in% nm) as.character(`primary_topic.field.id`) else NA_character_,
      field_name = if ("primary_topic.field.display_name" %in% nm) as.character(`primary_topic.field.display_name`) else NA_character_,
      domain_id_rich = if ("primary_topic.domain.id" %in% nm) as.character(`primary_topic.domain.id`) else NA_character_,
      domain_name_rich = if ("primary_topic.domain.display_name" %in% nm) as.character(`primary_topic.domain.display_name`) else NA_character_
    ) |>
    distinct(work_id, .keep_all = TRUE)
} else {
  stop("No rich metadata file found. Run scripts/07_fetch_openalex_rich_metadata.R first.")
}

rich_meta <- rich_meta |>
  mutate(
    work_id = as.character(work_id),
    work_id = if_else(str_detect(work_id, "^W\\d+"), paste0("https://openalex.org/", work_id), work_id),
    oa_status_rich = if ("oa_status_rich" %in% names(.)) as.character(oa_status_rich) else NA_character_
  ) |>
  distinct(work_id, .keep_all = TRUE)

scores_rich <- scores |>
  left_join(rich_meta, by = "work_id", suffix = c("", ".rich")) |>
  mutate(
    publication_year = coalesce(publication_year, publication_year.rich),
    fwci = coalesce(fwci, fwci.rich),
    source_display_name = coalesce(source_display_name, source_display_name.rich),
    publisher = coalesce(publisher, publisher.rich),
    subfield_id = coalesce(subfield_id, subfield_id.rich),
    subfield_name = coalesce(subfield_name, subfield_name.rich),
    domain_id = coalesce(as.character(domain_id), as.character(domain_id_rich)),
    domain_name = coalesce(domain_name, domain_name_rich),
    oa_status = coalesce(as.character(oa_status), oa_status_rich),
    oa_status = factor(str_to_lower(oa_status), levels = OA_LEVELS),
    dataset = factor(as.character(dataset), levels = DATASET_LEVELS),
    similarity = if ("similarity" %in% names(.)) similarity else semantic_similarity
  ) |>
  select(-matches("\\.rich$"))

saveRDS(scores_rich, file.path(DIR_INTER, "scores_enriched_rich.rds"))

scores_full_rich <- scores_rich |>
  filter(!is.na(oa_status), is.finite(similarity))

saveRDS(scores_full_rich, file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds"))

diag <- tibble(
  variable = c(
    "publication_year", "fwci", "source_display_name", "publisher",
    "subfield_id", "subfield_name", "domain_name", "oa_status",
    "patent_id", "work_id", "dataset", "similarity"
  )
) |>
  mutate(
    present = variable %in% names(scores_rich),
    n_missing = map_int(variable, ~ if (.x %in% names(scores_rich)) sum(is.na(scores_rich[[.x]])) else NA_integer_),
    pct_missing = map_dbl(variable, ~ if (.x %in% names(scores_rich)) mean(is.na(scores_rich[[.x]])) else NA_real_)
  )

write_csv(diag, file.path(DIR_CHECKS, "model_variable_availability_after_rich_metadata.csv"))
print(diag)
message("Saved enriched rich scored pairs: ", nrow(scores_full_rich), " rows.")
