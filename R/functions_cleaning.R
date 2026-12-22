# functions_cleaning.R — standardisation helpers

suppressPackageStartupMessages(library(tidyverse))

first_existing_col <- function(nms, candidates) {
  hit <- candidates[candidates %in% nms][1]
  if (length(hit) == 0 || is.na(hit)) NA_character_ else hit
}

first_non_missing <- function(x) {
  y <- x[!is.na(x) & !(is.character(x) & !nzchar(x))]
  if (length(y) == 0) return(NA)
  y[[1]]
}

normalize_openalex_work_id <- function(x) {
  x <- as.character(x)
  x <- str_trim(x)
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x)
  xx <- x[ok]
  # accept URL, W123, or numeric 123
  w <- str_extract(xx, "W[0-9]+")
  no_w <- is.na(w) & str_detect(xx, "^[0-9]+$")
  w[no_w] <- paste0("W", xx[no_w])
  out[ok] <- if_else(!is.na(w), paste0("https://openalex.org/", w), NA_character_)
  out
}

normalize_patent_id_us <- function(x) {
  x <- as.character(x)
  x <- str_to_lower(str_trim(x))
  x[x %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_
  pid <- str_extract(x, "(?<=us-)[a-z]*[0-9]+|(?<=us)[a-z]*[0-9]+")
  # If the score file already stores PatentsView IDs without country prefix, keep them.
  pid <- if_else(is.na(pid) & str_detect(x, "^[a-z]*[0-9]+$"), x, pid)
  str_to_upper(pid)
}

normalize_position <- function(x) {
  # Robust standardisation for Marx & Fuegi / Reliance on Science `wherefound` values.
  # Expected values include: front, frontonly, front-only, body, bodyonly, body-only, both.
  x <- as.character(x)
  x <- stringr::str_to_lower(stringr::str_trim(x))
  x[x %in% c("", "na", "nan", "null", "none", "unknown")] <- NA_character_

  out <- dplyr::case_when(
    is.na(x) ~ NA_character_,
    stringr::str_detect(x, "both|front.*body|body.*front") ~ "Both",
    stringr::str_detect(x, "front") ~ "Front",
    stringr::str_detect(x, "body") ~ "Body",
    TRUE ~ NA_character_
  )
  factor(out, levels = c("Front", "Body", "Both"))
}

standardize_score_file <- function(df, dataset) {
  nms <- names(df)
  work_col <- first_existing_col(nms, c("work_id", "oaid", "oai", "openalex_id", "id"))
  patent_col <- first_existing_col(nms, c("patent_id", "patent", "patent_number"))
  sim_col <- first_existing_col(nms, c("semantic_similarity", "similarity", "cosine", "score"))

  if (any(is.na(c(work_col, patent_col, sim_col)))) {
    stop("Cannot standardize score file for ", dataset, ". Found columns: ", paste(nms, collapse = ", "))
  }

  df |>
    transmute(
      dataset = dataset,
      work_id = normalize_openalex_work_id(.data[[work_col]]),
      patent_id = normalize_patent_id_us(.data[[patent_col]]),
      semantic_similarity = as.numeric(.data[[sim_col]])
    ) |>
    filter(!is.na(work_id), !is.na(patent_id), is.finite(semantic_similarity)) |>
    distinct(dataset, work_id, patent_id, .keep_all = TRUE)
}

standardize_domain_table <- function(df, dataset_name = NA_character_) {
  nms <- names(df)
  work_col <- first_existing_col(nms, c("work_id", "id", "oaid", "oai", "openalex_id"))
  oa_col <- first_existing_col(nms, c("oa_status", "open_access.oa_status", "oa"))
  domain_col <- first_existing_col(nms, c("domain_name", "domain", "primary_topic.domain.display_name"))
  domain_id_col <- first_existing_col(nms, c("domain_id", "primary_topic.domain.id"))
  dataset_col <- first_existing_col(nms, c("dataset", "citation_position", "position"))

  if (is.na(work_col)) stop("No work_id-like column found in domain table. Columns: ", paste(nms, collapse = ", "))

  tibble(
    dataset = if (!is.na(dataset_col)) as.character(df[[dataset_col]]) else dataset_name,
    work_id = normalize_openalex_work_id(df[[work_col]]),
    oa_status = if (!is.na(oa_col)) as.character(df[[oa_col]]) else NA_character_,
    domain_id = if (!is.na(domain_id_col)) as.character(df[[domain_id_col]]) else NA_character_,
    domain_name = if (!is.na(domain_col)) as.character(df[[domain_col]]) else NA_character_
  ) |>
    mutate(
      dataset = case_when(
        str_detect(str_to_lower(dataset), "front") ~ "Front",
        str_detect(str_to_lower(dataset), "body") ~ "Body",
        str_detect(str_to_lower(dataset), "both") ~ "Both",
        TRUE ~ as.character(dataset)
      ),
      oa_status = str_to_lower(oa_status)
    ) |>
    filter(!is.na(work_id)) |>
    distinct(dataset, work_id, oa_status, domain_id, domain_name)
}

empty_openalex_metadata <- function() {
  tibble(
    work_id = character(),
    oa_status = character(),
    publication_year = integer(),
    fwci = numeric(),
    source_display_name = character(),
    publisher = character(),
    domain_id = character(),
    domain_name = character(),
    subfield_id = character(),
    subfield_name = character()
  )
}

extract_openalex_metadata <- function(df) {
  if (!is.data.frame(df) || nrow(df) == 0) return(empty_openalex_metadata())
  nms <- names(df)

  id_col <- first_existing_col(nms, c("id", "work_id", "oaid", "oai", "openalex_id"))
  if (is.na(id_col)) return(empty_openalex_metadata())

  oa_col <- first_existing_col(nms, c("oa_status", "open_access.oa_status"))
  year_col <- first_existing_col(nms, c("publication_year", "year"))
  fwci_col <- first_existing_col(nms, c("fwci", "cited_by_percentile.value", "citation_normalized_percentile.value"))
  source_col <- first_existing_col(nms, c("primary_location.source.display_name", "source_display_name", "journal", "host_venue.display_name"))
  publisher_col <- first_existing_col(nms, c("primary_location.source.host_organization_name", "publisher", "host_organization_name"))
  domain_col <- first_existing_col(nms, c("domain_name", "domain", "primary_topic.domain.display_name"))
  domain_id_col <- first_existing_col(nms, c("domain_id", "primary_topic.domain.id"))
  subfield_col <- first_existing_col(nms, c("subfield_name", "primary_topic.subfield.display_name"))
  subfield_id_col <- first_existing_col(nms, c("subfield_id", "primary_topic.subfield.id"))

  tibble(
    work_id = normalize_openalex_work_id(df[[id_col]]),
    oa_status = if (!is.na(oa_col)) as.character(df[[oa_col]]) else NA_character_,
    publication_year = if (!is.na(year_col)) as.integer(df[[year_col]]) else NA_integer_,
    fwci = if (!is.na(fwci_col)) suppressWarnings(as.numeric(df[[fwci_col]])) else NA_real_,
    source_display_name = if (!is.na(source_col)) as.character(df[[source_col]]) else NA_character_,
    publisher = if (!is.na(publisher_col)) as.character(df[[publisher_col]]) else NA_character_,
    domain_id = if (!is.na(domain_id_col)) as.character(df[[domain_id_col]]) else NA_character_,
    domain_name = if (!is.na(domain_col)) as.character(df[[domain_col]]) else NA_character_,
    subfield_id = if (!is.na(subfield_id_col)) as.character(df[[subfield_id_col]]) else NA_character_,
    subfield_name = if (!is.na(subfield_col)) as.character(df[[subfield_col]]) else NA_character_
  ) |>
    filter(!is.na(work_id)) |>
    group_by(work_id) |>
    summarise(across(everything(), first_non_missing), .groups = "drop")
}
