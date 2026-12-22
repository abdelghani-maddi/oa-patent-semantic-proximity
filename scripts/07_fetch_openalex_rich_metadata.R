# 07_fetch_openalex_rich_metadata_light.R
# Lightweight OpenAlex metadata fetch with selected fields only

library(tidyverse)
library(httr2)
library(jsonlite)

source("00_config.R")
OPENALEX_API_KEY <- Sys.getenv("OPENALEX_API_KEY")
OPENALEX_EMAIL   <- Sys.getenv("OPENALEX_EMAIL")

message("OpenAlex API key loaded: ", OPENALEX_API_KEY != "")
if (!nzchar(OPENALEX_API_KEY)) stop("Set OPENALEX_API_KEY in your environment before requesting live metadata.")

scores_path <- file.path(DIR_INTER, "scores_enriched.rds")
if (!file.exists(scores_path)) stop("Run scripts/05_join_openalex_metadata.R first.")

scores <- readRDS(scores_path)

work_ids <- scores |>
  distinct(work_id) |>
  filter(!is.na(work_id)) |>
  pull(work_id)

oa_ids <- stringr::str_replace(work_ids, "^https://openalex\\.org/", "")
oa_ids <- unique(oa_ids)

# Number of work IDs per request.
batch_size <- 100

out_file <- file.path(DIR_INTER, "openalex_rich_metadata_light_batches.rds")

if (file.exists(out_file)) {
  batches <- readRDS(out_file)
  batches <- purrr::compact(batches)
  
  done_ids <- batches |>
    purrr::map(~ if (is.null(.x) || nrow(.x) == 0 || !("work_id" %in% names(.x))) character() else .x$work_id) |>
    unlist(use.names = FALSE) |>
    stringr::str_replace("^https://openalex\\.org/", "") |>
    unique()
  
  remaining <- setdiff(oa_ids, done_ids)
  message("Already downloaded: ", length(done_ids), " works. Remaining: ", length(remaining))
} else {
  batches <- list()
  remaining <- oa_ids
  message("Starting new lightweight OpenAlex fetch for ", length(remaining), " works.")
}

fetch_openalex_batch_light <- function(ids_batch, max_tries = 5) {
  filter_value <- paste0("openalex:", paste(ids_batch, collapse = "|"))
  
  for (attempt in seq_len(max_tries)) {
    req <- httr2::request("https://api.openalex.org/works") |>
      httr2::req_url_query(
        filter = filter_value,
        per_page = length(ids_batch),
        select = paste(
          c(
            "id",
            "doi",
            "display_name",
            "publication_year",
            "publication_date",
            "cited_by_count",
            "fwci",
            "open_access",
            "primary_topic",
            "primary_location"
          ),
          collapse = ","
        ),
        api_key = OPENALEX_API_KEY,
        mailto = OPENALEX_EMAIL
      ) |>
      httr2::req_error(is_error = function(resp) FALSE)
    
    resp <- httr2::req_perform(req)
    status <- httr2::resp_status(resp)
    
    if (status == 200) {
      body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
      results <- body$results
      
      if (length(results) == 0) {
        return(tibble())
      }
      
      out <- purrr::map_dfr(results, function(x) {
        source <- x$primary_location$source
        topic  <- x$primary_topic
        
        tibble(
          work_id = x$id %||% NA_character_,
          doi = x$doi %||% NA_character_,
          title = x$display_name %||% NA_character_,
          publication_year = x$publication_year %||% NA_integer_,
          publication_date = x$publication_date %||% NA_character_,
          cited_by_count = x$cited_by_count %||% NA_real_,
          fwci = x$fwci %||% NA_real_,
          
          oa_status_rich = x$open_access$oa_status %||% NA_character_,
          is_oa_rich = x$open_access$is_oa %||% NA,
          
          source_id = source$id %||% NA_character_,
          source_display_name = source$display_name %||% NA_character_,
          source_type = source$type %||% NA_character_,
          publisher = source$host_organization_name %||% NA_character_,
          
          topic_id = topic$id %||% NA_character_,
          topic_name = topic$display_name %||% NA_character_,
          subfield_id = topic$subfield$id %||% NA_character_,
          subfield_name = topic$subfield$display_name %||% NA_character_,
          field_id = topic$field$id %||% NA_character_,
          field_name = topic$field$display_name %||% NA_character_,
          domain_id_rich = topic$domain$id %||% NA_character_,
          domain_name_rich = topic$domain$display_name %||% NA_character_
        )
      })
      
      return(out)
    }
    
    if (status == 429) {
      wait <- 60 * attempt
      message("429 Too Many Requests. Waiting ", wait, " seconds before retry...")
      Sys.sleep(wait)
    } else {
      message("OpenAlex HTTP status ", status, " on attempt ", attempt)
      Sys.sleep(10 * attempt)
    }
  }
  
  NULL
}

if (length(remaining) > 0) {
  chunks <- split(remaining, ceiling(seq_along(remaining) / batch_size))
  
  for (i in seq_along(chunks)) {
    ids_batch <- chunks[[i]]
    message("Fetching lightweight batch ", i, "/", length(chunks), " (", length(ids_batch), " IDs)")
    
    res <- fetch_openalex_batch_light(ids_batch)
    
    batches[[length(batches) + 1]] <- res
    saveRDS(purrr::compact(batches), out_file)
    
    Sys.sleep(1.5)
  }
}

raw <- readRDS(out_file)
meta <- raw |>
  purrr::compact() |>
  bind_rows() |>
  distinct(work_id, .keep_all = TRUE)

saveRDS(meta, file.path(DIR_INTER, "openalex_rich_metadata_light.rds"))

message("Saved lightweight rich metadata: ", nrow(meta), " works.")
