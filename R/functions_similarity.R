# R/functions_similarity.R — helpers for semantic score columns

ensure_similarity_column <- function(df) {
  nms <- names(df)

  # Common names observed across exploratory scripts
  candidates <- c(
    "similarity",
    "semantic_similarity",
    "specter_similarity",
    "cosine_similarity",
    "score",
    "sim"
  )

  hit <- candidates[candidates %in% nms][1]

  if (is.na(hit)) {
    # Last-resort heuristic: any numeric column with similarity/sim in its name
    sim_like <- nms[stringr::str_detect(stringr::str_to_lower(nms), "similarity|sim")]
    sim_like <- sim_like[purrr::map_lgl(df[sim_like], is.numeric)]
    hit <- sim_like[1]
  }

  if (is.na(hit) || length(hit) == 0) {
    stop(
      "No semantic similarity column found. Available columns are: ",
      paste(names(df), collapse = ", ")
    )
  }

  if (hit != "similarity") {
    message("Using `", hit, "` as semantic similarity and creating `similarity`.")
    df <- dplyr::mutate(df, similarity = as.numeric(.data[[hit]]))
  } else {
    df <- dplyr::mutate(df, similarity = as.numeric(.data[["similarity"]]))
  }

  df
}

similarity_basic_summary <- function(df) {
  df |> 
    ensure_similarity_column() |>
    dplyr::filter(!is.na(similarity)) |>
    dplyr::group_by(dataset) |>
    dplyr::summarise(
      n_pairs = dplyr::n(),
      n_patents = dplyr::n_distinct(patent_id),
      n_works = dplyr::n_distinct(work_id),
      mean_similarity = mean(similarity, na.rm = TRUE),
      median_similarity = median(similarity, na.rm = TRUE),
      sd_similarity = sd(similarity, na.rm = TRUE),
      p05 = stats::quantile(similarity, 0.05, na.rm = TRUE),
      p25 = stats::quantile(similarity, 0.25, na.rm = TRUE),
      p75 = stats::quantile(similarity, 0.75, na.rm = TRUE),
      p95 = stats::quantile(similarity, 0.95, na.rm = TRUE),
      .groups = "drop"
    )
}

similarity_oa_summary <- function(df) {
  df |> 
    ensure_similarity_column() |>
    dplyr::filter(!is.na(similarity), !is.na(oa_status)) |>
    dplyr::group_by(dataset, oa_status) |>
    dplyr::summarise(
      n_pairs = dplyr::n(),
      n_patents = dplyr::n_distinct(patent_id),
      n_works = dplyr::n_distinct(work_id),
      mean_similarity = mean(similarity, na.rm = TRUE),
      median_similarity = median(similarity, na.rm = TRUE),
      sd_similarity = sd(similarity, na.rm = TRUE),
      .groups = "drop"
    )
}
