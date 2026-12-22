# functions_io.R — robust file inventory helpers

suppressPackageStartupMessages({
  library(tidyverse)
  library(fs)
  library(readr)
})

list_candidate_files <- function(roots, exts = c("csv", "rds", "tsv", "gz")) {
  roots <- roots[fs::dir_exists(roots)]
  if (length(roots) == 0) return(tibble(path = character()))

  map_dfr(roots, function(root) {
    message("Scanning: ", root)
    x <- tryCatch(
      fs::dir_ls(root, recurse = TRUE, type = "file", fail = FALSE),
      error = function(e) character()
    )
    tibble(path = as.character(x), root = root)
  }) |>
    filter(str_detect(path, regex(paste0("\\.(", paste(exts, collapse = "|"), ")$"), ignore_case = TRUE))) |>
    mutate(
      path_norm = normalizePath(path, winslash = "/", mustWork = FALSE),
      filename = basename(path_norm),
      size_mb = suppressWarnings(as.numeric(fs::file_size(path_norm)) / 1024^2),
      modified = suppressWarnings(as.character(fs::file_info(path_norm)$modification_time))
    ) |>
    distinct(path_norm, .keep_all = TRUE)
}

match_patterns <- function(files_tbl, patterns, data_root = DATA_ROOT) {
  map_dfr(names(patterns), function(object) {
    pats <- patterns[[object]]
    if (nrow(files_tbl) == 0) {
      return(tibble(object = object, rank = NA_integer_, filename = NA_character_, path = NA_character_, root = NA_character_, size_mb = NA_real_, modified = NA_character_))
    }
    hits <- files_tbl |>
      filter(reduce(map(pats, ~ str_detect(filename, regex(.x, ignore_case = TRUE))), `|`)) |>
      arrange(
        desc(str_starts(path_norm, fixed(data_root))),
        desc(size_mb),
        path_norm
      ) |>
      mutate(object = object, rank = row_number()) |>
      select(object, rank, filename, path = path_norm, root, size_mb, modified)
    if (nrow(hits) == 0) {
      tibble(object = object, rank = NA_integer_, filename = NA_character_, path = NA_character_, root = NA_character_, size_mb = NA_real_, modified = NA_character_)
    } else {
      hits
    }
  })
}

manual_override_inventory <- function(overrides) {
  if (length(overrides) == 0) return(tibble(object = character(), path = character(), source = character()))
  imap_dfr(overrides, function(path, object) {
    if (is.null(path) || is.na(path) || !nzchar(path) || !file.exists(path)) {
      warning("Manual override ignored for ", object, ": file does not exist: ", path)
      return(tibble())
    }
    tibble(object = object, path = normalizePath(path, winslash = "/", mustWork = FALSE), source = "manual_override")
  })
}

read_any <- function(path, n_max = Inf) {
  stopifnot(!is.na(path), file.exists(path))
  if (str_detect(path, "\\.rds$")) return(readRDS(path))
  if (str_detect(path, "\\.csv(\\.gz)?$")) return(readr::read_csv(path, n_max = n_max, show_col_types = FALSE))
  if (str_detect(path, "\\.tsv(\\.gz)?$")) return(readr::read_tsv(path, n_max = n_max, show_col_types = FALSE))
  stop("Unsupported file type: ", path)
}

quick_structure <- function(path) {
  out <- tryCatch({
    obj <- read_any(path, n_max = 500)
    if (is.list(obj) && !is.data.frame(obj)) {
      obj2 <- tryCatch(dplyr::bind_rows(obj), error = function(e) NULL)
      if (!is.null(obj2)) obj <- obj2
    }
    tibble(
      path = path,
      class = paste(class(obj), collapse = ";"),
      n_rows_preview = ifelse(is.data.frame(obj), nrow(obj), length(obj)),
      n_cols_preview = ifelse(is.data.frame(obj), ncol(obj), NA_integer_),
      columns = ifelse(is.data.frame(obj), paste(names(obj), collapse = " | "), NA_character_)
    )
  }, error = function(e) {
    tibble(path = path, class = NA_character_, n_rows_preview = NA_integer_, n_cols_preview = NA_integer_, columns = paste("ERROR:", conditionMessage(e)))
  })
  out
}

find_loose_candidates <- function(files_tbl) {
  if (nrow(files_tbl) == 0) return(tibble())
  files_tbl |>
    filter(str_detect(filename, regex("similarity|specter|openalex|oax|domain|patent|abstract|family|inventor|assignee|location|merge3|pcs", ignore_case = TRUE))) |>
    arrange(desc(size_mb), filename) |>
    select(filename, path = path_norm, root, size_mb, modified)
}

known_path_inventory <- function(known_paths) {
  if (length(known_paths) == 0) return(tibble(object = character(), path = character(), source = character()))
  imap_dfr(known_paths, function(paths, object) {
    paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)
    paths <- paths[file.exists(paths)]
    if (length(paths) == 0) return(tibble())
    tibble(object = object, path = paths[1], source = "auto_known_path")
  })
}

choose_inventory <- function(inventory, overrides = list(), known_paths = list()) {
  auto <- inventory |>
    filter(!is.na(path)) |>
    group_by(object) |>
    slice_min(rank, n = 1, with_ties = FALSE) |>
    ungroup() |>
    transmute(object, path, source = "auto_pattern")

  known <- known_path_inventory(known_paths)
  manual <- manual_override_inventory(overrides)

  bind_rows(manual, known, auto) |>
    mutate(priority = case_when(
      source == "manual_override" ~ 0L,
      source == "auto_known_path" ~ 1L,
      TRUE ~ 2L
    )) |>
    arrange(object, priority) |>
    group_by(object) |>
    slice(1) |>
    ungroup() |>
    select(object, path, source)
}
