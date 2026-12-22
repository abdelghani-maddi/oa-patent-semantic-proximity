source("00_config.R")

known <- FILE_AUTO_KNOWN_PATHS
manual <- FILE_MANUAL_OVERRIDES

check_tbl <- purrr::imap_dfr(known, function(paths, object) {
  tibble::tibble(
    object = object,
    path = normalizePath(paths, winslash = "/", mustWork = FALSE),
    exists = file.exists(path),
    source = "auto_known_path"
  )
})

if (length(manual) > 0) {
  check_tbl <- dplyr::bind_rows(
    purrr::imap_dfr(manual, function(path, object) {
      tibble::tibble(object = object, path = normalizePath(path, winslash = "/", mustWork = FALSE), exists = file.exists(path), source = "manual_override")
    }),
    check_tbl
  )
}

readr::write_csv(check_tbl, file.path(DIR_CHECKS, "score_known_path_diagnostics.csv"))
print(check_tbl, n = Inf)
message("If scores_body or scores_both are FALSE here, either copy the files to DATA_ROOT or add exact paths in FILE_MANUAL_OVERRIDES in 00_config.R.")
