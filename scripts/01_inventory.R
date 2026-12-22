source("00_config.R")
source("R/functions_io.R")

files <- list_candidate_files(SEARCH_ROOTS)
write_csv(find_loose_candidates(files), file.path(DIR_CHECKS, "loose_file_candidates.csv"))

inventory_all <- match_patterns(files, FILE_PATTERNS)
inventory_chosen <- choose_inventory(inventory_all, FILE_MANUAL_OVERRIDES, FILE_AUTO_KNOWN_PATHS)

write_csv(inventory_all, file.path(DIR_CHECKS, "input_file_inventory_all_matches.csv"))
write_csv(inventory_chosen, file.path(DIR_CHECKS, "input_file_inventory_chosen.csv"))

missing <- setdiff(names(FILE_PATTERNS), inventory_chosen$object)
write_lines(missing, file.path(DIR_CHECKS, "missing_expected_objects.txt"))

message("\nChosen files:")
print(inventory_chosen, n = Inf)
if (length(missing) > 0) {
  warning("Missing expected objects: ", paste(missing, collapse = ", "),
          "\nOpen outputs_revision_qss/checks/loose_file_candidates.csv to see potentially relevant files.")
}
