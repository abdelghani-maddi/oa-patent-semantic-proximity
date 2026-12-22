source("00_config.R")
source("R/functions_io.R")

files <- list_candidate_files(SEARCH_ROOTS)
loose <- find_loose_candidates(files)
write_csv(loose, file.path(DIR_CHECKS, "loose_file_candidates.csv"))

message("Potentially relevant files found under SEARCH_ROOTS:")
print(loose, n = 100)
message("\nIf a needed file is visible here but not selected, add its exact path to FILE_MANUAL_OVERRIDES in 00_config.R.")
message("If it is not visible here, either move/copy the file into DATA_ROOT or add its folder to SEARCH_ROOTS in 00_config.R.")
