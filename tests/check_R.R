# Run from the repository root.
files <- c("00_config.R", list.files("R", pattern = "\\.R$", full.names = TRUE),
           list.files("scripts", pattern = "\\.R$", full.names = TRUE))
for (f in files) {
  parse(file = f)
  message("Parsed: ", f)
}
suppressPackageStartupMessages(library(tidyverse))
source("R/functions_cleaning.R")
stopifnot(identical(normalize_openalex_work_id(c("W123", "https://openalex.org/W456")),
                    c("https://openalex.org/W123", "https://openalex.org/W456")))
stopifnot(identical(normalize_patent_id_us(c("US-123", "456")), c("123", "456")))
stopifnot(identical(as.character(normalize_position(c("front-only", "body-only", "both"))),
                    c("Front", "Body", "Both")))
message("PASS: R parsing and ID/position harmonization.")
