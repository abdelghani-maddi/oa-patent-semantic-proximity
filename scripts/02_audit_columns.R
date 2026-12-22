source("00_config.R")
source("R/functions_io.R")

inventory <- read_csv(file.path(DIR_CHECKS, "input_file_inventory_chosen.csv"), show_col_types = FALSE)
column_audit <- inventory |>
  mutate(structure = map(path, quick_structure)) |>
  select(-path) |>
  unnest(structure)

write_csv(column_audit, file.path(DIR_CHECKS, "input_column_audit.csv"))
print(column_audit, n = Inf)
