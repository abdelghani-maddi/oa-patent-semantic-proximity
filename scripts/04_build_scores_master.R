source("00_config.R")
source("R/functions_io.R")
source("R/functions_cleaning.R")

inventory <- read_csv(file.path(DIR_CHECKS, "input_file_inventory_chosen.csv"), show_col_types = FALSE)
get_path <- function(obj) inventory$path[inventory$object == obj][1]

scores_list <- list(
  Front = get_path("scores_front"),
  Body  = get_path("scores_body"),
  Both  = get_path("scores_both")
)

scores_master <- imap_dfr(scores_list, function(path, dataset) {
  if (is.na(path) || !file.exists(path)) {
    warning("Missing score file for ", dataset, ". This dataset will be skipped for semantic analyses.")
    return(tibble())
  }
  message("Reading score file for ", dataset, ": ", path)
  read_any(path) |> standardize_score_file(dataset)
}) |>
  mutate(dataset = factor(dataset, levels = DATASET_LEVELS))

if (nrow(scores_master) == 0) stop("No semantic score files found. Check FILE_MANUAL_OVERRIDES or DATA_ROOT.")

score_flow <- scores_master |>
  group_by(dataset) |>
  summarise(
    n_pairs = n(),
    n_patents = n_distinct(patent_id),
    n_works = n_distinct(work_id),
    mean_similarity = mean(semantic_similarity, na.rm = TRUE),
    sd_similarity = sd(semantic_similarity, na.rm = TRUE),
    .groups = "drop"
  )

missing_scores <- names(scores_list)[map_lgl(scores_list, ~ is.na(.x) || !file.exists(.x))]
write_lines(missing_scores, file.path(DIR_CHECKS, "missing_score_files.txt"))

saveRDS(scores_master, file.path(DIR_INTER, "scores_master.rds"))
write_csv(score_flow, file.path(DIR_TABLES, "table_scores_flow.csv"))
print(score_flow)
if (length(missing_scores) > 0) warning("Missing semantic datasets: ", paste(missing_scores, collapse = ", "))
