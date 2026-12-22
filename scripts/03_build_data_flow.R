source("00_config.R")
source("R/functions_io.R")
source("R/functions_cleaning.R")

inventory <- read_csv(file.path(DIR_CHECKS, "input_file_inventory_chosen.csv"), show_col_types = FALSE)
get_path <- function(obj) inventory$path[inventory$object == obj][1]

npr_path <- get_path("npr_raw")
if (is.na(npr_path) || !file.exists(npr_path)) stop("Missing raw NPR file (_pcs_oa.csv).")

npr <- read_any(npr_path)

patent_col <- first_existing_col(names(npr), c("patent", "patent_id"))
work_col <- first_existing_col(names(npr), c("oaid", "oai", "openalex_id", "id"))
where_col <- first_existing_col(names(npr), c("wherefound", "citation_position", "where_found"))
reftype_col <- first_existing_col(names(npr), c("reftype", "ref_type", "citation_actor"))
self_col <- first_existing_col(names(npr), c("self", "is_self", "self_citation"))

if (is.na(patent_col) || is.na(work_col)) {
  stop("Cannot identify patent/work columns in NPR file. Columns: ", paste(names(npr), collapse = ", "))
}

npr2 <- npr |>
  mutate(
    patent_raw = .data[[patent_col]],
    patent_id_us = normalize_patent_id_us(patent_raw),
    work_id = normalize_openalex_work_id(.data[[work_col]]),
    citation_position_raw = if (!is.na(where_col)) as.character(.data[[where_col]]) else NA_character_,
    citation_position = normalize_position(citation_position_raw),
    reftype_raw = if (!is.na(reftype_col)) as.character(.data[[reftype_col]]) else NA_character_,
    self_raw = if (!is.na(self_col)) as.character(.data[[self_col]]) else NA_character_,
    is_publication_ref = if (!is.na(reftype_col)) str_to_lower(reftype_raw) == "app" else TRUE
  )

n_us_pub <- npr2 |> filter(is_publication_ref, !is.na(patent_id_us), !is.na(work_id))

count_links <- function(df) df |> distinct(patent_id_us, work_id) |> nrow()
count_patents <- function(df) n_distinct(df$patent_id_us, na.rm = TRUE)
count_works <- function(df) n_distinct(df$work_id, na.rm = TRUE)

flow <- tibble(
  step = c(
    "01 Raw NPR records",
    "02 Publication-reference records (reftype == app, when available)",
    "03 USPTO publication-reference records",
    "04 USPTO publication-reference records with OpenAlex work ID",
    "05 Distinct USPTO patent-publication links",
    "06 Front-only USPTO links",
    "07 Body-only USPTO links",
    "08 Both USPTO links"
  ),
  n_rows = c(
    nrow(npr2),
    sum(npr2$is_publication_ref, na.rm = TRUE),
    npr2 |> filter(is_publication_ref, !is.na(patent_id_us)) |> nrow(),
    nrow(n_us_pub),
    count_links(n_us_pub),
    n_us_pub |> filter(citation_position == "Front") |> count_links(),
    n_us_pub |> filter(citation_position == "Body") |> count_links(),
    n_us_pub |> filter(citation_position == "Both") |> count_links()
  ),
  n_patents = c(
    n_distinct(npr2$patent_raw, na.rm = TRUE),
    npr2 |> filter(is_publication_ref) |> summarise(n = n_distinct(patent_raw, na.rm = TRUE)) |> pull(n),
    npr2 |> filter(is_publication_ref, !is.na(patent_id_us)) |> summarise(n = n_distinct(patent_id_us, na.rm = TRUE)) |> pull(n),
    count_patents(n_us_pub),
    count_patents(n_us_pub |> distinct(patent_id_us, work_id)),
    n_us_pub |> filter(citation_position == "Front") |> count_patents(),
    n_us_pub |> filter(citation_position == "Body") |> count_patents(),
    n_us_pub |> filter(citation_position == "Both") |> count_patents()
  ),
  n_works = c(
    count_works(npr2),
    npr2 |> filter(is_publication_ref) |> count_works(),
    npr2 |> filter(is_publication_ref, !is.na(patent_id_us)) |> count_works(),
    count_works(n_us_pub),
    count_works(n_us_pub |> distinct(patent_id_us, work_id)),
    n_us_pub |> filter(citation_position == "Front") |> count_works(),
    n_us_pub |> filter(citation_position == "Body") |> count_works(),
    n_us_pub |> filter(citation_position == "Both") |> count_works()
  )
)

write_csv(flow, file.path(DIR_TABLES, "table_M1_data_flow_preliminary.csv"))
saveRDS(npr2, file.path(DIR_INTER, "npr_raw_harmonized.rds"))
saveRDS(n_us_pub, file.path(DIR_INTER, "npr_uspto_publication_links_harmonized.rds"))

position_diag <- npr2 |>
  count(citation_position_raw, citation_position, sort = TRUE)
write_csv(position_diag, file.path(DIR_CHECKS, "citation_position_diagnostics.csv"))

print(flow)
