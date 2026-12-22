# Recompute the final regression tables, aggregation, coverage, upper-tail and leave-one-domain-out diagnostics.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
})

if (!requireNamespace("fixest", quietly = TRUE)) {
  stop("Package 'fixest' is required. Install with install.packages('fixest').")
}

# Robust project-root detection

get_source_file <- function() {
  tryCatch({
    p <- sys.frame(1)$ofile
    if (is.null(p) || length(p) == 0 || is.na(p)) return(NA_character_)
    normalizePath(p, winslash = "/", mustWork = FALSE)
  }, error = function(e) NA_character_)
}

find_code_root <- function() {
  # Optional explicit override, useful if source() is called from elsewhere.
  env_root <- Sys.getenv("QSS_CODE_ROOT", unset = "")
  if (nzchar(env_root) && file.exists(file.path(env_root, "scripts", "00_paths_and_helpers.R"))) {
    return(normalizePath(env_root, winslash = "/", mustWork = FALSE))
  }

  sf <- get_source_file()
  if (!is.na(sf)) {
    cand <- dirname(dirname(sf))
    if (file.exists(file.path(cand, "scripts", "00_paths_and_helpers.R"))) {
      return(normalizePath(cand, winslash = "/", mustWork = FALSE))
    }
  }

  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  candidates <- unique(c(
    wd,
    dirname(wd),
    if (basename(wd) == "scripts") dirname(wd) else NA_character_
  ))
  candidates <- candidates[!is.na(candidates)]
  for (cand in candidates) {
    if (file.exists(file.path(cand, "scripts", "00_paths_and_helpers.R"))) {
      return(normalizePath(cand, winslash = "/", mustWork = FALSE))
    }
  }

  stop(
    "Cannot locate the project Code folder. Either run from the Code folder, ",
    "or set Sys.setenv(QSS_CODE_ROOT='/path/to/repository') before sourcing this script."
  )
}

CODE_ROOT <- find_code_root()
ROOT <- CODE_ROOT
OUTPUT_ROOT <- file.path(ROOT, "outputs_revision_qss")
DIR_CHECKS <- file.path(OUTPUT_ROOT, "checks")
DIR_INTER <- file.path(OUTPUT_ROOT, "data_intermediate")
DIR_TABLES <- file.path(OUTPUT_ROOT, "tables")
DIR_FIGURES <- file.path(OUTPUT_ROOT, "figures")
DIR_LOGS <- file.path(OUTPUT_ROOT, "logs")

helpers_path <- file.path(ROOT, "scripts", "00_paths_and_helpers.R")
if (!file.exists(helpers_path)) stop("Missing helper file: ", helpers_path)
source(helpers_path)

message("==== Final robustness and regression tables ====")
message("Detected Code root: ", ROOT)

# 0. User options

RUN_LODO_M2 <- TRUE       # Refit main M2 after excluding each broad domain.
RUN_ECDF_LODO <- TRUE     # ECDF leave-one-domain-out descriptive sensitivity.

# ECDF calculations can use all rows. If memory/time is a concern, set e.g. 250000.
# Any finite cap is explicitly recorded in the output table.
ECDF_MAX_PER_GROUP <- Inf
ECDF_GRID_N <- 300

# Reproducibility
SEED_LOCAL <- if (exists("SEED")) SEED else 123
set.seed(SEED_LOCAL)

# 1. Paths and small helpers

# ROOT was detected above from the sourced script path (or QSS_CODE_ROOT).
FINAL_DIR <- file.path(ROOT, "outputs_revision_qss", "final_revision")
FINAL_TABLES <- file.path(FINAL_DIR, "tables")
FINAL_MODELS <- file.path(FINAL_DIR, "models")
OUT_DIR <- file.path(FINAL_DIR, "submission_gap_outputs")
OUT_TABLES <- file.path(OUT_DIR, "tables")
OUT_FIGURES <- file.path(OUT_DIR, "figures")
OUT_VALIDATION <- file.path(OUT_DIR, "validation")
OUT_EXISTING <- file.path(OUT_DIR, "canonical_existing_outputs")

for (d in c(OUT_DIR, OUT_TABLES, OUT_FIGURES, OUT_VALIDATION, OUT_EXISTING)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Preflight: these are the only existing pipeline locations this script needs.
required_locations <- tibble::tibble(
  item = c("data_intermediate", "final_revision"),
  path = c(DIR_INTER, FINAL_DIR),
  exists = c(dir.exists(DIR_INTER), dir.exists(FINAL_DIR))
)
print(required_locations)
if (!all(required_locations$exists)) {
  stop(
    "Required existing pipeline folders were not found under detected Code root: ", ROOT,
    "\nMissing: ", paste(required_locations$item[!required_locations$exists], collapse = ", "),
    "\nIf the Code root was detected incorrectly, run for example:\n",
    "Sys.setenv(QSS_CODE_ROOT='/path/to/repository')\n",
    "source('scripts/24_submission_gap_outputs.R')"
  )
}

safe_write_csv_local <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(x, path)
  message("Saved: ", path)
  invisible(path)
}

find_existing <- function(paths) {
  hit <- paths[file.exists(paths)]
  if (length(hit) == 0) NA_character_ else hit[[1]]
}

run_info <- tibble::tibble(
  key = c("CODE_ROOT", "OUTPUT_ROOT", "DIR_INTER", "FINAL_DIR", "run_time"),
  value = c(ROOT, OUTPUT_ROOT, DIR_INTER, FINAL_DIR, as.character(Sys.time()))
)
readr::write_csv(run_info, file.path(OUT_DIR, "00_RUN_INFO.csv"))

fmt_p_local <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "<0.001",
    TRUE ~ sprintf("%.3f", p)
  )
}

fmt_int_local <- function(x) {
  format(as.integer(round(x)), big.mark = ",", scientific = FALSE, trim = TRUE)
}

save_plot_local <- function(p, name, width = 9, height = 6) {
  ggsave(file.path(OUT_FIGURES, paste0(name, ".png")), p,
         width = width, height = height, dpi = 320, bg = "white")
  try(
    ggsave(file.path(OUT_FIGURES, paste0(name, ".pdf")), p,
           width = width, height = height, bg = "white"),
    silent = TRUE
  )
}

# 2. Read scored data: unfiltered for coverage, filtered rich for models

scores_unfiltered_path <- file.path(DIR_INTER, "scores_enriched_rich.rds")

if (!file.exists(scores_unfiltered_path)) {
  stop("Missing unfiltered rich scores (scores_enriched_rich.rds); coverage must not be estimated from the filtered sample.")
}

message("Coverage source: ", scores_unfiltered_path)
scores_unfiltered <- readRDS(scores_unfiltered_path)
if (!"similarity" %in% names(scores_unfiltered) && "semantic_similarity" %in% names(scores_unfiltered)) {
  scores_unfiltered <- scores_unfiltered %>% mutate(similarity = semantic_similarity)
}

rich_path <- file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds")

if (!file.exists(rich_path)) {
  stop("No final scored analytical dataset found. Run script 14 first.")
}

message("Model source: ", rich_path)
dat <- readRDS(rich_path) %>% prepare_vars()

# Mirror script 15 exactly enough for M2 re-estimation.
dat <- dat %>%
  mutate(
    domain_name = if_else(is.na(domain_name), "Missing domain", as.character(domain_name)),
    subfield_name = if_else(is.na(subfield_name), "Missing subfield", as.character(subfield_name)),
    source_display_name = if_else(is.na(source_display_name), "Missing source", as.character(source_display_name)),
    publisher = if_else(is.na(publisher), "Missing publisher", as.character(publisher)),
    publication_year_fe = if_else(is.na(publication_year), -999L, as.integer(publication_year)),
    fwci_missing = is.na(fwci),
    log1p_fwci_model = if_else(is.na(log1p_fwci), 0, log1p_fwci),
    oa_status = relevel(factor(as.character(oa_status)), ref = "closed"),
    dataset = relevel(factor(as.character(dataset)), ref = "Front")
  ) %>%
  filter(
    !is.na(oa_status), !is.na(dataset), is.finite(similarity),
    !is.na(patent_id), !is.na(work_id)
  )

# 3. scored-data coverage by citation position

if (!"oa_status" %in% names(scores_unfiltered)) stop("Unfiltered rich scores require oa_status.")
if (!"patent_id" %in% names(scores_unfiltered)) stop("Unfiltered rich scores require patent_id.")
if (!"work_id" %in% names(scores_unfiltered)) stop("Unfiltered rich scores require work_id.")

coverage_scored <- scores_unfiltered %>%
  mutate(
    dataset = as.character(dataset),
    oa_status_chr = as.character(oa_status)
  ) %>%
  filter(dataset %in% c("Front", "Body", "Both"), is.finite(similarity)) %>%
  group_by(dataset) %>%
  summarise(
    n_scored_all = n(),
    n_scored_with_OA = sum(!is.na(oa_status_chr)),
    n_missing_OA = sum(is.na(oa_status_chr)),
    n_patents_scored = n_distinct(patent_id, na.rm = TRUE),
    n_works_scored = n_distinct(work_id, na.rm = TRUE),
    .groups = "drop"
  )

flow_path <- find_existing(c(
  file.path(DIR_TABLES, "table_M1_data_flow_preliminary.csv"),
  file.path(FINAL_TABLES, "Table_1_data_flow.csv"),
  file.path(ROOT, "Table_1_data_flow.csv")
))

if (!is.na(flow_path)) {
  flow <- read_csv(flow_path, show_col_types = FALSE)

  # Accept either preliminary column names or cleaned table names.
  step_col <- intersect(c("step", "Step"), names(flow))[1]
  rows_col <- intersect(c("n_rows", "Records / links", "records_links", "links"), names(flow))[1]

  if (!is.na(step_col) && !is.na(rows_col)) {
    flow_pos <- flow %>%
      transmute(
        step_txt = as.character(.data[[step_col]]),
        n_full_links = suppressWarnings(as.numeric(gsub(",", "", as.character(.data[[rows_col]])))),
        dataset = case_when(
          str_detect(str_to_lower(step_txt), "front") ~ "Front",
          str_detect(str_to_lower(step_txt), "body") ~ "Body",
          str_detect(str_to_lower(step_txt), "both") ~ "Both",
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(dataset), is.finite(n_full_links)) %>%
      group_by(dataset) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      select(dataset, n_full_links)

    coverage_scored <- coverage_scored %>%
      left_join(flow_pos, by = "dataset") %>%
      mutate(
        scored_share_of_full_links = n_scored_all / n_full_links,
        OA_usable_share_of_full_links = n_scored_with_OA / n_full_links
      )
  }
}

if (!"n_full_links" %in% names(coverage_scored) || anyNA(coverage_scored$n_full_links)) {
  stop("Full-link counts missing; restore table_M1_data_flow_preliminary.csv or run script 03.")
}

safe_write_csv_local(
  coverage_scored,
  file.path(OUT_TABLES, "Table_S0_scored_coverage_by_position.csv")
)

if (nrow(coverage_scored) > 0 && "scored_share_of_full_links" %in% names(coverage_scored)) {
  p_cov <- coverage_scored %>%
    ggplot(aes(x = factor(dataset, levels = c("Front", "Body", "Both")),
               y = scored_share_of_full_links)) +
    geom_col() +
    scale_y_continuous(labels = scales::percent_format(accuracy = 0.1)) +
    labs(
      title = "Coverage of USPTO patent-publication links in the scored semantic data",
      subtitle = "Share of distinct USPTO links for which a semantic score is available",
      x = "Citation position", y = "Scored share"
    ) +
    theme_minimal(base_size = 12)
  save_plot_local(p_cov, "Figure_S0_scored_coverage_by_position", 8, 5)
}

# 4. Load final models and rebuild canonical model outputs

models_path <- find_existing(c(
  file.path(FINAL_MODELS, "final_fixest_models.rds"),
  file.path(DIR_INTER, "final_fixest_models.rds")
))

if (is.na(models_path)) {
  stop("Missing final_fixest_models.rds. Run script 15 first.")
}

models <- readRDS(models_path)
models_closed <- models[!str_detect(names(models), "gold_ref")]

if (length(models_closed) == 0) stop("No closed-reference models found.")

# Tidy coefficients.
tidy_one <- function(m, id) {
  ct <- as.data.frame(summary(m)$coeftable)
  ct <- rownames_to_column(ct, "term")
  names(ct)[2:5] <- c("estimate", "std_error", "statistic", "p_value")
  ct %>%
    mutate(
      conf_low = estimate - 1.96 * std_error,
      conf_high = estimate + 1.96 * std_error,
      model_id = id,
      p_formatted = fmt_p_local(p_value)
    ) %>%
    select(model_id, term, estimate, std_error, statistic, p_value,
           p_formatted, conf_low, conf_high)
}

coef_full <- imap_dfr(models_closed, tidy_one)
safe_write_csv_local(
  coef_full,
  file.path(OUT_TABLES, "Table_S1_full_regression_coefficients_M0_M4_LONG.csv")
)

# Reviewer-friendly wide table: estimate (SE) + p-value per model.
coef_wide <- coef_full %>%
  mutate(
    estimate_se = paste0(sprintf("%+.6f", estimate), " (", sprintf("%.6f", std_error), ")"),
    p = p_formatted
  ) %>%
  select(term, model_id, estimate_se, p) %>%
  pivot_wider(names_from = model_id, values_from = c(estimate_se, p), names_glue = "{model_id}_{.value}")

safe_write_csv_local(
  coef_wide,
  file.path(OUT_TABLES, "Table_S1_full_regression_coefficients_M0_M4_WIDE.csv")
)

get_fitstat_one <- function(model, type) {
  tryCatch(as.numeric(fixest::fitstat(model, type)[[1]]), error = function(e) NA_real_)
}

fit_stats <- imap_dfr(models_closed, function(m, id) {
  tibble(
    model_id = id,
    nobs = as.numeric(stats::nobs(m)),
    r2 = get_fitstat_one(m, "r2"),
    within_r2 = get_fitstat_one(m, "wr2"),
    rmse = get_fitstat_one(m, "rmse"),
    vcov = "Two-way clustered by patent_id and work_id"
  )
})

model_spec <- tibble(
  model_id = c(
    "M0_closed_ref_domain",
    "M1_closed_ref_domain_year_FE",
    "M2_closed_ref_subfield_year_FE",
    "M3_closed_ref_publisher_subfield_year_FE",
    "M4_closed_ref_source_subfield_year_FE"
  ),
  specification = c(
    "OA status x citation position + broad domain control",
    "OA status x citation position + log(1+FWCI) + FWCI-missing indicator | domain FE + publication-year FE",
    "OA status x citation position + log(1+FWCI) + FWCI-missing indicator | subfield FE + publication-year FE",
    "OA status x citation position + log(1+FWCI) + FWCI-missing indicator | publisher FE + subfield FE + publication-year FE",
    "OA status x citation position + log(1+FWCI) + FWCI-missing indicator | source/journal FE + subfield FE + publication-year FE"
  ),
  intended_role = c(
    "Baseline",
    "Temporal + citation-impact robustness",
    "Main specification",
    "Publisher-composition robustness",
    "Source/journal-composition robustness"
  )
) %>%
  filter(model_id %in% names(models_closed)) %>%
  left_join(fit_stats, by = "model_id")

safe_write_csv_local(
  model_spec,
  file.path(OUT_TABLES, "Table_S2_model_specifications_fit_and_controls.csv")
)

# 5. Canonical OA-vs-closed contrasts across ALL models

lincom_manual <- function(model, weights) {
  b <- coef(model)
  V <- vcov(model)

  weights <- weights[!is.na(names(weights)) & nzchar(names(weights))]
  keep <- names(weights)[names(weights) %in% names(b)]
  missing <- setdiff(names(weights), keep)

  if (length(keep) == 0) {
    return(tibble(
      estimate = NA_real_, std_error = NA_real_, statistic = NA_real_,
      p_value = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
      missing_terms = paste(missing, collapse = "; ")
    ))
  }

  w <- rep(0, length(b)); names(w) <- names(b)
  w[keep] <- weights[keep]
  est <- sum(w * b)
  se <- sqrt(as.numeric(t(w) %*% V %*% w))
  z <- est / se
  p <- 2 * pnorm(abs(z), lower.tail = FALSE)

  tibble(
    estimate = est,
    std_error = se,
    statistic = z,
    p_value = p,
    conf_low = est - 1.96 * se,
    conf_high = est + 1.96 * se,
    missing_terms = paste(missing, collapse = "; ")
  )
}

find_interaction <- function(model, a, b) {
  nms <- names(coef(model))
  candidates <- c(paste0(a, ":", b), paste0(b, ":", a))
  hit <- candidates[candidates %in% nms]
  if (length(hit) == 0) NA_character_ else hit[[1]]
}

make_one_oa_contrast <- function(model, model_id, oa) {
  main <- paste0("oa_status", oa)
  int_body <- find_interaction(model, main, "datasetBody")
  int_both <- find_interaction(model, main, "datasetBoth")

  rows <- list(
    Front = setNames(1, main),
    Body = c(setNames(1, main), if (!is.na(int_body)) setNames(1, int_body) else numeric()),
    Both = c(setNames(1, main), if (!is.na(int_both)) setNames(1, int_both) else numeric())
  )

  imap_dfr(rows, function(w, pos) {
    lincom_manual(model, w) %>%
      mutate(
        model_id = model_id,
        oa_status = oa,
        dataset = pos,
        contrast = paste0(oa, " vs closed within ", pos),
        p_formatted = fmt_p_local(p_value)
      )
  })
}

contrasts_all <- imap_dfr(models_closed, function(m, id) {
  map_dfr(c("bronze", "green", "hybrid", "gold", "diamond"),
          ~ make_one_oa_contrast(m, id, .x))
}) %>%
  select(model_id, contrast, oa_status, dataset, estimate, std_error,
         statistic, p_value, p_formatted, conf_low, conf_high, missing_terms)

safe_write_csv_local(
  contrasts_all,
  file.path(OUT_TABLES, "Table_S3_OA_vs_closed_contrasts_ALL_MODELS.csv")
)

# 6. FIX: corrected publication-level and patent-level aggregation summaries

work_level <- dat %>%
  group_by(work_id, dataset, oa_status, domain_name) %>%
  summarise(
    work_mean_similarity = mean(similarity, na.rm = TRUE),
    n_patent_links = n_distinct(patent_id),
    .groups = "drop"
  )

work_summary <- work_level %>%
  group_by(dataset, oa_status) %>%
  summarise(
    n_works = n(),
    mean_similarity = mean(work_mean_similarity, na.rm = TRUE),
    median_similarity = median(work_mean_similarity, na.rm = TRUE),
    p25_similarity = quantile(work_mean_similarity, .25, na.rm = TRUE),
    p75_similarity = quantile(work_mean_similarity, .75, na.rm = TRUE),
    mean_patent_links_per_work = mean(n_patent_links, na.rm = TRUE),
    .groups = "drop"
  )

safe_write_csv_local(
  work_summary,
  file.path(OUT_TABLES, "Table_S4_publication_level_aggregation_CORRECTED.csv")
)

patent_level <- dat %>%
  group_by(patent_id, dataset, oa_status, domain_name) %>%
  summarise(
    patent_mean_similarity = mean(similarity, na.rm = TRUE),
    n_work_links = n_distinct(work_id),
    .groups = "drop"
  )

patent_summary <- patent_level %>%
  group_by(dataset, oa_status) %>%
  summarise(
    n_patent_OA_cells = n(),
    mean_similarity = mean(patent_mean_similarity, na.rm = TRUE),
    median_similarity = median(patent_mean_similarity, na.rm = TRUE),
    p25_similarity = quantile(patent_mean_similarity, .25, na.rm = TRUE),
    p75_similarity = quantile(patent_mean_similarity, .75, na.rm = TRUE),
    mean_work_links_per_patent_OA_cell = mean(n_work_links, na.rm = TRUE),
    .groups = "drop"
  )

safe_write_csv_local(
  patent_summary,
  file.path(OUT_TABLES, "Table_S5_patent_level_aggregation_CORRECTED.csv")
)

# 7. global vs within-position top-5% / top-1% tail robustness

global_p95 <- quantile(dat$similarity, .95, na.rm = TRUE)
global_p99 <- quantile(dat$similarity, .99, na.rm = TRUE)

position_thresholds <- dat %>%
  group_by(dataset) %>%
  summarise(
    position_p95 = quantile(similarity, .95, na.rm = TRUE),
    position_p99 = quantile(similarity, .99, na.rm = TRUE),
    .groups = "drop"
  )

tail_full <- dat %>%
  left_join(position_thresholds, by = "dataset") %>%
  mutate(
    top5_global = similarity >= global_p95,
    top1_global = similarity >= global_p99,
    top5_within_position = similarity >= position_p95,
    top1_within_position = similarity >= position_p99
  ) %>%
  group_by(dataset, oa_status) %>%
  summarise(
    n = n(),
    rate_top5_global = mean(top5_global),
    rate_top1_global = mean(top1_global),
    rate_top5_within_position = mean(top5_within_position),
    rate_top1_within_position = mean(top1_within_position),
    .groups = "drop"
  )

threshold_table <- position_thresholds %>%
  mutate(global_p95 = global_p95, global_p99 = global_p99)

safe_write_csv_local(
  threshold_table,
  file.path(OUT_TABLES, "Table_S6_tail_thresholds_global_and_within_position.csv")
)
safe_write_csv_local(
  tail_full,
  file.path(OUT_TABLES, "Table_S7_tail_concentration_global_and_within_position.csv")
)

# 8. Diamond leave-one-domain-out means + tail sensitivity

domains <- sort(unique(dat$domain_name))
domains <- domains[!is.na(domains) & domains != "Missing domain"]

make_lodo_descriptive <- function(left_out) {
  tmp <- dat %>% filter(domain_name != left_out)
  gp95 <- quantile(tmp$similarity, .95, na.rm = TRUE)
  gp99 <- quantile(tmp$similarity, .99, na.rm = TRUE)

  pos_thr <- tmp %>%
    group_by(dataset) %>%
    summarise(
      pos_p95 = quantile(similarity, .95, na.rm = TRUE),
      pos_p99 = quantile(similarity, .99, na.rm = TRUE),
      .groups = "drop"
    )

  tmp %>%
    filter(as.character(oa_status) %in% c("closed", "gold", "diamond")) %>%
    left_join(pos_thr, by = "dataset") %>%
    mutate(
      top5_global = similarity >= gp95,
      top1_global = similarity >= gp99,
      top5_within_position = similarity >= pos_p95,
      top1_within_position = similarity >= pos_p99
    ) %>%
    group_by(dataset, oa_status) %>%
    summarise(
      excluded_domain = left_out,
      n = n(),
      mean_similarity = mean(similarity),
      median_similarity = median(similarity),
      rate_top5_global = mean(top5_global),
      rate_top1_global = mean(top1_global),
      rate_top5_within_position = mean(top5_within_position),
      rate_top1_within_position = mean(top1_within_position),
      .groups = "drop"
    )
}

lodo_desc_long <- map_dfr(domains, make_lodo_descriptive)
safe_write_csv_local(
  lodo_desc_long,
  file.path(OUT_TABLES, "Table_S8_Diamond_LODO_means_and_tails_LONG.csv")
)

# Contrasts Diamond - closed / Gold for each sensitivity statistic.
lodo_desc_wide <- lodo_desc_long %>%
  mutate(oa_status = as.character(oa_status)) %>%
  pivot_wider(
    id_cols = c(excluded_domain, dataset),
    names_from = oa_status,
    values_from = c(n, mean_similarity, median_similarity,
                    rate_top5_global, rate_top1_global,
                    rate_top5_within_position, rate_top1_within_position),
    names_sep = "__"
  ) %>%
  mutate(
    diamond_minus_closed_mean = mean_similarity__diamond - mean_similarity__closed,
    diamond_minus_gold_mean = mean_similarity__diamond - mean_similarity__gold,
    diamond_minus_closed_top5_global = rate_top5_global__diamond - rate_top5_global__closed,
    diamond_minus_closed_top1_global = rate_top1_global__diamond - rate_top1_global__closed,
    diamond_minus_closed_top5_within = rate_top5_within_position__diamond - rate_top5_within_position__closed,
    diamond_minus_closed_top1_within = rate_top1_within_position__diamond - rate_top1_within_position__closed,
    diamond_minus_gold_top5_global = rate_top5_global__diamond - rate_top5_global__gold,
    diamond_minus_gold_top1_global = rate_top1_global__diamond - rate_top1_global__gold
  )

safe_write_csv_local(
  lodo_desc_wide,
  file.path(OUT_TABLES, "Table_S9_Diamond_LODO_contrasts_means_and_tails.csv")
)

# 9. ECDF diagnostics for Closed / Gold / Diamond

limit_vec <- function(x, max_n = Inf) {
  x <- x[is.finite(x)]
  if (is.finite(max_n) && length(x) > max_n) {
    sample(x, max_n)
  } else x
}

build_ecdf_grid <- function(df, max_per_group = ECDF_MAX_PER_GROUP) {
  focus <- df %>% filter(as.character(oa_status) %in% c("closed", "gold", "diamond"))
  lo <- quantile(focus$similarity, .001, na.rm = TRUE)
  hi <- quantile(focus$similarity, .999, na.rm = TRUE)
  grid <- seq(lo, hi, length.out = ECDF_GRID_N)

  focus %>%
    group_by(dataset, oa_status) %>%
    group_modify(~ {
      x <- limit_vec(.x$similarity, max_per_group)
      f <- ecdf(x)
      tibble(
        similarity = grid,
        ecdf = f(grid),
        n_ecdf = length(x),
        sampled = is.finite(max_per_group) && nrow(.x) > max_per_group
      )
    }) %>%
    ungroup()
}

ecdf_full <- build_ecdf_grid(dat)
safe_write_csv_local(
  ecdf_full,
  file.path(OUT_TABLES, "Table_S10_ECDF_closed_gold_diamond.csv")
)

p_ecdf <- ecdf_full %>%
  mutate(
    oa_status = factor(as.character(oa_status), levels = c("closed", "gold", "diamond")),
    dataset = factor(as.character(dataset), levels = c("Front", "Body", "Both"))
  ) %>%
  ggplot(aes(x = similarity, y = ecdf, linetype = oa_status)) +
  geom_line(linewidth = 0.75) +
  facet_wrap(~ dataset, nrow = 1, scales = "free_x") +
  labs(
    title = "ECDF of semantic proximity: Closed, Gold OA and Diamond OA",
    subtitle = "Descriptive distributional diagnostic",
    x = "SPECTER2 cosine similarity", y = "Empirical cumulative probability",
    linetype = "Access status"
  ) +
  theme_minimal(base_size = 12)
save_plot_local(p_ecdf, "Figure_S1_ECDF_closed_gold_diamond", 11, 5.5)

# Leave-one-domain-out ECDF maximum absolute distances.
if (RUN_ECDF_LODO && length(domains) > 0) {
  lodo_ecdf <- map_dfr(domains, function(d) {
    tmp <- dat %>%
      filter(domain_name != d, as.character(oa_status) %in% c("closed", "gold", "diamond"))

    map_dfr(c("Front", "Body", "Both"), function(pos) {
      z <- tmp %>% filter(as.character(dataset) == pos)
      x_d <- limit_vec(z$similarity[as.character(z$oa_status) == "diamond"], ECDF_MAX_PER_GROUP)
      x_c <- limit_vec(z$similarity[as.character(z$oa_status) == "closed"], ECDF_MAX_PER_GROUP)
      x_g <- limit_vec(z$similarity[as.character(z$oa_status) == "gold"], ECDF_MAX_PER_GROUP)

      if (length(x_d) < 5 || length(x_c) < 5 || length(x_g) < 5) {
        return(tibble(
          excluded_domain = d, dataset = pos,
          comparison = c("Diamond - closed", "Diamond - gold"),
          max_abs_ecdf_distance = NA_real_,
          n_diamond = length(x_d), n_comparison = c(length(x_c), length(x_g)),
          max_per_group = ECDF_MAX_PER_GROUP
        ))
      }

      grid <- seq(
        min(c(x_d, x_c, x_g), na.rm = TRUE),
        max(c(x_d, x_c, x_g), na.rm = TRUE),
        length.out = ECDF_GRID_N
      )
      fd <- ecdf(x_d)(grid)
      fc <- ecdf(x_c)(grid)
      fg <- ecdf(x_g)(grid)

      tibble(
        excluded_domain = d,
        dataset = pos,
        comparison = c("Diamond - closed", "Diamond - gold"),
        max_abs_ecdf_distance = c(max(abs(fd - fc)), max(abs(fd - fg))),
        n_diamond = length(x_d),
        n_comparison = c(length(x_c), length(x_g)),
        max_per_group = ECDF_MAX_PER_GROUP
      )
    })
  })

  safe_write_csv_local(
    lodo_ecdf,
    file.path(OUT_TABLES, "Table_S11_Diamond_LODO_ECDF_distances.csv")
  )
}

# 10. Diamond leave-one-domain-out M2 regression contrasts

has_fwci <- mean(!is.na(dat$fwci)) > 0.20
has_year <- n_distinct(dat$publication_year_fe) > 2
has_subfield <- n_distinct(dat$subfield_name) > 2

rhs_base <- "oa_status * dataset"
rhs_m2 <- if (has_fwci) {
  paste(rhs_base, "+ log1p_fwci_model + fwci_missing")
} else rhs_base

fe_m2 <- c(if (has_subfield) "subfield_name", if (has_year) "publication_year_fe")
if (length(fe_m2) > 0) {
  formula_m2 <- as.formula(paste("similarity ~", rhs_m2, "|", paste(fe_m2, collapse = " + ")))
} else {
  formula_m2 <- as.formula(paste("similarity ~", rhs_m2))
}

make_diamond_contrasts <- function(model, label) {
  make_one_oa_contrast(model, label, "diamond") %>%
    select(model_id, dataset, estimate, std_error, p_value, conf_low, conf_high, missing_terms)
}

# Full-sample M2 first (prefer saved final model).
main_id <- intersect("M2_closed_ref_subfield_year_FE", names(models_closed))
if (length(main_id) == 0) {
  main_id <- intersect(c("M1_closed_ref_domain_year_FE", "M0_closed_ref_domain"), names(models_closed))[1]
}
full_main <- models_closed[[main_id]]
full_diamond <- make_diamond_contrasts(full_main, paste0(main_id, "__FULL")) %>%
  mutate(excluded_domain = "NONE (full sample)")

if (RUN_LODO_M2 && length(domains) > 0) {
  lodo_m2 <- map_dfr(domains, function(d) {
    message("LODO M2: excluding domain = ", d)
    tmp <- dat %>% filter(domain_name != d)

    fit <- tryCatch(
      fixest::feols(
        formula_m2,
        data = tmp,
        cluster = ~ patent_id + work_id,
        notes = FALSE
      ),
      error = function(e) {
        message("LODO model failed for ", d, ": ", conditionMessage(e))
        NULL
      }
    )

    if (is.null(fit)) {
      return(tibble(
        model_id = "M2_LODO_failed", dataset = c("Front", "Body", "Both"),
        estimate = NA_real_, std_error = NA_real_, p_value = NA_real_,
        conf_low = NA_real_, conf_high = NA_real_, missing_terms = conditionMessage(simpleError("fit failed")),
        excluded_domain = d
      ))
    }

    make_diamond_contrasts(fit, paste0("M2_LODO__", d)) %>%
      mutate(excluded_domain = d)
  })

  diamond_lodo_m2 <- bind_rows(full_diamond, lodo_m2) %>%
    mutate(
      estimate_x1000 = estimate * 1000,
      conf_low_x1000 = conf_low * 1000,
      conf_high_x1000 = conf_high * 1000,
      p_formatted = fmt_p_local(p_value)
    )

  safe_write_csv_local(
    diamond_lodo_m2,
    file.path(OUT_TABLES, "Table_S12_Diamond_M2_leave_one_domain_out_regression.csv")
  )

  p_lodo <- diamond_lodo_m2 %>%
    filter(excluded_domain != "NONE (full sample)") %>%
    ggplot(aes(x = estimate_x1000, y = excluded_domain)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbar(aes(xmin = conf_low_x1000, xmax = conf_high_x1000),
                  orientation = "y", width = 0) +
    geom_point() +
    facet_wrap(~ dataset, nrow = 1, scales = "free_y") +
    labs(
      title = "Diamond OA vs closed access: leave-one-domain-out M2 sensitivity",
      subtitle = "Coefficient contrasts x 1,000; two-way clustered SEs by patent and publication",
      x = "Diamond OA - closed access (x 1,000)", y = "Excluded domain"
    ) +
    theme_minimal(base_size = 11)
  save_plot_local(p_lodo, "Figure_S2_Diamond_M2_leave_one_domain_out", 12, 6)
}

# 11. Collect semantic-validation outputs if available

validation_candidates <- c(
  file.path(ROOT, "outputs_semantic_validation", "tables", "validation_cited_vs_controls_body.csv"),
  file.path(ROOT, "outputs_semantic_validation", "validation_cited_vs_controls_body.csv")
)
validation_by_type_candidates <- c(
  file.path(ROOT, "outputs_semantic_validation", "tables", "validation_by_control_type_body.csv"),
  file.path(ROOT, "outputs_semantic_validation", "validation_by_control_type_body.csv")
)
validation_corr_candidates <- c(
  file.path(ROOT, "outputs_semantic_validation", "tables", "method_rank_correlations_body.csv"),
  file.path(ROOT, "outputs_semantic_validation", "method_rank_correlations_body.csv")
)

copy_if_exists <- function(candidates, dest_name) {
  src <- find_existing(candidates)
  if (!is.na(src)) {
    file.copy(src, file.path(OUT_VALIDATION, dest_name), overwrite = TRUE)
    message("Copied validation output: ", src)
    TRUE
  } else FALSE
}

has_val_main <- copy_if_exists(validation_candidates, "Validation_cited_vs_controls_body.csv")
has_val_type <- copy_if_exists(validation_by_type_candidates, "Validation_by_control_type_body.csv")
has_val_corr <- copy_if_exists(validation_corr_candidates, "Validation_method_rank_correlations_body.csv")

# 11b. Collect other canonical outputs already produced by the pipeline

canonical_existing <- list(
  Data_flow = c(
    file.path(DIR_TABLES, "table_M1_data_flow_preliminary.csv"),
    file.path(FINAL_TABLES, "Table_1_data_flow.csv")
  ),
  H1_by_domain = c(
    file.path(DIR_TABLES, "table_H1_enrichment_by_domain.csv"),
    file.path(FINAL_TABLES, "table_H1_enrichment_by_domain.csv")
  ),
  H1_summary = c(
    file.path(DIR_TABLES, "table_H1_enrichment_summary.csv"),
    file.path(FINAL_TABLES, "table_H1_enrichment_summary.csv")
  ),
  Model_errors_or_skips = c(
    file.path(FINAL_TABLES, "final_model_errors_or_skips.csv")
  ),
  Rich_variable_availability = c(
    file.path(FINAL_TABLES, "rich_dataset_variable_availability.csv"),
    file.path(FINAL_TABLES, "model_variable_availability.csv"),
    file.path(DIR_CHECKS, "model_variable_availability_after_rich_metadata.csv")
  ),
  Diamond_position_sizes = c(
    file.path(FINAL_TABLES, "diamond_OA_position_sample_sizes_all_OA.csv"),
    file.path(DIR_TABLES, "Table_5_sample_sizes_OA_position.csv")
  ),
  Diamond_by_domain = c(
    file.path(FINAL_TABLES, "diamond_sample_sizes_by_position_domain.csv"),
    file.path(DIR_TABLES, "table_Diamond_N_by_position_domain.csv")
  )
)

canonical_copy_log <- imap_dfr(canonical_existing, function(candidates, label) {
  src <- find_existing(candidates)
  if (is.na(src)) {
    return(tibble(label = label, source = NA_character_, copied = FALSE))
  }
  dest <- file.path(OUT_EXISTING, paste0(label, ".csv"))
  ok <- file.copy(src, dest, overwrite = TRUE)
  tibble(label = label, source = src, copied = ok)
})

safe_write_csv_local(
  canonical_copy_log,
  file.path(OUT_EXISTING, "00_COPY_LOG.csv")
)

message("Final analytical outputs: ", OUT_DIR)
