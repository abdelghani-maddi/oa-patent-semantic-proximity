# Estimate M0–M4 and the reference-category sensitivity model.
# Two-way clustered standard errors: patent and publication.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
  library(ggplot2)
})

source("00_config.R")
source("scripts/00_paths_and_helpers.R")

if (!requireNamespace("fixest", quietly = TRUE)) {
  stop("Package 'fixest' is required. Install with install.packages('fixest').")
}

message("==== 15. Final regression models ====")

# 0. Output folders

DIR_FINAL <- file.path(OUTPUT_ROOT, "final_revision")
DIR_FINAL_TABLES <- file.path(DIR_FINAL, "tables")
DIR_FINAL_FIGURES <- file.path(DIR_FINAL, "figures")
DIR_FINAL_MODELS <- file.path(DIR_FINAL, "models")

safe_dir(DIR_FINAL)
safe_dir(DIR_FINAL_TABLES)
safe_dir(DIR_FINAL_FIGURES)
safe_dir(DIR_FINAL_MODELS)

# 1. Read analytical dataset

rich_path <- file.path(DIR_INTER, "semantic_full_scored_pairs_rich.rds")

if (!file.exists(rich_path)) {
  stop("No scored dataset found. Run script 14 first.")
}

message("Reading analytical dataset: ", rich_path)

dat <- readRDS(rich_path) %>%
  prepare_vars()

# 2. Prepare model variables

dat <- dat %>%
  mutate(
    domain_name = if_else(is.na(domain_name), "Missing domain", domain_name),
    subfield_name = if_else(is.na(subfield_name), "Missing subfield", subfield_name),
    source_display_name = if_else(is.na(source_display_name), "Missing source", source_display_name),
    publisher = if_else(is.na(publisher), "Missing publisher", publisher),
    publication_year_fe = if_else(is.na(publication_year), -999L, publication_year),
    fwci_missing = is.na(fwci),
    log1p_fwci_model = if_else(is.na(log1p_fwci), 0, log1p_fwci),
    oa_status = relevel(oa_status, ref = "closed"),
    dataset = relevel(dataset, ref = "Front")
  ) %>%
  filter(
    !is.na(oa_status),
    !is.na(dataset),
    is.finite(similarity),
    !is.na(patent_id),
    !is.na(work_id)
  )

# Optional quick-test guard.
# Keep Inf for final models.
N_MAX_MODEL <- Inf
if (is.finite(N_MAX_MODEL) && nrow(dat) > N_MAX_MODEL) {
  set.seed(SEED %||% 123)
  dat <- dat %>% slice_sample(n = N_MAX_MODEL)
}

model_availability <- availability(
  dat,
  c("publication_year", "fwci", "domain_name", "subfield_name",
    "source_display_name", "publisher", "patent_id", "work_id",
    "oa_status", "dataset", "similarity")
)

safe_write_csv(
  model_availability,
  file.path(DIR_FINAL_TABLES, "model_variable_availability.csv")
)

has_fwci <- mean(!is.na(dat$fwci)) > 0.20
has_year <- n_distinct(dat$publication_year_fe) > 2
has_subfield <- n_distinct(dat$subfield_name) > 2
has_publisher <- n_distinct(dat$publisher) > 2
has_source <- n_distinct(dat$source_display_name) > 2

message("Rows for modeling: ", nrow(dat))
message("FWCI usable: ", has_fwci, " | Year FE usable: ", has_year)
message("Distinct domains: ", n_distinct(dat$domain_name))
message("Distinct subfields: ", n_distinct(dat$subfield_name))
message("Distinct publishers: ", n_distinct(dat$publisher))
message("Distinct sources: ", n_distinct(dat$source_display_name))

# 3. Formula builder

rhs_base <- "oa_status * dataset"

rhs_with_fwci <- if (has_fwci) {
  paste(rhs_base, "+ log1p_fwci_model + fwci_missing")
} else {
  rhs_base
}

make_fe_formula <- function(rhs, fe_vars = character()) {
  fe_vars <- fe_vars[!is.na(fe_vars) & nzchar(fe_vars)]
  if (length(fe_vars) == 0) {
    as.formula(paste("similarity ~", rhs))
  } else {
    as.formula(paste("similarity ~", rhs, "|", paste(fe_vars, collapse = " + ")))
  }
}

# 4. Fit models safely

try_fit <- function(model_id, formula, data = dat) {
  message("Fitting ", model_id, ": ", paste(deparse(formula), collapse = " "))

  out <- tryCatch(
    {
      m <- fixest::feols(
        formula,
        data = data,
        cluster = ~ patent_id + work_id,
        notes = FALSE
      )
      list(model_id = model_id, model = m, error = NA_character_)
    },
    error = function(e) {
      msg <- conditionMessage(e)
      message("FAILED ", model_id, ": ", msg)
      list(model_id = model_id, model = NULL, error = msg)
    }
  )

  out
}

models_raw <- list()

# M0: simple closed-reference model with domain as regular control.
models_raw[["M0_closed_ref_domain"]] <- try_fit(
  "M0_closed_ref_domain",
  similarity ~ oa_status * dataset + domain_name
)

# M1: domain + year fixed effects, with FWCI if available.
fe_m1 <- c("domain_name", if (has_year) "publication_year_fe")
models_raw[["M1_closed_ref_domain_year_FE"]] <- try_fit(
  "M1_closed_ref_domain_year_FE",
  make_fe_formula(rhs_with_fwci, fe_m1)
)

# M2: subfield + year fixed effects.
fe_m2 <- c(if (has_subfield) "subfield_name", if (has_year) "publication_year_fe")
models_raw[["M2_closed_ref_subfield_year_FE"]] <- try_fit(
  "M2_closed_ref_subfield_year_FE",
  make_fe_formula(rhs_with_fwci, fe_m2)
)

# M3: publisher + subfield + year fixed effects, if not too many publishers.
n_publishers <- n_distinct(dat$publisher)
if (has_publisher && n_publishers <= 5000) {
  fe_m3 <- c("publisher", if (has_subfield) "subfield_name", if (has_year) "publication_year_fe")
  models_raw[["M3_closed_ref_publisher_subfield_year_FE"]] <- try_fit(
    "M3_closed_ref_publisher_subfield_year_FE",
    make_fe_formula(rhs_with_fwci, fe_m3)
  )
} else {
  models_raw[["M3_closed_ref_publisher_subfield_year_FE"]] <- list(
    model_id = "M3_closed_ref_publisher_subfield_year_FE",
    model = NULL,
    error = paste0("Skipped: publisher FE not usable or too many publishers (", n_publishers, ")")
  )
}

# M4: source/journal + subfield + year fixed effects, if feasible.
n_sources <- n_distinct(dat$source_display_name)
if (has_source && n_sources <= 15000) {
  fe_m4 <- c("source_display_name", if (has_subfield) "subfield_name", if (has_year) "publication_year_fe")
  models_raw[["M4_closed_ref_source_subfield_year_FE"]] <- try_fit(
    "M4_closed_ref_source_subfield_year_FE",
    make_fe_formula(rhs_with_fwci, fe_m4)
  )
} else {
  models_raw[["M4_closed_ref_source_subfield_year_FE"]] <- list(
    model_id = "M4_closed_ref_source_subfield_year_FE",
    model = NULL,
    error = paste0("Skipped: source FE not usable or too many sources (", n_sources, ")")
  )
}

# Supplementary gold-reference model, to connect to submitted version.
dat_gold <- dat %>%
  mutate(oa_status = relevel(oa_status, ref = "gold"))

models_raw[["S1_gold_ref_domain"]] <- tryCatch(
  {
    message("Fitting S1_gold_ref_domain")
    list(
      model_id = "S1_gold_ref_domain",
      model = fixest::feols(
        similarity ~ oa_status * dataset + domain_name,
        data = dat_gold,
        cluster = ~ patent_id + work_id,
        notes = FALSE
      ),
      error = NA_character_
    )
  },
  error = function(e) {
    list(model_id = "S1_gold_ref_domain", model = NULL, error = conditionMessage(e))
  }
)

model_errors <- tibble(
  model_id = map_chr(models_raw, "model_id"),
  error = map_chr(models_raw, "error")
)

safe_write_csv(
  model_errors,
  file.path(DIR_FINAL_TABLES, "final_model_errors_or_skips.csv")
)

models <- models_raw %>%
  keep(~ !is.null(.x$model)) %>%
  map("model")

names(models) <- models_raw %>%
  keep(~ !is.null(.x$model)) %>%
  map_chr("model_id")

if (length(models) == 0) {
  stop("No model was successfully estimated. Check final_model_errors_or_skips.csv")
}

saveRDS(models, file.path(DIR_FINAL_MODELS, "final_fixest_models.rds"))
saveRDS(models, file.path(DIR_INTER, "final_fixest_models.rds"))

# 5. Tidy coefficients

tidy_fixest_safe <- function(model, model_id) {
  if (requireNamespace("broom", quietly = TRUE)) {
    broom::tidy(model, conf.int = TRUE) %>%
      rename(
        std_error = std.error,
        p_value = p.value,
        conf_low = conf.low,
        conf_high = conf.high
      ) %>%
      mutate(model_id = model_id)
  } else {
    ct <- as.data.frame(summary(model)$coeftable)
    ct <- rownames_to_column(ct, "term")
    names(ct) <- c("term", "estimate", "std_error", "statistic", "p_value")
    ct %>%
      mutate(
        conf_low = estimate - 1.96 * std_error,
        conf_high = estimate + 1.96 * std_error,
        model_id = model_id
      )
  }
}

coef_tbl <- imap_dfr(models, tidy_fixest_safe) %>%
  select(model_id, term, estimate, std_error, statistic, p_value, conf_low, conf_high) %>%
  mutate(
    p_formatted = fmt_p(p_value),
    stars = case_when(
      is.na(p_value) ~ "",
      p_value < 0.001 ~ "***",
      p_value < 0.01 ~ "**",
      p_value < 0.05 ~ "*",
      p_value < 0.1 ~ "+",
      TRUE ~ ""
    )
  )

safe_write_csv(
  coef_tbl,
  file.path(DIR_FINAL_TABLES, "final_model_coefficients_full.csv")
)

key_coef <- coef_tbl %>%
  filter(str_detect(term, "oa_status|dataset")) %>%
  arrange(model_id, term)

safe_write_csv(
  key_coef,
  file.path(DIR_FINAL_TABLES, "final_model_key_coefficients.csv")
)

# 6. Fit statistics

get_fitstat_one <- function(model, type) {
  tryCatch({
    x <- fixest::fitstat(model, type)
    as.numeric(x[[1]])
  }, error = function(e) NA_real_)
}

fit_stats <- imap_dfr(models, function(m, id) {
  tibble(
    model_id = id,
    nobs = tryCatch(as.numeric(stats::nobs(m)), error = function(e) NA_real_),
    r2 = get_fitstat_one(m, "r2"),
    within_r2 = get_fitstat_one(m, "wr2"),
    rmse = get_fitstat_one(m, "rmse"),
    vcov = "Two-way clustered by patent_id and work_id"
  )
})

safe_write_csv(
  fit_stats,
  file.path(DIR_FINAL_TABLES, "final_model_fit_statistics.csv")
)

# 7. Direct contrasts OA vs closed by citation position

lincom_manual <- function(model, weights) {
  b <- coef(model)
  V <- vcov(model)

  keep <- names(weights)[names(weights) %in% names(b)]
  missing <- setdiff(names(weights), keep)

  if (length(keep) == 0) {
    return(tibble(
      estimate = NA_real_, std_error = NA_real_, statistic = NA_real_,
      p_value = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
      missing_terms = paste(missing, collapse = "; ")
    ))
  }

  w <- rep(0, length(b))
  names(w) <- names(b)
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

main_model_id <- intersect(
  c("M2_closed_ref_subfield_year_FE", "M1_closed_ref_domain_year_FE", "M0_closed_ref_domain"),
  names(models)
)[1]

main_model <- models[[main_model_id]]

make_contrasts <- function(model, oa) {
  main <- paste0("oa_status", oa)
  int_body <- find_interaction(model, main, "datasetBody")
  int_both <- find_interaction(model, main, "datasetBoth")

  bind_rows(
    lincom_manual(model, setNames(1, main)) %>%
      mutate(oa_status = oa, dataset = "Front"),
    lincom_manual(model, c(setNames(1, main), setNames(1, int_body))) %>%
      mutate(oa_status = oa, dataset = "Body"),
    lincom_manual(model, c(setNames(1, main), setNames(1, int_both))) %>%
      mutate(oa_status = oa, dataset = "Both")
  ) %>%
    mutate(
      model_id = main_model_id,
      contrast = paste0(oa_status, " vs closed within ", dataset),
      p_formatted = fmt_p(p_value)
    )
}

direct_contrasts <- map_dfr(
  c("bronze", "green", "hybrid", "gold", "diamond"),
  ~ make_contrasts(main_model, .x)
) %>%
  select(model_id, contrast, oa_status, dataset, estimate, std_error,
         statistic, p_value, p_formatted, conf_low, conf_high, missing_terms)

safe_write_csv(
  direct_contrasts,
  file.path(DIR_FINAL_TABLES, "final_direct_OA_vs_closed_contrasts_by_position.csv")
)

# 8. Simple publication coefficient figure

plot_tbl <- coef_tbl %>%
  filter(model_id == main_model_id, str_detect(term, "oa_status|dataset")) %>%
  mutate(
    term_clean = term %>%
      str_replace_all("oa_status", "OA: ") %>%
      str_replace_all("dataset", "Position: ") %>%
      str_replace_all(":", " × ")
  )

if (nrow(plot_tbl) > 0) {
  p_coef <- ggplot(plot_tbl, aes(x = estimate, y = reorder(term_clean, estimate))) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0) +
    geom_point(size = 2) +
    labs(
      title = "Key coefficients from the main closed-reference model",
      subtitle = paste0("Model: ", main_model_id, "; SEs clustered by patent and publication"),
      x = "Coefficient estimate",
      y = NULL
    ) +
    theme_minimal(base_size = 12)

  ggsave(
    file.path(DIR_FINAL_FIGURES, "final_key_coefficients_closed_reference.png"),
    p_coef,
    width = 9,
    height = 7,
    dpi = 300
  )
}

message("Main closed-reference model used for contrasts: ", main_model_id)
message("==== 15 completed ====")
