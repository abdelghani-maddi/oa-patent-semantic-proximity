# 15b_summarise_contrasts_all_models.R
# Produce OA vs closed contrasts by position for all closed-reference models

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
})

source("00_config.R")
source("scripts/00_paths_and_helpers.R")

DIR_FINAL <- file.path(OUTPUT_ROOT, "final_revision")
DIR_FINAL_TABLES <- file.path(DIR_FINAL, "tables")
safe_dir(DIR_FINAL_TABLES)

models_path <- file.path(DIR_FINAL, "models", "final_fixest_models.rds")
models <- readRDS(models_path)

# Keep only closed-reference models
models <- models[!str_detect(names(models), "gold_ref")]

lincom_manual <- function(model, weights) {
  b <- coef(model)
  V <- vcov(model)
  
  keep <- names(weights)[names(weights) %in% names(b)]
  missing <- setdiff(names(weights), keep)
  
  if (length(keep) == 0) {
    return(tibble(
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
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

make_contrasts <- function(model, model_id, oa) {
  main <- paste0("oa_status", oa)
  int_body <- find_interaction(model, main, "datasetBody")
  int_both <- find_interaction(model, main, "datasetBoth")
  
  bind_rows(
    lincom_manual(model, setNames(1, main)) |>
      mutate(dataset = "Front"),
    lincom_manual(model, c(setNames(1, main), setNames(1, int_body))) |>
      mutate(dataset = "Body"),
    lincom_manual(model, c(setNames(1, main), setNames(1, int_both))) |>
      mutate(dataset = "Both")
  ) |>
    mutate(
      model_id = model_id,
      oa_status = oa,
      contrast = paste0(oa_status, " vs closed within ", dataset),
      p_formatted = case_when(
        is.na(p_value) ~ "",
        p_value < 0.001 ~ "<0.001",
        TRUE ~ sprintf("%.3f", p_value)
      )
    )
}

all_contrasts <- imap_dfr(models, function(model, model_id) {
  map_dfr(
    c("bronze", "green", "hybrid", "gold", "diamond"),
    ~ make_contrasts(model, model_id, .x)
  )
}) |>
  select(
    model_id, contrast, oa_status, dataset,
    estimate, std_error, statistic, p_value, p_formatted,
    conf_low, conf_high, missing_terms
  )

write_csv(
  all_contrasts,
  file.path(DIR_FINAL_TABLES, "final_direct_OA_vs_closed_contrasts_ALL_MODELS.csv")
)

# A compact table focused on Gold and Diamond
gold_diamond <- all_contrasts |>
  filter(oa_status %in% c("gold", "diamond")) |>
  arrange(oa_status, dataset, model_id)

write_csv(
  gold_diamond,
  file.path(DIR_FINAL_TABLES, "final_gold_diamond_contrasts_ALL_MODELS.csv")
)

message("Saved:")
message(file.path(DIR_FINAL_TABLES, "final_direct_OA_vs_closed_contrasts_ALL_MODELS.csv"))
message(file.path(DIR_FINAL_TABLES, "final_gold_diamond_contrasts_ALL_MODELS.csv"))
