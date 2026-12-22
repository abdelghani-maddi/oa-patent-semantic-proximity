# R/functions_sampling.R — robust stratified sampling helpers
# Purpose: create reproducible stratified samples without integer overflow.

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
  library(rlang)
})

# Safe NA-to-label helper for grouping variables
.as_group_label <- function(x, missing_label = "Missing") {
  x <- as.character(x)
  x[is.na(x) | x == ""] <- missing_label
  x
}

# Allocate a target sample size across strata proportionally, while:
# - using numeric arithmetic to avoid integer overflow;
# - never requesting more rows than a stratum contains;
# - preserving at least one row per non-empty stratum when possible.
.allocate_strata <- function(counts, target_total) {
  counts <- counts %>%
    mutate(
      N_stratum = as.numeric(N_stratum),
      target_total = as.numeric(target_total)
    )

  total_N <- sum(counts$N_stratum, na.rm = TRUE)
  target_total <- min(as.numeric(target_total), total_N)

  if (!is.finite(target_total) || is.na(target_total) || target_total <= 0 || total_N <= 0) {
    return(counts %>% mutate(raw_n = 0, desired_n = 0L))
  }

  out <- counts %>%
    mutate(
      raw_n = target_total * N_stratum / total_N,
      desired_n = floor(raw_n),
      desired_n = if_else(N_stratum > 0 & desired_n < 1 & target_total >= n(), 1, desired_n),
      desired_n = pmin(desired_n, N_stratum),
      frac = raw_n - floor(raw_n),
      capacity = N_stratum - desired_n
    )

  # If the one-per-stratum rule overshoots, remove rows from the smallest strata first.
  overshoot <- sum(out$desired_n, na.rm = TRUE) - target_total
  if (is.finite(overshoot) && overshoot > 0) {
    ord <- order(out$desired_n, out$N_stratum, decreasing = FALSE)
    for (i in ord) {
      if (overshoot <= 0) break
      removable <- max(0, out$desired_n[i] - 1)
      take <- min(removable, overshoot)
      out$desired_n[i] <- out$desired_n[i] - take
      overshoot <- overshoot - take
    }
  }

  # Distribute remaining rows according to largest fractional remainders.
  remainder <- target_total - sum(out$desired_n, na.rm = TRUE)
  if (is.finite(remainder) && !is.na(remainder) && remainder > 0) {
    out <- out %>% mutate(capacity = N_stratum - desired_n)
    while (remainder > 0 && any(out$capacity > 0, na.rm = TRUE)) {
      candidates <- which(out$capacity > 0)
      # prioritize fractional remainder, then larger strata
      best <- candidates[order(out$frac[candidates], out$N_stratum[candidates], decreasing = TRUE)][1]
      out$desired_n[best] <- out$desired_n[best] + 1
      out$capacity[best] <- out$capacity[best] - 1
      remainder <- remainder - 1
    }
  }

  out %>%
    mutate(
      desired_n = as.integer(pmin(desired_n, N_stratum)),
      raw_n = as.numeric(raw_n)
    ) %>%
    select(-frac, -capacity, -target_total)
}

stratified_sample <- function(df,
                              n_per_dataset = 50000,
                              seed = 123,
                              strata = c("oa_status", "domain_name"),
                              dataset_col = "dataset") {
  if (!dataset_col %in% names(df)) {
    stop("dataset_col not found in df: ", dataset_col)
  }

  strata <- strata[strata %in% names(df)]
  if (length(strata) == 0) {
    warning("No requested strata found. Sampling only within dataset.")
  }

  set.seed(seed)

  group_cols <- c(dataset_col, strata)

  df2 <- df %>%
    mutate(.row_id_sampling = row_number()) %>%
    mutate(across(all_of(group_cols), .as_group_label))

  split(df2, df2[[dataset_col]], drop = TRUE) %>%
    imap_dfr(function(dset_df, dset_name) {
      target_total <- min(as.numeric(n_per_dataset), as.numeric(nrow(dset_df)))
      if (!is.finite(target_total) || target_total <= 0 || nrow(dset_df) == 0) return(dset_df[0, ])

      if (length(strata) == 0) {
        return(dset_df %>% slice_sample(n = as.integer(target_total)))
      }

      counts <- dset_df %>%
        count(across(all_of(strata)), name = "N_stratum")

      alloc <- .allocate_strata(counts, target_total = target_total)

      dset_df %>%
        left_join(alloc %>% select(all_of(strata), desired_n), by = strata) %>%
        group_by(across(all_of(strata))) %>%
        group_modify(function(.x, .y) {
          n_take <- unique(.x$desired_n)
          n_take <- n_take[!is.na(n_take)][1]
          if (length(n_take) == 0 || !is.finite(n_take) || n_take <= 0) return(.x[0, ])
          slice_sample(.x, n = as.integer(min(n_take, nrow(.x))))
        }) %>%
        ungroup() %>%
        select(-desired_n)
    }) %>%
    select(-.row_id_sampling)
}

stratified_samples_replicated <- function(df,
                                          n_per_dataset = 50000,
                                          n_replicates = 10,
                                          seed = 123,
                                          strata = c("oa_status", "domain_name"),
                                          dataset_col = "dataset") {
  map_dfr(seq_len(n_replicates), function(r) {
    stratified_sample(
      df = df,
      n_per_dataset = n_per_dataset,
      seed = seed + r - 1,
      strata = strata,
      dataset_col = dataset_col
    ) %>%
      mutate(sample_replicate = r, .before = 1)
  })
}
