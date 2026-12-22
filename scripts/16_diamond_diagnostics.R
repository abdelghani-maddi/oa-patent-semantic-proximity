# 16_diamond_diagnostics.R
#
# Diamond OA diagnostics requested by Reviewer 2:
# - sample sizes by position/domain/subfield;
# - mean similarity and uncertainty;
# - bootstrap differences vs closed and gold;
# - top 5% and top 1% tail concentration;
# - leave-one-domain-out sensitivity.

source("00_config.R")
source("scripts/00_paths_and_helpers.R")

suppressPackageStartupMessages({ library(scales) })

DIR_FINAL <- file.path(OUTPUT_ROOT, "final_revision")
DIR_FINAL_TABLES <- file.path(DIR_FINAL, "tables")
DIR_FINAL_FIGURES <- file.path(DIR_FINAL, "figures")
safe_dir(DIR_FINAL_TABLES); safe_dir(DIR_FINAL_FIGURES)

message("==== 16. Diamond diagnostics ====")

dat <- read_scores(DIR_INTER) %>%
  prepare_vars() %>%
  mutate(
    domain_name = if_else(is.na(domain_name), "Missing domain", domain_name),
    subfield_name = if_else(is.na(subfield_name), "Missing subfield", subfield_name)
  )

sizes <- dat %>%
  count(dataset, oa_status, name = "n_pairs") %>%
  group_by(dataset) %>%
  mutate(share_within_position = n_pairs / sum(n_pairs)) %>%
  ungroup()
safe_write_csv(sizes, file.path(DIR_FINAL_TABLES, "diamond_OA_position_sample_sizes_all_OA.csv"))

diamond_domain <- dat %>%
  filter(oa_status == "diamond") %>%
  count(dataset, domain_name, name = "n_diamond_pairs") %>%
  arrange(dataset, desc(n_diamond_pairs))
safe_write_csv(diamond_domain, file.path(DIR_FINAL_TABLES, "diamond_sample_sizes_by_position_domain.csv"))

diamond_subfield <- dat %>%
  filter(oa_status == "diamond") %>%
  count(dataset, domain_name, subfield_name, name = "n_diamond_pairs") %>%
  arrange(dataset, desc(n_diamond_pairs))
safe_write_csv(diamond_subfield, file.path(DIR_FINAL_TABLES, "diamond_sample_sizes_by_position_subfield.csv"))

p_size <- diamond_domain %>%
  ggplot(aes(x = n_diamond_pairs, y = reorder(domain_name, n_diamond_pairs))) +
  geom_col() +
  facet_wrap(~ dataset, nrow = 1, scales = "free_x") +
  scale_x_continuous(labels = label_number(big.mark = ",")) +
  labs(title = "Diamond OA sample sizes by citation position and domain", x = "Number of Diamond OA patent-publication links", y = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(DIR_FINAL_FIGURES, "diamond_sample_sizes_by_position_domain.png"), p_size, width = 11, height = 6, dpi = 300)

mean_ci <- function(x) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n == 0) return(tibble(n=0, mean=NA_real_, sd=NA_real_, lo=NA_real_, hi=NA_real_))
  m <- mean(x); s <- sd(x); se <- s/sqrt(n)
  tibble(n=n, mean=m, sd=s, lo=m-1.96*se, hi=m+1.96*se)
}

means <- dat %>%
  group_by(dataset, oa_status) %>%
  summarise(stat = list(mean_ci(similarity)), .groups = "drop") %>%
  unnest(stat)
safe_write_csv(means, file.path(DIR_FINAL_TABLES, "mean_similarity_by_OA_position_with_CI.csv"))

p_means <- means %>%
  filter(oa_status %in% c("closed", "gold", "diamond")) %>%
  ggplot(aes(x = mean, y = oa_status)) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0) +
  geom_point(size = 2) +
  facet_wrap(~ dataset, nrow = 1, scales = "free_x") +
  labs(title = "Mean semantic proximity for closed, Gold OA and Diamond OA", subtitle = "Bars are 95% confidence intervals; interpret Diamond OA cautiously because of small N.", x = "Mean semantic similarity", y = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(DIR_FINAL_FIGURES, "diamond_vs_closed_gold_mean_similarity.png"), p_means, width = 11, height = 5.8, dpi = 300)

# Bootstrap mean differences
BOOT_B <- 500
BOOT_MAX <- 50000
set.seed(SEED %||% 123)

boot_diff <- function(df, a, b, B = BOOT_B) {
  xa <- df %>% filter(oa_status == a) %>% pull(similarity)
  xb <- df %>% filter(oa_status == b) %>% pull(similarity)
  xa <- xa[is.finite(xa)]; xb <- xb[is.finite(xb)]
  if (length(xa) < 5 || length(xb) < 5) return(tibble(n_a=length(xa), n_b=length(xb), mean_a=mean(xa), mean_b=mean(xb), diff=mean(xa)-mean(xb), lo=NA_real_, hi=NA_real_))
  if (length(xa) > BOOT_MAX) xa <- sample(xa, BOOT_MAX)
  if (length(xb) > BOOT_MAX) xb <- sample(xb, BOOT_MAX)
  boots <- replicate(B, mean(sample(xa, replace=TRUE)) - mean(sample(xb, replace=TRUE)))
  tibble(n_a=length(xa), n_b=length(xb), mean_a=mean(xa), mean_b=mean(xb), diff=mean(xa)-mean(xb), lo=quantile(boots,.025), hi=quantile(boots,.975))
}

boot <- dat %>%
  group_by(dataset) %>%
  group_modify(~ bind_rows(
    boot_diff(.x, "diamond", "closed") %>% mutate(contrast = "Diamond - closed"),
    boot_diff(.x, "diamond", "gold") %>% mutate(contrast = "Diamond - gold")
  )) %>%
  ungroup() %>%
  select(dataset, contrast, everything())
safe_write_csv(boot, file.path(DIR_FINAL_TABLES, "diamond_bootstrap_mean_differences.csv"))

# Tail diagnostics
cut5 <- quantile(dat$similarity, .95, na.rm = TRUE)
cut1 <- quantile(dat$similarity, .99, na.rm = TRUE)

safe_write_csv(tibble(threshold=c("top_5_global","top_1_global"), cutoff=c(cut5, cut1)), file.path(DIR_FINAL_TABLES, "tail_thresholds_global.csv"))

tails <- dat %>%
  mutate(top5_global = similarity >= cut5, top1_global = similarity >= cut1) %>%
  group_by(dataset, oa_status) %>%
  summarise(n=n(), rate_top5_global=mean(top5_global), rate_top1_global=mean(top1_global), .groups="drop")
safe_write_csv(tails, file.path(DIR_FINAL_TABLES, "tail_concentration_by_OA_position_global_thresholds.csv"))

# Leave-one-domain-out
domains <- sort(unique(dat$domain_name))
loo <- map_dfr(domains, function(d) {
  dat %>%
    filter(domain_name != d, oa_status %in% c("closed", "gold", "diamond")) %>%
    group_by(dataset, oa_status) %>%
    summarise(excluded_domain=d, n=n(), mean_similarity=mean(similarity), .groups="drop")
})
safe_write_csv(loo, file.path(DIR_FINAL_TABLES, "leave_one_domain_out_closed_gold_diamond.csv"))

loo_wide <- loo %>%
  pivot_wider(names_from = oa_status, values_from = c(n, mean_similarity), names_sep = "__") %>%
  mutate(
    diamond_minus_closed = mean_similarity__diamond - mean_similarity__closed,
    diamond_minus_gold = mean_similarity__diamond - mean_similarity__gold
  )
safe_write_csv(loo_wide, file.path(DIR_FINAL_TABLES, "leave_one_domain_out_diamond_contrasts.csv"))

message("==== 16 completed ====")
