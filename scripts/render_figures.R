# Render the six figures in the accepted manuscript from numeric tables.
# Run from the repository root: Rscript scripts/render_figures.R reference|regenerated
suppressPackageStartupMessages({
  library(tidyverse)
  library(scales)
})
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !args[1] %in% c("reference", "regenerated")) {
  stop("Specify reference or regenerated; no automatic fallback.")
}
mode <- args[1]
source("00_config.R")
REF <- file.path(CODE_ROOT, "reference_outputs")
FINAL <- file.path(OUTPUT_ROOT, "final_revision", "submission_gap_outputs", "tables")
FIG_OUT <- file.path(DIR_FIGURES, mode)
dir.create(FIG_OUT, recursive = TRUE, showWarnings = FALSE)
read_input <- function(ref, path) {
  path <- if (mode == "reference") file.path(REF, ref) else path
  if (!file.exists(path)) stop("Missing input: ", path)
  message("Reading ", path)
  readr::read_csv(path, show_col_types = FALSE)
}
save_plot <- function(plot, name, width, height) {
  ggsave(file.path(FIG_OUT, paste0(name, ".pdf")), plot, width = width, height = height, bg = "white")
  ggsave(file.path(FIG_OUT, paste0(name, ".png")), plot, width = width, height = height, dpi = 600, bg = "white")
}

# Figure 1: domain-specific enrichment
h1 <- read_input("figure_1_H1_by_domain.csv", file.path(DIR_TABLES, "table_H1_enrichment_by_domain.csv"))
OA_ORDER <- c("closed", "bronze", "green", "hybrid", "gold", "diamond")
POS_ORDER <- c("Front", "Body", "Both")

h1_plot <- h1 |>
  filter(
    !is.na(dataset), !is.na(domain_name), !is.na(oa_status),
    is.finite(log2_enrichment)
  ) |>
  mutate(
    dataset = factor(as.character(dataset), levels = POS_ORDER),
    oa_status = factor(tolower(as.character(oa_status)), levels = OA_ORDER),
    log2_plot = pmax(pmin(log2_enrichment, 3), -3),
    cell_label = sprintf("%+.2f", log2_enrichment)
  )

p1 <- ggplot(h1_plot, aes(x = oa_status, y = forcats::fct_rev(factor(domain_name)), fill = log2_plot)) +
  geom_tile(color = "white", linewidth = 0.55) +
  geom_text(aes(label = cell_label), size = 3.0) +
  facet_wrap(~ dataset, nrow = 1) +
  scale_fill_gradient2(
    low = "#2C7BB6",
    mid = "white",
    high = "#D7191C",
    midpoint = 0,
    limits = c(-3, 3),
    name = expression(log[2] * " enrichment")
  ) +
  labs(
    title = "Figure 1. OA status enrichment among USPTO patent-linked publications",
    subtitle = "Within-domain comparison with the OpenAlex baseline; cell labels report log2 enrichment",
    x = "OA status",
    y = NULL
  ) +
  theme_minimal(base_size = 11.5) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 14, margin = margin(b = 6), lineheight = 1.05),
    plot.subtitle = element_text(size = 10.5, margin = margin(b = 12), lineheight = 1.05),
    strip.text = element_text(face = "bold", size = 11),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 9.5),
    axis.text.y = element_text(size = 9.5),
    panel.grid = element_blank(),
    legend.position = "right",
    plot.margin = margin(t = 20, r = 24, b = 18, l = 18)
  )

save_plot(p1, "Figure_1", 11.5, 6.8)

# Figure 2: weighted domain-normalized enrichment
OA_LEVELS_DISPLAY <- OA_ORDER
DATASET_LEVELS_REVISED <- POS_ORDER
theme_qss <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold"),
      legend.position = "top"
    )
}

h1 <- read_input("figure_2_H1_summary.csv", file.path(DIR_TABLES, "table_H1_enrichment_summary.csv"))
  h1 <- h1 |>
    mutate(
      dataset = factor(dataset, levels = DATASET_LEVELS_REVISED),
      oa_status = factor(as.character(oa_status), levels = rev(OA_LEVELS_DISPLAY)),
      class = case_when(
        log2_enrichment_weighted > 0.15 ~ "Over-represented",
        log2_enrichment_weighted < -0.15 ~ "Under-represented",
        TRUE ~ "Near parity"
      )
    )

  p <- ggplot(h1, aes(x = log2_enrichment_weighted, y = oa_status)) +
    annotate("rect", xmin = -0.15, xmax = 0.15, ymin = -Inf, ymax = Inf, alpha = 0.12) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_segment(aes(x = 0, xend = log2_enrichment_weighted, yend = oa_status),
                 linewidth = 0.5, alpha = 0.7) +
    geom_point(aes(shape = class), size = 2.8) +
    geom_text(aes(label = sprintf("%+.2f", log2_enrichment_weighted)),
              hjust = if_else(h1$log2_enrichment_weighted >= 0, -0.25, 1.15),
              size = 3, show.legend = FALSE) +
    facet_wrap(~ dataset, nrow = 1) +
    scale_x_continuous(expand = expansion(mult = c(0.12, 0.18))) +
    labs(
      title = "Figure 2. Domain-normalized representation of OA models in USPTO patent-publication links",
      subtitle = "Values are log2 ratios relative to the OpenAlex baseline; the shaded band marks near-parity deviations.",
      x = "Domain-normalized enrichment (log2)",
      y = NULL,
      shape = NULL
    ) +
    theme_qss(12)

save_plot(p, "Figure_2", 11, 5.8)

# Figure 3: adjusted M2 contrasts
oa_label <- function(x) {
  dplyr::recode(
    as.character(x),
    "closed" = "Closed",
    "bronze" = "Bronze OA",
    "green" = "Green OA",
    "hybrid" = "Hybrid OA",
    "gold" = "Gold OA",
    "diamond" = "Diamond OA",
    .default = as.character(x)
  )
}

pos_label <- function(x) {
  factor(as.character(x), levels = c("Front", "Body", "Both"))
}

theme_qss <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 3, margin = margin(b = 6)),
      plot.subtitle = element_text(size = base_size, color = "grey30", margin = margin(b = 10)),
      plot.caption = element_text(size = base_size - 2, color = "grey35", hjust = 0),
      axis.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold", size = base_size),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

oa_palette <- c(
  "Closed" = "#4B5563",
  "Bronze OA" = "#B45309",
  "Green OA" = "#15803D",
  "Hybrid OA" = "#7C3AED",
  "Gold OA" = "#D97706",
  "Diamond OA" = "#0E7490"
)

main_model_id <- "M2_closed_ref_subfield_year_FE"
contrasts_all <- read_input("table_4_S4_OA_contrasts.csv", file.path(FINAL, "Table_S3_OA_vs_closed_contrasts_ALL_MODELS.csv"))
main_contrasts <- contrasts_all |>
  filter(model_id == main_model_id) |>
  mutate(
    estimate_1000 = estimate * 1000,
    lo_1000 = conf_low * 1000,
    hi_1000 = conf_high * 1000,
    `OA model` = factor(oa_label(oa_status), levels = c("Bronze OA", "Green OA", "Hybrid OA", "Gold OA", "Diamond OA")),
    `Citation position` = pos_label(dataset)
  )

fig2 <- ggplot(main_contrasts, aes(x = estimate_1000, y = fct_rev(`OA model`), color = `OA model`)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.4) +
  geom_errorbar(aes(xmin = lo_1000, xmax = hi_1000), width = 0.16, linewidth = 0.55) +
  geom_point(size = 2.4) +
  facet_wrap(~ `Citation position`, nrow = 1) +
  scale_color_manual(values = oa_palette[names(oa_palette) != "Closed"], guide = "none") +
  labs(
    title = "Adjusted OA vs closed-access contrasts",
    subtitle = "Main model: subfield and publication-year fixed effects; SEs clustered by patent and publication",
    x = "Coefficient relative to closed access (× 1,000)",
    y = NULL,
    caption = "Positive values indicate higher semantic proximity than closed access within the same citation position."
  ) +
  theme_qss()

save_plot(fig2, "Figure_3", 11, 5.5)

# Figure 4: shares above global similarity thresholds
tail <- read_input("table_S8_tail_concentration.csv", file.path(FINAL, "Table_S7_tail_concentration_global_and_within_position.csv"))
tail_long <- tail |>
  mutate(
    dataset = factor(as.character(dataset), levels = POS_ORDER),
    oa_status = factor(tolower(as.character(oa_status)), levels = OA_ORDER)
  ) |>
  pivot_longer(
    cols = c(rate_top5_global, rate_top1_global),
    names_to = "threshold",
    values_to = "rate"
  ) |>
  mutate(
    threshold = recode(
      threshold,
      rate_top5_global = "Top 5%",
      rate_top1_global = "Top 1%"
    ),
    threshold = factor(threshold, levels = c("Top 5%", "Top 1%")),
    oa_label = recode(
      as.character(oa_status),
      closed = "Closed",
      bronze = "Bronze OA",
      green = "Green OA",
      hybrid = "Hybrid OA",
      gold = "Gold OA",
      diamond = "Diamond OA"
    ),
    oa_label = factor(oa_label, levels = c("Closed", "Bronze OA", "Green OA", "Hybrid OA", "Gold OA", "Diamond OA")),
    rate_label = scales::percent(rate, accuracy = 0.1)
  )

thr <- read_input("tail_thresholds.csv", file.path(FINAL, "Table_S6_tail_thresholds_global_and_within_position.csv"))
gp95 <- unique(na.omit(thr$global_p95))
gp99 <- unique(na.omit(thr$global_p99))
stopifnot(length(gp95) == 1L, length(gp99) == 1L)
caption_txt <- sprintf("Global thresholds computed once from all scored links: p95 = %.3f; p99 = %.3f.", gp95, gp99)
p4 <- ggplot(tail_long, aes(x = dataset, y = forcats::fct_rev(oa_label), fill = rate)) +
  geom_tile(color = "white", linewidth = 0.7) +
  geom_text(aes(label = rate_label), size = 3.25) +
  facet_wrap(~ threshold, nrow = 1) +
  scale_fill_gradient(
    low = "#F8FAFC",
    high = "#0E7490",
    labels = scales::percent_format(accuracy = 1),
    name = "Share"
  ) +
  labs(
    title = "Figure 4. Concentration in the high-similarity tail by OA model and citation position",
    subtitle = "Shares above the global top-5% and top-1% SPECTER2 similarity thresholds",
    x = "Citation position",
    y = NULL,
    caption = caption_txt
  ) +
  theme_minimal(base_size = 11.5) +
  theme(
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.title = element_text(face = "bold", size = 13.5, margin = margin(b = 6), lineheight = 1.05),
    plot.subtitle = element_text(size = 10.5, margin = margin(b = 12), lineheight = 1.05),
    plot.caption = element_text(size = 9.0, hjust = 0, margin = margin(t = 10), lineheight = 1.05),
    strip.text = element_text(face = "bold", size = 11),
    axis.text.x = element_text(size = 10.5),
    axis.text.y = element_text(size = 9.8),
    panel.grid = element_blank(),
    legend.position = "right",
    plot.margin = margin(t = 22, r = 26, b = 22, l = 18)
  )

save_plot(p4, "Figure_4", 10.8, 6.9)

# Supplementary Figure S1
ecdf_full <- read_input("figure_S1_ECDF.csv", file.path(FINAL, "Table_S10_ECDF_closed_gold_diamond.csv"))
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
save_plot(p_ecdf, "Figure_S1", 11, 5.5)

# Supplementary Figure S2
diamond_lodo_m2 <- read_input("table_S11_LODO_M2.csv", file.path(FINAL, "Table_S12_Diamond_M2_leave_one_domain_out_regression.csv"))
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
save_plot(p_lodo, "Figure_S2", 12, 6)
