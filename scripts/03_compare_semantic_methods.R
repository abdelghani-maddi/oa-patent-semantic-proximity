# Comparison of TF-IDF, SBERT MiniLM and SPECTER2
# Validation des scores de similarité : cited vs controls

library(tidyverse)
library(scales)

# 1. Chemins

OUTPUT_ROOT <- Sys.getenv("QSS_VALIDATION_ROOT", unset = file.path(getwd(), "outputs_semantic_validation"))

SCORES_PATH <- file.path(OUTPUT_ROOT, "semantic_scores_multi_body.csv")

DIR_TABLES <- file.path(OUTPUT_ROOT, "tables")
DIR_FIGURES <- file.path(OUTPUT_ROOT, "figures")

dir.create(DIR_TABLES, showWarnings = FALSE, recursive = TRUE)
dir.create(DIR_FIGURES, showWarnings = FALSE, recursive = TRUE)

# 2. Lecture

if (!file.exists(SCORES_PATH)) {
  stop("Fichier introuvable : ", SCORES_PATH)
}

df <- readr::read_csv(SCORES_PATH, show_col_types = FALSE)

# Colonnes de similarité détectées automatiquement
sim_cols <- names(df)[stringr::str_detect(names(df), "^sim_")]

if (length(sim_cols) == 0) {
  stop("Aucune colonne de similarité trouvée.")
}

message("Méthodes détectées : ", paste(sim_cols, collapse = ", "))

# 3. Mise en forme long format

if (!"control_type" %in% names(df)) {
  stop("La colonne control_type est absente.")
}

long <- df |>
  pivot_longer(
    cols = all_of(sim_cols),
    names_to = "method",
    values_to = "similarity"
  ) |>
  filter(is.finite(similarity))

# 4. Fonctions statistiques

fast_auc <- function(score, label) {
  ok <- is.finite(score) & !is.na(label)
  
  score <- score[ok]
  label <- label[ok]
  
  if (length(unique(label)) != 2) {
    return(NA_real_)
  }
  
  r <- rank(score, ties.method = "average")
  
  n_pos <- as.numeric(sum(label == 1))
  n_neg <- as.numeric(sum(label == 0))
  
  auc <- (
    sum(r[label == 1]) - n_pos * (n_pos + 1) / 2
  ) / (n_pos * n_neg)
  
  as.numeric(auc)
}

cohen_d <- function(x1, x0) {
  n1 <- length(x1)
  n0 <- length(x0)
  
  if (n1 < 2 || n0 < 2) return(NA_real_)
  
  s <- sqrt(
    ((n1 - 1) * var(x1) + (n0 - 1) * var(x0)) /
      (n1 + n0 - 2)
  )
  
  (mean(x1) - mean(x0)) / s
}

# 5. Tableau descriptif

method_descriptives <- long |>
  group_by(method, control_type) |>
  summarise(
    n = n(),
    mean = mean(similarity, na.rm = TRUE),
    sd = sd(similarity, na.rm = TRUE),
    p05 = quantile(similarity, 0.05, na.rm = TRUE),
    median = median(similarity, na.rm = TRUE),
    p95 = quantile(similarity, 0.95, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(
  method_descriptives,
  file.path(DIR_TABLES, "method_descriptives_body.csv")
)

print(method_descriptives)

# 6. Validation principale : cited vs tous contrôles

validation <- long |>
  mutate(label = if_else(control_type == "cited", 1L, 0L)) |>
  group_by(method) |>
  summarise(
    n_cited = sum(label == 1),
    n_controls = sum(label == 0),
    mean_cited = mean(similarity[label == 1], na.rm = TRUE),
    mean_controls = mean(similarity[label == 0], na.rm = TRUE),
    diff = mean_cited - mean_controls,
    cohen_d = cohen_d(similarity[label == 1], similarity[label == 0]),
    auc = fast_auc(similarity, label),
    .groups = "drop"
  ) |>
  arrange(desc(auc))

write_csv(
  validation,
  file.path(DIR_TABLES, "validation_cited_vs_controls_body.csv")
)

print(validation)

# 7. Validation par type de contrôle

validation_by_control <- purrr::map_dfr(
  setdiff(unique(long$control_type), "cited"),
  function(control) {
    tmp <- long |>
      filter(control_type %in% c("cited", control)) |>
      mutate(label = if_else(control_type == "cited", 1L, 0L))
    
    tmp |>
      group_by(method) |>
      summarise(
        control_type = control,
        n_cited = sum(label == 1),
        n_controls = sum(label == 0),
        mean_cited = mean(similarity[label == 1], na.rm = TRUE),
        mean_controls = mean(similarity[label == 0], na.rm = TRUE),
        diff = mean_cited - mean_controls,
        cohen_d = cohen_d(similarity[label == 1], similarity[label == 0]),
        auc = fast_auc(similarity, label),
        .groups = "drop"
      )
  }
)

write_csv(
  validation_by_control,
  file.path(DIR_TABLES, "validation_by_control_type_body.csv")
)

print(validation_by_control)

# 8. Corrélation entre méthodes

if (length(sim_cols) >= 2) {
  corr_spearman <- df |>
    select(all_of(sim_cols)) |>
    cor(use = "pairwise.complete.obs", method = "spearman") |>
    as.data.frame() |>
    rownames_to_column("method_1") |>
    pivot_longer(
      cols = -method_1,
      names_to = "method_2",
      values_to = "spearman"
    )
  
  write_csv(
    corr_spearman,
    file.path(DIR_TABLES, "method_rank_correlations_body.csv")
  )
  
  print(corr_spearman)
}

# 9. Figures

p_dist <- long |>
  ggplot(aes(x = similarity, linetype = control_type)) +
  geom_density(linewidth = 0.8, adjust = 1.2) +
  facet_wrap(~ method, scales = "free") +
  labs(
    title = "Validation: cited pairs vs controls",
    subtitle = "Body citations only",
    x = "Similarity score",
    y = "Density",
    linetype = "Pair type"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(DIR_FIGURES, "fig_validation_distributions_body.png"),
  p_dist,
  width = 11,
  height = 7,
  dpi = 300
)

p_auc <- validation |>
  mutate(method = reorder(method, auc)) |>
  ggplot(aes(x = auc, y = method)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  geom_text(
    aes(label = round(auc, 3)),
    hjust = -0.15,
    size = 4
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.1)
  ) +
  labs(
    title = "Ability to distinguish cited patent-publication pairs from controls",
    subtitle = "Body citations only; AUC > 0.5 indicates that cited pairs tend to be more similar than controls",
    x = "AUC",
    y = NULL
  ) +
  theme_minimal(base_size = 12)

ggsave(
  file.path(DIR_FIGURES, "fig_validation_auc_body_labeled.png"),
  p_auc,
  width = 8,
  height = 5,
  dpi = 300
)

if (length(sim_cols) >= 2) {
  p_corr <- corr_spearman |>
    ggplot(aes(x = method_1, y = method_2, fill = spearman)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(spearman, 2)), size = 4) +
    scale_fill_gradient2(limits = c(-1, 1), midpoint = 0) +
    labs(
      title = "Rank correlations between similarity methods",
      x = NULL,
      y = NULL,
      fill = "Spearman"
    ) +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))
  
  ggsave(
    file.path(DIR_FIGURES, "fig_method_correlations_body.png"),
    p_corr,
    width = 7,
    height = 6,
    dpi = 300
  )
}

message("Terminé.")
message("Tables : ", DIR_TABLES)
message("Figures : ", DIR_FIGURES)
