# Maps from performer OLS outputs: levels, shared βs, consistency.
# Does not refit. Run from the repo root after analyses/performer_ols.R:
#   Rscript analyses/performer_ols_maps.R

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/_score_feature_v1_helpers.R")

PIECES <- c("542a", "542b", "MI", "MIV")
FAMILY_LABS <- c(
  articulation = "Articulation",
  ioi = "IOI",
  onset_asynchrony = "Onset asynchrony",
  offset_asynchrony = "Offset asynchrony"
)
FAMILY_ORDER <- unname(FAMILY_LABS)

family_lab <- function(x) {
  factor(unname(FAMILY_LABS[x]), levels = FAMILY_ORDER)
}

read_globs <- function(dir, pattern) {
  paths <- list.files(dir, pattern = pattern, full.names = TRUE)
  if (length(paths) == 0) {
    stop("No files matching ", pattern, " in ", dir, call. = FALSE)
  }
  bind_rows(lapply(paths, read_csv, show_col_types = FALSE))
}

elig <- read_globs(
  "output/performer_ols/summaries",
  "^performer_ols_(542a|542b|MI|MIV)_(articulation|ioi|onset_asynchrony|offset_asynchrony)_eligibility\\.csv$"
)
coefs <- read_globs(
  "output/performer_ols/models",
  "^performer_ols_(542a|542b|MI|MIV)_(articulation|ioi|onset_asynchrony|offset_asynchrony)_coefs\\.csv$"
)

levels_df <- elig %>%
  mutate(piece = factor(piece, levels = PIECES)) %>%
  group_by(piece, family) %>%
  mutate(
    z_mean = as.numeric(scale(outcome_mean)),
    rank_mean = rank(-outcome_mean, ties.method = "min"),
    n_in = n()
  ) %>%
  ungroup() %>%
  mutate(family_lab = family_lab(family))

cluster_order <- function(df) {
  wide <- df %>%
    mutate(key = paste(family, piece, sep = "_")) %>%
    select(performer, key, z_mean) %>%
    pivot_wider(names_from = key, values_from = z_mean)
  complete <- wide %>% filter(if_all(-performer, ~ is.finite(.x)))
  mat <- as.matrix(complete[, -1, drop = FALSE])
  rownames(mat) <- complete$performer
  cors <- stats::cor(t(mat), use = "pairwise.complete.obs")
  cors[!is.finite(cors)] <- 0
  hc <- stats::hclust(stats::as.dist(1 - cors), method = "complete")
  c(hc$labels[hc$order], setdiff(wide$performer, complete$performer))
}

player_levels <- cluster_order(levels_df)

level_heat <- levels_df %>%
  mutate(performer = factor(performer, levels = rev(player_levels))) %>%
  ggplot(aes(piece, performer, fill = z_mean)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0,
    na.value = "grey92", name = "z of mean\n(within piece)"
  ) +
  facet_wrap(~family_lab, nrow = 1) +
  labs(
    title = "Mean outcome relative to the other players on that piece",
    subtitle = paste(
      "Articulation: overlap vs gap. IOI: shorter vs longer.",
      "Asynchrony: more vs less rolled. Grey: not on that piece."
    ),
    x = NULL, y = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(
    axis.text.y = element_text(size = 7),
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("performer_ols_maps", "figures", "levels", "performer_ols_level_z_heatmap.png"),
  level_heat, width = 12, height = 7.5, dpi = 150, bg = "white"
)

art_ioi <- levels_df %>%
  filter(family %in% c("articulation", "ioi")) %>%
  group_by(performer, family) %>%
  summarise(mean_z = mean(z_mean, na.rm = TRUE), n_pieces = n(), .groups = "drop") %>%
  pivot_wider(names_from = family, values_from = c(mean_z, n_pieces))
art_ioi_plot <- ggplot(art_ioi, aes(mean_z_articulation, mean_z_ioi)) +
  geom_hline(yintercept = 0, colour = "grey80") +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_point(size = 2.2) +
  geom_text(aes(label = performer), size = 2.4, vjust = -0.7, check_overlap = TRUE) +
  labs(
    title = "Articulation vs IOI (mean of within-piece z)",
    subtitle = "Right = more overlap than the piece. Up = shorter IOI than the piece.",
    x = "Articulation z",
    y = "IOI z"
  ) +
  theme_bw(base_size = 11)
save_figure(
  output_path("performer_ols_maps", "figures", "levels", "performer_ols_art_vs_ioi_mean_z.png"),
  art_ioi_plot, width = 7.5, height = 6.5, dpi = 150, bg = "white"
)

consistency <- levels_df %>%
  group_by(family, family_lab, performer) %>%
  filter(n_distinct(piece) == 4) %>%
  summarise(
    n_pos = sum(z_mean > 0),
    n_neg = sum(z_mean < 0),
    min_z = min(z_mean),
    max_z = max(z_mean),
    .groups = "drop"
  ) %>%
  mutate(
    category = case_when(
      max_z >= 1 & min_z <= -1 ~ "Reverse (|z| ≥ 1 both ways)",
      n_pos == 4 ~ "Above the piece mean on all 4",
      n_neg == 4 ~ "Below the piece mean on all 4",
      TRUE ~ "Mixed signs"
    ),
    category = factor(
      category,
      levels = c(
        "Above the piece mean on all 4",
        "Below the piece mean on all 4",
        "Mixed signs",
        "Reverse (|z| ≥ 1 both ways)"
      )
    )
  )
cons_counts <- consistency %>%
  count(family, family_lab, category, .drop = FALSE) %>%
  group_by(family) %>%
  mutate(pct = 100 * n / sum(n), n_players = sum(n)) %>%
  ungroup()
cons_bar <- ggplot(cons_counts, aes(pct, family_lab, fill = category)) +
  geom_col() +
  scale_fill_manual(
    values = c(
      "Above the piece mean on all 4" = "#B2182B",
      "Below the piece mean on all 4" = "#2166AC",
      "Mixed signs" = "grey70",
      "Reverse (|z| ≥ 1 both ways)" = "#C65314"
    ),
    name = NULL
  ) +
  labs(
    title = "Level consistency across four pieces",
    subtitle = "29 players on all four pieces. Same side of that piece's mean.",
    x = "% of players",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", legend.direction = "vertical")
save_figure(
  output_path("performer_ols_maps", "figures", "levels", "performer_ols_level_consistency.png"),
  cons_bar, width = 9, height = 4.8, dpi = 150, bg = "white"
)

sign_pairs <- levels_df %>%
  group_by(family, performer) %>%
  filter(n_distinct(piece) == 4) %>%
  ungroup() %>%
  select(family, family_lab, performer, piece, z_mean) %>%
  inner_join(
    select(
      ., family, family_lab, performer,
      piece2 = piece, z2 = z_mean
    ),
    by = c("family", "family_lab", "performer"),
    relationship = "many-to-many"
  ) %>%
  filter(as.character(piece) < as.character(piece2)) %>%
  group_by(family, family_lab, piece, piece2) %>%
  summarise(pct_same_sign = 100 * mean(sign(z_mean) == sign(z2)), .groups = "drop")
sign_heat <- ggplot(sign_pairs, aes(piece, piece2, fill = pct_same_sign)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.0f", pct_same_sign)), size = 3) +
  scale_fill_gradient(
    low = "white", high = "#2166AC", limits = c(40, 100),
    name = "% same\nside of mean"
  ) +
  facet_wrap(~family_lab) +
  labs(
    title = "Do two pieces put a player on the same side of the mean?",
    subtitle = "Chance is 50% if independent. 29 players.",
    x = NULL, y = NULL
  ) +
  theme_bw(base_size = 10)
save_figure(
  output_path("performer_ols_maps", "figures", "stability", "performer_ols_piece_sign_agreement.png"),
  sign_heat, width = 8.5, height = 7, dpi = 150, bg = "white"
)

b <- coefs %>%
  filter(term != "(Intercept)") %>%
  mutate(
    family_lab = family_lab(family),
    term_lab = label_coef_term(term),
    est_over_sd = estimate_over_piece_sd,
    dev_over_sd = deviation / piece_y_sd
  )

shared <- b %>%
  group_by(family, family_lab, term, term_lab) %>%
  summarise(
    n_fits = n(),
    pct_positive = 100 * mean(estimate > 0, na.rm = TRUE),
    median_beta = median(estimate, na.rm = TRUE),
    median_abs_over_sd = median(abs(est_over_sd), na.rm = TRUE),
    median_over_sd = median(est_over_sd, na.rm = TRUE),
    pct_noticeable = 100 * mean(noticeable, na.rm = TRUE),
    median_abs_dev_over_sd = median(abs(dev_over_sd), na.rm = TRUE),
    between_player_sd_over_ysd = sd(estimate, na.rm = TRUE) / mean(piece_y_sd),
    .groups = "drop"
  ) %>%
  arrange(family, desc(median_abs_over_sd))

shared_plot_df <- shared %>%
  group_by(family) %>%
  slice_max(median_abs_over_sd, n = 8) %>%
  ungroup() %>%
  mutate(term_lab = fct_reorder(term_lab, median_over_sd))
shared_col <- ggplot(
  shared_plot_df,
  aes(median_over_sd, term_lab)
) +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_vline(xintercept = c(-0.1, 0.1), linetype = "dashed", colour = "grey70") +
  geom_point(aes(size = pct_positive), colour = "#2166AC") +
  scale_size_continuous(name = "% of fits\nwith β > 0", range = c(1.5, 5)) +
  facet_wrap(~family_lab, scales = "free_y") +
  labs(
    title = "Largest typical predictor effects (median β / piece SD)",
    subtitle = "Dashed: |β| / SD = 0.1 (noticeable in the v1 tables). Point size = how often the sign is positive.",
    x = "Median β / piece outcome SD",
    y = NULL
  ) +
  theme_bw(base_size = 10)
save_figure(
  output_path("performer_ols_maps", "figures", "terms", "performer_ols_shared_terms.png"),
  shared_col, width = 11, height = 7.5, dpi = 150, bg = "white"
)

idio <- shared %>%
  filter(median_abs_over_sd >= 0.05) %>%
  ggplot(aes(median_abs_over_sd, median_abs_dev_over_sd)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey80") +
  geom_point(size = 1.8, alpha = 0.85) +
  geom_text(
    aes(label = term_lab),
    size = 2.2, vjust = -0.5, check_overlap = TRUE
  ) +
  facet_wrap(~family_lab) +
  labs(
    title = "Shared score effect vs leftover player disagreement",
    subtitle = "x = typical |piece OLS β| / SD. y = typical |player β − piece β| / SD. Above the line: more personal than shared.",
    x = "Median |piece β| / piece SD",
    y = "Median |player − piece| / piece SD"
  ) +
  theme_bw(base_size = 10)
save_figure(
  output_path("performer_ols_maps", "figures", "terms", "performer_ols_shared_vs_idiosyncratic.png"),
  idio, width = 10, height = 8, dpi = 150, bg = "white"
)

key_terms <- tribble(
  ~family, ~term,
  "articulation", "is_on_beat",
  "articulation", "on_vs_inside_beat_2",
  "articulation", "on_vs_inside_beat_3",
  "articulation", "on_vs_inside_beat_4",
  "articulation", "iso_run_fterminator",
  "articulation", "iso_run_fpenultimate",
  "articulation", "log_duration_z",
  "ioi", "phrase_l1_is_start",
  "ioi", "iso_run_fpenultimate",
  "ioi", "is_cadence",
  "ioi", "is_on_beat",
  "ioi", "on_vs_inside_beat_2",
  "ioi", "on_vs_inside_beat_3",
  "ioi", "on_vs_inside_beat_4"
)
key_df <- b %>%
  inner_join(key_terms, by = c("family", "term")) %>%
  group_by(performer, family, family_lab, term, term_lab) %>%
  summarise(
    mean_over_sd = mean(est_over_sd, na.rm = TRUE),
    n_pieces = n(),
    n_pos = sum(estimate > 0, na.rm = TRUE),
    n_neg = sum(estimate < 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    axis_lab = paste(family_lab, term_lab, sep = " · "),
    performer = factor(performer, levels = rev(player_levels))
  )
key_levels <- key_df %>%
  distinct(axis_lab, family, term) %>%
  arrange(family, term) %>%
  pull(axis_lab)
key_heat <- key_df %>%
  mutate(axis_lab = factor(axis_lab, levels = key_levels)) %>%
  ggplot(aes(axis_lab, performer, fill = mean_over_sd)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0,
    na.value = "grey92", name = "Mean β / piece SD"
  ) +
  labs(
    title = "Who uses the large shared terms more or less than the piece",
    subtitle = paste(
      "Row order matches the level heatmap.",
      "IOI cadence: trust 542b / MI / MIV event counts, not 542a articulation."
    ),
    x = NULL, y = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8),
        axis.text.y = element_text(size = 7))
save_figure(
  output_path("performer_ols_maps", "figures", "terms", "performer_ols_key_term_heatmap.png"),
  key_heat, width = 14, height = 7.5, dpi = 150, bg = "white"
)

beta_cors <- b %>%
  group_by(family, family_lab, performer) %>%
  filter(n_distinct(piece) == 4) %>%
  group_modify(function(.x, .y) {
    wide <- .x %>%
      select(piece, term, estimate) %>%
      pivot_wider(names_from = piece, values_from = estimate)
    mat <- as.matrix(select(wide, -term))
    cors <- combn(ncol(mat), 2, function(ij) {
      stats::cor(mat[, ij[[1]]], mat[, ij[[2]]], use = "pairwise.complete.obs")
    })
    tibble(
      mean_cor = mean(cors, na.rm = TRUE),
      min_cor = min(cors, na.rm = TRUE),
      n_neg_pairs = sum(cors < 0, na.rm = TRUE),
      n_pairs = length(cors)
    )
  }) %>%
  ungroup()
beta_stab <- ggplot(beta_cors, aes(mean_cor, family_lab)) +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_vline(xintercept = 0.4, linetype = "dashed", colour = "grey50") +
  geom_boxplot(width = 0.45, outlier.shape = NA) +
  geom_jitter(height = 0.12, width = 0, size = 1.4, alpha = 0.7) +
  labs(
    title = "Stability of a player's β profile across pieces",
    subtitle = "Each point is one player: mean correlation of their coefficient vector across the six piece-pairs. Dashed: r = 0.4.",
    x = "Mean pairwise correlation of βs (excluding intercept)",
    y = NULL
  ) +
  theme_bw(base_size = 11)
save_figure(
  output_path("performer_ols_maps", "figures", "stability", "performer_ols_beta_stability.png"),
  beta_stab, width = 8.5, height = 4.5, dpi = 150, bg = "white"
)

write_csv(
  levels_df %>%
    select(
      piece, family, performer, n, eligible, outcome_mean, outcome_sd,
      z_mean, rank_mean, n_in
    ),
  output_path("performer_ols_maps", "summaries", "performer_ols_level_z.csv")
)
write_csv(
  consistency %>%
    select(family, performer, category, n_pos, n_neg, min_z, max_z) %>%
    arrange(family, category, performer),
  output_path("performer_ols_maps", "summaries", "performer_ols_level_consistency.csv")
)
write_csv(
  cons_counts,
  output_path("performer_ols_maps", "summaries", "performer_ols_level_consistency_counts.csv")
)
write_csv(shared, output_path("performer_ols_maps", "summaries", "performer_ols_shared_terms.csv"))
write_csv(
  key_df %>% select(-axis_lab),
  output_path("performer_ols_maps", "summaries", "performer_ols_key_term_means.csv")
)
write_csv(beta_cors, output_path("performer_ols_maps", "summaries", "performer_ols_beta_stability.csv"))
write_csv(sign_pairs, output_path("performer_ols_maps", "summaries", "performer_ols_piece_sign_agreement.csv"))

message("Wrote level, term, and consistency maps.")
