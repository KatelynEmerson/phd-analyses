# Same piece, other organ: paired Emmanuel vs Queens' mean outcomes.
# v1 samples, one row per performer × piece × family with both organs
# and n ≥ MIN_PERFORMER_N on each. z is within piece × organ × family
# so a shared Queens' shift drops out of the ranks.
# Run from the repo root:
#   Rscript analyses/performer_ols_organs.R

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("tools/playing_technique_colours.R")
source("../Speech_music/analyses/_performer_ols.R")

assert_pins()

PIECES <- c("542a", "542b", "MI", "MIV")
FAMILY_LABS <- c(
  articulation = "Articulation",
  ioi = "IOI",
  onset_asynchrony = "Onset asynchrony",
  offset_asynchrony = "Offset asynchrony"
)

message("Reading note rows…")
columns <- unique(c(NOTE_FEATURE_COLS, ASYNC_FEATURE_COLS))
raw_all <- read_score_note_table(columns) %>%
  filter(movement %in% PIECES)

organ_means <- bind_rows(lapply(PIECES, function(piece) {
  piece_raw <- raw_all %>% filter(movement == piece)
  bind_rows(lapply(names(performer_ols_families), function(family_name) {
    spec <- performer_ols_families[[family_name]]
    samp <- family_sample(piece_raw, spec)
    samp %>%
      group_by(performer, organ) %>%
      summarise(
        n = n(),
        outcome_mean = mean(.data[[spec$dv]]),
        .groups = "drop"
      ) %>%
      mutate(piece = piece, family = family_name)
  }))
}))

z_df <- organ_means %>%
  filter(n >= MIN_PERFORMER_N) %>%
  group_by(piece, family, organ) %>%
  mutate(z_mean = as.numeric(scale(outcome_mean))) %>%
  ungroup()

paired <- z_df %>%
  select(piece, family, performer, organ, n, outcome_mean, z_mean) %>%
  pivot_wider(
    names_from = organ,
    values_from = c(n, outcome_mean, z_mean),
    names_sep = "_"
  ) %>%
  filter(is.finite(z_mean_E), is.finite(z_mean_Q)) %>%
  mutate(
    family_lab = factor(
      unname(FAMILY_LABS[family]),
      levels = unname(FAMILY_LABS)
    ),
    piece = factor(piece, levels = PIECES),
    delta_z = z_mean_Q - z_mean_E,
    same_sign = sign(z_mean_E) == sign(z_mean_Q)
  )

write_csv(paired, output_path("performer_ols_organs", "summaries", "performer_ols_organ_pairs.csv"))

agree <- paired %>%
  group_by(family, family_lab, piece) %>%
  summarise(
    n_pairs = n(),
    pct_same_sign = 100 * mean(same_sign),
    spearman = suppressWarnings(cor(z_mean_E, z_mean_Q, method = "spearman")),
    median_abs_delta_z = median(abs(delta_z)),
    .groups = "drop"
  )
agree_fam <- paired %>%
  group_by(family, family_lab) %>%
  summarise(
    n_pairs = n(),
    pct_same_sign = 100 * mean(same_sign),
    spearman = suppressWarnings(cor(z_mean_E, z_mean_Q, method = "spearman")),
    median_abs_delta_z = median(abs(delta_z)),
    .groups = "drop"
  ) %>%
  mutate(piece = NA_character_)
write_csv(
  bind_rows(agree, agree_fam),
  output_path("performer_ols_organs", "summaries", "performer_ols_organ_agreement.csv")
)

scatter <- ggplot(paired, aes(z_mean_E, z_mean_Q, colour = piece, shape = piece)) +
  geom_hline(yintercept = 0, colour = "grey85") +
  geom_vline(xintercept = 0, colour = "grey85") +
  geom_abline(slope = 1, intercept = 0, colour = "grey70") +
  geom_point(size = 2, alpha = 0.8) +
  scale_colour_manual(values = piece_id_colours, name = NULL) +
  scale_shape_manual(values = c("542a" = 16, "542b" = 17, "MI" = 15, "MIV" = 18), name = NULL) +
  facet_wrap(~family_lab) +
  coord_equal() +
  labs(
    title = "Same piece, other organ",
    subtitle = paste(
      "z of the player's mean vs others on that piece and organ.",
      "Identity line: same standing on Emmanuel (E) and Queens' (Q).",
      "Shared instrument shifts are not in these z's."
    ),
    x = "z on Emmanuel",
    y = "z on Queens'"
  ) +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom")
save_figure(
  output_path("performer_ols_organs", "figures", "scatter", "performer_ols_organ_z_scatter.png"),
  scatter, width = 8.5, height = 8.5, dpi = 150, bg = "white"
)

delta <- ggplot(paired, aes(delta_z, piece, colour = piece)) +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_boxplot(width = 0.45, outlier.shape = NA, colour = "grey30") +
  geom_jitter(height = 0.12, width = 0, size = 1.5, alpha = 0.75) +
  scale_colour_manual(values = piece_id_colours, guide = "none") +
  facet_wrap(~family_lab) +
  labs(
    title = "Change in standing from Emmanuel to Queens'",
    subtitle = "Δz = z_Q − z_E. Positive: relatively higher (more overlap / shorter IOI / more rolled) at Queens'.",
    x = "Δz (Queens' − Emmanuel)",
    y = NULL
  ) +
  theme_bw(base_size = 11)
save_figure(
  output_path("performer_ols_organs", "figures", "delta", "performer_ols_organ_delta_z.png"),
  delta, width = 9, height = 6.5, dpi = 150, bg = "white"
)

same_bar <- ggplot(agree, aes(piece, pct_same_sign, fill = piece)) +
  geom_hline(yintercept = 50, linetype = "dashed", colour = "grey50") +
  geom_col(width = 0.7) +
  scale_fill_manual(values = piece_id_colours, guide = "none") +
  scale_y_continuous(limits = c(0, 100)) +
  facet_wrap(~family_lab) +
  labs(
    title = "Same side of the piece×organ mean on both organs",
    subtitle = "Dashed: 50% if independent. One pair per player who has both organs on that piece.",
    x = NULL,
    y = "% of players"
  ) +
  theme_bw(base_size = 11)
save_figure(
  output_path("performer_ols_organs", "figures", "agreement", "performer_ols_organ_same_sign.png"),
  same_bar, width = 8.5, height = 6.5, dpi = 150, bg = "white"
)

message("Organ pairs: ", nrow(paired), " player×piece×family.")
print(agree_fam %>% select(family_lab, n_pairs, pct_same_sign, spearman, median_abs_delta_z))
message("Done.")
