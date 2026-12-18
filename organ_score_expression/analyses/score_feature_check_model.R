# v1 OLS vs lmer (1|performer) R² by piece, for IOI, articulation, and
# onset/offset asynchrony. 542a articulation also writes within-performer z OLS
# and performance::check_model() panels.
# Run from project root. Pass r2-only to skip the 542a diagnostic panels:
#   Rscript analyses/score_feature_check_model.R r2-only

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
  library(lme4)
  library(performance)
  library(see)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

GAP_OUTLIER_CUT <- 80
IOI_OUTLIER_CUT <- 0.8
DV <- "gap_pct_of_ioi"

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat",
  "pitch_score", "duration_beat", "score_gap_beat",
  "gap_pct_of_ioi", "log_note_relative_tempo",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

args <- commandArgs(trailingOnly = TRUE)
r2_only <- "r2-only" %in% args
PIECES <- c("542a", "542b", "MI", "MIV")

articulation_v1_sample <- function(raw, movement) {
  recode_v1_predictors(filter(raw, movement == !!movement)) %>%
    filter_interpretation_abutted_articulation() %>%
    filter(is.finite(.data[[DV]]), !is.na(performer)) %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role() %>%
    filter(abs(.data[[DV]]) <= GAP_OUTLIER_CUT) %>%
    mutate(performer = factor(performer))
}

note_v1_sample <- function(raw, movement, dv, abs_cut = NULL, abut = FALSE) {
  out <- recode_v1_predictors(filter(raw, movement == !!movement)) %>%
    filter(is.finite(.data[[dv]]), !is.na(performer)) %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
  if (abut) {
    out <- filter_interpretation_abutted_articulation(out)
  }
  if (!is.null(abs_cut)) {
    out <- filter(out, abs(.data[[dv]]) <= abs_cut)
  }
  mutate(out, performer = factor(performer))
}

asynchrony_v1_sample <- function(
  raw,
  movement,
  spread_sec_col,
  n_pitches_col,
  beat_col,
  beat_on_col,
  beat_f_col
) {
  piece <- raw %>%
    filter(movement == !!movement, is.finite(.data[[spread_sec_col]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_pitches_col]]),
      spread_pct_crotchet = 100 * .data[[spread_sec_col]] / performance_sec_per_beat
    )
  recoded <- recode_v1_predictors(piece, beat_on_col, beat_f_col)
  recoded$n_pitches <- piece$n_pitches
  recoded$spread_pct_crotchet <- piece$spread_pct_crotchet
  highest_pitch_per_event(recoded, beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2, !is.na(performer)) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role() %>%
    mutate(performer = factor(performer))
}

ols_vs_lmer_r2 <- function(fit_notes, family, piece, dv, chord_grain = FALSE) {
  ols <- fit_v1(
    fit_notes, piece, dv,
    include_movement = FALSE,
    chord_grain = chord_grain
  )
  mf <- ols$mf
  stopifnot(nrow(mf) == nrow(fit_notes))
  mf$performer <- fit_notes$performer
  f_mix <- update(formula(ols$fit), . ~ . + (1 | performer))
  message(
    family, " ", piece, ": n = ", ols$n,
    "; performers = ", nlevels(mf$performer)
  )
  mix <- lmer(
    f_mix,
    data = mf,
    REML = TRUE,
    control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
  )
  mix_r2 <- performance::r2(mix)
  dropped <- setdiff(names(stats::coef(ols$fit)), names(lme4::fixef(mix)))
  dropped <- setdiff(dropped, "(Intercept)")
  tibble(
    family = family,
    piece = piece,
    n = ols$n,
    n_performers = nlevels(mf$performer),
    ols_r2 = unname(performance::r2(ols$fit)$R2),
    mixed_marginal_r2 = unname(mix_r2$R2_marginal),
    mixed_conditional_r2 = unname(mix_r2$R2_conditional),
    performer_r2 = unname(mix_r2$R2_conditional) - unname(mix_r2$R2_marginal),
    lmer_dropped_terms = paste(dropped, collapse = "; ")
  )
}

save_check_model <- function(fit, filename) {
  cm <- check_model(
    fit,
    panel = TRUE,
    check = "all",
    maximum_dots = 2000,
    verbose = TRUE
  )
  p <- plot(cm)
  out <- output_fig("analyses", filename)
  ggsave(out, p, width = 12, height = 16, dpi = 140, bg = "white")
  message(out)
  invisible(out)
}

message("v1 OLS vs mixed R² by piece (IOI, articulation, asynchrony)…")
raw_notes <- read_interpretation_note_features(columns = FEATURE_COLS)
by_piece <- purrr::map_dfr(PIECES, function(piece) {
  bind_rows(
    ols_vs_lmer_r2(
      note_v1_sample(
        raw_notes, piece, "log_note_relative_tempo",
        abs_cut = IOI_OUTLIER_CUT
      ),
      "IOI", piece, "log_note_relative_tempo"
    ),
    ols_vs_lmer_r2(
      articulation_v1_sample(raw_notes, piece),
      "Articulation", piece, DV
    ),
    ols_vs_lmer_r2(
      asynchrony_v1_sample(
        raw_notes, piece,
        "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
        "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
      ),
      "Onset asynchrony", piece, "spread_pct_crotchet", chord_grain = TRUE
    ),
    ols_vs_lmer_r2(
      asynchrony_v1_sample(
        raw_notes, piece,
        "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
        "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
      ),
      "Offset asynchrony", piece, "spread_pct_crotchet", chord_grain = TRUE
    )
  )
})
by_piece <- by_piece %>%
  mutate(family = factor(
    family,
    levels = modelled_technique_levels
  ))
write_csv(
  by_piece,
  output_model("analyses", "score_feature_v1_ols_vs_lmer_r2_by_piece.csv")
)
write_csv(
  filter(by_piece, family == "Articulation"),
  output_model("analyses", "articulation_v1_ols_vs_lmer_r2_by_piece.csv")
)
message("R² by family and piece:")
print(by_piece, n = Inf)

r2_long <- by_piece %>%
  select(family, piece, ols_r2, mixed_marginal_r2, mixed_conditional_r2) %>%
  pivot_longer(-c(family, piece), names_to = "model", values_to = "r2") %>%
  mutate(
    piece = factor(piece, levels = PIECES),
    model = factor(
      model,
      levels = c("ols_r2", "mixed_marginal_r2", "mixed_conditional_r2"),
      labels = c("OLS", "Mixed (marginal)", "Mixed (conditional)")
    )
  )

r2_by_piece_plot <- ggplot(r2_long, aes(model, r2, fill = piece)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(
    aes(label = sprintf("%.3f", r2)),
    position = position_dodge(width = 0.75),
    vjust = -0.25,
    size = 2.4
  ) +
  facet_wrap(~family, ncol = 2) +
  scale_fill_manual(values = piece_id_colours, name = NULL) +
  scale_y_continuous(limits = c(0, max(r2_long$r2) * 1.22), expand = c(0, 0)) +
  labs(
    title = "Score features vs a performer intercept",
    subtitle = "Nakagawa R². Marginal = score features. Conditional adds the performer baseline.",
    x = NULL,
    y = "R²"
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 20, hjust = 1))

ggsave(
  output_fig("analyses", "score_feature_v1_ols_vs_lmer_r2_by_piece.png"),
  r2_by_piece_plot,
  width = 9,
  height = 7,
  dpi = 150,
  bg = "white"
)
art_plot <- ggplot(
  filter(r2_long, family == "Articulation"),
  aes(model, r2, fill = piece)
) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(
    aes(label = sprintf("%.3f", r2)),
    position = position_dodge(width = 0.75),
    vjust = -0.3,
    size = 2.8
  ) +
  scale_fill_manual(values = piece_id_colours, name = NULL) +
  scale_y_continuous(
    limits = c(0, max(r2_long$r2[r2_long$family == "Articulation"]) * 1.18),
    expand = c(0, 0)
  ) +
  labs(
    title = "Articulation v1: OLS vs performer random intercept",
    subtitle = "Nakagawa R². Marginal = score features. Conditional adds the performer intercept.",
    x = NULL,
    y = "R²"
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.x = element_blank())

ggsave(
  output_fig("analyses", "articulation_v1_ols_vs_lmer_r2_by_piece.png"),
  art_plot,
  width = 8,
  height = 4.5,
  dpi = 150,
  bg = "white"
)

if (r2_only) {
  quit(save = "no", status = 0)
}

message("Reading notes and fitting 542a articulation v1 panels…")
fit_notes <- articulation_v1_sample(raw_notes, "542a") %>%
  group_by(performer) %>%
  mutate(gap_wp_z = scale_vec(.data[[DV]])) %>%
  ungroup() %>%
  filter(is.finite(gap_wp_z))

ols <- fit_v1(fit_notes, "542a", DV, include_movement = FALSE)
ols_wp <- fit_v1(fit_notes, "542a_wp", "gap_wp_z", include_movement = FALSE)
mf <- ols$mf
stopifnot(nrow(mf) == nrow(fit_notes))
mf$performer <- fit_notes$performer

f_ols <- formula(ols$fit)
f_mix <- update(f_ols, . ~ . + (1 | performer))
message("n = ", ols$n, "; performers = ", nlevels(mf$performer))
mix <- lmer(
  f_mix,
  data = mf,
  REML = TRUE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
)

save_check_model(ols$fit, "articulation_v1_542a_ols_check_model.png")
save_check_model(
  ols_wp$fit,
  "articulation_v1_542a_ols_within_performer_check_model.png"
)
save_check_model(mix, "articulation_v1_542a_lmer_check_model.png")

ols_r2 <- unname(performance::r2(ols$fit)$R2)
wp_r2 <- unname(performance::r2(ols_wp$fit)$R2)
mix_r2 <- performance::r2(mix)

r2_tbl <- tibble(
  model = factor(
    c(
      "OLS (sample z)",
      "OLS (within-performer z)",
      "Mixed (marginal)",
      "Mixed (conditional)"
    ),
    levels = c(
      "OLS (sample z)",
      "OLS (within-performer z)",
      "Mixed (marginal)",
      "Mixed (conditional)"
    )
  ),
  r2 = c(
    ols_r2,
    wp_r2,
    unname(mix_r2$R2_marginal),
    unname(mix_r2$R2_conditional)
  ),
  y = c(
    "gap, z-scored in the 542a sample",
    "gap, z-scored within performer (then sample z in the fit)",
    "same y as OLS sample z",
    "same y as OLS sample z"
  ),
  note = c(
    "Between-player means remain in y",
    "Player mean and SD stripped from y before OLS",
    "Nakagawa: fixed effects share of total variance",
    "Nakagawa: fixed effects + performer intercept"
  )
)
write_csv(
  r2_tbl,
  output_model("analyses", "articulation_v1_542a_ols_wp_vs_lmer_r2.csv")
)

cmp_same_y <- performance::compare_performance(
  OLS = ols$fit,
  Mixed = mix,
  metrics = c("R2", "RMSE", "AIC", "BIC")
)
write_csv(
  as_tibble(cmp_same_y),
  output_model("analyses", "articulation_v1_542a_ols_vs_lmer_performance.csv")
)

r2_plot <- ggplot(r2_tbl, aes(r2, model)) +
  geom_col(fill = unname(playing_technique_colours[["Articulation"]]), width = 0.65) +
  geom_text(aes(label = sprintf("%.3f", r2)), hjust = -0.1, size = 3.5) +
  scale_x_continuous(limits = c(0, max(r2_tbl$r2) * 1.18), expand = c(0, 0)) +
  labs(
    title = "542a articulation: sample OLS vs within-performer OLS vs mixed",
    subtitle = paste(
      "Same score-feature fixed effects.",
      "Do not compare AIC across the within-performer OLS (different y)."
    ),
    x = "R²",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.y = element_blank())

ggsave(
  output_fig("analyses", "articulation_v1_542a_ols_wp_vs_lmer_r2.png"),
  r2_plot,
  width = 9,
  height = 4.5,
  dpi = 150,
  bg = "white"
)

message("R² comparison:")
print(r2_tbl, n = Inf)
print(cmp_same_y)
