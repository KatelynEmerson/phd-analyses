# Dummy VIF on the v1 design matrix (not the older collinearity matrix).
# IOI, articulation, onset asynchrony, offset asynchrony × piece + pooled.
# Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

GAP_OUTLIER_CUT <- 80
IOI_OUTLIER_CUT <- 0.8

vif_from_model_matrix <- function(mm) {
  keep <- apply(mm, 2, function(col) sd(col) > 1e-10)
  keep[1] <- TRUE
  mm <- mm[, keep, drop = FALSE]
  cols <- colnames(mm)[-1]
  tibble(
    term = cols,
    vif = map_dbl(cols, function(cn) {
      j <- match(cn, colnames(mm))
      y <- mm[, j]
      others <- mm[, -j, drop = FALSE]
      fit <- try(lm(y ~ others - 1), silent = TRUE)
      if (inherits(fit, "try-error")) {
        return(NA_real_)
      }
      r2 <- summary(fit)$r.squared
      if (!is.finite(r2) || r2 >= 1) {
        return(Inf)
      }
      1 / (1 - r2)
    })
  )
}

vif_slices <- function(fit_notes, dv, chord_grain) {
  one <- function(df, slice, include_movement) {
    mf <- prepare_v1_model_frame(
      df, dv,
      include_movement = include_movement,
      chord_grain = chord_grain
    )
    drop_terms <- one_level_factors(
      mf, c("voice_f", "iso_run_f", "organ", "metrical_beat_f", "movement")
    )
    f <- v1_formula(
      include_movement,
      chord_grain = chord_grain,
      drop_terms = drop_terms
    )
    mm <- model.matrix(f, data = mf)
    vif_from_model_matrix(mm) %>%
      mutate(
        slice = slice,
        n = nrow(mf),
        dropped_one_level = paste(drop_terms, collapse = ";"),
        .before = 1
      )
  }
  bind_rows(
    one(fit_notes, "pooled", TRUE),
    map_dfr(PIECES, function(pc) {
      one(filter(fit_notes, movement == pc), pc, FALSE)
    })
  )
}

COLS <- c(
  "movement", "organ", "performance", "onset_beat", "offset_beat", "pitch_score",
  "duration_beat", "score_gap_beat", "gap_pct_of_ioi", "log_note_relative_tempo",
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

message("Reading interpretation note features (v1 VIF)…")
raw <- read_interpretation_note_features(columns = COLS) %>%
  filter(movement %in% PIECES)

note_recoded <- recode_v1_predictors(raw)

art_notes <- note_recoded %>%
  filter_interpretation_abutted_articulation() %>%
  filter(is.finite(gap_pct_of_ioi)) %>%
  filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
  filter_labelled_voice() %>%
  filter_iso_run_single_role() %>%
  filter(abs(gap_pct_of_ioi) <= GAP_OUTLIER_CUT)

ioi_notes <- note_recoded %>%
  filter(is.finite(log_note_relative_tempo)) %>%
  filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
  filter_labelled_voice() %>%
  filter_iso_run_single_role() %>%
  filter(abs(log_note_relative_tempo) <= IOI_OUTLIER_CUT)

async_fit <- function(spread_sec, n_pitches, beat_col, beat_on, beat_f) {
  members <- raw %>%
    filter(is.finite(.data[[spread_sec]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_pitches]]),
      spread_pct_crotchet = 100 * .data[[spread_sec]] / performance_sec_per_beat
    )
  recoded_beat <- recode_v1_predictors(members, beat_on, beat_f)
  recoded_beat$n_pitches <- members$n_pitches
  recoded_beat$spread_pct_crotchet <- members$spread_pct_crotchet
  highest_pitch_per_event(recoded_beat, beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
}

onset_notes <- async_fit(
  "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
  "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
)
offset_notes <- async_fit(
  "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
  "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
)

vif_all <- bind_rows(
  vif_slices(ioi_notes, "log_note_relative_tempo", FALSE) %>% mutate(family = "IOI", .before = 1),
  vif_slices(art_notes, "gap_pct_of_ioi", FALSE) %>% mutate(family = "articulation", .before = 1),
  vif_slices(onset_notes, "spread_pct_crotchet", TRUE) %>%
    mutate(family = "onset_asynchrony", .before = 1),
  vif_slices(offset_notes, "spread_pct_crotchet", TRUE) %>%
    mutate(family = "offset_asynchrony", .before = 1)
)

ge5 <- vif_all %>%
  filter(is.infinite(vif) | vif >= 5) %>%
  arrange(family, slice, desc(vif))
top <- vif_all %>%
  group_by(family, slice) %>%
  slice_max(vif, n = 5, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(family, slice, desc(vif))

write_csv(vif_all, output_summary("analyses", "v1_vif.csv"))
write_csv(ge5, output_summary("analyses", "v1_vif_ge5.csv"))
write_csv(top, output_summary("analyses", "v1_vif_top5.csv"))

message("VIF >= 5 (v1 dummy VIF):")
print(ge5 %>% mutate(vif = round(vif, 2)), n = Inf)
message("Top 5 VIF per family × slice:")
print(top %>% mutate(vif = round(vif, 2)), n = Inf)
