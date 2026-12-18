# v1 onset and offset asynchrony spread (% of performance-median crotchet).
# Same predictors as articulation, but one row per chord event (highest pitch).
# Chord texture = n_pitches (all rows are chords; is_in_chord would be constant).
# Offset metre uses offset_is_on_beat / offset_metrical_beat.
# No frozen outlier cut: 80% of a crotchet is too loose. Quantiles are written.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat", "pitch_score",
  "duration_beat", "score_gap_beat",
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

run_asynchrony_family <- function(
  recoded,
  family,
  spread_sec_col,
  n_pitches_col,
  beat_col,
  beat_on_col,
  beat_f_col,
  file_prefix,
  titles,
  x_lab
) {
  members <- recoded %>%
    filter(is.finite(.data[[spread_sec_col]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_pitches_col]]),
      spread_pct_crotchet = 100 * .data[[spread_sec_col]] / performance_sec_per_beat
    )
  recoded_beat <- recode_v1_predictors(members, beat_on_col, beat_f_col)
  recoded_beat$n_pitches <- members$n_pitches
  recoded_beat$spread_pct_crotchet <- members$spread_pct_crotchet

  events <- highest_pitch_per_event(recoded_beat, beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2)
  complete <- events %>% filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x)))
  labelled <- complete %>% filter_labelled_voice()
  fit_notes <- labelled %>% filter_iso_run_single_role()

  q <- quantile(fit_notes$spread_pct_crotchet, c(0.5, 0.9, 0.95, 0.99, 1), na.rm = TRUE)
  tails <- tibble(
    family = family,
    n_member_notes = nrow(members),
    n_chord_events = nrow(events),
    n_complete = nrow(complete),
    n_fit = nrow(fit_notes),
    median_pct = unname(q[[1]]),
    p90_pct = unname(q[[2]]),
    p95_pct = unname(q[[3]]),
    p99_pct = unname(q[[4]]),
    max_pct = unname(q[[5]]),
    n_gt_20pct_crotchet = sum(fit_notes$spread_pct_crotchet > 20),
    n_gt_50pct_crotchet = sum(fit_notes$spread_pct_crotchet > 50),
    n_gt_80pct_crotchet = sum(fit_notes$spread_pct_crotchet > 80)
  )
  write_csv(tails, output_outlier("analyses", paste0(file_prefix, "_spread_quantiles.csv")))

  audit_by_piece <- complete %>%
    group_by(movement) %>%
    summarise(
      n_complete_before_cut = n(),
      n_dropped_unlabelled_voice = sum(voice_f == "other"),
      n_before_cut = sum(voice_f != "other" & iso_run_f != "multi"),
      n_dropped_cut = 0,
      pct_dropped = 0,
      n_fit = sum(voice_f != "other" & iso_run_f != "multi"),
      .groups = "drop"
    )

  write_csv(
    tibble(
      stage = c(
        "member_notes_with_spread",
        "one_row_per_chord_event",
        "complete_predictors",
        "labelled_voice_only",
        "iso_run_single_role_only"
      ),
      n = c(
        nrow(members), nrow(events), nrow(complete),
        nrow(labelled), nrow(fit_notes)
      )
    ),
    output_audit("analyses", paste0(file_prefix, "_sample_audit.csv"))
  )
  write_csv(
    complete %>%
      group_by(movement) %>%
      summarise(
        n_complete_predictors = n(),
        n_dropped_unlabelled_voice = sum(voice_f == "other"),
        n_dropped_iso_run_multi = sum(voice_f != "other" & iso_run_f == "multi"),
        .groups = "drop"
      ),
    output_audit("analyses", paste0(file_prefix, "_drops_by_piece.csv"))
  )

  out <- write_v1_three_tables(
    fit_notes,
    dv = "spread_pct_crotchet",
    file_prefix = file_prefix,
    grain = "chord",
    titles = titles,
    x_lab = x_lab,
    chord_grain = TRUE,
    event_beat_col = beat_col,
    n_before_cut = nrow(fit_notes),
    n_dropped_cut = 0,
    pct_dropped_cut = 0,
    audit_by_piece = audit_by_piece
  )
  list(out = out, tails = tails, n_fit = nrow(fit_notes), audit_by_piece = audit_by_piece)
}

message("Reading interpretation note features (asynchrony)…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)
recoded <- recode_v1_predictors(raw)

onset <- run_asynchrony_family(
  recoded,
  family = "onset_asynchrony",
  spread_sec_col = "onset_asynchrony_spread_sec",
  n_pitches_col = "onset_asynchrony_n_pitches",
  beat_col = "onset_beat",
  beat_on_col = "onset_is_on_beat",
  beat_f_col = "onset_metrical_beat",
  file_prefix = "onset_asynchrony_v1",
  titles = list(
    pooled = "Onset asynchrony · pooled chords (companion; movement intercepts included)",
    averaged = "Onset asynchrony · averaged chords (score event × organ)",
    by_piece = "Onset asynchrony by piece"
  ),
  x_lab = "← tighter          more rolled →   (SD of onset spread, % of median crotchet)"
)

offset <- run_asynchrony_family(
  recoded,
  family = "offset_asynchrony",
  spread_sec_col = "offset_asynchrony_spread_sec",
  n_pitches_col = "offset_asynchrony_n_pitches",
  beat_col = "offset_beat",
  beat_on_col = "offset_is_on_beat",
  beat_f_col = "offset_metrical_beat",
  file_prefix = "offset_asynchrony_v1",
  titles = list(
    pooled = "Offset asynchrony · pooled chords (companion; movement intercepts included)",
    averaged = "Offset asynchrony · averaged chords (score event × organ)",
    by_piece = "Offset asynchrony by piece"
  ),
  x_lab = "← tighter          more rolled →   (SD of offset spread, % of median crotchet)"
)

message("Onset asynchrony glances:")
print(onset$out$glances %>% select(slice, n, adj.r.squared, n_cadence_events), n = Inf)
print(onset$tails)
message("Offset asynchrony glances:")
print(offset$out$glances %>% select(slice, n, adj.r.squared, n_cadence_events), n = Inf)
print(offset$tails)
