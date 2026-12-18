# v1 IOI regressions (note inter-onset, not IBI / beat tempo).
# Column: log_note_relative_tempo (historical name). Never label this family Tempo.
# DV: 0 = in time, positive = faster (shorter IOI), negative = slower (longer IOI).
# Drop |log_note_relative_tempo| > 0.8 on every table.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

# Pinned for mixed_methods_analyses in analyses/score_feature_v1_contract.R.
IOI_OUTLIER_CUT <- 0.8
DV <- "log_note_relative_tempo"

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat", DV,
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

message("Reading interpretation note features (IOI)…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

recoded <- recode_v1_predictors(raw)
with_dv <- recoded %>% filter(is.finite(.data[[DV]]))
complete <- with_dv %>% filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x)))
labelled <- complete %>% filter_labelled_voice()
single_role <- labelled %>% filter_iso_run_single_role()
fit_notes <- single_role %>% filter(abs(.data[[DV]]) <= IOI_OUTLIER_CUT)

audit_cut <- single_role %>%
  summarise(
    n_complete_before_cut = n(),
    n_dropped_abs_gt_cut = sum(abs(.data[[DV]]) > IOI_OUTLIER_CUT),
    pct_dropped = 100 * mean(abs(.data[[DV]]) > IOI_OUTLIER_CUT)
  ) %>%
  mutate(cut = IOI_OUTLIER_CUT, .before = 1)

audit_by_piece <- complete %>%
  group_by(movement) %>%
  summarise(
    n_complete_before_cut = n(),
    n_dropped_unlabelled_voice = sum(voice_f == "other"),
    n_labelled_voice = sum(voice_f != "other"),
    n_dropped_iso_run_multi = sum(voice_f != "other" & iso_run_f == "multi"),
    n_before_cut = sum(voice_f != "other" & iso_run_f != "multi"),
    n_dropped_cut = sum(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) > IOI_OUTLIER_CUT
    ),
    pct_dropped = 100 * mean(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) > IOI_OUTLIER_CUT
    ),
    n_fit = sum(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) <= IOI_OUTLIER_CUT
    ),
    .groups = "drop"
  ) %>%
  mutate(cut = IOI_OUTLIER_CUT, .before = 1)

write_csv(
  labelled %>%
    group_by(movement) %>%
    summarise(
      n_labelled_voice = n(),
      n_dropped_iso_run_multi = sum(iso_run_f == "multi"),
      .groups = "drop"
    ),
  output_audit("analyses", "ioi_v1_iso_run_multi_drops.csv")
)
write_csv(
  complete %>%
    group_by(movement) %>%
    summarise(
      n_complete_predictors = n(),
      n_dropped_unlabelled_voice = sum(voice_f == "other"),
      .groups = "drop"
    ),
  output_audit("analyses", "ioi_v1_unlabelled_voice_drops.csv")
)

sample_audit <- tibble(
  stage = c(
    "finite_log_note_relative_tempo",
    "complete_predictors",
    "labelled_voice_only",
    "iso_run_single_role_only",
    paste0("after_abs_log_le_", IOI_OUTLIER_CUT)
  ),
  n = c(
    nrow(with_dv), nrow(complete), nrow(labelled),
    nrow(single_role), nrow(fit_notes)
  )
)
write_csv(sample_audit, output_audit("analyses", "ioi_v1_sample_audit.csv"))
write_csv(audit_cut, output_outlier("analyses", "ioi_v1_outlier_cut.csv"))
write_csv(audit_by_piece, output_outlier("analyses", "ioi_v1_outlier_cut_by_piece.csv"))

out <- write_v1_three_tables(
  fit_notes,
  dv = DV,
  file_prefix = "ioi_v1",
  grain = "note",
  titles = list(
    pooled = "IOI · pooled notes (companion; movement intercepts included)",
    averaged = "IOI · averaged notes (score note × organ)",
    by_piece = "IOI by piece"
  ),
  x_lab = "← longer IOI (slower)          shorter IOI (faster) →   (SD of log IOI)",
  n_before_cut = nrow(single_role),
  n_dropped_cut = audit_cut$n_dropped_abs_gt_cut,
  pct_dropped_cut = audit_cut$pct_dropped,
  audit_by_piece = audit_by_piece
)

message("IOI pooled glance (companion):")
print(
  out$glances %>%
    select(slice, n, adj.r.squared, n_dropped_abs_gt_cut, n_cadence_events),
  n = Inf
)
message("IOI |log| > 0.8 drops by piece:")
print(audit_by_piece %>% select(movement, n_before_cut, n_dropped_cut, pct_dropped, n_fit), n = Inf)
