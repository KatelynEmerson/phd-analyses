# Articulation v1 sensitivity: same skeleton, drop |gap_pct_of_ioi| > 100
# (frozen default remains 80). Writes articulation_v1_gap100_* only.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

GAP_OUTLIER_CUT <- 100
DV <- "gap_pct_of_ioi"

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

message("Reading interpretation note features (articulation |gap| > 100 check)…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

recoded <- recode_v1_predictors(raw)
abutted <- recoded %>% filter_interpretation_abutted_articulation()
with_dv <- abutted %>% filter(is.finite(.data[[DV]]))
complete <- with_dv %>% filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x)))
labelled <- complete %>% filter_labelled_voice()
single_role <- labelled %>% filter_iso_run_single_role()
fit_notes <- single_role %>% filter(abs(.data[[DV]]) <= GAP_OUTLIER_CUT)

between_80_100 <- single_role %>%
  filter(abs(.data[[DV]]) > 80, abs(.data[[DV]]) <= 100)

cut_compare <- single_role %>%
  group_by(movement) %>%
  summarise(
    n_single_role = n(),
    n_gt_80 = sum(abs(.data[[DV]]) > 80),
    n_gt_80_le_100 = sum(abs(.data[[DV]]) > 80 & abs(.data[[DV]]) <= 100),
    n_gt_100 = sum(abs(.data[[DV]]) > 100),
    pct_gt_80 = 100 * mean(abs(.data[[DV]]) > 80),
    pct_gt_100 = 100 * mean(abs(.data[[DV]]) > 100),
    mean_gap_80_100 = mean(.data[[DV]][abs(.data[[DV]]) > 80 & abs(.data[[DV]]) <= 100]),
    n_80_100_mendel = NA_real_,
    .groups = "drop"
  )
write_csv(cut_compare, output_outlier("analyses", "articulation_v1_gap80_vs_100_by_piece.csv"))
write_csv(
  between_80_100 %>%
    count(movement, organ, name = "n"),
  output_outlier("analyses", "articulation_v1_gap80_to_100_counts.csv")
)

audit_cut <- single_role %>%
  summarise(
    n_complete_before_cut = n(),
    n_dropped_abs_gt_cut = sum(abs(.data[[DV]]) > GAP_OUTLIER_CUT),
    pct_dropped = 100 * mean(abs(.data[[DV]]) > GAP_OUTLIER_CUT)
  ) %>%
  mutate(cut = GAP_OUTLIER_CUT, .before = 1)

audit_by_piece <- complete %>%
  group_by(movement) %>%
  summarise(
    n_before_cut = sum(voice_f != "other" & iso_run_f != "multi"),
    n_dropped_cut = sum(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) > GAP_OUTLIER_CUT
    ),
    pct_dropped = 100 * mean(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) > GAP_OUTLIER_CUT
    ),
    n_fit = sum(
      voice_f != "other" & iso_run_f != "multi" & abs(.data[[DV]]) <= GAP_OUTLIER_CUT
    ),
    .groups = "drop"
  )

write_csv(audit_cut, output_outlier("analyses", "articulation_v1_gap100_outlier_cut.csv"))
write_csv(audit_by_piece, output_outlier("analyses", "articulation_v1_gap100_outlier_cut_by_piece.csv"))

out <- write_v1_three_tables(
  fit_notes,
  dv = DV,
  file_prefix = "articulation_v1_gap100",
  grain = "note",
  titles = list(
    pooled = "Articulation (|gap|≤100) · pooled notes (companion)",
    averaged = "Articulation (|gap|≤100) · averaged notes",
    by_piece = "Articulation by piece (|gap| ≤ 100)"
  ),
  x_lab = "← more gap          more overlap →   (SD of articulation)",
  n_before_cut = nrow(single_role),
  n_dropped_cut = audit_cut$n_dropped_abs_gt_cut,
  pct_dropped_cut = audit_cut$pct_dropped,
  audit_by_piece = audit_by_piece
)

message("Gap 80 vs 100 counts:")
print(cut_compare, n = Inf)
message("Articulation |gap|≤100 glances:")
print(out$glances %>% select(slice, n, adj.r.squared, n_dropped_abs_gt_cut), n = Inf)
