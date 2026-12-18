# v1 articulation regressions (gap_pct_of_ioi).
# Start here; IOI and asynchrony use the same skeleton once this is stable.
#
# Three tables, same predictors:
#   (a) pooled notes + movement, Bach/Mendelssohn caution (CR1 on performer)
#   (b) one row per score note × organ, gap averaged across performances (OLS)
#   (c) four pieces separately (CR1 on performer)
# Organ dummy is not in (a)/(c); piece × organ forests stay for later.
#
# Chord: diminished + listed cadence vs none (forest label Cadential resolution; no PAC vs IAC).
# Pedal = voice Pedal (no is_pedal). No rel_height.
# Ascending-next and Descending-next. Rest flags (note after / before rest) in Phrase.
# Metre: is_on_beat * onset_metrical_beat (ref = within beat 1). Not 1+3.
# Drop |gap_pct_of_ioi| > GAP_OUTLIER_CUT on every table.
# Drop voice_f == "other" (unlabelled or split/shared attacks); no other-vs-soprano term.
# Drop iso_run_f == "multi" (semicolon-merged roles; annotation edge case, not texture).
# Iso-run factor: ref interior (within-run contrasts; not_in_run vs interior = outside runs).
# Pooled OLS (a) is a companion: movement intercepts + caution; do not lead.
#
# Coefficients: DV and continuous predictors scaled in the fitted sample.
# Binary/factor 0→1 is in SD(gap) units. |β| ≥ 0.1 is a table flag only.
# (a) and (c) inference is CR1 clustered on performer.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

# Pinned for mixed_methods_analyses in analyses/score_feature_v1_contract.R.
GAP_OUTLIER_CUT <- 80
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

message("Reading interpretation note features…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

recoded <- recode_v1_predictors(raw)
abutted <- recoded %>% filter_interpretation_abutted_articulation()
with_dv <- abutted %>% filter(is.finite(.data[[DV]]))
complete <- with_dv %>% filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x)))
labelled <- complete %>% filter_labelled_voice()
single_role <- labelled %>% filter_iso_run_single_role()
fit_notes <- single_role %>% filter(abs(.data[[DV]]) <= GAP_OUTLIER_CUT)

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
    n_complete_before_cut = n(),
    n_dropped_unlabelled_voice = sum(voice_f == "other"),
    pct_dropped_unlabelled_voice = 100 * mean(voice_f == "other"),
    n_labelled_voice = sum(voice_f != "other"),
    n_dropped_iso_run_multi = sum(voice_f != "other" & iso_run_f == "multi"),
    pct_dropped_iso_run_multi = 100 * mean(voice_f != "other" & iso_run_f == "multi"),
    n_single_iso_run_role = sum(voice_f != "other" & iso_run_f != "multi"),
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
  ) %>%
  mutate(cut = GAP_OUTLIER_CUT, .before = 1)

write_csv(
  complete %>%
    group_by(movement) %>%
    summarise(
      n_complete_predictors = n(),
      n_dropped_unlabelled_voice = sum(voice_f == "other"),
      pct_dropped_unlabelled_voice = 100 * mean(voice_f == "other"),
      .groups = "drop"
    ),
  output_audit("analyses", "articulation_v1_unlabelled_voice_drops.csv")
)

write_csv(
  labelled %>%
    group_by(movement) %>%
    summarise(
      n_labelled_voice = n(),
      n_dropped_iso_run_multi = sum(iso_run_f == "multi"),
      pct_dropped_iso_run_multi = 100 * mean(iso_run_f == "multi"),
      .groups = "drop"
    ),
  output_audit("analyses", "articulation_v1_iso_run_multi_drops.csv")
)

sample_audit <- tibble(
  stage = c(
    "abutted_notes",
    "finite_gap_pct_of_ioi",
    "complete_predictors",
    "labelled_voice_only",
    "iso_run_single_role_only",
    paste0("after_abs_gap_le_", GAP_OUTLIER_CUT)
  ),
  n = c(
    nrow(abutted), nrow(with_dv), nrow(complete), nrow(labelled),
    nrow(single_role), nrow(fit_notes)
  )
)

write_csv(sample_audit, output_audit("analyses", "articulation_v1_sample_audit.csv"))
write_csv(audit_cut, output_outlier("analyses", "articulation_v1_outlier_cut.csv"))
write_csv(audit_by_piece, output_outlier("analyses", "articulation_v1_outlier_cut_by_piece.csv"))

out <- write_v1_three_tables(
  fit_notes,
  dv = DV,
  file_prefix = "articulation_v1",
  grain = "note",
  titles = list(
    pooled = "Articulation · pooled notes (companion; movement intercepts included)",
    averaged = "Articulation · averaged notes (score note × organ)",
    by_piece = "Articulation by piece"
  ),
  x_lab = "← more gap          more overlap →   (SD of articulation)",
  n_before_cut = nrow(single_role),
  n_dropped_cut = audit_cut$n_dropped_abs_gt_cut,
  pct_dropped_cut = audit_cut$pct_dropped,
  audit_by_piece = audit_by_piece
)

glances <- out$glances
coefs <- out$coefs

message("Pooled glance (companion; CR1 on performer):")
print(
  glances %>%
    filter(slice == "pooled_notes") %>%
    select(slice, n, n_clusters, se_type, adj.r.squared, n_dropped_abs_gt_cut, n_cadence_events)
)
message("Pooled metre, organ, movement:")
print(
  coefs %>%
    filter(
      slice == "pooled_notes",
      grepl("is_on_beat|metrical_beat|organ|movement", term)
    ) %>%
    select(term, estimate, std.error, p.value, ols_p.value, n_clusters),
  n = Inf
)
message("Cadence n notes vs n events:")
print(out$cadence_n, n = Inf)
message("is_cadence coefficients:")
print(
  coefs %>%
    filter(term == "is_cadence") %>%
    select(slice, estimate, std.error, p.value, ols_p.value, n_cadence_events),
  n = Inf
)
