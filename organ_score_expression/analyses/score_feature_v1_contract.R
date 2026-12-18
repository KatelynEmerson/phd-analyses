# v1 score-feature contract pinned by the sibling folders mixed_methods_analyses
# and Speech_music.
#
# Source from the organ_score_expression project root, or from either sibling
# after tools/update_model_pin.R has copied this file next to the helpers.
# Do not change a cut, a term, or a sign here without the same change in the
# normative fit scripts, then an explicit pin update in mixed_methods_analyses
# and Speech_music.
# Phrase start (recode_v1_predictors): an onset that begins a level-1 phrase
# on phrase_l1_* or phrase_l1b_*. Elided boundaries count. Reads must include
# phrase_l1b_is_start. Position stays the primary-slot phrase (1 at that onset).
# Iso-run definition (2026-11-16, recode_v1_predictors): a run is at least two
# equal notes followed by a Terminator, judged on iso_run_n_run_notes and
# iso_run_terminator_duration_beat. Notes of runs that fail (the hand-listed
# unterminated groups) are not_in_run. Reads must include both columns.
# Release not observed (2026-11-16): the builder sets gap_pct_of_ioi to NA and
# leaves the offset out of offset asynchrony where release_observed is FALSE
# (tools/build_release_unobserved_flags.py). Per-performer fits inherit this
# through the parquet.
# 542b cadential resolution and Phrase-start (2026-11-16): fit_v1() fits one term in the
# Fugue (is_cadence) and copies it into the Phrase-start row. Scripts that
# build their own formula still carry both terms there.
# Organ is recoded but is not a v1 predictor (piece × organ forests are separate).
# Metre is is_on_beat * metrical_beat_f. Not an additive on-beat flag. Not 1+3.
# Reported rows (not the raw interaction coefficients): on beat k versus
# within beat k, and within beats 2–4 versus within beat 1.
#
# Two populations (same parquet, different row sets):
# - Regressions: v1_note_sample() (abutted articulation, outlier cuts, labelled
#   voice, single iso-run role).
# - nPVI, mean tempo, tempo SD: every row with a finite performed onset.
#   Do not reuse the regression mask for those descriptives.

if (file.exists("vendor/organ_score_expression/_score_feature_v1_helpers.R")) {
  source("vendor/organ_score_expression/_score_feature_v1_helpers.R")
} else {
  source("analyses/_score_feature_v1_helpers.R")
}

# Match analyses/score_feature_articulation.R and analyses/score_feature_ioi.R.
GAP_OUTLIER_CUT <- 80
IOI_OUTLIER_CUT <- 0.8

# Match setup/_interpretation_note_features.R. Do not source that file from
# mixed_methods_analyses or Speech_music: it rebuilds annotations.
V1_ABUTTED_SCORE_GAP_TOL <- 1e-6

filter_v1_abutted <- function(features) {
  features %>%
    filter(
      is.finite(score_gap_beat),
      abs(score_gap_beat) <= V1_ABUTTED_SCORE_GAP_TOL
    )
}

# Rows with a performed onset. Not the regression sample.
filter_performed_onsets <- function(features, onset_col = "onset_sec") {
  features %>% filter(is.finite(.data[[onset_col]]))
}

v1_note_sample <- function(df, dv, abs_cut = NULL, abut = FALSE) {
  out <- recode_v1_predictors(df) %>%
    filter(is.finite(.data[[dv]]), !is.na(performer))
  if (abut) {
    out <- filter_v1_abutted(out)
  }
  out <- out %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
  if (!is.null(abs_cut)) {
    out <- filter(out, abs(.data[[dv]]) <= abs_cut)
  }
  out
}

# Piece-level mean and SD for continuous predictors. Apply these inside every
# performer fit so one SD of |interval| is the same step for every player.
# Ascending-next and Descending-next use that SD and are not centered
# (center 0): 0 means no step in that direction. Do not scale the outcome here.
v1_predictor_scales <- function(df) {
  stat <- function(x) {
    list(center = mean(x, na.rm = TRUE), scale = stats::sd(x, na.rm = TRUE))
  }
  list(
    log_duration = stat(df$log_duration_beat),
    leap = list(
      center = 0,
      scale = stats::sd(df$leap_semitones, na.rm = TRUE),
      magnitude_center = mean(df$leap_semitones, na.rm = TRUE)
    ),
    phrase = stat(df$phrase_l1_position)
  )
}

v1_apply_predictor_scales <- function(df, scales, dv) {
  freeze <- function(x, center, scale) {
    if (!is.finite(scale) || scale < 1e-12) {
      return(rep(0, length(x)))
    }
    as.numeric((x - center) / scale)
  }
  df %>%
    mutate(
      y = .data[[dv]],
      log_duration_z = freeze(
        log_duration_beat, scales$log_duration$center, scales$log_duration$scale
      ),
      ascending_next_z = freeze(
        ascending_next, scales$leap$center, scales$leap$scale
      ),
      descending_next_z = freeze(
        descending_next, scales$leap$center, scales$leap$scale
      ),
      phrase_l1_position_z = freeze(
        phrase_l1_position, scales$phrase$center, scales$phrase$scale
      )
    )
}
