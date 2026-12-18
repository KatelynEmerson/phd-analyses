# Sensitivity refits for the chapter's Supplementary Materials (agreed 2026-11-16).
#
#   1. IOI, same-voice successor: the main IOI sample, kept only where the next
#      onset that ends the note's IOI is in the same score voice. Elsewhere the
#      IOI ends at another voice's entry while the note is still held, so it
#      times the texture rather than the line.
#   2. IOI, capped: extreme values set to the cut (|log| = 0.8) instead of dropped.
#   3. Articulation, capped: extreme values set to the cut (|gap| = 80%) instead
#      of dropped.
#
# Each is fitted by piece exactly as table (c): same predictors, same sample
# steps as analyses/score_feature_ioi.R and analyses/score_feature_articulation.R
# up to the cut (keep the two in step), CR1 standard errors clustered on
# performer. The main (cut) fit is refitted here too, so every comparison uses
# the same data. Outputs (output/analyses/models/sensitivity/):
#   sensitivity_v1_coefs_long.csv   every term, piece and fit
#   sensitivity_v1_by_piece.csv     one row per term: main vs sensitivity β and stars
#   sensitivity_v1_n.csv            n and adjusted R² per fit and piece
# Run after score_feature_ioi.R and score_feature_articulation.R (same parquet).

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

IOI_OUTLIER_CUT <- 0.8
GAP_OUTLIER_CUT <- 80
IOI_DV <- "log_note_relative_tempo"
GAP_DV <- "gap_pct_of_ioi"

base_cols <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

message("Reading interpretation note features (sensitivity)…")
raw <- read_interpretation_note_features(
  columns = c(base_cols, IOI_DV, GAP_DV, "note_delta_beats")
) %>%
  filter(movement %in% PIECES)

# --- same-voice successor --------------------------------------------------
# The note's IOI runs from its onset to onset_beat + note_delta_beats. Keep it
# when a note at that onset (same performance) shares one of its score voices.
# Shared attacks carry several voices separated by ";".
voice_at_onset <- raw %>%
  filter(!is.na(score_voice)) %>%
  transmute(performance, onset_key = round(onset_beat, 6), voice = as.character(score_voice)) %>%
  separate_rows(voice, sep = ";") %>%
  distinct()

add_next_same_voice <- function(df) {
  keyed <- df %>%
    mutate(.row = row_number(), next_key = round(onset_beat + note_delta_beats, 6))
  hits <- keyed %>%
    filter(is.finite(next_key), !is.na(score_voice)) %>%
    transmute(.row, performance, next_key, score_voice = as.character(score_voice)) %>%
    separate_rows(score_voice, sep = ";") %>%
    inner_join(
      voice_at_onset,
      by = c("performance", "next_key" = "onset_key", "score_voice" = "voice")
    ) %>%
    distinct(.row)
  keyed %>%
    mutate(next_in_same_voice = .row %in% hits$.row) %>%
    select(-.row, -next_key)
}

# --- samples (same steps as the main scripts up to the cut) ----------------
ioi_single_role <- recode_v1_predictors(raw) %>%
  filter(is.finite(.data[[IOI_DV]])) %>%
  filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
  filter_labelled_voice() %>%
  filter_iso_run_single_role() %>%
  add_next_same_voice()

gap_single_role <- recode_v1_predictors(raw) %>%
  filter_interpretation_abutted_articulation() %>%
  filter(is.finite(.data[[GAP_DV]])) %>%
  filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
  filter_labelled_voice() %>%
  filter_iso_run_single_role()

cap <- function(x, cut) pmin(pmax(x, -cut), cut)

samples <- list(
  ioi_main = list(
    family = "IOI", fit = "Main (extremes dropped)", dv = IOI_DV,
    data = ioi_single_role %>% filter(abs(.data[[IOI_DV]]) <= IOI_OUTLIER_CUT)
  ),
  ioi_same_voice = list(
    family = "IOI", fit = "Same-voice successor", dv = IOI_DV,
    data = ioi_single_role %>%
      filter(abs(.data[[IOI_DV]]) <= IOI_OUTLIER_CUT, next_in_same_voice)
  ),
  ioi_capped = list(
    family = "IOI", fit = "Extremes capped at the cut", dv = IOI_DV,
    data = ioi_single_role %>% mutate(!!IOI_DV := cap(.data[[IOI_DV]], IOI_OUTLIER_CUT))
  ),
  gap_main = list(
    family = "Articulation", fit = "Main (extremes dropped)", dv = GAP_DV,
    data = gap_single_role %>% filter(abs(.data[[GAP_DV]]) <= GAP_OUTLIER_CUT)
  ),
  gap_capped = list(
    family = "Articulation", fit = "Extremes capped at the cut", dv = GAP_DV,
    data = gap_single_role %>% mutate(!!GAP_DV := cap(.data[[GAP_DV]], GAP_OUTLIER_CUT))
  )
)

fits <- imap(samples, function(s, key) {
  map(PIECES, function(pc) {
    d <- filter(s$data, movement == pc)
    ft <- fit_v1(d, pc, s$dv, include_movement = FALSE, cluster = TRUE)
    list(
      tidy = ft$tidy %>% mutate(sample = key, family = s$family, fit = s$fit),
      n = tibble(
        sample = key, family = s$family, fit = s$fit, piece = pc,
        n = ft$n, adj_r_squared = ft$glance$adj.r.squared
      )
    )
  })
})

coefs <- map_dfr(fits, ~ map_dfr(.x, "tidy")) %>%
  filter(term != "(Intercept)") %>%
  mutate(predictor = unname(label_coef_term(term)))
n_tab <- map_dfr(fits, ~ map_dfr(.x, "n"))

# Same-voice share of the main IOI sample, by piece.
same_voice_share <- ioi_single_role %>%
  filter(abs(.data[[IOI_DV]]) <= IOI_OUTLIER_CUT) %>%
  group_by(piece = movement) %>%
  summarise(pct_next_onset_same_voice = 100 * mean(next_in_same_voice), .groups = "drop")

star <- function(p) {
  case_when(
    is.na(p) ~ "",
    p < .001 ~ "***",
    p < .01 ~ "**",
    p < .05 ~ "*",
    TRUE ~ ""
  )
}
fmt <- function(b, p) if_else(is.na(b), "—", paste0(sprintf("%+.3f", b), star(p)))

by_piece <- coefs %>%
  transmute(
    family, predictor, term, piece = slice, sample,
    cell = fmt(estimate, p.value)
  ) %>%
  pivot_wider(names_from = sample, values_from = cell) %>%
  arrange(family, factor(piece, levels = PIECES), predictor)

out <- function(f) output_model("analyses", f, topic = "sensitivity")
write_csv(coefs, out("sensitivity_v1_coefs_long.csv"))
write_csv(by_piece, out("sensitivity_v1_by_piece.csv"), na = "")
write_csv(
  n_tab %>% left_join(same_voice_share, by = "piece"),
  out("sensitivity_v1_n.csv")
)

message("Sensitivity n and adj. R²:")
print(n_tab, n = Inf)
message("Share of main IOI rows whose next onset is in the same voice:")
print(same_voice_share)
