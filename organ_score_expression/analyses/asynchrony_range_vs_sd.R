# Range versus standard deviation of asynchrony, on the frozen v1 chord sample.
#
# Chapter text (§2.2.3) says the standard deviation of the pitch times in a
# chord is nearly proportional to the range (latest minus earliest), with
# r = .99 for onsets and r = .97 for offsets, and that two-note chords are
# the majority (for those, the two summaries are exactly proportional).
#
# This script rebuilds the chord events behind
# output/analyses/outliers/score_feature/{onset,offset}_asynchrony_v1_spread_quantiles.csv:
# one row per performance x written chord time, two or more distinct pitches,
# after the v1 inclusion rules (labelled voice, one isochronous-run role,
# complete predictors; offsets already omit a release that was not observed).
# It checks that the rebuilt n matches those files, and that the recomputed
# range matches onset_asynchrony_spread_sec / offset_asynchrony_spread_sec.
#
# Pitch time is the mean performed time of that pitch in the chord, the same
# average the stored range uses. Sample SD divides by n - 1 (stats::sd).
# Population SD divides by n. For two pitches either SD is a fixed multiple
# of the range, so r = 1 inside that size.
#
# Run from the organ_score_expression project root:
#   Rscript analyses/asynchrony_range_vs_sd.R
#
# Writes:
#   output/analyses/summaries/asynchrony_range_vs_sd_correlation.csv
#   output/analyses/summaries/asynchrony_chord_size_shares.csv

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c(
  "performer", "player", "performers", "dropped_performer",
  "leave_one_out_most_influential", "largest_departure", "largest_mismatch",
  "strongest_negative", "strongest_positive", "source_name"
)
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) {
    return(d)
  }
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) {
      d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
    }
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(tidyverse))

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat",
  "pitch_score", "onset_sec", "offset_sec", "duration_beat", "score_gap_beat",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type", "release_observed"
)

PIECE_ORDER <- c("all", "542a", "542b", "MI", "MIV")

# Same rows as fit_notes in analyses/score_feature_asynchrony.R.
v1_chord_events <- function(df, spread_col, n_col, beat_col, beat_on_col, beat_f_col) {
  members <- df %>%
    filter(is.finite(.data[[spread_col]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_col]]),
      spread_pct_crotchet = 100 * .data[[spread_col]] / performance_sec_per_beat,
      spread_sec = .data[[spread_col]]
    )
  recoded <- recode_v1_predictors(members, beat_on_col, beat_f_col)
  recoded$n_pitches <- members$n_pitches
  recoded$spread_pct_crotchet <- members$spread_pct_crotchet
  recoded$spread_sec <- members$spread_sec
  recoded %>%
    highest_pitch_per_event(beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role() %>%
    transmute(
      performance,
      movement = as.character(movement),
      beat = .data[[beat_col]],
      n_pitches,
      spread_sec
    )
}

# Mean time per pitch, then range and both SDs. Offset times keep only an
# observed release, matching summarise_chord_asynchrony().
pitch_time_summaries <- function(df, time_col, beat_col, observed_release_only) {
  notes <- df
  if (observed_release_only) {
    notes <- notes %>% filter(release_observed %in% TRUE)
  }
  notes %>%
    filter(is.finite(.data[[time_col]]), is.finite(pitch_score)) %>%
    group_by(performance, beat = .data[[beat_col]], pitch_score) %>%
    summarise(event_time = mean(.data[[time_col]]), .groups = "drop") %>%
    group_by(performance, beat) %>%
    filter(n() >= 2) %>%
    summarise(
      n_pitches_recomputed = n(),
      range_sec = max(event_time) - min(event_time),
      sd_sample = stats::sd(event_time),
      sd_population = sqrt(sum((event_time - mean(event_time))^2) / n()),
      .groups = "drop"
    )
}

cor_row <- function(d, family, piece, chord_set) {
  sample_test <- stats::cor.test(d$range_sec, d$sd_sample)
  population_test <- stats::cor.test(d$range_sec, d$sd_population)
  tibble(
    family = family,
    piece = piece,
    chord_set = chord_set,
    n = nrow(d),
    r_sample_sd = unname(sample_test$estimate),
    p_sample_sd = sample_test$p.value,
    r_population_sd = unname(population_test$estimate),
    p_population_sd = population_test$p.value
  )
}

correlation_table <- function(joined, family) {
  slices <- list(list(piece = "all", data = joined))
  for (piece in c("542a", "542b", "MI", "MIV")) {
    slices[[length(slices) + 1L]] <- list(
      piece = piece,
      data = joined %>% filter(movement == piece)
    )
  }
  bind_rows(lapply(slices, function(slice) {
    bind_rows(
      cor_row(slice$data, family, slice$piece, "all_fitted_chords"),
      cor_row(
        slice$data %>% filter(n_pitches == 2),
        family,
        slice$piece,
        "two_note_only"
      )
    )
  }))
}

size_table <- function(joined, family) {
  pieces <- bind_rows(
    joined %>% mutate(piece = "all"),
    joined %>% mutate(piece = movement)
  )
  pieces %>%
    mutate(
      n_notes = case_when(
        n_pitches == 2 ~ "2",
        n_pitches == 3 ~ "3",
        n_pitches == 4 ~ "4",
        n_pitches >= 5 ~ "5+",
        TRUE ~ "other"
      )
    ) %>%
    group_by(family = family, piece, n_notes) %>%
    summarise(n = n(), .groups = "drop_last") %>%
    mutate(share = n / sum(n)) %>%
    ungroup()
}

expect_frozen_n <- function(family) {
  path <- file.path(
    "output/analyses/outliers/score_feature",
    paste0(family, "_v1_spread_quantiles.csv")
  )
  read_csv(path, show_col_types = FALSE)$n_fit[[1]]
}

df <- read_interpretation_note_features(columns = FEATURE_COLS)

onset_events <- v1_chord_events(
  df,
  "onset_asynchrony_spread_sec",
  "onset_asynchrony_n_pitches",
  "onset_beat",
  "onset_is_on_beat",
  "onset_metrical_beat"
)
offset_events <- v1_chord_events(
  df,
  "offset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches",
  "offset_beat",
  "offset_is_on_beat",
  "offset_metrical_beat"
)

stopifnot(nrow(onset_events) == expect_frozen_n("onset_asynchrony"))
stopifnot(nrow(offset_events) == expect_frozen_n("offset_asynchrony"))

onset_joined <- onset_events %>%
  inner_join(
    pitch_time_summaries(df, "onset_sec", "onset_beat", FALSE),
    by = c("performance", "beat")
  )
offset_joined <- offset_events %>%
  inner_join(
    pitch_time_summaries(df, "offset_sec", "offset_beat", TRUE),
    by = c("performance", "beat")
  )

stopifnot(nrow(onset_joined) == nrow(onset_events))
stopifnot(nrow(offset_joined) == nrow(offset_events))
stopifnot(all(abs(onset_joined$spread_sec - onset_joined$range_sec) <= 1e-6))
stopifnot(all(abs(offset_joined$spread_sec - offset_joined$range_sec) <= 1e-6))
stopifnot(all(onset_joined$n_pitches == onset_joined$n_pitches_recomputed))
stopifnot(all(offset_joined$n_pitches == offset_joined$n_pitches_recomputed))

correlations <- bind_rows(
  correlation_table(onset_joined, "onset"),
  correlation_table(offset_joined, "offset")
) %>%
  mutate(
    family = factor(family, levels = c("onset", "offset")),
    piece = factor(piece, levels = PIECE_ORDER),
    chord_set = factor(chord_set, levels = c("all_fitted_chords", "two_note_only"))
  ) %>%
  arrange(family, piece, chord_set)

sizes <- bind_rows(
  size_table(onset_joined, "onset"),
  size_table(offset_joined, "offset")
) %>%
  mutate(
    family = factor(family, levels = c("onset", "offset")),
    piece = factor(piece, levels = PIECE_ORDER),
    n_notes = factor(n_notes, levels = c("2", "3", "4", "5+"))
  ) %>%
  arrange(family, piece, n_notes)

cor_path <- output_summary("analyses", "asynchrony_range_vs_sd_correlation.csv")
size_path <- output_summary("analyses", "asynchrony_chord_size_shares.csv")
write_csv(correlations, cor_path)
write_csv(sizes, size_path)

message("Wrote ", cor_path)
message("Wrote ", size_path)
print(as.data.frame(correlations), row.names = FALSE)
print(as.data.frame(sizes), row.names = FALSE)
