# Spot-check ~20 abutted notes with |gap_pct_of_ioi| > 80 in the score.
# Five per piece among labelled-voice, single-role iso-run rows (v1 sample
# before the cut). Mix: two largest |gap|, one nearest 80 from above, plus
# two more large positives (the wild tail). Writes a CSV for the score.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "movement", "organ", "performance", "performer", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat", "gap_pct_of_ioi", "overlap_sec",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

midi_to_name <- function(midi) {
  names <- c("C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B")
  oct <- floor(midi / 12) - 1
  paste0(names[(midi %% 12) + 1], oct)
}

message("Reading notes for |gap| > 80 spot-check…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

recoded <- recode_v1_predictors(raw)
pool <- recoded %>%
  filter_interpretation_abutted_articulation() %>%
  filter(is.finite(gap_pct_of_ioi)) %>%
  filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
  filter_labelled_voice() %>%
  filter_iso_run_single_role() %>%
  filter(abs(gap_pct_of_ioi) > 80) %>%
  mutate(
    bar_offset = if_else(as.character(movement) == "542b", 1.5, 0),
    bar_number = floor((onset_beat + bar_offset) / 4) + 1,
    beat_in_bar = (onset_beat + bar_offset) %% 4 + 1,
    pitch_name = midi_to_name(as.integer(round(pitch_score))),
    abs_gap = abs(gap_pct_of_ioi),
    just_over_80 = abs_gap - 80
  )

pick_piece <- function(d) {
  d <- d %>% arrange(desc(abs_gap))
  largest <- d %>% slice_head(n = 2)
  nearest_80 <- d %>% arrange(just_over_80) %>% slice_head(n = 1)
  mid_tail <- d %>%
    filter(gap_pct_of_ioi > 80) %>%
    arrange(desc(abs_gap)) %>%
    slice(3:min(n(), 6)) %>%
    slice_head(n = 2)
  bind_rows(largest, nearest_80, mid_tail) %>%
    distinct(performance, onset_beat, pitch_score, .keep_all = TRUE) %>%
    slice_head(n = 5)
}

spot <- map_dfr(PIECES, function(pc) pick_piece(filter(pool, movement == pc))) %>%
  mutate(spot_id = row_number(), .before = 1) %>%
  select(
    spot_id, movement, performer, organ, performance,
    bar_number, beat_in_bar, onset_beat,
    pitch_name, pitch_score, duration_beat, score_voice,
    gap_pct_of_ioi, overlap_sec, score_gap_beat,
    iso_run_role, n_distinct_pitches_at_onset
  )

write_csv(spot, output_outlier("analyses", "articulation_v1_gap80_spotcheck.csv"))

tally <- pool %>%
  group_by(movement) %>%
  summarise(
    n_gt_80 = n(),
    n_gt_80_le_100 = sum(abs_gap <= 100),
    n_gt_100 = sum(abs_gap > 100),
    n_gt_200 = sum(abs_gap > 200),
    median_gap = median(gap_pct_of_ioi),
    max_gap = max(gap_pct_of_ioi),
    min_overlap_sec = min(overlap_sec, na.rm = TRUE),
    median_overlap_sec = median(overlap_sec, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(tally, output_outlier("analyses", "articulation_v1_gap80_tail_by_piece.csv"))

message("Spot-check rows (open in the score):")
print(
  spot %>%
    select(spot_id, movement, performer, organ, bar_number, beat_in_bar, pitch_name, duration_beat, gap_pct_of_ioi),
  n = Inf
)
message("Tail tally:")
print(tally, n = Inf)
