# Step 3b (Chapter 6, section 6.3.2): how much articulation varies within a
# performance, Emmanuel (E) vs Queens' (Q).
#
# Written 22 Dec 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step3b_articulation_range.R
#
# Same notes and filters as step 3: gap_pct_of_ioi from the score-feature
# parquet, take 1, notes abutted in the score, |gap| <= 80, and only notes
# kept at BOTH organs for that player.
#
#   1  Range: 90th percentile (most legato) minus 10th percentile (most
#      detached) of each performance's articulation, in points of the IOI.
#      The same measure as 'spread' in step7g_postplay_measures.R.
#      CHECKS: pedal left out; middle 50% of notes (IQR) in place of the
#      10th to 90th percentiles.
#   2  Tempo adjustment. At a slower tempo the same overlap or gap in
#      milliseconds is a smaller percentage of a longer IOI, so a slower
#      performance has a narrower range in percent and a wider one in
#      milliseconds. Q is therefore also read at the player's own E tempo:
#        percent       range at Q x tempo ratio
#        milliseconds  range at Q / tempo ratio
#      tempo ratio = seconds per beat at Q / seconds per beat at E
#      (performance_sec_per_beat).
#   3  Joined notes: the share of notes held at least until the next onset
#      (gap_pct_of_ioi >= 0: joined or overlapping). Each note counts once,
#      whatever its length.
#
# Every difference is Q minus E: a negative range difference is a narrower
# range at Queens'.
#
# Outputs (output/organ_comparison/summaries/):
#   step3b_articulation_range_per_performance.csv  percentiles and ranges, per version
#   step3b_articulation_range_paired.csv           Q - E per player x movement x version
#   step3b_articulation_range_by_movement.csv      counts and medians per movement x version
#   step3b_joined_notes_paired.csv                 share of joined notes at each organ, and its rank

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")

MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")
GAP_CUT <- 80
key_cols <- c("performer", "movement", "onset_beat", "pitch_score")

pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
take1 <- open_dataset(pq) %>%
  select(performer, movement, organ, take_number, onset_beat, pitch_score,
         is_matched, score_gap_beat, gap_pct_of_ioi, overlap_sec, score_voice,
         performance_sec_per_beat) %>%
  filter(take_number == 1, organ %in% c("E", "Q")) %>%
  collect() %>%
  mutate(movement = factor(movement, levels = MOVEMENT_LEVELS))

tempo <- take1 %>%
  filter(is.finite(performance_sec_per_beat)) %>%
  group_by(movement, performer, organ) %>%
  summarise(sec_per_beat = first(performance_sec_per_beat), .groups = "drop")

d <- take1 %>%
  filter(coalesce(is_matched, FALSE),
         abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi),
         abs(gap_pct_of_ioi) <= GAP_CUT) %>%
  mutate(is_pedal_voice = coalesce(score_voice == "Pedal", FALSE))

matched_notes <- function(df) {
  both <- df %>%
    distinct(across(all_of(key_cols)), organ) %>%
    count(across(all_of(key_cols)), name = "n_organs") %>%
    filter(n_organs == 2) %>%
    select(-n_organs)
  semi_join(df, both, by = key_cols)
}

main_notes <- matched_notes(d)
versions <- list(
  "MAIN: 10th to 90th percentile, pedal included" =
    list(notes = main_notes, probs = c(.10, .90)),
  "CHECK: 10th to 90th percentile, pedal left out" =
    list(notes = matched_notes(filter(d, !is_pedal_voice)), probs = c(.10, .90)),
  "CHECK: middle 50% of notes, pedal included" =
    list(notes = main_notes, probs = c(.25, .75))
)

# ---- 1. range per performance ----
per_perf <- imap_dfr(versions, function(v, name) {
  v$notes %>%
    group_by(movement, performer, organ) %>%
    summarise(n_notes = n(),
              low_pct = unname(quantile(gap_pct_of_ioi, v$probs[1])),
              high_pct = unname(quantile(gap_pct_of_ioi, v$probs[2])),
              range_pct = high_pct - low_pct,
              range_ms = 1000 * unname(diff(quantile(overlap_sec, v$probs))),
              .groups = "drop") %>%
    mutate(version = name, .before = 1)
}) %>%
  left_join(tempo, by = c("movement", "performer", "organ"))

# ---- 2. paired differences, as measured and at the player's E tempo ----
paired <- per_perf %>%
  pivot_wider(names_from = organ,
              values_from = c(n_notes, low_pct, high_pct, range_pct, range_ms, sec_per_beat)) %>%
  filter(!is.na(range_pct_E), !is.na(range_pct_Q)) %>%
  mutate(
    tempo_ratio = sec_per_beat_Q / sec_per_beat_E,
    diff_low_pct = low_pct_Q - low_pct_E,
    diff_high_pct = high_pct_Q - high_pct_E,
    diff_range_pct = range_pct_Q - range_pct_E,
    diff_range_pct_tempo_adjusted = range_pct_Q * tempo_ratio - range_pct_E,
    diff_range_ms = range_ms_Q - range_ms_E,
    diff_range_ms_tempo_adjusted = range_ms_Q / tempo_ratio - range_ms_E
  ) %>%
  group_by(version, movement) %>%
  mutate(rank_narrowing = min_rank(diff_range_pct),
         rank_narrowing_tempo_adjusted = min_rank(diff_range_pct_tempo_adjusted)) %>%
  ungroup()

by_movement <- paired %>%
  group_by(version, movement) %>%
  summarise(
    players = n(),
    narrower_at_Q_pct = sum(diff_range_pct < 0),
    narrower_at_Q_pct_tempo_adjusted = sum(diff_range_pct_tempo_adjusted < 0),
    narrower_at_Q_ms = sum(diff_range_ms < 0),
    narrower_at_Q_ms_tempo_adjusted = sum(diff_range_ms_tempo_adjusted < 0),
    median_diff_range_pct = median(diff_range_pct),
    median_diff_range_pct_tempo_adjusted = median(diff_range_pct_tempo_adjusted),
    median_diff_range_ms = median(diff_range_ms),
    median_diff_range_ms_tempo_adjusted = median(diff_range_ms_tempo_adjusted),
    median_low_pct_E = median(low_pct_E),
    median_low_pct_Q = median(low_pct_Q),
    median_high_pct_E = median(high_pct_E),
    median_high_pct_Q = median(high_pct_Q),
    .groups = "drop"
  )

# ---- 3. share of joined notes ----
joined <- main_notes %>%
  group_by(movement, performer, organ) %>%
  summarise(n_notes = n(), joined_pct = 100 * mean(gap_pct_of_ioi >= 0), .groups = "drop") %>%
  pivot_wider(names_from = organ, values_from = c(n_notes, joined_pct)) %>%
  filter(!is.na(joined_pct_E), !is.na(joined_pct_Q)) %>%
  mutate(diff_joined_pct = joined_pct_Q - joined_pct_E) %>%
  group_by(movement) %>%
  mutate(rank_towards_legato = min_rank(desc(diff_joined_pct))) %>%
  ungroup()

write_piece_csv(per_perf, output_path("organ_comparison", "summaries", "step3b_articulation_range_per_performance.csv"))
write_piece_csv(paired, output_path("organ_comparison", "summaries", "step3b_articulation_range_paired.csv"))
write_piece_csv(by_movement, output_path("organ_comparison", "summaries", "step3b_articulation_range_by_movement.csv"))
write_piece_csv(joined, output_path("organ_comparison", "summaries", "step3b_joined_notes_paired.csv"))

cat("\nArticulation range, Queens' minus Emmanuel:\n")
print(as.data.frame(by_movement), digits = 3)
