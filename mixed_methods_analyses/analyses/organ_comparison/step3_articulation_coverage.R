# Step 3, preparation (Chapter 6 outline v3, section 6): how many notes does the
# Ch3 articulation measure leave per performance, under each filter, and do
# the mean and the median per performance tell the same story?
#
# Written 13 Nov 2026 so KE can decide 3a-3d with the numbers in front of her.
# Run from the mixed_methods_analyses project root:
#
#   Rscript analyses/organ_comparison/step3_articulation_coverage.R
#
# Measure: the Ch3 note-level articulation, gap_pct_of_ioi from the score-feature
# parquet in organ_score_expression = 100 x (offset - next onset in the same
# MIDI track group) / IOI. Positive = overlap (over-legato), negative = gap.
# Filters, in order (each count is cumulative):
#   1. all take-1 score notes in the performance;
#   2. captured (is_matched);
#   3. abutted in the score (|score_gap_beat| <= 1e-6) with a finite value (Ch3 rule);
#   4. |gap_pct_of_ioi| <= 80 (Ch3 outlier cut);
#   5. not pedal (score_voice != "Pedal");
#   6. the same score note kept at both organs for that player.
# Then, on the step-6 notes, the mean and the median per performance, and the
# Q - E difference by each.
#
# Note on the measure at the two organs: "next onset" is taken within a MIDI
# track group. At Queens' the pedal (track 0) and manuals (track 1) are separate
# groups; at Emmanuel every captured note is track 0 (Great, plus pedal only
# through the coupler), so manual and coupled pedal notes share one group.
# Leaving the pedal out (filter 5) and matching notes (filter 6) narrow, but do
# not fully remove, that difference.

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")

MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")
GAP_CUT <- 80

pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
d <- open_dataset(pq) %>%
  select(performer, movement, organ, take_number, onset_beat, pitch_score,
         is_matched, score_gap_beat, gap_pct_of_ioi, score_voice) %>%
  filter(take_number == 1, organ %in% c("E", "Q")) %>%
  collect() %>%
  mutate(
    movement = factor(movement, levels = MOVEMENT_LEVELS),
    f2_captured = coalesce(is_matched, FALSE),
    f3_abutted = f2_captured & abs(score_gap_beat) <= 1e-6 & is.finite(gap_pct_of_ioi),
    f4_within80 = f3_abutted & abs(gap_pct_of_ioi) <= GAP_CUT,
    is_pedal_voice = coalesce(score_voice == "Pedal", FALSE),
    f5_manual = f4_within80 & !is_pedal_voice
  )

# Filter 6: kept at both organs (same player, movement, score note)
key_cols <- c("performer", "movement", "onset_beat", "pitch_score")
both <- d %>%
  filter(f5_manual) %>%
  distinct(across(all_of(key_cols)), organ) %>%
  count(across(all_of(key_cols)), name = "n_organs") %>%
  filter(n_organs == 2) %>%
  mutate(f6_matched = TRUE) %>%
  select(-n_organs)
d <- d %>%
  left_join(both, by = key_cols) %>%
  mutate(f6_matched = coalesce(f6_matched, FALSE) & f5_manual)

counts <- d %>%
  group_by(movement, performer, organ) %>%
  summarise(
    n1_score_notes = n(),
    n2_captured = sum(f2_captured),
    n3_abutted = sum(f3_abutted),
    n4_within80 = sum(f4_within80),
    n5_no_pedal = sum(f5_manual),
    n6_matched_both = sum(f6_matched),
    .groups = "drop"
  )

counts_summary <- counts %>%
  pivot_longer(starts_with("n"), names_to = "stage", values_to = "n") %>%
  group_by(movement, organ, stage) %>%
  summarise(players = n(), median_n = median(n), min_n = min(n), max_n = max(n),
            .groups = "drop") %>%
  arrange(movement, stage, organ)

# Mean vs median per performance, on the matched notes ---------------------
per_perf <- d %>%
  filter(f6_matched) %>%
  group_by(movement, performer, organ) %>%
  summarise(n = n(), mean_gap = mean(gap_pct_of_ioi), median_gap = median(gap_pct_of_ioi),
            sd_gap = sd(gap_pct_of_ioi), .groups = "drop")

paired <- per_perf %>%
  select(movement, performer, organ, mean_gap, median_gap) %>%
  pivot_wider(names_from = organ, values_from = c(mean_gap, median_gap)) %>%
  mutate(
    diff_mean = mean_gap_Q - mean_gap_E,
    diff_median = median_gap_Q - median_gap_E,
    same_direction = sign(diff_mean) == sign(diff_median)
  )

agreement <- paired %>%
  group_by(movement) %>%
  summarise(
    players = n(),
    more_legato_at_Q_by_mean = sum(diff_mean > 0),
    more_legato_at_Q_by_median = sum(diff_median > 0),
    same_direction = sum(same_direction),
    r_mean_vs_median_diff = cor(diff_mean, diff_median),
    median_diff_mean = median(diff_mean),
    median_diff_median = median(diff_median),
    .groups = "drop"
  )

shape <- per_perf %>%
  group_by(movement, organ) %>%
  summarise(median_of_means = median(mean_gap), median_of_medians = median(median_gap),
            median_mean_minus_median = median(mean_gap - median_gap), .groups = "drop")

write_piece_csv(counts, output_path("organ_comparison", "summaries", "step3_articulation_coverage_counts.csv"))
write_piece_csv(counts_summary, output_path("organ_comparison", "summaries", "step3_articulation_coverage_summary.csv"))
write_piece_csv(paired, output_path("organ_comparison", "summaries", "step3_articulation_mean_vs_median_paired.csv"))
write_piece_csv(agreement, output_path("organ_comparison", "summaries", "step3_articulation_mean_vs_median_agreement.csv"))
write_piece_csv(shape, output_path("organ_comparison", "summaries", "step3_articulation_mean_vs_median_shape.csv"))

options(width = 160)
print(counts_summary %>% select(-players, -max_n) %>%
        pivot_wider(names_from = organ, values_from = c(median_n, min_n)), n = 40)
print(agreement)
print(shape)
