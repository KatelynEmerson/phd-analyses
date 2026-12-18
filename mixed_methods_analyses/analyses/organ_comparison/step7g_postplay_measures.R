# Step 7g (Chapter 6): extra whole-movement measures for the post-play and end-of-interview statements.
# Written 20 Nov 2026. Point list fixed before this was run:
#   Interviews/probe_inventory_scripts/postplay_pointlist_2026-11-20.py
# Uses the same notes and filters as step 3 (Chapter 4's note-level articulation, gap_pct_of_ioi, matched
# notes present at both organs, |gap| <= 80, take 1), and adds, per performance:
#   spread       p90 minus p10 of articulation (measure set D), points of IOI
#   middle_share share of notes in the middle third of the performance's own p10-p90 range (set D, 'black and white')
#   half1, half2 median articulation in the first and second half of the movement (by score position)
# and, from notes.csv with Chapter 4's release rules (step7e_helpers.R), the final chord:
#   final_sec    longest observed hold among the notes at the last onset of the movement, seconds
# Run from the mixed_methods_analyses root:
#   TZ=UTC ORGAN_SCORE_EXPRESSION_ROOT=../organ_score_expression Rscript analyses/organ_comparison/step7g_postplay_measures.R
suppressPackageStartupMessages({ library(tidyverse); library(arrow) })
source("tools/pins.R"); source("tools/output_paths.R")
source("analyses/organ_comparison/step7e_helpers.R")
MV <- c("542a" = "Fantasia", "542b" = "Fugue", "MI" = "MI", "MIV" = "MIV")
GAP_CUT <- 80
key_cols <- c("performer", "movement", "onset_beat", "pitch_score")
pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
d <- open_dataset(pq) %>%
  select(performer, movement, organ, take_number, onset_beat, pitch_score, is_matched, score_gap_beat, gap_pct_of_ioi) %>%
  filter(take_number == 1, organ %in% c("E", "Q")) %>% collect() %>%
  filter(coalesce(is_matched, FALSE), abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= GAP_CUT)
both <- d %>% distinct(across(all_of(key_cols)), organ) %>% count(across(all_of(key_cols)), name = "k") %>% filter(k == 2) %>% select(-k)
d <- semi_join(d, both, by = key_cols)
mid <- d %>% group_by(movement) %>% summarise(mid_beat = (min(onset_beat) + max(onset_beat)) / 2, .groups = "drop")
art <- d %>% left_join(mid, by = "movement") %>% group_by(movement, performer, organ) %>%
  summarise(n = n(), median_gap = median(gap_pct_of_ioi),
            p10 = quantile(gap_pct_of_ioi, .1), p90 = quantile(gap_pct_of_ioi, .9), spread = p90 - p10,
            middle_share = 100 * mean(gap_pct_of_ioi > p10 + spread / 3 & gap_pct_of_ioi < p10 + 2 * spread / 3),
            half1 = median(gap_pct_of_ioi[onset_beat < mid_beat]), half2 = median(gap_pct_of_ioi[onset_beat >= mid_beat]),
            n_half1 = sum(onset_beat < mid_beat), n_half2 = sum(onset_beat >= mid_beat), .groups = "drop") %>%
  mutate(movement = MV[as.character(movement)])

nt <- load_notes_7e()
fin <- nt %>% group_by(movement, performer, organ) %>% filter(onset_beat >= max(onset_beat) - 1e-6) %>%
  summarise(final_onset_beat = first(onset_beat), n_final_notes = n(), n_final_observed = sum(is.finite(offset_sec)),
            final_sec = if (any(is.finite(offset_sec))) max((offset_sec - onset_sec)[is.finite(offset_sec)]) else NA_real_,
            .groups = "drop") %>%
  mutate(movement = MV[as.character(movement)])
# the score's last onset must be the same at both organs, or the hold is not compared
fin <- fin %>% group_by(movement) %>% mutate(score_last = max(final_onset_beat)) %>% ungroup() %>%
  mutate(final_sec = if_else(abs(final_onset_beat - score_last) < 1e-6, final_sec, NA_real_))
out <- art %>% full_join(fin %>% select(movement, performer, organ, n_final_notes, n_final_observed, final_sec), by = c("movement", "performer", "organ"))
write_csv(out, output_path("organ_comparison", "summaries", "step7g_postplay_measures_per_performance.csv"))
cat("rows:", nrow(out), "\n"); print(out %>% group_by(movement, organ) %>% summarise(players = n_distinct(performer), med_spread = median(spread, na.rm = TRUE),
  med_middle = median(middle_share, na.rm = TRUE), final_obs = sum(is.finite(final_sec)), .groups = "drop"))
