# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c("performer", "player", "performers", "dropped_performer", "leave_one_out_most_influential", "largest_departure", "largest_mismatch", "strongest_negative", "strongest_positive", "source_name")
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) return(d)
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------
# Step 6 (Chapter 6 outline v5): where do each player's two performances differ most? A listening list for KE.
# Written 20 Nov 2026. Run from the mixed_methods_analyses root:
#   TZ=UTC ORGAN_SCORE_EXPRESSION_ROOT=../organ_score_expression Rscript analyses/organ_comparison/step6_listening_bars.R
#
# Window: one bar (decided 14 Nov). Same retained beat IBIs as steps 1-2 (take 1).
# For each performance, each bar's mean IBI is taken relative to that performance's median IBI (log ratio), so the
# player's overall slowing at Queens' does not decide which bars are picked. The difference for a bar is
#   d = log(bar IBI / median IBI) at Queens' minus the same at Emmanuel
# (positive = that bar relatively slower, i.e. more time taken, at Queens'). Bars need at least 2 IBIs at each organ.
# The 2 bars with the largest |d| per player and movement are listed (8 per player), with the bar's start time in
# each take's MIDI (seconds from the MIDI start; the audio may start at a different moment). The final two bars of a
# movement are flagged, since closing ritardandos differ a lot.
# Also: 15's Fantasia articulation (narrowest step-5 articulation margin) per bar, and 20's Fugue (narrowest
# timing margin) is in the main list.
# Caveat for all listening (KE, 14 Nov): MIDI is key timing; the audio is the sound in the room, after onset delays
# (about 50 ms at E, 130 ms at Q), release delays and reverberation. Listening illustrates; it doesn't confirm or refute.
suppressPackageStartupMessages({ library(tidyverse); library(arrow) })
source("tools/pins.R"); source("tools/output_paths.R"); source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
MV <- c("542a" = "Fantasia", "542b" = "Fugue", "MI" = "MI", "MIV" = "MIV")
n <- read_csv(notes_csv_path(), col_select = c("performance", "performer", "organ", "piece", "take", "onset_beat", "onset_sec", "duration_beat", "duration_sec"), show_col_types = FALSE)
ibi <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo_from_notes(n))) %>% mutate(bar = floor(bar_position + 1e-9))
bars <- ibi %>% group_by(performer, movement, organ) %>% mutate(med = median(duration_seconds)) %>%
  group_by(performer, movement, organ, bar) %>%
  summarise(n_ibi = n(), rel = log(mean(duration_seconds) / first(med)), bar_ms = 1000 * mean(duration_seconds), first_beat = min(event_beat), .groups = "drop")
# bar start time: the earliest captured onset in that bar of the take's MIDI (Fugue grid shifted 1.5 beats, as in _pacing.R)
starts <- n %>% filter(take == "take1") %>% mutate(movement = recode(piece, MendelssohnI = "MI", MendelssohnIV = "MIV"),
  bar = floor((onset_beat + if_else(movement == "542b", 1.5, 0)) / 4 + 1e-9) + 1) %>%
  filter(is.finite(onset_sec)) %>% group_by(performer, movement, organ, bar) %>% summarise(t = min(onset_sec), .groups = "drop")
bars <- bars %>% left_join(starts, by = c("performer", "movement", "organ", "bar"))
last_bar <- bars %>% group_by(movement) %>% summarise(last = max(bar), .groups = "drop")
w <- bars %>% filter(n_ibi >= 2) %>% select(performer, movement, organ, bar, rel, bar_ms, t) %>%
  pivot_wider(names_from = organ, values_from = c(rel, bar_ms, t)) %>% filter(!is.na(rel_E), !is.na(rel_Q)) %>%
  mutate(d = rel_Q - rel_E, pct = 100 * (exp(d) - 1)) %>% left_join(last_bar, by = "movement") %>%
  mutate(final_bars = bar >= last - 1)
top <- w %>% group_by(performer, movement) %>% slice_max(abs(d), n = 2, with_ties = FALSE) %>% ungroup() %>%
  mutate(movement = MV[movement],
         what = if_else(d > 0, "relatively more time at Queens'", "relatively more time at Emmanuel"),
         across(c(t_E, t_Q), ~ round(.x, 1)), bar_ms_E = round(bar_ms_E), bar_ms_Q = round(bar_ms_Q), pct = round(pct)) %>%
  arrange(performer, factor(movement, levels = MV), desc(abs(d))) %>%
  transmute(performer, movement, bar, difference_pct = pct, what, mean_beat_ms_E = bar_ms_E, mean_beat_ms_Q = bar_ms_Q,
            midi_time_E_s = t_E, midi_time_Q_s = t_Q, final_two_bars = final_bars)
write_csv(top, output_path("organ_comparison", "summaries", "step6_listening_bars.csv"))
write_csv(w %>% mutate(movement = MV[movement]), output_path("organ_comparison", "summaries", "step6_bar_differences_all.csv"))

# 15, Fantasia articulation per bar (matched notes, as step 3)
pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
d <- open_dataset(pq) %>% select(performer, movement, organ, take_number, onset_beat, pitch_score, is_matched, score_gap_beat, gap_pct_of_ioi) %>%
  filter(take_number == 1, organ %in% c("E", "Q"), movement == "542a", performer == "15") %>% collect() %>%
  filter(coalesce(is_matched, FALSE), abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= 80)
k <- c("onset_beat", "pitch_score")
b <- d %>% distinct(across(all_of(k)), organ) %>% count(across(all_of(k))) %>% filter(n == 2) %>% select(-n)
la <- semi_join(d, b, by = k) %>% mutate(bar = floor(onset_beat / 4) + 1) %>% group_by(organ, bar) %>%
  summarise(median = median(gap_pct_of_ioi), joined_pct = 100 * mean(gap_pct_of_ioi >= 0), n = n(), .groups = "drop") %>%
  pivot_wider(names_from = organ, values_from = c(median, joined_pct, n)) %>% mutate(diff = median_Q - median_E) %>%
  left_join(starts %>% filter(performer == "15", movement == "542a") %>% select(organ, bar, t) %>%
              pivot_wider(names_from = organ, values_from = t, names_prefix = "midi_time_"), by = "bar")
write_csv(la, output_path("organ_comparison", "summaries", "step6_15_fantasia_articulation_by_bar.csv"))
cat("listening rows:", nrow(top), "players:", n_distinct(top$performer), "\n")
