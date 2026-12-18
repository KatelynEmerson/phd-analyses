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
# Step 7e: Fugue subject entries (template: organ_score_expression/input/
# df_542b_all_subject_entries_template.csv, read only; entry 9 'without_G'),
# for every player at both organs. Per entry: time into the first note and on
# it (span ratios at the player's basic Fugue pace), the entering voice's
# lift before it (if that voice was sounding), the first note's articulation
# into note 2, onset spread at the entry, and lifts in the OTHER voices
# around the entry (-0.5 to +2 beats). Within-entry joins (notes 1-12) are
# kept for the beat-placement claims.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e(); features <- load_features_7e()
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_all <- read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542b")
tmpl <- read_csv(file.path(root, "input", "df_542b_all_subject_entries_template.csv"), show_col_types = FALSE) %>%
  filter(variant != "with_G", note_idx <= 12) %>% select(entry_id, bar_number, beat_number, note_idx, onset_beat, duration_beat, pitch_score)
vmap <- voice_map_7e(features, "542b")
players <- notes %>% filter(movement == "542b") %>% distinct(performer, organ)
beats <- beat_lengths_7e(beat_grid_7e(notes %>% filter(movement == "542b")))
pstats <- beats %>% group_by(performer, organ) %>% summarise(median_beat_sec = median(beat_length_sec), .groups = "drop")
J <- read_csv(output_path("organ_comparison", "summaries", "step7e_fugue_joins_by_voice.csv"), show_col_types = FALSE)
score_pos <- sort(unique(notes_all$onset_beat))
fe <- features %>% filter(movement == "542b") %>% group_by(performer, organ, onset_beat) %>% summarise(on_spread = first(onset_asynchrony_spread_sec), .groups = "drop")
first <- tmpl %>% filter(note_idx == 1) %>% left_join(vmap, by = c("onset_beat", "pitch_score")) %>% rename(entry_voice = score_voice)

entries <- pmap_dfr(list(players$performer, players$organ), function(p, o) {
  mb <- pstats$median_beat_sec[pstats$performer == p & pstats$organ == o]
  jp <- J %>% filter(performer == p, organ == o)
  first %>% rowwise() %>% mutate(
    prev_pos = max(score_pos[score_pos < onset_beat - 1e-6]), next_pos = min(score_pos[score_pos > onset_beat + 1e-6]),
    time_into = span_ratio_7e(notes, p, o, "542b", prev_pos, onset_beat, mb),
    time_on = span_ratio_7e(notes, p, o, "542b", onset_beat, next_pos, mb),
    voice_lift_before = { d <- jp %>% filter(abs(next_onset_beat - onset_beat) < 1e-6, next_pitch == pitch_score); if (nrow(d)) d$lift_sec[1] else NA_real_ },
    first_artic = { d <- jp %>% filter(abs(.data$onset_beat - onset_beat) < 1e-6, pitch_score == .env$pitch_score)
      d2 <- jp[abs(jp$onset_beat - onset_beat) < 1e-6 & jp$pitch_score == pitch_score, ]; if (nrow(d2)) d2$artic_pct[1] else NA_real_ },
    onset_spread = { v <- fe$on_spread[fe$performer == p & fe$organ == o & abs(fe$onset_beat - onset_beat) < 1e-6]; if (length(v)) v[1] else NA_real_ },
    other_lift_around = { d <- jp[jp$score_voice != entry_voice & jp$next_onset_beat >= onset_beat - 0.5 - 1e-6 & jp$next_onset_beat <= onset_beat + 2 + 1e-6, ]; if (nrow(d) >= 2) median(d$lift_sec) else NA_real_ },
    upper_lift_around = { d <- jp[jp$score_voice %in% c("Soprano", "Alto") & jp$score_voice != entry_voice & jp$next_onset_beat >= onset_beat - 0.5 - 1e-6 & jp$next_onset_beat <= onset_beat + 2 + 1e-6, ]; if (nrow(d) >= 2) median(d$lift_sec) else NA_real_ }
  ) %>% ungroup() %>% mutate(performer = p, organ = o, median_beat_sec = mb)
})
# usual lifts per voice group (whole Fugue) for the 'other hand' comparison
H <- read_csv(output_path("organ_comparison", "summaries", "step7e_fugue_joins_hands.csv"), show_col_types = FALSE) %>% filter(score_voice == "Hands")
usual <- J %>% group_by(performer, organ) %>% summarise(usual_upper_lift = median(lift_sec[score_voice %in% c("Soprano", "Alto")]), .groups = "drop") %>%
  left_join(H %>% group_by(performer, organ) %>% summarise(usual_manual_lift = median(lift_sec), usual_manual_artic = median(artic_pct), .groups = "drop"), by = c("performer", "organ"))
entries <- entries %>% left_join(usual, by = c("performer", "organ"))

# within-entry joins (notes 1-12 of each entry, in the entering voice)
within <- tmpl %>% left_join(first %>% select(entry_id, entry_voice), by = "entry_id") %>% select(entry_id, note_idx, onset_beat, pitch_score, entry_voice)
wj <- J %>% inner_join(within, by = c("onset_beat", "pitch_score"), relationship = "many-to-many") %>% filter(score_voice == entry_voice) %>%
  mutate(next_on_beat = abs(to_beat_in_bar - round(to_beat_in_bar)) < 1e-6, from_beat_pos = round(beat_in_bar, 3))
write_csv(entries, output_path("organ_comparison", "summaries", "step7e_fugue_entries.csv"))
write_csv(wj, output_path("organ_comparison", "summaries", "step7e_fugue_entry_joins.csv"))
cat("Entry coverage (non-NA time_into) by entry and organ:\n")
print(entries %>% group_by(entry_id, organ) %>% summarise(n = sum(!is.na(time_into)), into = median(time_into, na.rm = TRUE), on = median(time_on, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = organ, values_from = c(n, into, on)), n = 20)
