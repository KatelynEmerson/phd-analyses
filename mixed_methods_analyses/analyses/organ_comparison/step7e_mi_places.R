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
# Step 7e: Mendelssohn I and IV places for the bespoke claims and the Set M
# points deferred earlier. Every player, both organs.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e(); features <- load_features_7e()
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
read_all <- function(pc) read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == pc)
out <- function(x, f) write_csv(x, output_path("organ_comparison", "summaries", f))

for (mv in c("MI", "MIV")) {
  na <- read_all(if (mv == "MI") "MendelssohnI" else "MendelssohnIV")
  vmap <- voice_map_7e(features, mv)
  pl <- notes %>% filter(movement == mv) %>% distinct(performer, organ)
  bl <- beat_lengths_7e(beat_grid_7e(notes %>% filter(movement == mv)))
  ps <- bl %>% group_by(performer, organ) %>% summarise(median_beat_sec = median(beat_length_sec), mean_beat_sec = mean(beat_length_sec), .groups = "drop")
  joins <- map2_dfr(pl$performer, pl$organ, function(p, o) voice_joins_7e(notes, na, vmap, p, o, mv, -10, 1e6) %>% mutate(performer = p, organ = o)) %>%
    mutate(bar = onset_beat_to_bar_beat(mv, onset_beat)$bar, beat_in_bar = onset_beat_to_bar_beat(mv, onset_beat)$beat_in_bar,
           to_bar = onset_beat_to_bar_beat(mv, next_onset_beat)$bar, to_beat_in_bar = onset_beat_to_bar_beat(mv, next_onset_beat)$beat_in_bar)
  out(joins, sprintf("step7e_%s_joins_by_voice.csv", mv))
  hv <- hands_vmap_7e(vmap)
  hj <- map2_dfr(pl$performer, pl$organ, function(p, o) voice_joins_7e(notes, na, hv, p, o, mv, -10, 1e6) %>% mutate(performer = p, organ = o)) %>%
    mutate(bar = onset_beat_to_bar_beat(mv, onset_beat)$bar, beat_in_bar = onset_beat_to_bar_beat(mv, onset_beat)$beat_in_bar,
           to_bar = onset_beat_to_bar_beat(mv, next_onset_beat)$bar, to_beat_in_bar = onset_beat_to_bar_beat(mv, next_onset_beat)$beat_in_bar)
  out(hj, sprintf("step7e_%s_joins_hands.csv", mv))
  out(bl %>% left_join(ps, by = c("performer", "organ")) %>% select(performer, organ, onset_beat, bar, beat_in_bar, beat_length_sec, span_beats, median_beat_sec, mean_beat_sec), sprintf("step7e_%s_beats.csv", mv))
  # every note with its voice, captured timing, and hold share (played duration / written at basic pace)
  nv <- notes %>% filter(movement == mv) %>% inner_join(vmap, by = c("onset_beat", "pitch_score")) %>% left_join(ps, by = c("performer", "organ")) %>%
    mutate(bar = onset_beat_to_bar_beat(mv, onset_beat)$bar, beat_in_bar = onset_beat_to_bar_beat(mv, onset_beat)$beat_in_bar,
           hold_share = duration_sec / (duration_beat * median_beat_sec)) %>%
    select(performer, organ, onset_beat, bar, beat_in_bar, pitch_score, score_voice, onset_sec, offset_sec, duration_beat, hold_share)
  out(nv, sprintf("step7e_%s_notes_by_voice.csv", mv))
  out(map2_dfr(pl$performer, pl$organ, function(p, o) pedal_lead_7e(notes, vmap, p, o, mv, -10, 1e6) %>% mutate(performer = p, organ = o)), sprintf("step7e_%s_pedal_leads.csv", mv))
  if (mv == "MI") {
    # silences before bar lines / named onsets, beyond written rest
    pts <- c("72/1","73/1","74/1","75/1","118/1","119/1","120/1","120/3","121/1","122/1","123/1","124/1","125/1")
    sil <- map2_dfr(pl$performer, pl$organ, function(p, o) {
      tibble(point = pts) %>% mutate(det = map(point, function(pt) { s <- as.numeric(strsplit(pt, "/")[[1]])
        local_beat_detail_7e(bl, p, o, bar_beat_to_onset_beat(mv, s[1], s[2])) }),
        local_beat_sec = map_dbl(det, "local_beat_sec"),
        local_beat_n_spans = map_int(det, "local_beat_n_spans"),
        local_beat_window = map_int(det, "local_beat_window"),
        silence_before = map2_dbl(point, local_beat_sec, function(pt, lb) { s <- as.numeric(strsplit(pt, "/")[[1]])
          silence_before_beyond_written_7e(notes, na, p, o, mv, s[1], s[2], lb) }), performer = p, organ = o) %>%
        select(-det) })
    out(sil, "step7e_MI_silences.csv")
    # chord holds (onsets with >= 3 pitches), for 'among his longest holds'
    ch <- notes %>% filter(movement == mv) %>% group_by(performer, organ, onset_beat) %>%
      summarise(n_p = n_distinct(pitch_score), hold_sec = release_of_7e(offset_sec) - min(onset_sec), .groups = "drop") %>%
      filter(n_p >= 3, hold_sec < MAX_PLAUSIBLE_HOLD_SEC)
    out(ch, "step7e_MI_chord_holds.csv")
  }
  cat(mv, ": joins", nrow(joins), "notes", nrow(nv), "\n")
}
