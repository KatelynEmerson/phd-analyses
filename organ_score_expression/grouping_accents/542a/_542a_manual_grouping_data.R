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
library(tidyverse)

# Manual, voice-separated grouping accents for BWV 542a.
#
# These helpers build a score-layer table from a Q-organ score template
# (first Q take-1 performance alphabetically, currently 01). Grouping
# selection (voice, track, explicit partids) runs on Q only. The E template
# is that organ's own ID grid; Q groupings are copied onto it by written
# onset and pitch (`score_542a_e_groupings_from_q()`). Do not reuse Q IDs
# on E. A missing 01 alignment does not drop a note: track is filled
# from other take-1 performances of the same organ. Selected score
# coordinates are then joined to all take-1 E/Q performances.
# The manual voice labels are authoritative; automatic selection is only used
# for passages whose line can be followed unambiguously from the supplied
# start/end locations and pitches.

source("grouping_accents/_grouping_accents_helpers.R")

manual_542a_piece <- "542a"
manual_542a_excerpt <- "manual"
manual_542a_beats_per_bar <- 4
manual_542a_organs <- c("E", "Q")
manual_542a_takes <- "take1"

manual_542a_pitch_classes <- c(
  C = 0, "C#" = 1, Db = 1, D = 2, "D#" = 3, Eb = 3,
  E = 4, "E#" = 5, F = 5, "F#" = 6, Gb = 6, G = 7,
  "G#" = 8, Ab = 8, A = 9, "A#" = 10, Bb = 10, B = 11
)

manual_542a_note_names <- c(
  "C", "C#", "D", "Eb", "E", "F",
  "F#", "G", "Ab", "A", "Bb", "B"
)

manual_542a_score_beat <- function(bar, beat) {
  (bar - 1) * manual_542a_beats_per_bar + (beat - 1)
}

manual_542a_bar_from_beat <- function(onset_beat) {
  floor(onset_beat / manual_542a_beats_per_bar) + 1
}

manual_542a_beat_in_bar <- function(onset_beat) {
  onset_beat %% manual_542a_beats_per_bar + 1
}

manual_542a_pitch_class <- function(pitch_name) {
  if (is.na(pitch_name) || !nzchar(pitch_name)) {
    return(NA_integer_)
  }
  unname(manual_542a_pitch_classes[[pitch_name]])
}

manual_542a_pitch_name <- function(pitch_score) {
  paste0(
    manual_542a_note_names[(as.integer(round(pitch_score)) %% 12) + 1],
    floor(as.integer(round(pitch_score)) / 12) - 1
  )
}

manual_542a_duration_grid <- function(duration_beat) {
  if_else(is.finite(duration_beat), round(duration_beat * 16) / 16, NA_real_)
}

manual_542a_duration_label <- function(duration_grid) {
  case_when(
    !is.finite(duration_grid) ~ NA_character_,
    near(duration_grid, 0.0625) ~ "hemidemisemiquaver",
    near(duration_grid, 0.125) ~ "demisemiquaver",
    near(duration_grid, 0.1875) ~ "dotted_demisemiquaver",
    near(duration_grid, 0.25) ~ "semiquaver",
    near(duration_grid, 0.375) ~ "dotted_semiquaver",
    near(duration_grid, 0.5) ~ "quaver",
    near(duration_grid, 0.75) ~ "dotted_quaver",
    near(duration_grid, 1) ~ "crotchet",
    near(duration_grid, 1.5) ~ "dotted_crotchet",
    near(duration_grid, 2) ~ "minim",
    near(duration_grid, 3) ~ "dotted_minim",
    near(duration_grid, 4) ~ "semibreve",
    TRUE ~ paste0("grid_", format(duration_grid, scientific = FALSE, trim = TRUE))
  )
}

manual_542a_output <- function(category, filename) {
  grouping_accents_output(manual_542a_piece, manual_542a_excerpt, category, filename)
}

manual_542a_kth_overrides <- function() {
  grouping_accents_empty_kth_overrides()
}

manual_542a_rank_for_voice <- function(voice) {
  case_when(
    voice %in% c("Soprano", "top voice") ~ "highest",
    voice == "Alto" ~ "second_highest",
    voice == "Lower alto" ~ "second_lowest",
    voice == "Tenor" ~ "lowest",
    voice == "Pedal" ~ "lowest",
    TRUE ~ "highest"
  )
}

manual_542a_group_definitions <- function() {
  tribble(
    ~group_id, ~section, ~voice, ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~start_pitch, ~end_pitch, ~expected_fast_notes, ~fast_unit, ~explicit_partids, ~annotation_note,
    "chain_01", "chain", "Soprano", 1, 2.81364, 1, 3, "F#", "Eb", 3, "hemidemisemiquaver", NA_character_, "Corrected score spelling resolves to F#-G-A to Eb.",
    "chain_02", "chain", "Soprano", 1, 4.81364, 2, 1, "C", "B", 3, "hemidemisemiquaver", NA_character_, NA_character_,
    "chain_03", "chain", "Soprano", 2, 1.5, 2, 3, "G", "F", 12, "semiquaver", NA_character_, "Start pitch corrected from B to G.",
    "chain_04", "chain", "Soprano", 2, 3.5, 3, 1, "Eb", "G", 12, "semiquaver", NA_character_, NA_character_,
    "chain_05", "chain", "Soprano", 3, 1.5, 3, 2.25, "F#", "C", 6, "semiquaver", NA_character_, NA_character_,
    "chain_06a", "chain", "Soprano", 3, 2.62727, 8, 1.5, "Bb", "A", 151, "demisemiquaver", NA_character_, "Long run endpoint at bar 8 beat 1.5.",
    "chain_06b", "chain", "Soprano", 3, 2.62727, 9, 1, "Bb", "D", 179, "demisemiquaver", NA_character_, "Long run endpoint passed down to D at bar 9 beat 1. Bar 8 beat 1.5 A n237 is kept as a fast note, as if it were a demisemiquaver.",
    "chain_07", "chain", "Soprano", 14, 2.62727, 14, 4, "A", NA_character_, 11, "demisemiquaver", "n410 n411 n412 n413 n414 n415 n416 n417 n418 n419 n420 n426", "Start corrected to first A after rest, bar 14 beat 2.62727.",
    "chain_08", "chain", "Soprano", 16, 2.125, 16, 2.75, "F", NA_character_, 5, "demisemiquaver", NA_character_, NA_character_,
    "chain_09", "chain", "Soprano", 16, 3, 16, 3.75, NA_character_, NA_character_, 6, "demisemiquaver", NA_character_, NA_character_,
    "chain_10", "chain", "Soprano", 16, 4, 16, 4.75, NA_character_, NA_character_, 6, "demisemiquaver", NA_character_, NA_character_,
    "chain_11", "chain", "Soprano", 18, 2.5, 18, 3, NA_character_, NA_character_, 4, "demisemiquaver", NA_character_, NA_character_,
    "chain_12", "chain", "Soprano", 18, 4.5, 19, 1, NA_character_, NA_character_, 4, "demisemiquaver", NA_character_, NA_character_,
    "chain_13", "chain", "Alto", 19, 2.125, 19, 2.5, NA_character_, NA_character_, 3, "demisemiquaver", NA_character_, NA_character_,
    "chain_14", "chain", "Soprano", 19, 2.625, 19, 3, NA_character_, NA_character_, 3, "demisemiquaver", NA_character_, NA_character_,
    "chain_15", "chain", "Alto", 19, 3.125, 19, 3.5, NA_character_, NA_character_, 3, "demisemiquaver", NA_character_, NA_character_,
    "chain_16", "chain", "Alto", 19, 3.625, 19, 4, NA_character_, NA_character_, 3, "demisemiquaver", NA_character_, NA_character_,
    "chain_17", "chain", "Tenor", 21, 1.25, 21, 1.75, NA_character_, NA_character_, 4, "demisemiquaver", NA_character_, NA_character_,
    "chain_18", "chain", "Lower alto", 23, 2.25, 23, 3, NA_character_, NA_character_, 3, "semiquaver", NA_character_, NA_character_,
    "chain_19", "chain", "Soprano", 24, 2.25, 24, 4.5, NA_character_, "D", 18, "demisemiquaver", "n651 n652 n653 n654 n655 n656 n657 n658 n659 n660 n661 n662 n663 n664 n665 n666 n667 n668 n669", "All notes through D5 at beat 4.375 are demisemiquavers; C n661 and F# n662 MIDI was a dotted 32nd + 64th and has been corrected to even 32nds. Semiquaver high D n669 at beat 4.5 is the terminator.",
    "chain_20", "chain", "Tenor", 36, 1.25, 36, 1.75, NA_character_, NA_character_, 4, "demisemiquaver", NA_character_, NA_character_,
    "chain_21", "chain", "Tenor", 38, 4.25, 39, 1, NA_character_, NA_character_, 3, "semiquaver", "n1006 n1008 n1009 n1011", "No D at bar 39 beat 1 in notes.csv; user confirmed concurrent pedal low B n1011 as endpoint.",
    "chain_22", "chain", "Soprano", 39, 1.25, 39, 3, NA_character_, NA_character_, 7, "semiquaver", NA_character_, NA_character_,
    "chain_23", "chain", "Alto", 39, 3.25, 40, 1, NA_character_, NA_character_, 7, "semiquaver", NA_character_, NA_character_,
    "chain_24", "chain", "Tenor", 40, 1.25, 40, 3, NA_character_, "G", 7, "semiquaver", "n1036 n1038 n1040 n1042 n1045 n1047 n1050 n1060", "Endpoint is dotted-crotchet G n1060 at bar 40 beat 3.",
    "chain_25", "chain", "Alto", 40, 2.25, 40, 3, "C", "G", 3, "semiquaver", "n1046 n1048 n1051 n1053", "Second-highest path C-Bb-A-G.",
    "chain_26", "chain", "Soprano", 40, 3.25, 41, 1, NA_character_, "F#", 7, "semiquaver", "n1054 n1055 n1057 n1058 n1062 n1063 n1066 n1069", "Endpoint corrected to F# at bar 41 beat 1.",
    "chain_27", "chain", "Tenor", 41, 1.25, 41, 3, NA_character_, "G", 7, "semiquaver", "n1068 n1070 n1072 n1074 n1075 n1077 n1079 n1085", "Endpoint corrected to G at beat 3.",
    "chain_28", "chain", "Soprano", 41, 3.625, 42, 1.25, "D", "Eb", 13, "demisemiquaver", "n1083 n1084 n1087 n1088 n1089 n1090 n1091 n1092 n1093 n1094 n1097 n1098 n1099 n1102", "Manual path D-C-B-C-Bb-Ab-G-Ab-C-Bb-Ab-G-F# to Eb.",
    "chain_29", "chain", "Soprano", 42, 1.75, 42, 2.875, NA_character_, NA_character_, 9, "demisemiquaver", NA_character_, NA_character_,
    "chain_30", "chain", "Soprano", 42, 3.625, 42, 4.875, NA_character_, NA_character_, 10, "demisemiquaver", NA_character_, NA_character_,
    "chain_31", "chain", "Soprano", 43, 3.125, 43, 3.75, NA_character_, "A", 5, "demisemiquaver", "n1161 n1162 n1164 n1165 n1167 n1169", "Endpoint corrected to A.",
    "chain_32", "chain", "Tenor", 43, 3.5, 43, 4.5, "A", "C", 4, "semiquaver", "n1166 n1168 n1170 n1171 n1176", "A starts; C ends at beat 4.5.",
    "chain_33", "chain", "Soprano", 45, 2.125, 45, 2.75, NA_character_, NA_character_, 5, "demisemiquaver", NA_character_, NA_character_,
    "chain_34", "chain", "Soprano", 45, 3, 45, 3.75, NA_character_, NA_character_, 6, "demisemiquaver", NA_character_, NA_character_,
    "chain_35", "chain", "Soprano", 45, 4, 45, 4.75, NA_character_, NA_character_, 6, "demisemiquaver", NA_character_, NA_character_,
    "chain_36", "chain", "Soprano", 46, 3.125, 46, 3.75, NA_character_, NA_character_, 5, "demisemiquaver", NA_character_, NA_character_,
    "chain_37", "chain", "Alto", 46, 4.125, 46, 4.75, NA_character_, NA_character_, 5, "demisemiquaver", NA_character_, NA_character_,
    "chain_38", "chain", "Soprano", 47, 1.125, 47, 1.75, NA_character_, NA_character_, 5, "demisemiquaver", NA_character_, NA_character_,
    "chain_39", "chain", "Soprano", 47, 2, 47, 4, "G", "G", 16, "demisemiquaver", "n1275 n1276 n1277 n1280 n1281 n1282 n1283 n1286 n1287 n1288 n1289 n1292 n1293 n1294 n1295 n1299 n1319", "Manual path G-Bb-A-G-A-C-Bb-A-Bb-G-A-Bb-C-D-E-F# to G.",
    "chain_40a", "chain", "Lower alto", 48, 1.25, 48, 2, NA_character_, NA_character_, 3, "semiquaver", "n1308 n1310 n1312 n1317", "User confirmed lower alto is the higher path.",
    "chain_40b", "chain", "Tenor", 48, 1.25, 48, 2, NA_character_, NA_character_, 3, "semiquaver", "n1307 n1309 n1311 n1315", "User confirmed tenor is the lower path.",
    "chain_41", "chain", "Pedal", 48, 2.25, 48, 4, NA_character_, NA_character_, 7, "semiquaver", NA_character_, NA_character_,
    "trill_01", "trill", "Soprano", 1, 1.62727, 1, 2.5, "Bb", NA_character_, 7, "demisemiquaver", NA_character_, "Going to trill.",
    "trill_02", "trill", "Soprano", 1, 3.62727, 1, 4.5, "F", NA_character_, 7, "demisemiquaver", NA_character_, "Going to trill.",
    "trill_03", "trill", "Soprano", 15, 2.12727, 15, 2.5, "B", NA_character_, 3, "demisemiquaver", NA_character_, "Going to trill.",
    "trill_04", "trill", "Soprano", 15, 3, 15, 3.5, "D", NA_character_, 4, "demisemiquaver", NA_character_, "Going to trill.",
    "trill_05", "trill", "Soprano", 44, 2.12727, 44, 2.5, "E", NA_character_, 3, "demisemiquaver", NA_character_, "Going to trill.",
    "trill_06", "trill", "Soprano", 44, 3, 44, 3.5, "Bb", NA_character_, 4, "demisemiquaver", "n1193 n1194 n1195 n1196 n1197", "Start pitch corrected to Bb; going to trill.",
    "struct_09_s_01", "structured_9", "Soprano", 9, 2.5, 9, 3.5, "F", "D", 4, "semiquaver", NA_character_, "Endpoint corrected to beat 3.5.",
    "struct_09_s_02", "structured_9", "Soprano", 10, 1.5, 10, 2.5, "C", "Eb", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_s_03", "structured_9", "Soprano", 11, 2.5, 11, 3.5, "G", "E", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_s_04", "structured_9", "Soprano", 12, 1.5, 12, 2.5, "D", "F", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_s_05", "structured_9", "Soprano", 12, 3.5, 12, 4.5, "E", "D", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_s_06", "structured_9", "Soprano", 13, 1.25, 13, 2, "B", "A", 3, "semiquaver", NA_character_, NA_character_,
    "struct_09_s_07", "structured_9", "Soprano", 13, 4.25, 14, 1, "F", "D", 3, "semiquaver", NA_character_, NA_character_,
    "struct_09_a_01", "structured_9", "Alto", 10, 3.5, 10, 4.5, "C", "A", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_a_02", "structured_9", "Alto", 11, 3.5, 11, 4.5, "G", "E", 4, "semiquaver", NA_character_, "Start pitch corrected from B to G.",
    "struct_09_a_03", "structured_9", "Alto", 13, 2.25, 13, 4, "G", "B", 7, "semiquaver", NA_character_, NA_character_,
    "struct_09_t_01", "structured_9", "Tenor", 9, 3.5, 9, 4.5, "F", "D", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_t_02", "structured_9", "Tenor", 10, 2.5, 10, 3.5, "C", "A", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_t_03", "structured_9", "Tenor", 11, 1.5, 11, 2.5, "G", "Bb", 4, "semiquaver", NA_character_, NA_character_,
    "struct_09_t_04", "structured_9", "Tenor", 12, 1.5, 12, 3.25, "F", "F", 8, "semiquaver", NA_character_, "Eight tenor semis F-E-F-G-A-F-D-F. No G3 at 12:3.5 on E or Q; Q G4 n384 (2.75 beats) is not the terminator. Keep the run without terminator metrics; do not continue into struct_09_t_05.",
    "struct_09_t_05", "structured_9", "Tenor", 12, 4.25, 13, 1, "A", "E", 3, "semiquaver", NA_character_, NA_character_,
    "struct_09_t_06", "structured_9", "Tenor", 13, 1.5, 13, 4, "A", "G#", 10, "semiquaver", NA_character_, "Expected fast notes corrected from 11 to 10; MIDI ends on Ab3 n402 (G#). Analyse D n401 as a semiquaver; MIDI duration is overlap-inflated.",
    "struct_09_p_01", "structured_9", "Pedal", 9, 3.5, 12, 3, "B", "Bb", 23, "quaver", NA_character_, "All notes until the last Bb minim are composed quavers; G n298 at 10/1.5 score duration corrected from dotted crotchet to quaver.",
    "struct_25_s_01", "structured_25", "Soprano", 25, 3.5, 25, 4.5, "Bb", "G", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_s_02", "structured_25", "Soprano", 27, 3.5, 27, 4.5, "C", "A", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_s_03", "structured_25", "Soprano", 28, 2.25, 28, 3, "A", "Eb", 3, "semiquaver", NA_character_, NA_character_,
    "struct_25_s_04", "structured_25", "Soprano", 29, 1.5, 29, 2.5, "D", "D", 4, "semiquaver", NA_character_, "First four notes are composed semiquavers; Bb n812 MIDI duration is inflated by lower-voice overlap.",
    "struct_25_s_05", "structured_25", "Soprano", 30, 2.25, 30, 4, "C", "C#", 7, "semiquaver", NA_character_, NA_character_,
    "struct_25_a_01", "structured_25", "Alto", 26, 2.5, 26, 3.5, "F", "D", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_a_02", "structured_25", "Alto", 27, 1.5, 27, 3.5, "C", "A", 8, "semiquaver", "n735 n738 n740 n744 n745 n748 n749 n752 n765", "Start corrected to beat 1.5; user confirmed the higher C below the Eb.",
    "struct_25_a_03", "structured_25", "Alto", 28, 1.5, 28, 2.5, "D", "Bb", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_a_04", "structured_25", "Alto", 28, 4.25, 29, 1, "Bb", "F#", 3, "semiquaver", "n789 n790 n792 n796", "Manual path Bb-A-G-F#; contour_auto had taken tenor Bb3-C4 then G-F#.",
    "struct_25_a_05", "structured_25", "Alto", 29, 3.5, 29, 4.5, "A", "G", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_a_06", "structured_25", "Alto", 30, 1.25, 30, 2, "E", "D", 3, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_01", "structured_25", "Tenor", 25, 2.5, 25, 3.5, "Bb", "G", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_02", "structured_25", "Tenor", 26, 3.5, 26, 4.5, "F", "D", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_03", "structured_25", "Tenor", 28, 3.5, 28, 4.5, "Eb", "C", 4, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_04", "structured_25", "Tenor", 29, 2.25, 29, 3.5, "C", "C", 5, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_05", "structured_25", "Tenor", 29, 4.25, 30, 1, "D", "A", 3, "semiquaver", NA_character_, NA_character_,
    "struct_25_t_06", "structured_25", "Tenor", 30, 1.5, 30, 2.25, "D", "A", 3, "semiquaver", NA_character_, "Ends before struct_25_t_07 at beat 2.5 (G3 n834).",
    "struct_25_t_07", "structured_25", "Tenor", 30, 2.5, 30, 4, "G", "E", 4, "semiquaver", "n834 n839 n841 n843 n851", "Tenor line G3-A3-Bb3-G3-E4; E4 crotchet at beat 4.",
    "struct_25_t_08", "structured_25", "Tenor", 30, 4.25, 31, 1, "G", "A", 3, "semiquaver", NA_character_, NA_character_,
    "struct_25_p_01", "structured_25", "Pedal", 25, 3.5, 29, 3, "E", "Eb", 31, "quaver", NA_character_, NA_character_,
    "pedal_context_01", "pedal_context", "Pedal", 38, 4, 40, 3, "E#", "Eb", NA_real_, "quaver", NA_character_, "Pedal under florid bits. Eb n1034 at 39/4 MIDI duration was 1.25 and overlapped the next pedal C and D; corrected to a quaver releasing at 39/4.5. Final Eb at 40/3 remains a dotted crotchet.",
    "pedal_context_02", "pedal_context", "Pedal", 42, 2.5, 43, 3, "Bb", "D", NA_real_, "quaver", NA_character_, "Pedal under florid bits.",
    "pedal_context_03", "pedal_context", "Pedal", 46, 1.5, 48, 1, "D", "C#", NA_real_, "quaver", NA_character_, "Pedal under florid bits.",
    "pedal_context_04", "pedal_context", "Pedal", 31, 2, 35, 1, "D", "Bb", 31, "quaver", "n860 n861 n864 n865 n867 n868 n871 n872 n875 n876 n879 n880 n883 n884 n887 n888 n891 n893 n9109 n897 n899 n900 n904 n905 n907 n908 n912 n913 n915 n916 n920", "Pedal comparison passage. Bar 33 beat 3: pedal quaver F#3 is the restored row n9109 (track 0); the manual crotchet F#3 n896 (n895 on some performances) is Tenor.",
    "unusual_01", "unusual", "Tenor", 17, 3.5, 17, 4.5, "D", "C", 4, "demisemiquaver", "n496 n498 n500 n501 n504", "Middle D n496 to middle C n504; endpoint is perceptual rather than a long duration.",
    "chain_q_p_17", "chain", "Pedal", 17, 1.5, 17, 4, "A", "Eb", 5, "quaver", "n480 n485 n489 n493 n497 n506", "Quaver pedal chain A-Bb-F#-G-D-Eb; last Eb is a crotchet.",
    "chain_q_s_41", "chain", "Soprano", 41, 1, 41, 2.5, "F#", "Bb", 3, "quaver", "n1069 n1073 n1076 n1081", "Listed bar 41 beat 1-25; taken as 1-2.5 F#-A-G-Bb.",
    "chain_q_a_42", "chain", "Alto", 42, 4.5, 43, 3, "G", "D", 5, "quaver", "n1140 n1144 n1147 n1152 n1159 n1173", "Inner-voice quavers G-A-F#-D-E-D.",
    "short_a_09", "short", "Alto", 9, 4.5, 10, 1, "G", "F", 2, "semiquaver", "n278 n281 n285", "Listed beat 4.5-beat 1; taken as 9:4.5-10:1.",
    "short_t_10a", "short", "Tenor", 10, 1, 10, 1.5, "G", "C", 2, "semiquaver", "n282 n284 n293", NA_character_,
    "short_a_10", "short", "Alto", 10, 1.5, 10, 2, "Eb", "Eb", 2, "semiquaver", "n287 n289 n294", "Listed E-D-E; score is Eb-D-Eb.",
    "short_s_10", "short", "Soprano", 10, 4.5, 11, 1, "D", "C", 2, "semiquaver", "n310 n313 n318", NA_character_,
    "short_a_11", "short", "Alto", 11, 1, 11, 1.5, "D", "G", 2, "semiquaver", "n314 n317 n327", NA_character_,
    "short_s_11", "short", "Soprano", 11, 1.5, 11, 2, "Bb", "Bb", 2, "semiquaver", "n320 n323 n328", NA_character_,
    "short_a_12", "short", "Alto", 12, 1, 12, 1.5, "A", "D", 2, "semiquaver", "n345 n348 n354", NA_character_,
    "short_a_17", "short", "Alto", 17, 2, 17, 4, "G", "G", 4, "quaver", "n487 n491 n495 n499 n508", "G-A-G-F#-G; last G is a crotchet.",
    "short_s_20a", "short", "Soprano", 20, 2.25, 20, 2.5, "D", "F#", 2, "demisemiquaver", "n563 n564 n565", NA_character_,
    "short_s_20b", "short", "Soprano", 20, 2.75, 20, 3, "F#", "A", 2, "demisemiquaver", "n566 n567 n568", NA_character_,
    "short_s_20c", "short", "Soprano", 20, 3.25, 20, 3.5, "A", "C", 2, "demisemiquaver", "n569 n570 n571", "Listed A-B-C; score is A-Bb-C.",
    "short_s_20d", "short", "Soprano", 20, 3.75, 20, 4, "C", "Eb", 2, "demisemiquaver", "n572 n573 n574", NA_character_,
    "short_s_20e", "short", "Soprano", 20, 4, 20, 4.5, "Eb", "C", 2, "semiquaver", "n574 n575 n578", "Eb at 4, D at 4.25, C at 4.5.",
    "short_s_20f", "short", "Soprano", 20, 4.5, 21, 1, "Eb", "Eb", 2, "semiquaver", "n576 n579 n586", "Listed 4.45; taken as 4.5 Eb-D-Eb.",
    "short_t_22", "short", "Tenor", 22, 2.75, 22, 3, "Eb", "D", 2, "demisemiquaver", "n604 n606 n607", NA_character_,
    "short_s_22", "short", "Soprano", 22, 3.5, 22, 4, "Gb", "Gb", 2, "semiquaver", "n612 n617 n622", "Listed Gb-F-Gb; MIDI F#-F-F#.",
    "short_a_23", "short", "Alto", 23, 1.5, 23, 2, "Db", "B", 2, "semiquaver", "n623 n626 n632", "Listed Db-C-B; MIDI C#-C-B.",
    "short_s_24", "short", "Soprano", 24, 4.5, 25, 1, "D", "F#", 2, "semiquaver", "n669 n674 n676", NA_character_,
    "short_a_25", "short", "Alto", 25, 4.5, 26, 1, "C", "Bb", 2, "semiquaver", "n694 n696 n701", NA_character_,
    "short_s_26a", "short", "Soprano", 26, 1, 26, 1.5, "C", "F", 2, "semiquaver", "n698 n702 n709", NA_character_,
    "short_a_26", "short", "Alto", 26, 1.5, 26, 2, "Ab", "Ab", 2, "semiquaver", "n704 n707 n711", NA_character_,
    "short_t_26", "short", "Tenor", 26, 1.5, 26, 2, "F", "F", 2, "semiquaver", "n703 n706 n708", NA_character_,
    "short_s_26b", "short", "Soprano", 26, 4.5, 27, 1, "G", "F", 2, "semiquaver", "n726 n729 n734", NA_character_,
    "short_t_27a", "short", "Tenor", 27, 1, 27, 1.5, "G", "C", 2, "semiquaver", "n730 n732 n743", "Listed beat 1.1-5; taken as 1-1.5 G-B-C.",
    "short_s_27", "short", "Soprano", 27, 1.5, 27, 2, "Eb", "Eb", 2, "semiquaver", "n736 n739 n741", NA_character_,
    "short_t_27b", "short", "Tenor", 27, 4.5, 28, 1, "D", "D", 2, "semiquaver", "n760 n762 n780", NA_character_,
    "short_a_29", "short", "Alto", 29, 1.5, 29, 2, "G", "Bb", 2, "semiquaver", "n799 n802 n812", NA_character_,
    "short_t_35", "short", "Tenor", 35, 4, 36, 1, "E", "G", 2, "quaver", "n934 n936 n944", NA_character_,
    "short_a_37", "short", "Alto", 37, 2.5, 37, 3, "A", "C", 2, "semiquaver", "n969 n965 n967", "A3-C4 ending on pedal C3 at 37:3 (listed D#; no D# in score or performances).",
    "short_s_37", "short", "Soprano", 37, 3.5, 37, 4, "E", "E", 2, "semiquaver", "n974 n978 n985", "Listed E-D#-E; MIDI E-Eb-E.",
    "short_s_38", "short", "Soprano", 38, 3.5, 38, 4, "E", "G#", 2, "semiquaver", "n999 n1003 n1010", "Listed E-F#-G#; MIDI E-F#-Ab.",
    "short_a_41", "short", "Alto", 41, 4.5, 42, 1.5, "Eb", "A", 2, "quaver", "n1096 n1101 n1106", NA_character_,
    "short_a_42", "short", "Alto", 42, 2.5, 42, 3.5, "D", "E", 2, "quaver", "n1117 n1122 n1128", "Listed 2.5-3.5 D-C#-E.",
    "short_t_43", "short", "Tenor", 43, 2.5, 43, 3, "G", "Bb", 2, "semiquaver", "n1155 n1158 n1163", NA_character_,
    "short_s_43", "short", "Soprano", 43, 1.25, 43, 1.5, "C", "C", 2, "demisemiquaver", "n1142 n1145 n1148", NA_character_,
    "short_t_46", "short", "Tenor", 46, 1.5, 46, 3, "F", "Eb", 3, "quaver", "n1235 n1239 n1243 n1250", NA_character_,
    "short_a_46", "short", "Alto", 46, 2, 46, 3, "Eb", "Eb", 2, "quaver", "n1241 n1245 n1252", NA_character_,
    "short_t_47", "short", "Tenor", 47, 2.5, 47, 3.5, "A", "A", 2, "quaver", "n1285 n1290 n1297", "n1290 is the manual G3; the pedal G3 is the restored row n9111. User confirmed keep the manual (same duration as the tenor As).",
    "short_a_47", "short", "Alto", 47, 4.5, 48, 1, "Eb", "E", 2, "semiquaver", "n1302 n1305 n1318", "Highest line Eb5-D5-E5; lower manuals are G-F-E.",
    "short_s_15a", "short", "Soprano", 15, 2.875, 15, 3, "A#", "D", 2, "hemidemisemiquaver", "n438 n439 n440", "Listed 2.75; MIDI 2.875 Bb-B-D (A#=Bb). Overlaps trill_04 start.",
    "short_s_15b", "short", "Soprano", 15, 3.875, 15, 4, "A#", "Ab", 2, "hemidemisemiquaver", "n445 n446 n452", "Bb-B-Ab5 (A#=Bb).",
    "short_s_44a", "short", "Soprano", 44, 2.875, 44, 3, "D#", "Bb", 2, "hemidemisemiquaver", "n1191 n1192 n1193", "Listed 2.75; MIDI 2.875 Eb-E-Bb. Overlaps trill_06 start.",
    "short_s_44b", "short", "Soprano", 44, 3.875, 44, 4, "D#", "Db", 2, "hemidemisemiquaver", "n1198 n1199 n1205", "Eb-E-C#5 (D#=Eb).",
    "cadence_09", "cadence", "mixed", 8, 4, 9, 1.5, "G", "F#", 9, "demisemiquaver", "n250 n251 n252 n253 n254 n255 n256 n257 n262 n265", "Bar 8 beat 4 G-Bb-A-G-C#-E-D-C# (demisemiquavers in MIDI) then tenor D to soprano F#.",
    "cadence_13", "cadence", "mixed", 13, 4, 14, 1.5, "B", "C#", 5, "semiquaver", "n403 n399 n400 n404 n405 n409", "Tenor B then soprano F-E-D-D-C#.",
    "cadence_14", "cadence", "mixed", 14, 4, 15, 1.5, "E", "D", 3, "crotchet", "n426 n425 n427 n433", "Soprano E-C#, pedal D, soprano D.",
    "cadence_15", "cadence", "mixed", 15, 4, 16, 1.5, "Ab", "G", 3, "crotchet", "n452 n451 n453 n458", "Soprano Ab-F, pedal Eb (tenor G3 n454 fallback at 16/1), soprano G.",
    "cadence_19", "cadence", "mixed", 19, 4, 20, 1.5, "E", "F#", 2, "quaver", "n554 n559 n562", "E5, G4 at 19/4.5, F#4 at 20/1.5 (no attack at 20/1); fallback D4 n561 or A3 n560 at 20/1.5.",
    "cadence_23", "cadence", "mixed", 23, 4, 24, 1.5, "G", "F", 3, "crotchet", "n645 n644 n646 n650", "Soprano G, alto C#/Db at 23:4.5, pedal Ab, soprano F.",
    "cadence_24", "cadence", "mixed", 24, 4.5, 25, 1.5, "D", "G", 3, "semiquaver", "n669 n674 n676 n681", "Soprano D-F#-F#-G; first three overlap short_s_24.",
    "cadence_37", "cadence", "mixed", 37, 4, 38, 1.5, "E", "D", 3, "crotchet", "n985 n982 n986 n991", "Soprano E, tenor C#, pedal D (tenor F#3 n987 fallback at 38/1), soprano D.",
    "cadence_43", "cadence", "mixed", 43, 4, 44, 1.5, "G", "E", 5, "quaver", "n1172 n1176 n1177 n1178 n1181 n1185", "Manual G4-C4-Eb4-G4-F4-E4: quaver at 43/4 and 43/4.5, semiquaver 43/4.75, demisemiquaver 43/4.875, quavers 44/1 and 44/1.5.",
    "cadence_44", "cadence", "mixed", 44, 4, 45, 1.5, "Db", "C", 3, "crotchet", "n1205 n1200 n1206 n1211", "Soprano Db/C#, pedal G, pedal C, soprano C."
  ) %>%
    mutate(
      start_onset_beat = manual_542a_score_beat(start_bar, start_beat),
      end_onset_beat = manual_542a_score_beat(end_bar, end_beat),
      expected_total_notes = case_when(
        group_id == "struct_09_t_04" ~ expected_fast_notes,
        is.na(expected_fast_notes) ~ NA_real_,
        section == "pedal_context" ~ expected_fast_notes,
        TRUE ~ expected_fast_notes + 1
      ),
      selection_rank = manual_542a_rank_for_voice(voice)
    ) %>%
    grouping_accents_attach_kth_overrides(manual_542a_kth_overrides())
}

manual_542a_syncopation_notes <- function() {
  tribble(
    ~syncopation_id, ~bar, ~beat, ~pitch, ~voice, ~explicit_template_partid, ~annotation_note,
    "sync_01", 3, 2.25, "C", "Soprano", NA_character_, "Top C.",
    "sync_02", 8, 1.5, "A", "Soprano", NA_character_, "Top A; overlaps chain_06a endpoint.",
    "sync_03", 16, 2.75, "B", "Soprano", NA_character_, NA_character_,
    "sync_04", 16, 3.75, "G", "Soprano", NA_character_, NA_character_,
    "sync_05", 16, 4.75, "Eb", "Soprano", NA_character_, NA_character_,
    "sync_06", 17, 1.25, "F#", "Soprano", NA_character_, NA_character_,
    "sync_07", 17, 1.5, "Eb", "Soprano", NA_character_, NA_character_,
    "sync_08", 17, 1.75, "F#", "Soprano", "n482", "Sustained F#4 attack at beat 1.25.",
    "sync_09", 18, 3.25, "Eb", "Soprano", NA_character_, NA_character_,
    "sync_10", 19, 1.25, "D", "Soprano", NA_character_, NA_character_,
    "sync_11", 19, 4.5, "G", "Soprano", NA_character_, NA_character_,
    "sync_12", 20, 4.5, "Gb", "Soprano", NA_character_, NA_character_,
    "sync_13", 24, 4.5, "D", "Soprano", NA_character_, "High D (D6).",
    "sync_14", 29, 3.5, "C", "Soprano", NA_character_, "Top C.",
    "sync_15", 37, 2, "F#", "Soprano", NA_character_, "Top F#.",
    "sync_16", 38, 2, "F#", "Soprano", NA_character_, "High F#.",
    "sync_17", 41, 2.5, "Bb", "Soprano", NA_character_, "Top Bb.",
    "sync_18", 41, 3.25, "Eb", "Soprano", NA_character_, "Top Eb.",
    "sync_19", 42, 1.25, "Eb", "Soprano", NA_character_, "Top Eb.",
    "sync_20", 42, 4.875, "D", "Soprano", NA_character_, "High D.",
    "sync_21", 45, 2.75, "E", "Soprano", NA_character_, NA_character_,
    "sync_22", 45, 3.75, "C", "Alto", NA_character_, "Alto C demisemiquaver.",
    "sync_23", 45, 4.75, "Ab", "Soprano", NA_character_, NA_character_,
    "sync_24", 47, 1.25, "B", "Soprano", "n1267", "Template Bb4 demisemiquaver at beat 1.127.",
    "sync_25", 46, 1.5, "Ab", "Soprano", NA_character_, NA_character_,
    "sync_26", 47, 1.75, "F#", "Soprano", NA_character_, NA_character_,
    "sync_27", 46, 3.75, "B", "Soprano", NA_character_, NA_character_,
    "sync_28", 46, 4.75, "C", "Soprano", NA_character_, NA_character_
  ) %>%
    mutate(
      target_onset_beat = manual_542a_score_beat(bar, beat),
      selection_rank = manual_542a_rank_for_voice(voice)
    )
}

manual_542a_onset_tolerance <- function(beat) {
  frac <- beat %% 0.25
  if (
    near(frac, 0) ||
      near(frac, 0.25) ||
      near(frac, 0.5) ||
      near(frac, 0.75)
  ) {
    0.05
  } else {
    0.125
  }
}

manual_542a_select_syncopation_note <- function(score_template, sync_row) {
  explicit_partid <- sync_row$explicit_template_partid[[1]]
  if (!is.na(explicit_partid) && nzchar(explicit_partid)) {
    explicit_match <-
      score_template %>%
      filter(partid == explicit_partid) %>%
      manual_542a_track_filter(sync_row$voice[[1]])

    if (nrow(explicit_match) > 0) {
      return(explicit_match %>% slice(1L))
    }
  }

  tolerance <- manual_542a_onset_tolerance(sync_row$beat[[1]])
  onset <- sync_row$target_onset_beat[[1]]

  onset_candidates <-
    score_template %>%
    filter(abs(onset_beat - onset) <= tolerance) %>%
    manual_542a_track_filter(sync_row$voice[[1]]) %>%
    manual_542a_pitch_filter(sync_row$pitch[[1]])

  if (nrow(onset_candidates) > 0) {
    return(
      manual_542a_rank_candidates(
        onset_candidates,
        sync_row$selection_rank[[1]]
      )
    )
  }

  sounding_candidates <-
    score_template %>%
    manual_542a_track_filter(sync_row$voice[[1]]) %>%
    manual_542a_pitch_filter(sync_row$pitch[[1]]) %>%
    filter(
      onset_beat <= onset + tolerance,
      offset_beat >= onset - tolerance
    )

  if (nrow(sounding_candidates) == 0) {
    return(sounding_candidates)
  }

  manual_542a_rank_candidates(
    sounding_candidates,
    sync_row$selection_rank[[1]]
  )
}

score_542a_syncopation_events <- function(
  score_template = load_542a_score_template(),
  syncopations = manual_542a_syncopation_notes()
) {
  map_dfr(
    seq_len(nrow(syncopations)),
    function(i) {
      row <- syncopations[i, ]
      selected <- manual_542a_select_syncopation_note(score_template, row)

      if (nrow(selected) == 0) {
        return(
          tibble(
            syncopation_id = row$syncopation_id,
            bar = row$bar,
            beat = row$beat,
            pitch = row$pitch,
            voice = row$voice,
            target_onset_beat = row$target_onset_beat,
            annotation_note = row$annotation_note,
            template_partid = NA_character_,
            onset_beat = NA_real_,
            duration_beat = NA_real_,
            pitch_score = NA_real_,
            pitch_name = NA_character_,
            track = NA_real_,
            resolution_status = "not_found"
          )
        )
      }

      selected %>%
        transmute(
          syncopation_id = row$syncopation_id,
          bar = row$bar,
          beat = row$beat,
          pitch = row$pitch,
          voice = row$voice,
          target_onset_beat = row$target_onset_beat,
          annotation_note = row$annotation_note,
          template_partid = partid,
          onset_beat = onset_beat,
          duration_beat = duration_beat,
          pitch_score = pitch_score,
          pitch_name = pitch_name,
          track = track,
          resolution_status = "matched"
        )
    }
  )
}

load_542a_score_template <- function(notes_path = "input/notes.csv", organ = "Q") {
  organ <- match.arg(organ, c("Q", "E"))
  organ_code <- organ

  df_notes <-
    read_csv(
      notes_path,
      show_col_types = FALSE,
      col_select = c(
        onset_beat, duration_beat, onset_div, duration_div, pitch_score,
        partid, track, performance, performer, organ, piece, take
      )
    ) %>%
    filter(
      piece == manual_542a_piece,
      organ == organ_code,
      take %in% manual_542a_takes
    )

  template_performance <- sort(unique(df_notes$performance))[[1]]

  track_consensus <-
    df_notes %>%
    filter(is.finite(track)) %>%
    count(partid, track, name = "n_performances") %>%
    group_by(partid) %>%
    arrange(desc(n_performances), track, .by_group = TRUE) %>%
    slice(1L) %>%
    ungroup() %>%
    select(partid, consensus_track = track)

  base_template <-
    df_notes %>%
    filter(performance == template_performance) %>%
    distinct(partid, onset_beat, duration_beat, pitch_score, track, .keep_all = TRUE)

  # Superseded by n9109 since the 2026-11-17 restoration. 01 Q already
  # has the pedal quaver F#3 as n9109 (track 0). Do not copy a Q partid onto E.
  template_rows <- base_template
  # if (identical(organ_code, "Q")) {
  #   pedal_supplement <-
  #     df_notes %>%
  #     filter(
  #       partid == "n896",
  #       track == 0,
  #       pitch_score == 54,
  #       abs(onset_beat - manual_542a_score_beat(33, 3)) < 0.01
  #     ) %>%
  #     distinct(partid, onset_beat, duration_beat, pitch_score, track, .keep_all = TRUE) %>%
  #     anti_join(
  #       base_template,
  #       by = c("partid", "onset_beat", "duration_beat", "pitch_score", "track")
  #     )
  #   template_rows <- bind_rows(base_template, pedal_supplement)
  # }

  template_rows %>%
    left_join(track_consensus, by = "partid") %>%
    mutate(
      template_organ = organ_code,
      track_imputed = is.na(track) & !is.na(consensus_track),
      track = coalesce(track, consensus_track),
      offset_beat = onset_beat + duration_beat,
      bar_number = manual_542a_bar_from_beat(onset_beat),
      beat_number = manual_542a_beat_in_bar(onset_beat),
      offset_bar_number = manual_542a_bar_from_beat(offset_beat),
      offset_beat_number = manual_542a_beat_in_bar(offset_beat),
      duration_grid = manual_542a_duration_grid(duration_beat),
      duration_label = manual_542a_duration_label(duration_grid),
      pitch_name = manual_542a_pitch_name(pitch_score)
    ) %>%
    select(-consensus_track) %>%
    distinct(
      partid, onset_beat, duration_beat, pitch_score, track,
      .keep_all = TRUE
    ) %>%
    arrange(onset_beat, pitch_score, partid)
}

manual_542a_track_filter <- function(data, voice) {
  if (identical(voice, "Pedal")) {
    return(data %>% filter(!is.na(track), track == 0))
  }

  data %>% filter(is.na(track) | track != 0)
}

manual_542a_rank_candidates <- function(candidates, selection_rank) {
  arranged <- candidates %>% arrange(pitch_score, partid)

  if (selection_rank == "highest") {
    arranged <- candidates %>% arrange(desc(pitch_score), partid)
  } else if (selection_rank == "second_highest") {
    arranged <- candidates %>% arrange(desc(pitch_score), partid)
    return(arranged %>% slice(min(2L, n())))
  } else if (selection_rank == "second_lowest") {
    return(arranged %>% slice(min(2L, n())))
  } else if (selection_rank == "lowest") {
    arranged <- candidates %>% arrange(pitch_score, partid)
  }

  arranged %>% slice(1L)
}

manual_542a_pitch_filter <- function(candidates, pitch_name) {
  pitch_class <- manual_542a_pitch_class(pitch_name)

  if (is.na(pitch_class)) {
    return(candidates)
  }

  filtered <- candidates %>%
    filter(as.integer(round(pitch_score)) %% 12 == pitch_class)

  if (nrow(filtered) == 0) {
    return(candidates[0, ])
  }

  filtered
}

manual_542a_choose_note <- function(
  candidates,
  previous_pitch = NA_real_,
  selection_rank = "highest",
  forced_pitch = NA_character_
) {
  if (nrow(candidates) == 0) {
    return(candidates)
  }

  pitch_candidates <- manual_542a_pitch_filter(candidates, forced_pitch)
  if (nrow(pitch_candidates) > 0) {
    candidates <- pitch_candidates
  }

  if (is.finite(previous_pitch) && is.na(forced_pitch)) {
    candidates <- candidates %>%
      mutate(.pitch_distance = abs(pitch_score - previous_pitch)) %>%
      arrange(.pitch_distance, desc(pitch_score), partid) %>%
      select(-.pitch_distance)
    return(candidates %>% slice(1L))
  }

  manual_542a_rank_candidates(candidates, selection_rank)
}

manual_542a_select_explicit_notes <- function(score_template, group) {
  partids <- str_split(group$explicit_partids[[1]], "\\s+")[[1]]
  partids <- partids[nzchar(partids)]

  tolerance <- 0.011
  candidates <-
    score_template %>%
    filter(
      partid %in% partids,
      onset_beat >= group$start_onset_beat[[1]] - tolerance,
      onset_beat <= group$end_onset_beat[[1]] + tolerance
    )

  if (identical(group$voice[[1]], "Pedal")) {
    candidates <- candidates %>%
      filter(!is.na(track), track == 0)
  }

  tibble(partid = partids, note_order = seq_along(partids)) %>%
    left_join(candidates, by = "partid", relationship = "many-to-many") %>%
    group_by(note_order) %>%
    arrange(onset_beat, pitch_score, partid) %>%
    slice(1L) %>%
    ungroup()
}

manual_542a_select_auto_notes <- function(score_template, group) {
  tolerance <- if_else(
    str_detect(group$fast_unit[[1]], "hemi|demi"),
    0.031,
    0.011
  )

  candidates <-
    score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - tolerance,
      onset_beat <= group$end_onset_beat[[1]] + tolerance
    ) %>%
    manual_542a_track_filter(group$voice[[1]]) %>%
    arrange(onset_beat, pitch_score, partid)

  if (nrow(candidates) == 0) {
    return(candidates %>% mutate(note_order = integer()))
  }

  onset_groups <- split(candidates, round(candidates$onset_beat, 8))
  selected <- vector("list", length(onset_groups))
  previous_pitch <- NA_real_

  for (i in seq_along(onset_groups)) {
    forced_pitch <- NA_character_
    if (i == 1L) {
      forced_pitch <- group$start_pitch[[1]]
    } else if (i == length(onset_groups)) {
      forced_pitch <- group$end_pitch[[1]]
    }

    chosen <- manual_542a_choose_note(
      onset_groups[[i]],
      previous_pitch = previous_pitch,
      selection_rank = group$selection_rank[[1]],
      forced_pitch = forced_pitch
    )
    previous_pitch <- chosen$pitch_score[[1]]
    selected[[i]] <- chosen
  }

  bind_rows(selected) %>%
    mutate(note_order = row_number())
}

manual_542a_select_group_notes <- function(score_template, group) {
  explicit <- !is.na(group$explicit_partids[[1]]) &&
    nzchar(group$explicit_partids[[1]])
  # Explicit partid lists are the annotation. Auto lines take a restored row
  # only when its voice claim is this line.
  if (!explicit) {
    score_template <- grouping_drop_other_voice_restored(
      score_template, group$voice[[1]]
    )
  }
  selected <- if (explicit) {
    manual_542a_select_explicit_notes(score_template, group)
  } else {
    manual_542a_select_auto_notes(score_template, group)
  }

  selected %>%
    mutate(
      group_id = group$group_id[[1]],
      section = group$section[[1]],
      voice = group$voice[[1]],
      start_bar = group$start_bar[[1]],
      start_beat = group$start_beat[[1]],
      end_bar = group$end_bar[[1]],
      end_beat = group$end_beat[[1]],
      start_onset_beat = group$start_onset_beat[[1]],
      end_onset_beat = group$end_onset_beat[[1]],
      expected_fast_notes = group$expected_fast_notes[[1]],
      expected_total_notes = group$expected_total_notes[[1]],
      fast_unit = group$fast_unit[[1]],
      selection_rank = group$selection_rank[[1]],
      annotation_note = group$annotation_note[[1]],
      selection_method = if_else(
        is.na(group$explicit_partids[[1]]),
        "contour_auto",
        "explicit_partids"
      )
    )
}

score_542a_manual_grouping_notes <- function(
  definitions = manual_542a_group_definitions(),
  score_template = load_542a_score_template()
) {
  score_template <- grouping_attach_claimed_voice(score_template, "542a")
  map_dfr(
    seq_len(nrow(definitions)),
    ~ manual_542a_select_group_notes(score_template, definitions[.x, ])
  ) %>%
    left_join(
      definitions %>%
        select(group_id, all_of(grouping_accents_kth_override_column_names())),
      by = "group_id"
    ) %>%
    group_by(group_id) %>%
    arrange(note_order, .by_group = TRUE) %>%
    mutate(
      n_notes = n(),
      role = case_when(
        note_order == n() & section == "trill" ~ "trill_target",
        note_order == n() & section == "pedal_context" ~ "pedal_context_end",
        group_id == "struct_09_t_04" ~ "fast_note",
        note_order == n() ~ "long_note",
        TRUE ~ "fast_note"
      ),
      is_group_end = note_order == n(),
      is_penultimate = if_else(
        group_id == "struct_09_t_04",
        FALSE,
        note_order == n() - 1L
      ),
      is_group_start = note_order == 1L
    ) %>%
    ungroup() %>%
    add_kth_rule_context() %>%
    select(
      group_id, section, voice, note_order, role,
      is_group_start, is_penultimate, is_group_end,
      template_partid = partid, onset_beat, duration_beat, offset_beat,
      bar_number, beat_number, offset_bar_number, offset_beat_number,
      pitch_score, pitch_name, track, track_imputed, duration_grid, duration_label,
      expected_fast_notes, expected_total_notes, fast_unit,
      selection_method, selection_rank, annotation_note,
      any_of(grouping_accents_kth_column_names())
    )
}

# Q groupings (voice, group, onset, pitch) with E's own partids. Selection is
# never re-run on E: E has no separate pedal track.
score_542a_e_groupings_from_q <- function(
  q_notes = score_542a_manual_grouping_notes(),
  e_template = load_542a_score_template(organ = "E")
) {
  grouping_accents_transfer_q_notes_to_organ_template(
    q_notes,
    e_template,
    organ = "E"
  )
}

score_542a_manual_grouping_groups <- function(score_notes = score_542a_manual_grouping_notes()) {
  score_notes %>%
    group_by(group_id, section, voice) %>%
    summarise(
      n_selected_notes = n(),
      expected_fast_notes = first(expected_fast_notes),
      expected_total_notes = first(expected_total_notes),
      fast_unit = first(fast_unit),
      start_bar = first(bar_number),
      start_beat = first(beat_number),
      end_bar = last(bar_number),
      end_beat = last(beat_number),
      start_partid = first(template_partid),
      end_partid = last(template_partid),
      selected_partids = paste(template_partid, collapse = " "),
      selected_pitches = paste(pitch_name, collapse = " "),
      selected_onsets = paste(
        format(round(onset_beat, 6), scientific = FALSE, trim = TRUE),
        collapse = " "
      ),
      has_duplicate_onsets = any(duplicated(round(onset_beat, 8))),
      count_matches_expected = if_else(
        is.na(expected_total_notes),
        NA,
        n_selected_notes == expected_total_notes
      ),
      selection_method = paste(unique(selection_method), collapse = ";"),
      annotation_note = first(annotation_note),
      phrase_id = first(phrase_id),
      phrase_level = first(phrase_level),
      is_movement_final = first(is_movement_final),
      punctuation_split_after = first(punctuation_split_after),
      n_punctuation_fragments = n_distinct(punctuation_id),
      n_double_duration_long = sum(is_double_duration_long, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      validation_status = case_when(
        str_detect(coalesce(annotation_note, ""), "intentional exception") ~
          "intentional_exception",
        has_duplicate_onsets ~ "duplicate_onsets",
        !is.na(count_matches_expected) & !count_matches_expected ~ "count_mismatch",
        TRUE ~ "ok"
      )
    )
}

manual_542a_load_performance_notes <- function(notes_path = "input/notes.csv") {
  read_csv(notes_path, show_col_types = FALSE) %>%
    filter(
      piece == manual_542a_piece,
      organ %in% manual_542a_organs,
      take %in% manual_542a_takes
    ) %>%
    mutate(
      offset_beat = onset_beat + duration_beat,
      offset_sec = onset_sec + duration_sec,
      is_matched = is.finite(onset_sec) & is.finite(duration_sec),
      bar_number = manual_542a_bar_from_beat(onset_beat),
      beat_number = manual_542a_beat_in_bar(onset_beat),
      offset_bar_number = manual_542a_bar_from_beat(offset_beat),
      offset_beat_number = manual_542a_beat_in_bar(offset_beat),
      duration_grid = manual_542a_duration_grid(duration_beat),
      duration_label = manual_542a_duration_label(duration_grid),
      pitch_name = manual_542a_pitch_name(pitch_score)
    )
}

manual_542a_note_fallbacks <- function() {
  tribble(
    ~group_id, ~note_order, ~fallback_priority, ~fallback_partid, ~fallback_pitch_score,
    "cadence_15", 3L, 1L, "n454", 55,
    "cadence_37", 3L, 1L, "n987", 54,
    "cadence_19", 3L, 1L, "n561", 62,
    "cadence_19", 3L, 2L, "n560", 57
  )
}

manual_542a_apply_performance_fallbacks <- function(
  joined,
  performance_notes,
  fallbacks = manual_542a_note_fallbacks()
) {
  if (nrow(fallbacks) == 0 || nrow(joined) == 0) {
    return(joined)
  }

  result <- joined
  keys <- fallbacks %>%
    distinct(group_id, note_order) %>%
    arrange(group_id, note_order)

  for (i in seq_len(nrow(keys))) {
    key <- keys[i, ]
    fb_rows <- fallbacks %>%
      filter(
        group_id == key$group_id[[1]],
        note_order == key$note_order[[1]]
      ) %>%
      arrange(fallback_priority)

    target_idx <- which(
      result$group_id == key$group_id[[1]] &
        result$note_order == key$note_order[[1]] &
        (!result$is_matched | is.na(result$is_matched))
    )
    if (length(target_idx) == 0) {
      next
    }

    for (idx in target_idx) {
      row <- result[idx, ]
      perf_notes <- performance_notes %>%
        filter(performance == row$performance[[1]])

      for (j in seq_len(nrow(fb_rows))) {
        fb <- fb_rows[j, ]
        candidates <- perf_notes %>%
          filter(
            abs(onset_beat - row$score_onset_beat[[1]]) < 0.011,
            pitch_score == fb$fallback_pitch_score[[1]]
          ) %>%
          mutate(
            track_candidate_ok = case_when(
              organ == "Q" & !is.na(row$score_track[[1]]) & row$score_track[[1]] == 0 ~
                !is.na(track) & track == 0,
              organ == "Q" & !is.na(row$score_track[[1]]) & row$score_track[[1]] != 0 ~
                is.na(track) | track != 0,
              TRUE ~ TRUE
            ),
            duration_distance = abs(duration_beat - row$score_duration_beat[[1]]),
            template_partid_match = partid == fb$fallback_partid[[1]],
            track_rank = case_when(
              organ == "Q" & !is.na(row$score_track[[1]]) & !is.na(track) &
                track == row$score_track[[1]] ~ 0L,
              organ == "Q" & !is.na(row$score_track[[1]]) & row$score_track[[1]] != 0 &
                !is.na(track) & track != 0 ~ 1L,
              organ == "Q" & is.na(track) ~ 2L,
              TRUE ~ 0L
            )
          ) %>%
          filter(track_candidate_ok) %>%
          arrange(desc(template_partid_match), duration_distance, track_rank, track, partid)

        if (nrow(candidates) == 0) {
          next
        }

        best <- candidates[1, ]
        if (!is.finite(best$onset_sec[[1]]) || !is.finite(best$duration_sec[[1]])) {
          next
        }

        result$partid[idx] <- best$partid[[1]]
        result$onset_sec[idx] <- best$onset_sec[[1]]
        result$duration_sec[idx] <- best$duration_sec[[1]]
        result$offset_sec[idx] <- best$offset_sec[[1]]
        result$pitch_performance[idx] <- best$pitch_performance[[1]]
        result$track[idx] <- best$track[[1]]
        result$duration_beat[idx] <- best$duration_beat[[1]]
        result$is_matched[idx] <- TRUE
        result$template_partid_match[idx] <- best$partid[[1]] == row$template_partid[[1]]
        break
      }
    }
  }

  result
}

manual_542a_join_performance_notes <- function(
  score_notes = score_542a_manual_grouping_notes(),
  performance_notes = manual_542a_load_performance_notes()
) {
  joined <-
    score_notes %>%
    select(
      group_id, section, voice, note_order, role,
      template_partid, score_onset_beat = onset_beat,
      score_duration_beat = duration_beat,
      score_offset_beat = offset_beat,
      score_pitch = pitch_score,
      score_track = track,
      score_pitch_name = pitch_name,
      score_bar_number = bar_number,
      score_beat_number = beat_number,
      expected_total_notes, fast_unit, annotation_note,
      any_of(grouping_accents_kth_column_names())
    ) %>%
    left_join(
      performance_notes,
      by = c(
        "score_onset_beat" = "onset_beat",
        "score_pitch" = "pitch_score"
      ),
      relationship = "many-to-many"
    ) %>%
    mutate(
      track_candidate_ok = case_when(
        organ == "Q" & !is.na(score_track) & score_track == 0 ~
          !is.na(track) & track == 0,
        organ == "Q" & !is.na(score_track) & score_track != 0 ~
          is.na(track) | track != 0,
        TRUE ~ TRUE
      ),
      duration_distance = abs(duration_beat - score_duration_beat),
      template_partid_match = partid == template_partid,
      track_rank = case_when(
        organ == "Q" & !is.na(score_track) & !is.na(track) & track == score_track ~ 0L,
        organ == "Q" & !is.na(score_track) & score_track != 0 & !is.na(track) & track != 0 ~ 1L,
        organ == "Q" & is.na(track) ~ 2L,
        TRUE ~ 0L
      )
    ) %>%
    filter(track_candidate_ok | is.na(performance)) %>%
    group_by(group_id, note_order, performance) %>%
    mutate(n_join_candidates = n()) %>%
    arrange(
      desc(template_partid_match),
      duration_distance,
      track_rank,
      track,
      partid,
      .by_group = TRUE
    ) %>%
    slice(1L) %>%
    ungroup()

  joined <- manual_542a_apply_performance_fallbacks(joined, performance_notes)

  joined %>%
    arrange(performance, group_id, note_order) %>%
    select(
      group_id, section, voice, note_order, role,
      template_partid, matched_partid = partid, n_join_candidates,
      performance, performer, organ, take,
      score_onset_beat, score_duration_beat, score_offset_beat,
      score_bar_number, score_beat_number,
      score_pitch, score_pitch_name, score_track,
      onset_sec, duration_sec, offset_sec, pitch_performance, track,
      is_matched, expected_total_notes, fast_unit, annotation_note,
      any_of(grouping_accents_kth_column_names())
    )
}

manual_542a_performance_tempo <- function(performance_notes) {
  performance_notes %>%
    filter(is.finite(onset_sec), near(onset_beat %% 1, 0)) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      next_beat = lead(onset_beat),
      next_beat_sec = lead(first_onset_sec),
      beat_delta = next_beat - onset_beat,
      beat_span_sec = next_beat_sec - first_onset_sec
    ) %>%
    summarise(
      performance_sec_per_beat = median(
        beat_span_sec[
          is.finite(beat_span_sec) &
            beat_span_sec > 0 &
            near(beat_delta, 1)
        ],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    filter(is.finite(performance_sec_per_beat), performance_sec_per_beat > 0)
}

manual_542a_beat_spans <- function(performance_notes) {
  whole_beat_onsets <-
    performance_notes %>%
    filter(is.finite(onset_sec), near(onset_beat %% 1, 0)) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat)

  whole_beat_onsets %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      next_whole_onset_beat = lead(onset_beat),
      next_whole_onset_sec = lead(first_onset_sec),
      beat_delta = next_whole_onset_beat - onset_beat,
      beat_span_duration_sec = next_whole_onset_sec - first_onset_sec
    ) %>%
    ungroup() %>%
    filter(
      near(beat_delta, 1),
      is.finite(beat_span_duration_sec),
      beat_span_duration_sec > 0
    ) %>%
    transmute(
      performance,
      containing_beat_start = onset_beat,
      span_bar_number = manual_542a_bar_from_beat(onset_beat),
      span_metrical_beat = floor(onset_beat %% manual_542a_beats_per_bar) + 1,
      beat_start_sec = first_onset_sec,
      beat_span_duration_sec,
      beat_span_bpm = 60 / beat_span_duration_sec,
      next_whole_onset_sec
    )
}

manual_542a_summarise_chord_asynchrony <- function(notes, beat_col, time_col, prefix) {
  beat_nm <- rlang::as_name(rlang::enquo(beat_col))
  time_nm <- rlang::as_name(rlang::enquo(time_col))

  events <-
    notes %>%
    filter(is.finite(.data[[time_nm]]), is.finite(pitch_score)) %>%
    group_by(performance, .data[[beat_nm]], pitch_score) %>%
    summarise(event_time_sec = mean(.data[[time_nm]], na.rm = TRUE), .groups = "drop")

  names(events)[names(events) == beat_nm] <- "event_beat"

  events %>%
    group_by(performance, event_beat) %>%
    filter(n() >= 2L) %>%
    summarise(
      "{prefix}_asynchrony_n_pitches" := n(),
      "{prefix}_asynchrony_spread_sec" :=
        max(event_time_sec, na.rm = TRUE) - min(event_time_sec, na.rm = TRUE),
      "{prefix}_asynchrony_lowest_pitch" := min(pitch_score, na.rm = TRUE),
      "{prefix}_asynchrony_highest_pitch" := max(pitch_score, na.rm = TRUE),
      "{prefix}_asynchrony_high_minus_low_sec" :=
        mean(event_time_sec[pitch_score == max(pitch_score, na.rm = TRUE)], na.rm = TRUE) -
        mean(event_time_sec[pitch_score == min(pitch_score, na.rm = TRUE)], na.rm = TRUE),
      "{prefix}_asynchrony_score_pitches" :=
        paste(sort(unique(pitch_score)), collapse = " "),
      .groups = "drop"
    ) %>%
    rename("{prefix}_event_beat" := event_beat)
}

manual_542a_grouping_metrics <- function(
  performance_group_notes = manual_542a_join_performance_notes(),
  performance_notes = manual_542a_load_performance_notes()
) {
  tempo <- manual_542a_performance_tempo(performance_notes)
  beat_spans <- manual_542a_beat_spans(performance_notes)
  onset_async <- manual_542a_summarise_chord_asynchrony(
    performance_notes, onset_beat, onset_sec, "onset"
  )
  offset_async <- manual_542a_summarise_chord_asynchrony(
    performance_notes, offset_beat, offset_sec, "offset"
  )

  performance_group_notes %>%
    left_join(tempo, by = c("performance", "performer", "organ", "take")) %>%
    mutate(
      containing_beat_start = floor(score_onset_beat),
      onset_event_beat = score_onset_beat,
      offset_event_beat = score_offset_beat
    ) %>%
    left_join(
      beat_spans,
      by = c("performance", "containing_beat_start")
    ) %>%
    left_join(onset_async, by = c("performance", "onset_event_beat" = "onset_event_beat")) %>%
    left_join(offset_async, by = c("performance", "offset_event_beat" = "offset_event_beat")) %>%
    arrange(performance, group_id, note_order) %>%
    group_by(performance, performer, organ, take, group_id) %>%
    mutate(
      next_template_partid = lead(template_partid),
      next_score_onset_beat = lead(score_onset_beat),
      next_score_pitch = lead(score_pitch),
      next_onset_sec = lead(onset_sec),
      previous_onset_sec = lag(onset_sec),
      score_ioi_beat = next_score_onset_beat - score_onset_beat,
      performed_ioi_sec = next_onset_sec - onset_sec,
      expected_ioi_sec = score_ioi_beat * performance_sec_per_beat,
      relative_ioi = performed_ioi_sec / expected_ioi_sec,
      log_relative_ioi = log(if_else(relative_ioi > 0, relative_ioi, NA_real_)),
      dev_ioi_sec = performed_ioi_sec - expected_ioi_sec,
      articulation_gap_sec = next_onset_sec - offset_sec,
      overlap_sec = -articulation_gap_sec,
      articulation_pct_of_ioi = 100 * overlap_sec / performed_ioi_sec,
      relative_duration_to_ioi = duration_sec / performed_ioi_sec
    ) %>%
    ungroup() %>%
    mutate(
      metric_row_complete = is.finite(onset_sec) &
        is.finite(duration_sec) &
        (is.na(next_template_partid) | is.finite(next_onset_sec))
    )
}

manual_542a_grouping_coverage <- function(performance_group_notes) {
  performance_group_notes %>%
    group_by(performance, performer, organ, take, group_id, section, voice) %>%
    summarise(
      expected_total_notes = first(expected_total_notes),
      n_score_notes = n(),
      n_matched_notes = sum(is_matched, na.rm = TRUE),
      n_unmatched_notes = n_score_notes - n_matched_notes,
      played_fraction = n_matched_notes / n_score_notes,
      n_join_candidates_gt1 = sum(n_join_candidates > 1, na.rm = TRUE),
      missing_template_partids =
        paste(template_partid[!is_matched], collapse = " "),
      .groups = "drop"
    ) %>%
    mutate(
      coverage_status = case_when(
        n_matched_notes == n_score_notes & n_join_candidates_gt1 == 0 ~ "complete",
        n_matched_notes == n_score_notes ~ "complete_with_join_tiebreaks",
        TRUE ~ "missing_performed_notes"
      )
    )
}

manual_542a_attach_syncopation_flags <- function(notes, syncopation_events) {
  sync_lookup <-
    syncopation_events %>%
    filter(resolution_status == "matched") %>%
    select(
      template_partid,
      syncopation_id,
      syncopation_annotation = annotation_note
    )

  notes %>%
    select(-any_of(c("syncopation_id", "syncopation_annotation", "is_syncopation"))) %>%
    left_join(sync_lookup, by = "template_partid") %>%
    mutate(is_syncopation = !is.na(syncopation_id))
}

write_542a_manual_grouping_spreadsheets <- function(notes_path = "input/notes.csv") {
  init_output_dirs("grouping_accents")

  definitions <- manual_542a_group_definitions()
  score_template <- load_542a_score_template(notes_path)
  syncopation_events <- score_542a_syncopation_events(score_template)
  score_notes <-
    manual_542a_attach_syncopation_flags(
      score_542a_manual_grouping_notes(definitions, score_template),
      syncopation_events
    )
  score_groups <- score_542a_manual_grouping_groups(score_notes)
  performance_notes <- manual_542a_load_performance_notes(notes_path)
  performance_group_notes <-
    manual_542a_attach_syncopation_flags(
      manual_542a_join_performance_notes(score_notes, performance_notes),
      syncopation_events
    )
  metric_notes <- manual_542a_grouping_metrics(performance_group_notes, performance_notes)
  coverage <- manual_542a_grouping_coverage(performance_group_notes)

  validation_summary <-
    score_groups %>%
    count(validation_status, name = "n_groups") %>%
    arrange(validation_status)

  write_csv(
    score_groups,
    manual_542a_output("audit", "542a_manual_grouping_score_groups.csv")
  )
  write_csv(
    score_notes,
    manual_542a_output("audit", "542a_manual_grouping_score_notes.csv")
  )
  write_csv(
    performance_group_notes,
    manual_542a_output("audit", "542a_manual_grouping_performance_notes.csv")
  )
  write_csv(
    metric_notes,
    manual_542a_output("audit", "542a_manual_grouping_performance_metrics.csv")
  )
  write_csv(
    coverage,
    manual_542a_output("summaries", "542a_manual_grouping_coverage.csv")
  )
  write_csv(
    validation_summary,
    manual_542a_output("summaries", "542a_manual_grouping_validation_summary.csv")
  )
  write_csv(
    syncopation_events,
    manual_542a_output("audit", "542a_syncopations.csv")
  )

  invisible(
    list(
      score_groups = score_groups,
      score_notes = score_notes,
      syncopation_events = syncopation_events,
      performance_notes = performance_group_notes,
      metric_notes = metric_notes,
      coverage = coverage,
      validation_summary = validation_summary
    )
  )
}
