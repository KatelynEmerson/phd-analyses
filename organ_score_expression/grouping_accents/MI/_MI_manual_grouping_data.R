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

# Manual grouping accents for Mendelssohn Sonata I (first movement).
#
# Grouping selection runs on the Q score template (first Q take-1
# performance alphabetically, currently 01). The E template is that
# organ's own ID grid; Q groupings are copied onto it by written onset and
# pitch (`score_mi_e_groupings_from_q()`). Q track 0 is pedal; tracks 1 and
# 2 are manuals. Groups may share onsets and overlap.

source("grouping_accents/_grouping_accents_helpers.R")

manual_mi_piece <- "MendelssohnI"
manual_mi_excerpt <- "manual"
manual_mi_beats_per_bar <- 4
manual_mi_organs <- c("E", "Q")
manual_mi_takes <- "take1"

manual_mi_pitch_classes <- c(
  C = 0, "C#" = 1, Db = 1, D = 2, "D#" = 3, Eb = 3,
  E = 4, "E#" = 5, Fb = 4, F = 5, "F#" = 6, Gb = 6,
  G = 7, "G#" = 8, Ab = 8, A = 9, "A#" = 10, Bb = 10,
  B = 11, Cb = 11
)

manual_mi_note_names <- c(
  "C", "C#", "D", "Eb", "E", "F",
  "F#", "G", "Ab", "A", "Bb", "B"
)

manual_mi_score_beat <- function(bar, beat) {
  (bar - 1) * manual_mi_beats_per_bar + (beat - 1)
}

manual_mi_bar_from_beat <- function(onset_beat) {
  floor(onset_beat / manual_mi_beats_per_bar) + 1
}

manual_mi_beat_in_bar <- function(onset_beat) {
  onset_beat %% manual_mi_beats_per_bar + 1
}

manual_mi_pitch_class <- function(pitch_name) {
  if (is.na(pitch_name) || !nzchar(pitch_name)) {
    return(NA_integer_)
  }
  unname(manual_mi_pitch_classes[[pitch_name]])
}

manual_mi_pitch_name <- function(pitch_score) {
  paste0(
    manual_mi_note_names[(as.integer(round(pitch_score)) %% 12) + 1],
    floor(as.integer(round(pitch_score)) / 12) - 1
  )
}

manual_mi_duration_grid <- function(duration_beat) {
  if_else(is.finite(duration_beat), round(duration_beat * 16) / 16, NA_real_)
}

manual_mi_duration_label <- function(duration_grid) {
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

manual_mi_output <- function(category, filename) {
  grouping_accents_output("MI", manual_mi_excerpt, category, filename)
}

# Optional KTH labels. Fill rows in this tibble:
#   phrase_id / phrase_level — Phrase-arch spans (several groups may share one id)
#   is_movement_final — Final ritardando candidate
#   punctuation_split_after — comma-separated note_order values to split AFTER
#   disable_auto_punctuation_split — keep the group as one fragment despite leaps
manual_mi_kth_overrides <- function() {
  grouping_accents_empty_kth_overrides()
}

manual_mi_count_path_notes <- function(pitch_path) {
  tokens <- manual_mi_parse_pitch_path(pitch_path)
  if (length(tokens) == 0) {
    return(NA_real_)
  }
  sum(vapply(tokens, nrow, integer(1)))
}

manual_mi_parse_pitch_path <- function(pitch_path) {
  if (is.na(pitch_path) || !nzchar(pitch_path)) {
    return(list())
  }

  cleaned <- pitch_path %>%
    str_replace_all(",", "-") %>%
    str_replace_all("\\s+", "") %>%
    str_replace("-rest$", "") %>%
    str_replace("\\(etc.*$", "") %>%
    str_replace("-etc.*$", "") %>%
    str_replace("etc.*$", "")

  tokens <- str_split(cleaned, "-")[[1]]
  tokens <- tokens[nzchar(tokens)]

  lapply(tokens, function(tok) {
    parts <- str_split(tok, "/")[[1]]
    pcs <- vapply(parts, function(p) {
      pc <- unname(manual_mi_pitch_class(p))
      if (length(pc) != 1L) NA_integer_ else as.integer(pc)
    }, integer(1))
    tibble(pitch_name = parts, pitch_class = unname(pcs))
  })
}

manual_mi_group_definitions <- function() {
  tribble(
    ~group_id, ~section, ~voice, ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~selection_mode, ~pitch_path, ~exclude_group_id, ~annotation_note,
    "q_top_10", "quaver", "Top", 10, 1.5, 10, 3, "pitch_path", "Db-C-Bb-Ab", NA_character_, "Annotated Eb-Ab; Q MIDI top quavers are Db-C-Bb-Ab.",
    "q_ped_10", "quaver", "Pedal", 10, 1, 10, 3, "pitch_path", "C-Bb-Ab-Bb-C", NA_character_, NA_character_,
    "q_mid_11", "quaver", "Middle", 11, 1, 11, 4, "pitch_path", "F-Bb-C-Ab-Bb-Db-C", NA_character_, "Bb at beat 3 is a crotchet in the Q MIDI; the chain still treats it as the next attack.",
    "q_mid_10_11", "quaver", "Middle", 10, 4.5, 11, 3, "pitch_path", "Bb-Ab-G-Ab-F-E", NA_character_, NA_character_,
    "q_mid_12_13", "quaver", "Middle", 12, 1, 13, 1, "pitch_path", "G-Bb-Ab-G-Ab-F-E-G-F", NA_character_, "Ab on beat 3 of bar 12 is shared with q_mid_12_db.",
    "q_mid_12_db", "quaver", "Middle", 12, 1.5, 12, 3, "pitch_path", "Db-C-Bb-Ab", NA_character_, "Ab on beat 3 is shared with the tenor/middle line.",
    "q_top_12_14", "quaver", "Top", 12, 2.5, 14, 3, "pitch_path", "E-F-Ab-G-Bb-Ab-C-F-C-B-D-C-Eb-D-Ab-G-F-Eb", NA_character_, NA_character_,
    "q_mid_14_16", "quaver", "Middle", 14, 2.5, 16, 1, "pitch_path", "B-C-Eb-D-F-Eb-G-E-G-Bb-Db-C-B-Bb", NA_character_, NA_character_,
    "q_top_16", "quaver", "Top", 16, 1, 16, 3, "pitch_path", "G-Db-C-Bb-Ab", NA_character_, NA_character_,
    "q_mid_16_17", "quaver", "Middle", 16, 2, 17, 2, "pitch_path", "Ab-G-F-C-E-G-F-C-F", NA_character_, NA_character_,
    "q_mid_16_18", "quaver", "Middle", 16, 2.5, 18, 3, "pitch_path", "E-F-Ab-G-Bb-Ab-C-Ab-C-B-D-C-Eb-D/F-Ab-G-F-Eb", NA_character_, NA_character_,
    "q_ped_18_22", "quaver", "Pedal", 18, 2.5, 22, 1, "pedal_all", NA_character_, NA_character_, "All Q pedal notes in the window.",
    "q_top_19_20", "quaver", "Top", 19, 2.5, 20, 2, "pitch_path", "C-B-D-C-Eb-D-F-Ab/F", NA_character_, NA_character_,
    "q_mid_19", "quaver", "Middle", 19, 2.5, 20, 3, "pitch_path", "G-F-Ab-G-Bb-Ab-C-B-C-D", NA_character_, "Ends on crotchet D5 n297 at bar 20 beat 3 (annotated Db).",
    "q_top_20_22", "quaver", "Top", 20, 4.5, 22, 2, "pitch_path", "F-Eb-C-G-Eb-Db-Bb-Ab-C-Bb-Eb-Eb", NA_character_, NA_character_,
    "q_mid_22_ab", "quaver", "Middle", 22, 1.5, 22, 3, "pitch_path", "Db-C-Bb-Ab", NA_character_, NA_character_,
    "q_mid_22_25", "quaver", "Middle", 22, 2.5, 25, 1, "pitch_path", "G-Ab-Cb-Bb-Db-C-Eb-Db-F-Gb-Ab-F-Gb-Bb/Gb-Ab/F-Gb/Eb-F-Db-C-Eb-Db", NA_character_, "Eb/Gb after the first Gb is Bb/Gb then Ab/F in the Q MIDI.",
    "q_top_22_25", "quaver", "Top", 22, 4, 25, 2, "pitch_path", "Db-Bb-Eb-C-Ab", NA_character_, NA_character_,
    "q_top_24_26", "quaver", "Top", 24, 2.5, 26, 3, "pitch_path", "C-Db-F-Eb-Gb-F-Ab-Db-F-E-G-F-Ab-G-Bb-Ab-G-C", NA_character_, NA_character_,
    "q_mid_26_ab", "quaver", "Middle", 26, 1.5, 26, 3, "pitch_path", "Db-C-Bb-Ab", NA_character_, NA_character_,
    "q_mid_26_27", "quaver", "Middle", 26, 2.5, 27, 4.5, "pitch_path", "E-F-Ab-G-Bb-Ab-C-Ab-G-Ab-F-Ab-F", NA_character_, NA_character_,
    "q_mid_27_d", "quaver", "Middle", 28, 1.5, 28, 3, "pitch_path", "D-Eb-G-F", NA_character_, "Annotated bar 27; Q MIDI D-Eb-G-F is bar 28 beats 1.5-3.",
    "q_top_27_28", "quaver", "Top", 28, 2.5, 29, 2.5, "pitch_path", "Eb-D-B-C-Eb-G-Eb-C-Eb", NA_character_, "Annotated bar 27 beat 2.5 to bar 28 beat 3; Q MIDI top line is bar 28 beat 2.5 to bar 29 beat 2.5.",
    "q_ped_28_31", "quaver", "Pedal", 28, 2.5, 31, 1, "pedal_all", NA_character_, NA_character_, "All Q pedal notes in the window.",
    "q_mid_30_31", "quaver", "Middle", 30, 2.5, 31, 1, "pitch_path", "C-B-D-C-Eb-D/G", NA_character_, NA_character_,
    "q_top_31_32", "quaver", "Top", 31, 1, 32, 2, "pitch_path", "F-G-B-D-G-C-G-F/B-Eb/C-C/G-G", NA_character_, "Bar 31 beat 4 is G4 (n498), not B3.",
    "q_mid_31_32", "quaver", "Middle", 31, 2.5, 32, 1, "pitch_path", "B-A-C-B-D-Eb", NA_character_, NA_character_,
    "q_mid_32_33", "quaver", "Middle", 32, 2.5, 33, 2, "pitch_path", "C/G-B/Ab-F-C-G/Eb-F/D-D/B", NA_character_, "Ab/F is sequential F after B/Ab; end is D/B before the rest.",
    "q_mid_33_34", "quaver", "Middle", 33, 2.5, 34, 2, "pitch_path", "C/G-B/Ab-F-C-G/Eb-F/D-D/B", NA_character_, "Repeated figure; annotated end bar 33 beat 2, taken as bar 34 beat 2.",
    "q_mid_34", "quaver", "Middle", 34, 2.5, 34, 4.5, "pitch_path", "C/Eb-F/D-D/B-F#/Eb-C", NA_character_, NA_character_,
    "q_mid_35", "quaver", "Middle", 35, 1.5, 35, 3, "pitch_path", "G-D/F-C/Eb-B/D", NA_character_, NA_character_,
    "q_top_35_39", "quaver", "Top", 35, 3.5, 39, 1, "pitch_path", "Ab-G-F-G-C-Eb-G-D-F-Eb-C-B-Ab-G-G-D-F-Eb-C-B-Ab-G-Eb-B-D-C-Ab-G", NA_character_, NA_character_,
    "q_mid_36_38", "quaver", "Middle", 36, 2.5, 38, 4.5, "remaining_manuals", NA_character_, "q_top_35_39", "Lower Q-manual quavers not already taken by the top-voice chain.",
    "q_mid_39", "quaver", "Middle", 39, 1.5, 40, 1, "pitch_path", "C-Eb-D/Ab-Eb-C-B-F-C", NA_character_, "Eb not Eb/G at beat 3. Closing C at bar 40 beat 1 is pedal C2 n667; manuals have F3 there.",
    "q_mid_40", "quaver", "Middle", 40, 1.5, 40, 3, "pitch_path", "F-Eb-D-Eb", NA_character_, NA_character_,
    "q_top_45", "quaver", "Top", 45, 2.5, 46, 1.5, "pitch_path", "G-Ab-Cb-Bb-Db-Cb-Eb", NA_character_, NA_character_,
    "q_mid_45", "quaver", "Middle", 45, 2.5, 46, 1, "pitch_path", "Db-Cb-Ab-G-G/Bb-Eb", NA_character_, NA_character_,
    "q_top_51", "quaver", "Top", 51, 2.5, 51, 4.5, "pitch_path", "E-F-Ab-G-F", NA_character_, "Opening pitch is E at beat 2.5, not D.",
    "q_top_52", "quaver", "Top", 52, 1.5, 52, 3, "pitch_path", "G-E/C-B-C", NA_character_, NA_character_,
    "q_mid_52", "quaver", "Middle", 52, 1.5, 52, 3, "pitch_path", "G-E/C-B-C", NA_character_, "Corrected to start beat 1.5 on G5; annotated Bb is B4 n786 in the Q MIDI.",
    "q_mid_55", "quaver", "Middle", 55, 2.5, 56, 2.5, "pitch_path", "C-D-F-E-G-F-Ab-C-F", NA_character_, NA_character_,
    "q_top_62", "quaver", "Top", 61, 2.5, 63, 4, "pitch_path", "Db-C-A-Bb-G-A-F-Eb-C-Db-Bb-C-A-Bb-Gb-F-A-F-Db-F", NA_character_, "Starts bar 61 beat 2.5 (annotated bar 62); G is G4 n869 at bar 61 beat 4.5.",
    "q_mid_63", "quaver", "Middle", 63, 2.5, 65, 1, "pitch_path", "Eb-Db-Bb-C-Ab-B-G-F-D-Eb-C-D-B-C", NA_character_, NA_character_,
    "q_top_65", "quaver", "Top", 65, 1.5, 66, 1, "pitch_path", "Ab-G-F#/Eb-G/D-D/Bb-Eb/C-C/A-D/Bb", NA_character_, NA_character_,
    "q_mid_65", "quaver", "Middle", 65, 4, 66, 2, "pitch_path", "A-Eb-D-G-E", NA_character_, NA_character_,
    "q_mid_66", "quaver", "Middle", 66, 3, 67, 1, "pitch_path", "F#-A-Bb-G-D", NA_character_, NA_character_,
    "q_ped_66_68", "quaver", "Pedal", 66, 1.5, 68, 3, "pedal_all", NA_character_, NA_character_, "All Q pedal notes in the window.",
    "q_top_68_75", "quaver", "Top", 68, 2.5, 75, 2, "top_two_after_path", "Bb-A-F#-G-E-F#-D-Ab-F-G-E-F-D-E-C-Gb-Eb-F-D-Eb-C-D/Bb-Bb/F-Db/Bb-Bb/F-C/Bb-Bb/G-C/Bb-Bb/G", NA_character_, "Listed dyads, then top two manual notes until bar 75 beat 2.",
    "q_ped_75_77", "quaver", "Pedal", 75, 2, 77, 1, "pedal_all", NA_character_, NA_character_, "All Q pedal notes in the window.",
    "q_top_80", "quaver", "Top", 80, 2.5, 81, 1, "pitch_path", "Bb-Ab-F-Gb-Eb-F", NA_character_, NA_character_,
    "q_top_85", "quaver", "Top", 85, 2.5, 86, 1, "pitch_path", "Gb-F-Db-Eb-C-Db", NA_character_, NA_character_,
    "q_ped_94_106", "quaver", "Pedal", 94, 2.5, 106, 2, "pedal_all", NA_character_, NA_character_, "All Q pedal notes in the window.",
    "q_mid_106", "quaver", "Middle", 106, 3.5, 108, 1, "pitch_path", "Db-C-Bb-A-Gb-F-E-Eb-A-Bb-F-C", NA_character_, "Annotated A-Bb-G-C; Q MIDI continues A-Bb-F-C, with no G.",
    "q_mid_108", "quaver", "Middle", 108, 1.5, 108, 3, "pitch_path", "Gb-F-Eb-Db", NA_character_, NA_character_,
    "q_top_108", "quaver", "Top", 108, 2.5, 109, 2, "pitch_path", "A-Bb-Db-C/Eb-Eb/Gb-Db/F-F/Bb-Bb", NA_character_, NA_character_,
    "q_mid_109", "quaver", "Middle", 109, 2.5, 110, 2, "pitch_path", "C-Db-E/Bb-F/C-C/Ab-Db/Bb-Bb/G-C/C", NA_character_, "Annotated CC taken as C/C.",
    "q_top_110", "quaver", "Top", 110, 2.5, 112, 2, "pitch_path", "E/Bb-F/Ab-Ab/C-G/Bb-Bb/Db-Ab/C-G-C/Ab/F", NA_character_, NA_character_,
    "q_mid_111", "quaver", "Middle", 111, 2.5, 113, 4.5, "pitch_path", "C-Db-G-F-C-G-E-F-C-Db-G-F-C-G-E-C-Ab-Db/G-E-C-F", NA_character_, "Annotated C-D; Q MIDI has C-Db.",
    "q_mid_114", "quaver", "Middle", 114, 1.5, 114, 3, "pitch_path", "Ab/F-G/E-F/F-E/G", NA_character_, NA_character_,
    "q_top_114", "quaver", "Top", 114, 3.5, 115, 2, "pitch_path", "Db/Bb-C/Ab-Bb/G-Ab/F-G-F", NA_character_, NA_character_,
    "q_mid_115_121", "quaver", "Middle", 115, 2, 121, 1, "pitch_path", "F-Db-F-C-E-Db-F-C-Ab-C-F-C-E-Bb-F-Db-C-B-Bb-G-Ab-C-E-C-F-E-Eb-C-Db-F-E-Db-F-Ab-Bb-G-Ab-C-E-C-F-E-Eb-C-Db-Bb-B/Ab/F/Db", NA_character_, "Closing A-F-B-Ab-F-Db is a C#/F/Ab/B arrival on bar 121 beat 1 in the Q MIDI.",
    "q_pair_mid_10", "quaver", "Middle", 10, 2, 10, 3, "pitch_path", "F-Db-C", NA_character_, "Two quavers plus longer C: F4-Db4-C4.",
    "q_pair_mid_20", "quaver", "Middle", 20, 4, 21, 1, "pitch_path", "B-D-Eb", NA_character_, "Listed C; confirmed B-D-Eb.",
    "q_pair_mid_28", "quaver", "Middle", 28, 3, 28, 4, "pitch_path", "B-D-C", NA_character_, "B3-D4-C4.",
    "q_pair_mid_29", "quaver", "Middle", 29, 3, 29, 4, "pitch_path", "Ab-F-G", NA_character_, NA_character_,
    "q_pair_mid_30a", "quaver", "Middle", 30, 3, 30, 4, "pitch_path", "B-D-C", NA_character_, "Overlaps q_mid_30_31 and q_pair_mid_30b on C5.",
    "q_pair_mid_30b", "quaver", "Middle", 30, 4, 31, 1, "pitch_path", "C-Eb-D", NA_character_, "C5 MIDI duration is a crotchet from overlap with the upper voice; analysed as a quaver.",
    "q_pair_ped_35", "quaver", "Pedal", 35, 4, 36, 1, "pitch_path", "Eb-D-Eb", NA_character_, NA_character_,
    "q_pair_mid_45", "quaver", "Middle", 45, 4, 46, 1, "pitch_path", "Bb-G-Eb", NA_character_, "Bb4-G4-Eb4.",
    "q_pair_mid_66", "quaver", "Middle", 66, 3, 66, 4, "pitch_path", "F#-C-Bb", NA_character_, "C5 at 66:3.5, not A4 (A is in q_mid_66).",
    "q_pair_mid_106", "quaver", "Middle", 106, 1, 106, 2, "pitch_path", "D-B-G", NA_character_, NA_character_
  ) %>%
    mutate(
      start_onset_beat = manual_mi_score_beat(start_bar, start_beat),
      end_onset_beat = manual_mi_score_beat(end_bar, end_beat),
      expected_total_notes = if_else(
        selection_mode == "pitch_path",
        map_dbl(pitch_path, manual_mi_count_path_notes),
        NA_real_
      ),
      expected_fast_notes = expected_total_notes
    ) %>%
    grouping_accents_attach_kth_overrides(manual_mi_kth_overrides())
}

load_mi_score_template <- function(notes_path = "input/notes.csv", organ = "Q") {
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
      piece == manual_mi_piece,
      organ == organ_code,
      take %in% manual_mi_takes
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

  df_notes %>%
    filter(performance == template_performance) %>%
    left_join(track_consensus, by = "partid") %>%
    mutate(
      template_organ = organ_code,
      track_imputed = is.na(track) & !is.na(consensus_track),
      track = coalesce(track, consensus_track),
      offset_beat = onset_beat + duration_beat,
      bar_number = manual_mi_bar_from_beat(onset_beat),
      beat_number = manual_mi_beat_in_bar(onset_beat),
      offset_bar_number = manual_mi_bar_from_beat(offset_beat),
      offset_beat_number = manual_mi_beat_in_bar(offset_beat),
      duration_grid = manual_mi_duration_grid(duration_beat),
      duration_label = manual_mi_duration_label(duration_grid),
      pitch_name = manual_mi_pitch_name(pitch_score)
    ) %>%
    select(-consensus_track) %>%
    distinct(
      partid, onset_beat, duration_beat, pitch_score, track,
      .keep_all = TRUE
    ) %>%
    arrange(onset_beat, pitch_score, partid)
}

manual_mi_track_filter <- function(data, voice) {
  if (identical(voice, "Pedal")) {
    return(data %>% filter(!is.na(track), track == 0))
  }

  data %>% filter(is.na(track) | track != 0)
}

manual_mi_syncopation_notes <- function() {
  tribble(
    ~syncopation_id, ~bar, ~beat, ~pitch, ~voice, ~explicit_template_partid, ~annotation_note,
    "sync_01", 3, 4, "C", "Top", NA_character_, NA_character_,
    "sync_02", 7, 3, "Db", "Top", NA_character_, NA_character_,
    "sync_03", 9, 3, "Bb", "Top", NA_character_, NA_character_,
    "sync_04", 16, 4, "C", "Top", NA_character_, NA_character_,
    "sync_05", 18, 2.5, "D", "Top", NA_character_, NA_character_,
    "sync_06", 18, 4.5, "Ab", "Top", NA_character_, NA_character_,
    "sync_07", 35, 2, "Ab", "Top", NA_character_, NA_character_,
    "sync_08", 46, 1.5, "Eb", "Top", NA_character_, NA_character_,
    "sync_09", 51, 4.5, "F", "Top", "n777", NA_character_,
    "sync_10", 81, 2, "F", "Top", NA_character_, NA_character_,
    "sync_11", 86, 2, "Db", "Top", NA_character_, NA_character_,
    "sync_12", 91, 2, "C", "Top", NA_character_, NA_character_,
    "sync_13", 111, 2, "C", "Top", NA_character_, NA_character_,
    "sync_14", 112, 2, "C", "Top", NA_character_, NA_character_,
    "sync_15", 113, 2, "Ab", "Top", NA_character_, NA_character_,
    "sync_16", 115, 2, "F", "Top", NA_character_, NA_character_,
    "sync_17", 116, 2, "F", "Top", NA_character_, NA_character_,
    "sync_18", 117, 2, "C", "Top", NA_character_, NA_character_
  ) %>%
    mutate(
      target_onset_beat = manual_mi_score_beat(bar, beat),
      selection_rank = manual_mi_rank_for_voice(voice)
    )
}

manual_mi_rank_for_voice <- function(voice) {
  case_when(
    voice == "Top" ~ "highest",
    voice == "Middle" ~ "middle_manual",
    voice == "Pedal" ~ "lowest",
    TRUE ~ "highest"
  )
}

manual_mi_onset_tolerance <- function(beat) {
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

manual_mi_rank_candidates <- function(candidates, selection_rank) {
  if (selection_rank == "highest") {
    return(candidates %>% arrange(desc(pitch_score), partid) %>% slice(1L))
  }

  if (selection_rank == "middle_manual") {
    highest <- suppressWarnings(max(candidates$pitch_score, na.rm = TRUE))
    middle <- candidates %>% filter(!is.finite(highest) | !near(pitch_score, highest))
    if (nrow(middle) > 0) {
      return(middle %>% arrange(desc(pitch_score), partid) %>% slice(1L))
    }
  }

  if (selection_rank == "lowest") {
    return(candidates %>% arrange(pitch_score, partid) %>% slice(1L))
  }

  candidates %>% arrange(desc(pitch_score), partid) %>% slice(1L)
}

manual_mi_pitch_filter <- function(candidates, pitch_name) {
  pitch_class <- manual_mi_pitch_class(pitch_name)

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

manual_mi_select_syncopation_note <- function(score_template, sync_row) {
  explicit_partid <- sync_row$explicit_template_partid[[1]]
  if (!is.na(explicit_partid) && nzchar(explicit_partid)) {
    explicit_match <-
      score_template %>%
      filter(partid == explicit_partid) %>%
      manual_mi_track_filter(sync_row$voice[[1]])

    if (nrow(explicit_match) > 0) {
      return(explicit_match %>% slice(1L))
    }
  }

  tolerance <- manual_mi_onset_tolerance(sync_row$beat[[1]])
  onset <- sync_row$target_onset_beat[[1]]

  onset_candidates <-
    score_template %>%
    filter(abs(onset_beat - onset) <= tolerance) %>%
    manual_mi_pitch_filter(sync_row$pitch[[1]])

  if (nrow(onset_candidates) == 1L) {
    return(onset_candidates %>% slice(1L))
  }

  if (nrow(onset_candidates) > 1L) {
    voiced <- manual_mi_track_filter(onset_candidates, sync_row$voice[[1]])
    if (nrow(voiced) == 1L) {
      return(voiced %>% slice(1L))
    }
    if (nrow(voiced) > 1L) {
      return(
        manual_mi_rank_candidates(
          voiced,
          sync_row$selection_rank[[1]]
        )
      )
    }
    return(manual_mi_rank_candidates(onset_candidates, "highest"))
  }

  sounding_candidates <-
    score_template %>%
    manual_mi_pitch_filter(sync_row$pitch[[1]]) %>%
    filter(
      onset_beat <= onset + tolerance,
      offset_beat >= onset - tolerance
    )

  if (nrow(sounding_candidates) == 1L) {
    return(sounding_candidates %>% slice(1L))
  }

  if (nrow(sounding_candidates) > 1L) {
    voiced <- manual_mi_track_filter(sounding_candidates, sync_row$voice[[1]])
    if (nrow(voiced) == 1L) {
      return(voiced %>% slice(1L))
    }
    if (nrow(voiced) > 1L) {
      return(
        manual_mi_rank_candidates(
          voiced,
          sync_row$selection_rank[[1]]
        )
      )
    }
    return(manual_mi_rank_candidates(sounding_candidates, "highest"))
  }

  sounding_candidates
}

score_mi_syncopation_events <- function(
  score_template = load_mi_score_template(),
  syncopations = manual_mi_syncopation_notes()
) {
  map_dfr(
    seq_len(nrow(syncopations)),
    function(i) {
      row <- syncopations[i, ]
      selected <- manual_mi_select_syncopation_note(score_template, row)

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

manual_mi_attach_syncopation_flags <- function(notes, syncopation_events) {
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

manual_mi_pick_pc <- function(pool, pitch_class, voice, used_partids) {
  cand <- pool %>%
    filter(
      as.integer(round(pitch_score)) %% 12 == pitch_class,
      !partid %in% used_partids
    )

  if (nrow(cand) == 0) {
    return(cand)
  }

  if (identical(voice, "Top")) {
    cand <- cand %>% arrange(desc(pitch_score), partid)
  } else if (identical(voice, "Pedal")) {
    cand <- cand %>% arrange(pitch_score, partid)
  } else {
    highest <- suppressWarnings(max(pool$pitch_score, na.rm = TRUE))
    cand <- cand %>%
      mutate(
        .is_top = is.finite(highest) & near(pitch_score, highest)
      ) %>%
      arrange(.is_top, pitch_score, partid) %>%
      select(-.is_top)
  }

  cand %>% slice(1L)
}

manual_mi_match_token_at_onset <- function(pool, token, voice) {
  used <- character()
  chosen <- vector("list", nrow(token))

  for (i in seq_len(nrow(token))) {
    picked <- manual_mi_pick_pc(pool, token$pitch_class[[i]], voice, used)
    if (nrow(picked) == 0) {
      return(pool[0, ])
    }
    used <- c(used, picked$partid[[1]])
    chosen[[i]] <- picked
  }

  bind_rows(chosen)
}

manual_mi_try_token_in <- function(later, token, voice) {
  onsets <- sort(unique(round(later$onset_beat, 8)))
  empty <- later[0, ]

  for (on in onsets) {
    pool <- later %>% filter(abs(onset_beat - on) < 0.05)
    trial <- manual_mi_match_token_at_onset(pool, token, voice)
    if (nrow(trial) == nrow(token)) {
      return(trial)
    }
  }

  if (nrow(token) < 2L) {
    return(empty)
  }

  last_on <- min(later$onset_beat, na.rm = TRUE) - 0.26
  sequential <- list()
  remaining <- later

  for (j in seq_len(nrow(token))) {
    one <- token[j, ]
    step <- remaining %>%
      filter(onset_beat > last_on + 0.2, onset_beat <= last_on + 1.15)
    picked <- if (nrow(step) == 0) {
      empty
    } else {
      manual_mi_try_token_in(step, one, voice)
    }
    if (nrow(picked) == 0) {
      picked <- manual_mi_try_token_in(
        remaining %>% filter(onset_beat > last_on + 0.2),
        one,
        voice
      )
    }
    if (nrow(picked) == 0) {
      return(empty)
    }
    sequential[[j]] <- picked
    last_on <- max(picked$onset_beat)
    remaining <- remaining %>% filter(!partid %in% picked$partid)
  }

  bind_rows(sequential)
}

manual_mi_match_one_token <- function(candidates, token, voice, last_onset, end_onset) {
  empty <- candidates[0, ]
  bands <- c(1.15, 2.6, Inf)

  for (band in bands) {
    later <- candidates %>%
      filter(
        onset_beat > last_onset + 0.2,
        onset_beat <= end_onset + 0.06
      )
    if (is.finite(band)) {
      later <- later %>% filter(onset_beat <= last_onset + band)
    }
    if (nrow(later) == 0) {
      next
    }
    trial <- manual_mi_try_token_in(later, token, voice)
    if (nrow(trial) > 0) {
      return(trial)
    }
  }

  empty
}

manual_mi_match_pitch_path <- function(candidates, group, pitch_path = group$pitch_path[[1]]) {
  tokens <- manual_mi_parse_pitch_path(pitch_path)
  if (length(tokens) == 0 || nrow(candidates) == 0) {
    return(candidates[0, ] %>% mutate(note_order = integer(), token_index = integer()))
  }

  selected <- list()
  last_onset <- group$start_onset_beat[[1]] - 0.26
  note_order <- 0L
  remaining <- candidates

  for (i in seq_along(tokens)) {
    token <- tokens[[i]]
    if (any(is.na(token$pitch_class))) {
      next
    }

    matched <- manual_mi_match_one_token(
      remaining,
      token,
      group$voice[[1]],
      last_onset,
      group$end_onset_beat[[1]]
    )

    if (nrow(matched) == 0) {
      break
    }

    last_onset <- max(matched$onset_beat)
    remaining <- remaining %>% filter(!partid %in% matched$partid)

    for (r in seq_len(nrow(matched))) {
      note_order <- note_order + 1L
      selected[[length(selected) + 1L]] <- matched[r, ] %>%
        mutate(note_order = note_order, token_index = i)
    }
  }

  if (length(selected) == 0) {
    return(candidates[0, ] %>% mutate(note_order = integer(), token_index = integer()))
  }

  bind_rows(selected)
}

manual_mi_select_pedal_all <- function(score_template, group) {
  score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    ) %>%
    manual_mi_track_filter("Pedal") %>%
    arrange(onset_beat, pitch_score, partid) %>%
    mutate(note_order = row_number(), token_index = row_number())
}

manual_mi_select_remaining_manuals <- function(score_template, group, excluded_partids) {
  score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    ) %>%
    manual_mi_track_filter(group$voice[[1]]) %>%
    filter(!partid %in% excluded_partids) %>%
    filter(is.finite(duration_grid), duration_grid <= 1) %>%
    arrange(onset_beat, pitch_score, partid) %>%
    mutate(note_order = row_number(), token_index = NA_integer_)
}

manual_mi_select_top_two_after_path <- function(score_template, group) {
  path_notes <- manual_mi_match_pitch_path(
    score_template %>%
      filter(
        onset_beat >= group$start_onset_beat[[1]] - 0.06,
        onset_beat <= group$end_onset_beat[[1]] + 0.06
      ) %>%
      manual_mi_track_filter(group$voice[[1]]),
    group
  )

  last_onset <- if (nrow(path_notes) == 0) {
    group$start_onset_beat[[1]] - 0.26
  } else {
    max(path_notes$onset_beat)
  }

  extras <-
    score_template %>%
    filter(
      onset_beat > last_onset + 0.2,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    ) %>%
    manual_mi_track_filter(group$voice[[1]]) %>%
    group_by(onset = round(onset_beat, 8)) %>%
    arrange(desc(pitch_score), partid, .by_group = TRUE) %>%
    slice_head(n = 2) %>%
    ungroup() %>%
    arrange(onset_beat, desc(pitch_score), partid) %>%
    mutate(
      note_order = nrow(path_notes) + row_number(),
      token_index = NA_integer_
    )

  bind_rows(path_notes, extras)
}

manual_mi_select_group_notes <- function(score_template, group, excluded_partids = character()) {
  score_template <- grouping_drop_other_voice_restored(
    score_template, group$voice[[1]]
  )
  windowed <- score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    )

  if (!identical(group$group_id[[1]], "q_mid_39")) {
    windowed <- manual_mi_track_filter(windowed, group$voice[[1]])
  }

  selected <- switch(
    group$selection_mode[[1]],
    pitch_path = manual_mi_match_pitch_path(windowed, group),
    pedal_all = manual_mi_select_pedal_all(score_template, group),
    remaining_manuals = manual_mi_select_remaining_manuals(
      score_template, group, excluded_partids
    ),
    top_two_after_path = manual_mi_select_top_two_after_path(score_template, group),
    windowed[0, ]
  )

  selected %>%
    mutate(
      group_id = group$group_id[[1]],
      section = group$section[[1]],
      voice = group$voice[[1]],
      expected_fast_notes = group$expected_fast_notes[[1]],
      expected_total_notes = group$expected_total_notes[[1]],
      fast_unit = "quaver",
      selection_mode = group$selection_mode[[1]],
      annotation_note = group$annotation_note[[1]],
      n_path_tokens = length(manual_mi_parse_pitch_path(group$pitch_path[[1]])),
      n_matched_tokens = if ("token_index" %in% names(.)) {
        n_distinct(token_index[!is.na(token_index)])
      } else {
        NA_integer_
      }
    )
}

score_mi_manual_grouping_notes <- function(
  definitions = manual_mi_group_definitions(),
  score_template = load_mi_score_template()
) {
  score_template <- grouping_attach_claimed_voice(score_template, "MendelssohnI")
  selected_by_group <- list()

  for (i in seq_len(nrow(definitions))) {
    group <- definitions[i, ]
    excluded <- character()
    if (!is.na(group$exclude_group_id[[1]]) &&
        group$exclude_group_id[[1]] %in% names(selected_by_group)) {
      excluded <- selected_by_group[[group$exclude_group_id[[1]]]]$partid
    }

    selected_by_group[[group$group_id[[1]]]] <-
      manual_mi_select_group_notes(score_template, group, excluded)
  }

  bind_rows(selected_by_group) %>%
    mutate(
      duration_beat = case_when(
        group_id == "q_pair_mid_30b" & note_order == 1L ~ 0.5,
        TRUE ~ duration_beat
      ),
      offset_beat = onset_beat + duration_beat,
      duration_grid = manual_mi_duration_grid(duration_beat),
      duration_label = manual_mi_duration_label(duration_grid),
      offset_bar_number = manual_mi_bar_from_beat(offset_beat),
      offset_beat_number = manual_mi_beat_in_bar(offset_beat)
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
        note_order == n() ~ "group_end",
        TRUE ~ "chain_note"
      ),
      is_group_end = note_order == n(),
      is_penultimate = note_order == n() - 1L,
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
      selection_mode, n_path_tokens, n_matched_tokens, token_index,
      annotation_note,
      any_of(grouping_accents_kth_column_names())
    )
}

score_mi_e_groupings_from_q <- function(
  q_notes = score_mi_manual_grouping_notes(),
  e_template = load_mi_score_template(organ = "E")
) {
  grouping_accents_transfer_q_notes_to_organ_template(
    q_notes,
    e_template,
    organ = "E"
  )
}

score_mi_manual_grouping_groups <- function(score_notes) {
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
      n_path_tokens = first(n_path_tokens),
      n_matched_tokens = first(n_matched_tokens),
      has_duplicate_onsets = any(duplicated(round(onset_beat, 8))),
      count_matches_expected = if_else(
        is.na(expected_total_notes),
        n_selected_notes >= 3,
        n_selected_notes == expected_total_notes
      ),
      selection_mode = first(selection_mode),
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
        n_selected_notes == 0 ~ "empty",
        selection_mode == "pitch_path" & !is.na(n_path_tokens) &
          n_path_tokens > 0 & n_matched_tokens < n_path_tokens ~ "path_mismatch",
        !count_matches_expected ~ "count_mismatch",
        TRUE ~ "ok"
      )
    )
}

manual_mi_load_performance_notes <- function(notes_path = "input/notes.csv") {
  read_csv(notes_path, show_col_types = FALSE) %>%
    filter(
      piece == manual_mi_piece,
      organ %in% manual_mi_organs,
      take %in% manual_mi_takes
    ) %>%
    mutate(
      offset_beat = onset_beat + duration_beat,
      offset_sec = onset_sec + duration_sec,
      is_matched = is.finite(onset_sec) & is.finite(duration_sec),
      bar_number = manual_mi_bar_from_beat(onset_beat),
      beat_number = manual_mi_beat_in_bar(onset_beat),
      offset_bar_number = manual_mi_bar_from_beat(offset_beat),
      offset_beat_number = manual_mi_beat_in_bar(offset_beat),
      duration_grid = manual_mi_duration_grid(duration_beat),
      duration_label = manual_mi_duration_label(duration_grid),
      pitch_name = manual_mi_pitch_name(pitch_score)
    )
}

manual_mi_join_performance_notes <- function(
  score_notes,
  performance_notes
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

manual_mi_performance_tempo <- function(performance_notes) {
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

manual_mi_beat_spans <- function(performance_notes) {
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
      span_bar_number = manual_mi_bar_from_beat(onset_beat),
      span_metrical_beat = floor(onset_beat %% manual_mi_beats_per_bar) + 1,
      beat_start_sec = first_onset_sec,
      beat_span_duration_sec,
      beat_span_bpm = 60 / beat_span_duration_sec,
      next_whole_onset_sec
    )
}

manual_mi_summarise_chord_asynchrony <- function(notes, beat_col, time_col, prefix) {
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

manual_mi_grouping_metrics <- function(performance_group_notes, performance_notes) {
  tempo <- manual_mi_performance_tempo(performance_notes)
  beat_spans <- manual_mi_beat_spans(performance_notes)
  onset_async <- manual_mi_summarise_chord_asynchrony(
    performance_notes, onset_beat, onset_sec, "onset"
  )
  offset_async <- manual_mi_summarise_chord_asynchrony(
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

manual_mi_grouping_coverage <- function(performance_group_notes) {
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

write_mi_manual_grouping_spreadsheets <- function(notes_path = "input/notes.csv") {
  init_output_dirs("grouping_accents")

  definitions <- manual_mi_group_definitions()
  score_template <- load_mi_score_template(notes_path)
  syncopation_events <- score_mi_syncopation_events(score_template)
  score_notes <- score_mi_manual_grouping_notes(definitions, score_template)
  score_groups <- score_mi_manual_grouping_groups(score_notes)
  performance_notes <- manual_mi_load_performance_notes(notes_path)
  performance_group_notes <-
    manual_mi_join_performance_notes(score_notes, performance_notes)
  metric_notes <- manual_mi_grouping_metrics(performance_group_notes, performance_notes)
  coverage <- manual_mi_grouping_coverage(performance_group_notes)

  validation_summary <-
    score_groups %>%
    count(validation_status, name = "n_groups") %>%
    arrange(validation_status)

  write_csv(
    score_groups,
    manual_mi_output("audit", "MI_manual_grouping_score_groups.csv")
  )
  write_csv(
    score_notes,
    manual_mi_output("audit", "MI_manual_grouping_score_notes.csv")
  )
  write_csv(
    performance_group_notes,
    manual_mi_output("audit", "MI_manual_grouping_performance_notes.csv")
  )
  write_csv(
    metric_notes,
    manual_mi_output("audit", "MI_manual_grouping_performance_metrics.csv")
  )
  write_csv(
    coverage,
    manual_mi_output("summaries", "MI_manual_grouping_coverage.csv")
  )
  write_csv(
    validation_summary,
    manual_mi_output("summaries", "MI_manual_grouping_validation_summary.csv")
  )
  write_csv(
    syncopation_events,
    manual_mi_output("audit", "MI_syncopations.csv")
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
