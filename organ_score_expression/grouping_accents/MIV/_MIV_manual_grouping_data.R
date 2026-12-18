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

# Manual grouping accents for Mendelssohn Sonata IV.
#
# Grouping selection runs on the Q score template (first Q take-1
# performance alphabetically, currently 01). The E template is that
# organ's own ID grid; Q groupings are copied onto it by written onset and
# pitch (`score_miv_e_groupings_from_q()`). Q track 0 is pedal; tracks 1 and
# 2 are manuals. Groups may share onsets and overlap.

source("grouping_accents/_grouping_accents_helpers.R")

manual_miv_piece <- "MendelssohnIV"
manual_miv_excerpt <- "manual"
manual_miv_beats_per_bar <- 4
manual_miv_organs <- c("E", "Q")
manual_miv_takes <- "take1"

manual_miv_pitch_classes <- c(
  C = 0, "C#" = 1, Db = 1, D = 2, "D#" = 3, Eb = 3,
  E = 4, "E#" = 5, Fb = 4, F = 5, "F#" = 6, Gb = 6,
  G = 7, "G#" = 8, Ab = 8, A = 9, "A#" = 10, Bb = 10,
  B = 11, Cb = 11, Bbb = 9, Abb = 7
)

manual_miv_note_names <- c(
  "C", "C#", "D", "Eb", "E", "F",
  "F#", "G", "Ab", "A", "Bb", "B"
)

manual_miv_score_beat <- function(bar, beat) {
  (bar - 1) * manual_miv_beats_per_bar + (beat - 1)
}

manual_miv_bar_from_beat <- function(onset_beat) {
  floor(onset_beat / manual_miv_beats_per_bar) + 1
}

manual_miv_beat_in_bar <- function(onset_beat) {
  onset_beat %% manual_miv_beats_per_bar + 1
}

manual_miv_pitch_class <- function(pitch_name) {
  if (is.na(pitch_name) || !nzchar(pitch_name)) {
    return(NA_integer_)
  }
  unname(manual_miv_pitch_classes[[pitch_name]])
}

manual_miv_pitch_name <- function(pitch_score) {
  paste0(
    manual_miv_note_names[(as.integer(round(pitch_score)) %% 12) + 1],
    floor(as.integer(round(pitch_score)) / 12) - 1
  )
}

manual_miv_duration_grid <- function(duration_beat) {
  if_else(is.finite(duration_beat), round(duration_beat * 16) / 16, NA_real_)
}

manual_miv_duration_label <- function(duration_grid) {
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

manual_miv_output <- function(category, filename) {
  grouping_accents_output("MIV", manual_miv_excerpt, category, filename)
}

manual_miv_kth_overrides <- function() {
  grouping_accents_empty_kth_overrides()
}

manual_miv_count_path_notes <- function(pitch_path) {
  tokens <- manual_miv_parse_pitch_path(pitch_path)
  if (length(tokens) == 0) {
    return(NA_real_)
  }
  sum(vapply(tokens, nrow, integer(1)))
}

manual_miv_parse_pitch_path <- function(pitch_path) {
  if (is.na(pitch_path) || !nzchar(pitch_path)) {
    return(list())
  }

  cleaned <- pitch_path %>%
    str_replace_all("\u2013", "-") %>%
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
      pc <- unname(manual_miv_pitch_class(p))
      if (length(pc) != 1L) NA_integer_ else as.integer(pc)
    }, integer(1))
    tibble(pitch_name = parts, pitch_class = unname(pcs))
  })
}

manual_miv_group_definitions <- function() {
  tribble(
    ~group_id, ~section, ~voice, ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~selection_mode, ~pitch_path, ~fast_unit, ~allow_pedal, ~annotation_note,
    "q_top_01_08", "quaver", "Top", 1, 1, 8, 1, "pitch_path", "C-F-A-C-F-A-C-F-G-F-E-D-C-Bb-G-E-F-A-C-F-A-C-F-A-Bb-A-G-F-E-C-Bb-G-A-C-Eb-F#-C-Eb-A-C-D-C-Bb-A-G-F-D-Bb-G-F-D-Bb-G-D-E-F-E/C/G", "quaver", FALSE, "Dropped extra C-F-A in the third arpeggio vs MIDI. 56 quavers plus minim E/C/G at bar 8 beat 1.",
    "q_mid_08_12", "quaver", "Middle", 8, 1, 12, 1, "pitch_path", "C-E-G-B-C-E-G-C-D-C-B-A-G-F-D-B-C-E-G-C-E-G-C-E-F-E-D-C-B-G-F-D-C#", "quaver", FALSE, NA_character_,
    "q_top_09_12", "quaver", "Top", 9, 1, 12, 3, "pitch_path", "F-D-G-F-D-B-G-F-E-G-C-E-G-C-E-G-F-G-F-A-D-F-B-D-G-A-Bb-C#-E", "quaver", FALSE, NA_character_,
    "q_mid_12_15", "quaver", "Middle", 12, 2, 15, 1, "pitch_path", "E-G-Bb-C#/C#-Bb/E-G-A-G-F-E-F-D-C#-A-D-A-G-E-F-A-F-D-E/G#", "quaver", FALSE, NA_character_,
    "q_top_15_19", "quaver", "Top", 15, 1, 19, 4, "pitch_path", "B-E-G#-B-E-G#-B-E-G#-F-E-D-C-B-G#-E-C-E-A-C-A-C-E-A-D-A-G#-F-E-D-B-G#-C#-E-A-C#-E-A-C#", "quaver", FALSE, "Ends on the C# at 19:4. No quaver E at 19:4.5 in score or performances.",
    "q_top_20_21", "quaver", "Top", 20, 1, 21, 1, "pitch_path", "C#-Bb-A-G-F-E-C#-A-D", "quaver", FALSE, "New group on the C# at 20:1 through D at 21:1.",
    "q_top_21_22", "quaver", "Top", 21, 1.5, 22, 1, "pitch_path", "A-G-F-E-D-A-F-C#", "quaver", FALSE, NA_character_,
    "q_top_22_23", "quaver", "Top", 22, 1.5, 23, 1, "pitch_path", "G-E-C#-A-G-E-C#-A", "quaver", FALSE, NA_character_,
    "q_top_23_35", "quaver", "Top", 23, 1, 35, 1, "top_and_mid_of_three", NA_character_, "quaver", FALSE, "Top manual at each onset; if three manuals, highest plus middle.",
    "q_mid_27_35", "quaver", "Middle", 27, 1.5, 35, 1, "lowest_manual", NA_character_, "quaver", FALSE, "Lowest manual throughout.",
    "q_mid_35_39", "quaver", "Middle", 35, 1, 39, 1, "pitch_path", "Db-Gb-Db-Bb-Gb-Db-Bb-Gb-Gb-Db-Bbb-Gb-Db-Bbb-Gb-Db-Gb-Eb-Db-Ab-Gb-Eb-Db-Ab-Gb-Eb-C-Ab-Gb-Eb-C-Ab", "quaver", FALSE, "Bbb taken as A. Bar 38 is Gb-Eb-C-Ab twice, not Ab-Eb-C...D-Ab-Ab.",
    "q_top_39_47", "quaver", "Top", 39, 1.5, 47, 1, "pitch_path", "Db-F-Ab-Db-F-Ab-Db-Eb-Db-C-Bb-Ab-Gb-Eb-C-Db-F-Ab-Db-F-Ab-Db-F-Gb-F-Eb/C-Db/Db-C/Eb-A-Gb-Eb-F-Ab-Db-F-Ab-Db-F-Ab-F-A-Db-F-A-Db-F-A-F-Bb-Db-F-Bb-Db-F-Bb-F-Ab-C-F-C-F-Ab-C", "quaver", FALSE, "No new Ab attack at 39:1 (held Ab2 from 38:4.5). Starts Db at 39:1.5. Bar 42 Bbb encoded as A; no D before bar 43. Bar 43 starts F not Ab.",
    "q_mid_55_62", "quaver", "Middle", 55, 1, 62, 1, "pitch_path", "C-F-A-C-F-A-C-F-G-F-E-D-C-Bb-G-E-F-A-C-F-A-C-F-A-Bb-A-G-F-E-C-Bb-G-A-C-Eb-F#-A-C-Eb-F#-D-C-Bb-A-G-F-D-Bb-G-F-D-Bb-G-F-E-D-E/C/G", "quaver", FALSE, NA_character_,
    "q_top_56", "quaver", "Top", 56, 1.5, 56, 3, "pitch_path", "F-E-F-G", "quaver", FALSE, NA_character_,
    "q_top_58", "quaver", "Top", 58, 1.5, 58, 3, "pitch_path", "A-G-A-Bb", "quaver", FALSE, NA_character_,
    "q_mid_62_65", "quaver", "Middle", 62, 1, 65, 1, "pitch_path", "C-E-G-B-C-E-G-C-D-C-B-A-G-F-D-B-C-E-G-C-E-G-C-E-F", "quaver", FALSE, NA_character_,
    "q_mid_65_76", "quaver", "Middle", 65, 1, 76, 1, "pitch_path", "F-E-D-C-B-G-F-D-C-G-E-G-C-E-G-C-E-G-E-D-C-Bb-A-G-F-C-A-C-A-F-Bb-F-A-C-F-A-Bb-F-G-E-F-C-F-C-A-F-A-C-F-D-Bb-F-A-C-F-Eb-D-Bb-F-Bb-D-Bb-Eb-Bb-D-Bb-D-F-Eb-G-F-Eb-F-Bb-D-Bb-D-F-Bb-D-E-G-Bb-E-F-Bb-D-F", "quaver", FALSE, "Low F start; rest is the downbeat of bar 76, not included.",
    "q_mid_66", "quaver", "Middle", 66, 1.5, 66, 3, "pitch_path", "G-E-D-C", "quaver", FALSE, NA_character_,
    "q_top_67_68", "quaver", "Top", 67, 1, 68, 1, "pitch_path", "C-Bb-G-F-E-D-C-Bb-A", "quaver", FALSE, NA_character_,
    "q_top_76_80", "quaver", "Top", 76, 1, 80, 1, "pitch_path", "Bb-A-Bb-A-G-F-G-F-E-D-C-G-F-E-D-A-G-F-E-D-C-Bb-G-E-D/F-C-A-F-E/Bb-C-Bb-G-F", "quaver", FALSE, NA_character_,
    "q_mid_80_81", "quaver", "Middle", 80, 1, 81, 1, "pitch_path", "C/A-Bb/G-A/F-G/E-A/F-G-F-E-F", "quaver", FALSE, NA_character_,
    "q_top_81_82", "quaver", "Top", 81, 1, 82, 1, "pitch_path", "F-A-C-F-Bb-F-E-D-C", "quaver", FALSE, NA_character_,
    "q_mid_82_84", "quaver", "Middle", 82, 1.5, 84, 1, "pitch_path", "Bb/G-A/F-G/E-F-A-F-G-A-F-C-A-Bb-F-E-D-C", "quaver", FALSE, NA_character_,
    "q_top_83_84", "quaver", "Top", 83, 4, 84, 3, "pitch_path", "A-Bb-A-E-F-C-C", "quaver", FALSE, NA_character_,
    "q_mid_84_85", "quaver", "Middle", 84, 3.5, 85, 2.5, "pitch_path", "Bb-A-G-F#-A-Bb-F#", "quaver", FALSE, "Annotated end bar 84 beat 2.5; taken as bar 85 beat 2.5. Closing F is F# in MIDI.",
    "q_mid_85_86", "quaver", "Middle", 85, 3.5, 86, 1, "pitch_path", "A-D-F#-G", "quaver", FALSE, "Listed F is F# in MIDI.",
    "q_top_86", "quaver", "Top", 86, 1.5, 86, 3, "pitch_path", "F#-G-D-D", "quaver", FALSE, NA_character_,
    "q_mid_86_87", "quaver", "Middle", 86, 3.5, 87, 2.5, "pitch_path", "C-B-A-G#-B-E-G#", "quaver", FALSE, "Closing G is G#/Ab in MIDI.",
    "q_mid_88_89", "quaver", "Middle", 88, 1.5, 89, 2.5, "pitch_path", "D/B-C/A-B/G#-A-C-B-A-A-C-E-A", "quaver", FALSE, NA_character_,
    "q_mid_89_90", "quaver", "Middle", 89, 3.5, 90, 1, "pitch_path", "A-G#-F-E", "quaver", FALSE, NA_character_,
    "q_mid_89_91", "quaver", "Middle", 89, 4, 91, 1, "pitch_path", "C-D-C-G#-A-E-C#-Bb-A-C#-D", "quaver", FALSE, "Path matches from bar 89 beat 4 (C5), not 4.5.",
    "q_top_91_92", "quaver", "Top", 91, 1, 92, 1, "pitch_path", "D-F-E-D-G-C#-A-G-D", "quaver", FALSE, NA_character_,
    "q_mid_92_100", "quaver", "Middle", 92, 1, 100, 1, "pitch_path", "F-A-F-D-A-F-D-A-A-F-D-A-F-D-A-F-G-Bb-D-F-G-Bb-D-F-G-D-Bb-A-G-F-D-Bb-A-F-C-Bb-A-F-Bb-F-A-C-F-A-Bb-F-E-D-C-A-F-A-Bb-F-E-D-C-F-A-F-Bb-F-G-E-F", "quaver", FALSE, "Opening F-C-F taken as F-A-F (MIDI 92:1.5 is A).",
    "q_top_99_101", "quaver", "Top", 99, 4, 101, 1, "highest", NA_character_, "quaver", FALSE, "Stops at 101:1. Nobody has F4 at 101:1.5; Q grids disagree after that attack. Do not take 01's C4 at 101:1.5 as the missing F4.",
    "q_top_101_108", "quaver", "Top", 101, 2, 108, 1, "highest_end_dyad", NA_character_, "quaver", FALSE, "Resumes at 101:2 after the missing F4. Highest manual quaver line; Bb/G dyad only on bar 108 beat 1.",
    "q_mid_101_108", "quaver", "Middle", 101, 4, 108, 1, "lowest_two_if_triple", NA_character_, "quaver", FALSE, "Lowest manual; bottom two if three simultaneous manuals.",
    "q_top_122_134", "quaver", "Top", 122, 1, 134, 1, "pitch_path", "C-F-A-C-F-A-C-F-A-G-F-Eb-D-C-A-F-D-F-Bb-D-F-Bb-D-F-Bb-A-G-F-E-C-Bb-G-F-A-C-F-A-C-F-A-C-Bb-A-G-F-Eb-C-A-B-A-G-F-D-B-G-F-E-D-C-Bb-G-E-C-Bb-A-F-C-Bb-A-F-Bb-F-A-C-A-F-E-Bb-C-Bb-F-A-F-C-A-F-Bb-F-A-C-A-F-E-C-Bb-C-F/A", "quaver", FALSE, NA_character_,
    "q_ped_134_138", "quaver", "Pedal", 134, 1.5, 138, 1, "pedal_all", NA_character_, "quaver", TRUE, "All Q pedal notes in the window.",
    "q_semi_138_142", "semiquaver", "Top", 138, 1.25, 142, 1, "pitch_path", "D-F-G-B-D-F-G-B-D-F-G-B-D-F-G-B-G-F-D-B-G-F-D-B-G-F-D-B-G-F-D-C-F-G-Bb-C-F-G-Bb-C-F-G-Bb-C-F-G-Bb-C-Bb-G-F-C-Bb-G-F-C-Bb-G-F-C-Bb-G-F-C", "semiquaver", TRUE, "Starts on pedal D at beat 1.25; manuals and pedal mixed.",
    "q_top_47_49", "quaver", "Top", 48, 3, 48, 4.5, "pitch_path", "B-D-B-D", "quaver", TRUE, "Only the 4 quavers (manual B then pedal D-B-D). Mixed-duration held notes and long G at 49:1 dropped.",
    "q_top_49_51", "quaver", "Top", 50, 3.5, 50, 4.5, "pitch_path", "B-G-B", "quaver", TRUE, "Only the 3 quavers (manual B then pedal G-B). Long E at 51:1 dropped.",
    "q_top_51_53", "quaver", "Top", 52, 3.5, 52, 4.5, "pitch_path", "G-E-G", "quaver", TRUE, "Only the 3 quavers (pedal G-E-G). Long C at 53:1 dropped.",
    "q_top_53_55", "quaver", "Top", 54, 3.5, 54, 4.5, "pitch_path", "Bb-G-C", "quaver", TRUE, "Only the 3 quavers (pedal Bb-G-C). Long F at 55:1 dropped."
  ) %>%
    mutate(
      start_onset_beat = manual_miv_score_beat(start_bar, start_beat),
      end_onset_beat = manual_miv_score_beat(end_bar, end_beat),
      expected_total_notes = if_else(
        selection_mode == "pitch_path",
        map_dbl(pitch_path, manual_miv_count_path_notes),
        NA_real_
      ),
      expected_fast_notes = expected_total_notes,
      exclude_group_id = NA_character_
    ) %>%
    grouping_accents_attach_kth_overrides(manual_miv_kth_overrides())
}

load_miv_score_template <- function(notes_path = "input/notes.csv", organ = "Q") {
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
      piece == manual_miv_piece,
      organ == organ_code,
      take %in% manual_miv_takes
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
      bar_number = manual_miv_bar_from_beat(onset_beat),
      beat_number = manual_miv_beat_in_bar(onset_beat),
      offset_bar_number = manual_miv_bar_from_beat(offset_beat),
      offset_beat_number = manual_miv_beat_in_bar(offset_beat),
      duration_grid = manual_miv_duration_grid(duration_beat),
      duration_label = manual_miv_duration_label(duration_grid),
      pitch_name = manual_miv_pitch_name(pitch_score)
    ) %>%
    select(-consensus_track) %>%
    distinct(
      partid, onset_beat, duration_beat, pitch_score, track,
      .keep_all = TRUE
    ) %>%
    arrange(onset_beat, pitch_score, partid)
}

manual_miv_track_filter <- function(data, voice) {
  if (identical(voice, "Pedal")) {
    return(data %>% filter(!is.na(track), track == 0))
  }

  data %>% filter(is.na(track) | track != 0)
}

manual_miv_syncopation_notes <- function() {
  tribble(
    ~syncopation_id, ~bar, ~beat, ~pitch, ~voice, ~explicit_template_partid, ~annotation_note,
    "sync_01", 12, 3, "E", "Top", NA_character_, NA_character_,
    "sync_02", 62, 3, "C", "Top", NA_character_, NA_character_,
    "sync_03", 80, 2, "C", "Top", NA_character_, NA_character_,
    "sync_04", 84, 3, "C", "Top", NA_character_, NA_character_,
    "sync_05", 86, 3, "D", "Top", NA_character_, NA_character_,
    "sync_06", 90, 3, "E", "Top", NA_character_, NA_character_,
    "sync_07", 96, 2, "C", "Top", NA_character_, NA_character_,
    "sync_08", 98, 2, "C", "Top", NA_character_, NA_character_,
    "sync_09", 99, 2, "F", "Top", NA_character_, NA_character_,
    "sync_10", 118, 2, "C", "Top", NA_character_, NA_character_,
    "sync_11", 119, 2, "C", "Top", NA_character_, NA_character_,
    "sync_12", 120, 2, "C", "Top", NA_character_, NA_character_
  ) %>%
    mutate(
      target_onset_beat = manual_miv_score_beat(bar, beat),
      selection_rank = manual_miv_rank_for_voice(voice)
    )
}

manual_miv_rank_for_voice <- function(voice) {
  case_when(
    voice == "Top" ~ "highest",
    voice == "Middle" ~ "middle_manual",
    voice == "Pedal" ~ "lowest",
    TRUE ~ "highest"
  )
}

manual_miv_onset_tolerance <- function(beat) {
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

manual_miv_rank_candidates <- function(candidates, selection_rank) {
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

manual_miv_pitch_filter <- function(candidates, pitch_name) {
  pitch_class <- manual_miv_pitch_class(pitch_name)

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

manual_miv_select_syncopation_note <- function(score_template, sync_row) {
  explicit_partid <- sync_row$explicit_template_partid[[1]]
  if (!is.na(explicit_partid) && nzchar(explicit_partid)) {
    explicit_match <-
      score_template %>%
      filter(partid == explicit_partid) %>%
      manual_miv_track_filter(sync_row$voice[[1]])

    if (nrow(explicit_match) > 0) {
      return(explicit_match %>% slice(1L))
    }
  }

  tolerance <- manual_miv_onset_tolerance(sync_row$beat[[1]])
  onset <- sync_row$target_onset_beat[[1]]

  onset_candidates <-
    score_template %>%
    filter(abs(onset_beat - onset) <= tolerance) %>%
    manual_miv_pitch_filter(sync_row$pitch[[1]])

  if (nrow(onset_candidates) == 1L) {
    return(onset_candidates %>% slice(1L))
  }

  if (nrow(onset_candidates) > 1L) {
    voiced <- manual_miv_track_filter(onset_candidates, sync_row$voice[[1]])
    if (nrow(voiced) == 1L) {
      return(voiced %>% slice(1L))
    }
    if (nrow(voiced) > 1L) {
      return(
        manual_miv_rank_candidates(
          voiced,
          sync_row$selection_rank[[1]]
        )
      )
    }
    return(manual_miv_rank_candidates(onset_candidates, "highest"))
  }

  sounding_candidates <-
    score_template %>%
    manual_miv_pitch_filter(sync_row$pitch[[1]]) %>%
    filter(
      onset_beat <= onset + tolerance,
      offset_beat >= onset - tolerance
    )

  if (nrow(sounding_candidates) == 1L) {
    return(sounding_candidates %>% slice(1L))
  }

  if (nrow(sounding_candidates) > 1L) {
    voiced <- manual_miv_track_filter(sounding_candidates, sync_row$voice[[1]])
    if (nrow(voiced) == 1L) {
      return(voiced %>% slice(1L))
    }
    if (nrow(voiced) > 1L) {
      return(
        manual_miv_rank_candidates(
          voiced,
          sync_row$selection_rank[[1]]
        )
      )
    }
    return(manual_miv_rank_candidates(sounding_candidates, "highest"))
  }

  sounding_candidates
}

score_miv_syncopation_events <- function(
  score_template = load_miv_score_template(),
  syncopations = manual_miv_syncopation_notes()
) {
  map_dfr(
    seq_len(nrow(syncopations)),
    function(i) {
      row <- syncopations[i, ]
      selected <- manual_miv_select_syncopation_note(score_template, row)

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

manual_miv_attach_syncopation_flags <- function(notes, syncopation_events) {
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

manual_miv_pick_pc <- function(pool, pitch_class, voice, used_partids, prefer_pedal = FALSE) {
  cand <- pool %>%
    filter(
      as.integer(round(pitch_score)) %% 12 == pitch_class,
      !partid %in% used_partids
    )

  if (nrow(cand) == 0) {
    return(cand)
  }

  if (isTRUE(prefer_pedal) && any(!is.na(cand$track) & cand$track == 0)) {
    cand <- cand %>%
      filter(!is.na(track), track == 0) %>%
      arrange(pitch_score, partid)
    return(cand %>% slice(1L))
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

manual_miv_match_token_at_onset <- function(pool, token, voice, prefer_pedal = FALSE) {
  used <- character()
  chosen <- vector("list", nrow(token))

  for (i in seq_len(nrow(token))) {
    picked <- manual_miv_pick_pc(pool, token$pitch_class[[i]], voice, used, prefer_pedal)
    if (nrow(picked) == 0) {
      return(pool[0, ])
    }
    used <- c(used, picked$partid[[1]])
    chosen[[i]] <- picked
  }

  bind_rows(chosen)
}

manual_miv_try_token_in <- function(later, token, voice, prefer_pedal = FALSE) {
  onsets <- sort(unique(round(later$onset_beat, 8)))
  empty <- later[0, ]

  for (on in onsets) {
    pool <- later %>% filter(abs(onset_beat - on) < 0.05)
    trial <- manual_miv_match_token_at_onset(pool, token, voice, prefer_pedal)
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
      filter(onset_beat > last_on + 0.08, onset_beat <= last_on + 1.15)
    picked <- if (nrow(step) == 0) {
      empty
    } else {
      manual_miv_try_token_in(step, one, voice, prefer_pedal)
    }
    if (nrow(picked) == 0) {
      picked <- manual_miv_try_token_in(
        remaining %>% filter(onset_beat > last_on + 0.08),
        one,
        voice,
        prefer_pedal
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

manual_miv_min_gap <- function(fast_unit) {
  if (identical(fast_unit, "semiquaver")) 0.08 else 0.2
}

manual_miv_match_bands <- function(fast_unit) {
  if (identical(fast_unit, "semiquaver")) {
    c(0.4, 0.7)
  } else {
    # Next quaver, then skip at most one quaver. Do not search the
    # rest of the excerpt for a later copy of the same pitch class.
    c(0.7, 1.2, 2.15)
  }
}

manual_miv_match_one_token <- function(candidates, token, voice, last_onset, end_onset, min_gap = 0.2, bands = c(0.7, 1.2, 2.15), prefer_pedal = FALSE) {
  empty <- candidates[0, ]

  for (band in bands) {
    later <- candidates %>%
      filter(
        onset_beat > last_onset + min_gap,
        onset_beat <= end_onset + 0.06
      )
    if (is.finite(band)) {
      later <- later %>% filter(onset_beat <= last_onset + band)
    }
    if (nrow(later) == 0) {
      next
    }
    trial <- manual_miv_try_token_in(later, token, voice, prefer_pedal)
    if (nrow(trial) > 0) {
      return(trial)
    }
  }

  empty
}

manual_miv_match_pitch_path <- function(candidates, group, pitch_path = group$pitch_path[[1]]) {
  tokens <- manual_miv_parse_pitch_path(pitch_path)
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

    matched <- manual_miv_match_one_token(
      remaining,
      token,
      group$voice[[1]],
      last_onset,
      group$end_onset_beat[[1]],
      min_gap = manual_miv_min_gap(group$fast_unit[[1]]),
      bands = manual_miv_match_bands(group$fast_unit[[1]]),
      prefer_pedal = isTRUE(group$allow_pedal[[1]])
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

manual_miv_select_pedal_all <- function(score_template, group) {
  score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    ) %>%
    manual_miv_track_filter("Pedal") %>%
    arrange(onset_beat, pitch_score, partid) %>%
    mutate(note_order = row_number(), token_index = row_number())
}

manual_miv_select_remaining_manuals <- function(score_template, group, excluded_partids) {
  score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    ) %>%
    manual_miv_track_filter(group$voice[[1]]) %>%
    filter(!partid %in% excluded_partids) %>%
    filter(is.finite(duration_grid), duration_grid <= 1) %>%
    arrange(onset_beat, pitch_score, partid) %>%
    mutate(note_order = row_number(), token_index = NA_integer_)
}

manual_miv_select_top_two_after_path <- function(score_template, group) {
  path_notes <- manual_miv_match_pitch_path(
    score_template %>%
      filter(
        onset_beat >= group$start_onset_beat[[1]] - 0.06,
        onset_beat <= group$end_onset_beat[[1]] + 0.06
      ) %>%
      manual_miv_track_filter(group$voice[[1]]),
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
    manual_miv_track_filter(group$voice[[1]]) %>%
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

manual_miv_select_onsets <- function(windowed, mode, end_dyad = FALSE) {
  if (nrow(windowed) == 0) {
    return(windowed %>% mutate(note_order = integer(), token_index = integer()))
  }

  onset_groups <- split(windowed, round(windowed$onset_beat, 8))
  picked <- lapply(onset_groups, function(g) {
    n <- nrow(g)
    hi <- g %>% arrange(desc(pitch_score), partid)
    lo <- g %>% arrange(pitch_score, partid)
    if (identical(mode, "highest")) {
      hi %>% slice(1L)
    } else if (identical(mode, "lowest")) {
      lo %>% slice(1L)
    } else if (identical(mode, "top_and_mid_of_three")) {
      if (n >= 3L) hi %>% slice(1:2) else hi %>% slice(1L)
    } else if (identical(mode, "lowest_two_if_triple")) {
      if (n >= 3L) lo %>% slice(1:2) else lo %>% slice(1L)
    } else {
      g[0, ]
    }
  })

  out <- bind_rows(picked)

  if (isTRUE(end_dyad) && nrow(out) > 0) {
    last_on <- max(out$onset_beat)
    extra <- windowed %>%
      filter(near(onset_beat, last_on, tol = 0.04)) %>%
      arrange(desc(pitch_score), partid) %>%
      slice(1:min(2L, n()))
    out <- bind_rows(
      out %>% filter(onset_beat < last_on - 0.04),
      extra
    )
  }

  out %>%
    arrange(onset_beat, desc(pitch_score), partid) %>%
    mutate(note_order = row_number(), token_index = NA_integer_)
}

manual_miv_select_group_notes <- function(score_template, group, excluded_partids = character()) {
  score_template <- grouping_drop_other_voice_restored(
    score_template, group$voice[[1]]
  )
  windowed <- score_template %>%
    filter(
      onset_beat >= group$start_onset_beat[[1]] - 0.06,
      onset_beat <= group$end_onset_beat[[1]] + 0.06
    )

  allow_pedal <- isTRUE(group$allow_pedal[[1]])
  if (!allow_pedal) {
    windowed <- manual_miv_track_filter(windowed, group$voice[[1]])
  } else if (!identical(group$voice[[1]], "Pedal") &&
      !identical(group$selection_mode[[1]], "pedal_all")) {
    windowed <- windowed
  }

  selected <- switch(
    group$selection_mode[[1]],
    pitch_path = manual_miv_match_pitch_path(windowed, group),
    pedal_all = manual_miv_select_pedal_all(score_template, group),
    remaining_manuals = manual_miv_select_remaining_manuals(
      score_template, group, excluded_partids
    ),
    top_two_after_path = manual_miv_select_top_two_after_path(score_template, group),
    top_and_mid_of_three = manual_miv_select_onsets(windowed, "top_and_mid_of_three"),
    lowest_manual = manual_miv_select_onsets(windowed, "lowest"),
    lowest_two_if_triple = manual_miv_select_onsets(windowed, "lowest_two_if_triple"),
    highest = manual_miv_select_onsets(windowed, "highest"),
    highest_end_dyad = manual_miv_select_onsets(windowed, "highest", end_dyad = TRUE),
    windowed[0, ]
  )

  selected %>%
    mutate(
      group_id = group$group_id[[1]],
      section = group$section[[1]],
      voice = group$voice[[1]],
      expected_fast_notes = group$expected_fast_notes[[1]],
      expected_total_notes = group$expected_total_notes[[1]],
      fast_unit = coalesce(group$fast_unit[[1]], "quaver"),
      selection_mode = group$selection_mode[[1]],
      annotation_note = group$annotation_note[[1]],
      n_path_tokens = length(manual_miv_parse_pitch_path(group$pitch_path[[1]])),
      n_matched_tokens = if ("token_index" %in% names(.)) {
        n_distinct(token_index[!is.na(token_index)])
      } else {
        NA_integer_
      }
    )
}

score_miv_manual_grouping_notes <- function(
  definitions = manual_miv_group_definitions(),
  score_template = load_miv_score_template()
) {
  score_template <- grouping_attach_claimed_voice(score_template, "MendelssohnIV")
  selected_by_group <- list()

  for (i in seq_len(nrow(definitions))) {
    group <- definitions[i, ]
    excluded <- character()
    if (!is.na(group$exclude_group_id[[1]]) &&
        group$exclude_group_id[[1]] %in% names(selected_by_group)) {
      excluded <- selected_by_group[[group$exclude_group_id[[1]]]]$partid
    }

    selected_by_group[[group$group_id[[1]]]] <-
      manual_miv_select_group_notes(score_template, group, excluded)
  }

  bind_rows(selected_by_group) %>%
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

score_miv_e_groupings_from_q <- function(
  q_notes = score_miv_manual_grouping_notes(),
  e_template = load_miv_score_template(organ = "E")
) {
  grouping_accents_transfer_q_notes_to_organ_template(
    q_notes,
    e_template,
    organ = "E"
  )
}

score_miv_manual_grouping_groups <- function(score_notes) {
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

manual_miv_load_performance_notes <- function(notes_path = "input/notes.csv") {
  read_csv(notes_path, show_col_types = FALSE) %>%
    filter(
      piece == manual_miv_piece,
      organ %in% manual_miv_organs,
      take %in% manual_miv_takes
    ) %>%
    mutate(
      offset_beat = onset_beat + duration_beat,
      offset_sec = onset_sec + duration_sec,
      is_matched = is.finite(onset_sec) & is.finite(duration_sec),
      bar_number = manual_miv_bar_from_beat(onset_beat),
      beat_number = manual_miv_beat_in_bar(onset_beat),
      offset_bar_number = manual_miv_bar_from_beat(offset_beat),
      offset_beat_number = manual_miv_beat_in_bar(offset_beat),
      duration_grid = manual_miv_duration_grid(duration_beat),
      duration_label = manual_miv_duration_label(duration_grid),
      pitch_name = manual_miv_pitch_name(pitch_score)
    )
}

manual_miv_join_performance_notes <- function(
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

manual_miv_performance_tempo <- function(performance_notes) {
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

manual_miv_beat_spans <- function(performance_notes) {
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
      span_bar_number = manual_miv_bar_from_beat(onset_beat),
      span_metrical_beat = floor(onset_beat %% manual_miv_beats_per_bar) + 1,
      beat_start_sec = first_onset_sec,
      beat_span_duration_sec,
      beat_span_bpm = 60 / beat_span_duration_sec,
      next_whole_onset_sec
    )
}

manual_miv_summarise_chord_asynchrony <- function(notes, beat_col, time_col, prefix) {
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

manual_miv_grouping_metrics <- function(performance_group_notes, performance_notes) {
  tempo <- manual_miv_performance_tempo(performance_notes)
  beat_spans <- manual_miv_beat_spans(performance_notes)
  onset_async <- manual_miv_summarise_chord_asynchrony(
    performance_notes, onset_beat, onset_sec, "onset"
  )
  offset_async <- manual_miv_summarise_chord_asynchrony(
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

manual_miv_grouping_coverage <- function(performance_group_notes) {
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

write_miv_manual_grouping_spreadsheets <- function(notes_path = "input/notes.csv") {
  init_output_dirs("grouping_accents")

  definitions <- manual_miv_group_definitions()
  score_template <- load_miv_score_template(notes_path)
  syncopation_events <- score_miv_syncopation_events(score_template)
  score_notes <- score_miv_manual_grouping_notes(definitions, score_template)
  score_groups <- score_miv_manual_grouping_groups(score_notes)
  performance_notes <- manual_miv_load_performance_notes(notes_path)
  performance_group_notes <-
    manual_miv_join_performance_notes(score_notes, performance_notes)
  metric_notes <- manual_miv_grouping_metrics(performance_group_notes, performance_notes)
  coverage <- manual_miv_grouping_coverage(performance_group_notes)

  validation_summary <-
    score_groups %>%
    count(validation_status, name = "n_groups") %>%
    arrange(validation_status)

  write_csv(
    score_groups,
    manual_miv_output("audit", "MIV_manual_grouping_score_groups.csv")
  )
  write_csv(
    score_notes,
    manual_miv_output("audit", "MIV_manual_grouping_score_notes.csv")
  )
  write_csv(
    performance_group_notes,
    manual_miv_output("audit", "MIV_manual_grouping_performance_notes.csv")
  )
  write_csv(
    metric_notes,
    manual_miv_output("audit", "MIV_manual_grouping_performance_metrics.csv")
  )
  write_csv(
    coverage,
    manual_miv_output("summaries", "MIV_manual_grouping_coverage.csv")
  )
  write_csv(
    validation_summary,
    manual_miv_output("summaries", "MIV_manual_grouping_validation_summary.csv")
  )
  write_csv(
    syncopation_events,
    manual_miv_output("audit", "MIV_syncopations.csv")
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
