# Score-based voice labels for BWV 542a.
#
# Pedal = Q track 0. Soprano = unique top manual except listed rest windows
# and three diversions (bars 17/1, 20/4, 46/1) where a written dotted quaver
# is treated as a semiquaver so the line stays monophonic. Alto 1 / Alto 2 /
# Tenor come from manual sequences. Unison/split attacks may share a score
# note (duplicate rows). Do not run this file directly.

source("grouping_accents/542a/_542a_manual_grouping_data.R")

manual_542a_voice_excerpt <- "voices"
manual_542a_hold_overlap_min <- 0.1

manual_542a_soprano_silent_windows <- function() {
  tribble(
    ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~restart,
    9, 2, 9, 2.5, "F quaver",
    13, 4, 13, 4.25, "F semiquaver",
    19, 2.5, 19, 2.627, "Bb demisemiquaver; G at 2.5 is Alto",
    25, 2, 25, 3.5, "Bb5 / hierarchy restart",
    27, 2.5, 27, 3.5, "C6 restart",
    48, 2.5, 48, 4.5, "final chord",
    38, 4.5, 39, 1.25, "soprano rests under the held D5 (Alto 1, restored 2026-11-17); resumes on G5 at 39/1.25"
  )
}

manual_542a_in_windows <- function(bar, beat, windows) {
  if (nrow(windows) == 0) {
    return(FALSE)
  }
  p <- manual_542a_score_beat(bar, beat)
  starts <- manual_542a_score_beat(windows$start_bar, windows$start_beat)
  ends <- manual_542a_score_beat(windows$end_bar, windows$end_beat)
  any(p >= starts - 1e-9 & p < ends - 1e-9)
}

manual_542a_soprano_active <- function(bar, beat) {
  !manual_542a_in_windows(bar, beat, manual_542a_soprano_silent_windows())
}

manual_542a_pitch_class_from_name <- function(pitch_name) {
  tok <- str_replace(pitch_name, "-?\\d+$", "")
  unname(manual_542a_pitch_classes[[tok]])
}

# Written durations that soprano treats as shorter so the next attack does not
# overlap. Also used as iso-run terminators (Eb5 / Ab4), not the shortened note.
manual_542a_soprano_duration_overrides <- function() {
  tribble(
    ~bar, ~beat, ~pitch_name, ~duration_beat, ~annotation_note,
    17, 1.25, "F#4", 0.25,
    "Soprano treats written dotted quaver F# as a semiquaver; run-end is Eb5 at 1.5.",
    46, 1.25, "B3", 0.25,
    "Soprano treats written dotted quaver B as a semiquaver; run-end is Ab4 at 1.5."
  )
}

manual_542a_iso_voice_to_score <- function(voice) {
  case_when(
    voice == "Soprano" ~ "Soprano",
    voice == "Alto" ~ "Alto 1",
    voice == "Lower alto" ~ "Alto 2",
    voice == "Tenor" ~ "Tenor",
    voice == "Pedal" ~ "Pedal",
    TRUE ~ NA_character_
  )
}

# Unique SATB labels from 542a iso-run grouping (not mixed cadence paths).
manual_542a_iso_run_voice_lookup <- function(score_template) {
  iso_notes <- score_542a_manual_grouping_notes(
    manual_542a_group_definitions(),
    score_template
  )
  iso_notes %>%
    mutate(score_voice = manual_542a_iso_voice_to_score(voice)) %>%
    filter(!is.na(score_voice)) %>%
    group_by(template_partid, score_voice) %>%
    summarise(
      iso_groups = paste(unique(group_id), collapse = "; "),
      iso_run_voice = paste(sort(unique(voice)), collapse = "|"),
      .groups = "drop"
    ) %>%
    arrange(template_partid, score_voice)
}

# Inner-voice (and a few soprano) attacks with bar/beat stamps.
# Pitch may be a class (Bb) or a named octave (Bb4). Splits may repeat a beat.
manual_542a_explicit_inner <- function() {
  tribble(
    ~bar, ~beat, ~pitch, ~score_voice, ~annotation_note,
    1, 1, "Bb4", "Alto 1", "Opening inner crotchet",
    1, 1, "G4", "Alto 2", "Opening inner crotchet",
    1, 1, "D4", "Tenor", "Opening inner crotchet",
    1, 3, "A4", "Alto 1", NA_character_,
    1, 3, "F#4", "Alto 2", NA_character_,
    1, 3, "C4", "Tenor", NA_character_,
    2, 1, "Ab4", "Alto 1", NA_character_,
    2, 1, "F4", "Alto 2", NA_character_,
    2, 1, "D4", "Tenor", NA_character_,
    2, 3, "C5", "Alto 1", "Higher inner C (C5 crotchet, restored 2026-11-17, n9101); Alto 2 is G4",
    2, 3, "C4", "Tenor", "Lower inner C (was labelled Alto 1 while the C5 was missing)",
    2, 3, "G4", "Alto 2", "Corrected from D",
    3, 1, "Eb4", "Alto 1", NA_character_,
    3, 1, "C4", "Alto 2", NA_character_,
    3, 1, "A3", "Tenor", NA_character_,
    3, 3, "Eb4", "Alto 1", NA_character_,
    3, 3, "C4", "Alto 2", NA_character_,
    3, 3, "A3", "Tenor", NA_character_,
    8, 1.627, "C5", "Alto 1", "Bar 8 inner from 1.627",
    8, 1.75, "Bb4", "Alto 1", NA_character_,
    8, 1.873, "A4", "Alto 1", NA_character_,
    8, 2, "Bb4", "Alto 1", NA_character_,
    8, 2.127, "D5", "Alto 1", NA_character_,
    8, 3, "E5", "Alto 1", NA_character_,
    9, 1.5, "D5", "Alto 1", "Quaver D, second-highest under F#",
    9, 1.5, "A4", "Alto 2", "Continues n258 Bb4 which offsets at this onset",
    8, 1.627, "C5", "Alto 2", "Doubles Alto 1 then continues C-Bb",
    8, 1.75, "Bb4", "Alto 2", NA_character_,
    8, 1.873, "A4", "Alto 2", NA_character_,
    8, 2, "Bb4", "Alto 2", NA_character_,
    8, 2.127, "D5", "Alto 2", "D treated as demisemiquaver for Alto 2",
    8, 2.25, "C5", "Alto 2", NA_character_,
    8, 2.373, "Bb4", "Alto 2", NA_character_,
    8, 2.627, "F4", "Tenor", "Fourth-highest 32nd line",
    8, 2.75, "Eb4", "Tenor", NA_character_,
    8, 2.873, "D4", "Tenor", NA_character_,
    8, 3, "C#4", "Tenor", NA_character_,
    8, 3.127, "Bb3", "Tenor", NA_character_,
    8, 3.25, "A3", "Tenor", NA_character_,
    8, 3.373, "G3", "Tenor", NA_character_,
    8, 3.5, "E4", "Tenor", NA_character_,
    8, 3.627, "C#4", "Tenor", NA_character_,
    8, 3.75, "Bb3", "Tenor", NA_character_,
    8, 3.873, "A3", "Tenor", NA_character_,
    8, 4, "G3", "Tenor", NA_character_,
    8, 4.127, "Bb3", "Tenor", NA_character_,
    8, 4.25, "A3", "Tenor", NA_character_,
    8, 4.373, "G3", "Tenor", NA_character_,
    8, 4.5, "C#4", "Tenor", NA_character_,
    8, 4.627, "E4", "Tenor", NA_character_,
    8, 4.75, "D4", "Tenor", NA_character_,
    8, 4.873, "C#4", "Tenor", NA_character_,
    9, 1, "D4", "Tenor", NA_character_,
    9, 3.5, "Ab4", "Alto 1", NA_character_,
    9, 4.5, "G4", "Alto 1", NA_character_,
    9, 4.75, "F4", "Alto 1", NA_character_,
    9, 3.5, "F4", "Tenor", NA_character_,
    9, 3.75, "D4", "Tenor", NA_character_,
    9, 4, "B3", "Tenor", NA_character_,
    9, 4.25, "C4", "Tenor", NA_character_,
    9, 4.5, "D4", "Tenor", NA_character_,
    10, 1, "F4", "Alto 1", NA_character_,
    10, 1, "G3", "Tenor", NA_character_,
    10, 1.25, "B3", "Tenor", NA_character_,
    10, 1.5, "Eb4", "Alto 1", NA_character_,
    10, 1.5, "C4", "Tenor", NA_character_,
    10, 1.75, "D4", "Alto 1", NA_character_,
    10, 2, "Eb4", "Alto 1", NA_character_,
    10, 2.5, "C4", "Tenor", NA_character_,
    10, 2.75, "A3", "Tenor", NA_character_,
    10, 3, "F#3", "Tenor", NA_character_,
    10, 3.25, "G3", "Tenor", NA_character_,
    10, 3.5, "C5", "Alto 1", NA_character_,
    10, 3.5, "A3", "Tenor", NA_character_,
    10, 3.75, "A4", "Alto 1", NA_character_,
    10, 4, "F#4", "Alto 1", NA_character_,
    10, 4.25, "G4", "Alto 1", NA_character_,
    10, 4.5, "A4", "Alto 1", NA_character_,
    11, 1, "D4", "Alto 1", NA_character_,
    11, 1.25, "F#4", "Alto 1", NA_character_,
    11, 1.5, "G4", "Alto 1", NA_character_,
    11, 1.5, "G3", "Tenor", NA_character_,
    11, 1.75, "F#3", "Tenor", NA_character_,
    11, 2, "G3", "Tenor", NA_character_,
    11, 2.25, "A3", "Tenor", NA_character_,
    11, 2.5, "Bb3", "Tenor", NA_character_,
    11, 3.5, "G4", "Alto 1", NA_character_,
    11, 3.75, "E4", "Alto 1", NA_character_,
    11, 4, "C#4", "Alto 1", NA_character_,
    11, 4.25, "D4", "Alto 1", NA_character_,
    11, 4.5, "E4", "Alto 1", NA_character_,
    11, 4.5, "A3", "Tenor", NA_character_,
    11, 4.75, "G3", "Tenor", NA_character_,
    12, 1, "A3", "Alto 1", NA_character_,
    12, 1.25, "C#4", "Alto 1", NA_character_,
    12, 1.5, "D4", "Alto 1", NA_character_,
    12, 1.5, "F3", "Tenor", NA_character_,
    12, 1.75, "E3", "Tenor", NA_character_,
    12, 2, "F3", "Tenor", NA_character_,
    12, 2.25, "G3", "Tenor", NA_character_,
    12, 2.5, "A4", "Alto 1", NA_character_,
    12, 2.5, "A3", "Tenor", NA_character_,
    12, 2.75, "F3", "Tenor", NA_character_,
    12, 3, "D3", "Tenor", NA_character_,
    12, 3.25, "F3", "Tenor", NA_character_,
    12, 3.5, "G4", "Alto 1", NA_character_,
    12, 3.5, "G3", "Tenor", "Dotted quaver G (restored 2026-11-17, n9102)",
    12, 4.25, "A3", "Tenor", NA_character_,
    12, 4.5, "Bb3", "Tenor", NA_character_,
    12, 4.75, "G3", "Tenor", NA_character_,
    13, 1, "E3", "Tenor", NA_character_,
    13, 1.5, "A3", "Tenor", NA_character_,
    13, 1.75, "G3", "Tenor", NA_character_,
    13, 2, "F3", "Tenor", NA_character_,
    13, 2.25, "G4", "Alto 1", NA_character_,
    13, 2.25, "E3", "Tenor", NA_character_,
    13, 2.5, "F4", "Alto 1", NA_character_,
    13, 2.5, "D3", "Tenor", NA_character_,
    13, 2.75, "E4", "Alto 1", NA_character_,
    13, 2.75, "C#3", "Tenor", NA_character_,
    13, 3, "F4", "Alto 1", NA_character_,
    13, 3, "D3", "Tenor", NA_character_,
    13, 3.25, "C#4", "Alto 1", NA_character_,
    13, 3.25, "E3", "Tenor", NA_character_,
    13, 3.5, "D4", "Alto 1", NA_character_,
    13, 3.5, "F3", "Tenor", NA_character_,
    13, 3.75, "F4", "Alto 1", NA_character_,
    13, 3.75, "D3", "Tenor", NA_character_,
    13, 4, "B3", "Alto 1", NA_character_,
    13, 4, "Ab3", "Alto 2", NA_character_,
    14, 1, "A3", "Alto 1", NA_character_,
    14, 1, "E3", "Tenor", NA_character_,
    15, 1.5, "F#3", "Tenor", NA_character_,
    16, 1.5, "C4", "Alto 2", "User: Alto 2, I think",
    17, 2, "D4", "Tenor", NA_character_,
    17, 2.5, "C5", "Alto 1", NA_character_,
    17, 2.5, "A3", "Alto 2", NA_character_,
    17, 3, "Bb3", "Tenor", NA_character_,
    17, 3.5, "D4", "Tenor", NA_character_,
    17, 3.75, "C4", "Tenor", NA_character_,
    17, 4, "Bb3", "Tenor", NA_character_,
    17, 4.25, "G3", "Tenor", NA_character_,
    17, 4.5, "A4", "Alto 1", NA_character_,
    17, 4.5, "C4", "Tenor", NA_character_,
    17, 4.75, "D4", "Tenor", NA_character_,
    17, 4.875, "Eb4", "Tenor", NA_character_,
    14, 4.5, "C#5", "Alto 1", "Alto 1 split 2nd-highest",
    14, 4.5, "G4", "Alto 1", "Alto 1 split 3rd-highest",
    15, 1.5, "B4", "Alto 1", NA_character_,
    15, 1.5, "F#4", "Alto 1", NA_character_,
    14, 4.5, "Bb3", "Alto 2", "Alto 2 split 4th-highest",
    14, 4.5, "G3", "Alto 2", "Alto 2 split 5th-highest",
    15, 1.5, "B3", "Alto 2", "Both Alto 2 lines resolve to B",
    15, 4.5, "F5", "Alto 1", NA_character_,
    15, 4.5, "B4", "Alto 1", NA_character_,
    16, 1.5, "Eb5", "Alto 1", NA_character_,
    16, 1.5, "C5", "Alto 1", NA_character_,
    15, 4.5, "D4", "Alto 2", NA_character_,
    14, 4.5, "E4", "Tenor", NA_character_,
    15, 1.5, "F#4", "Tenor", "2nd-highest F# quaver",
    15, 4.5, "F4", "Tenor", NA_character_,
    16, 1, "G4", "Tenor", "Crotchet G, only attack on the beat",
    17, 1, "G4", "Alto 1", "Unison with soprano then split",
    17, 1.25, "F#4", "Alto 1", NA_character_,
    17, 1.5, "C5", "Alto 1", NA_character_,
    17, 2, "Bb4", "Alto 1", NA_character_,
    17, 2.5, "A4", "Alto 1", NA_character_,
    17, 3, "Bb4", "Alto 1", NA_character_,
    18, 1, "A4", "Alto 1", NA_character_,
    17, 1, "G4", "Alto 2", NA_character_,
    17, 1.25, "F#4", "Alto 2", NA_character_,
    17, 2, "G4", "Alto 2", NA_character_,
    17, 2.5, "A4", "Alto 2", NA_character_,
    17, 3, "G4", "Alto 2", NA_character_,
    17, 3.5, "F#4", "Alto 2", "Score F#4 (was unmatched as F4)",
    17, 4, "G4", "Alto 2", NA_character_,
    18, 1, "F#4", "Alto 2", NA_character_,
    17, 1.5, "C4", "Tenor", NA_character_,
    18, 3.5, "D4", "Tenor", "Tenor split",
    18, 3.5, "F#4", "Tenor", "Tenor split",
    18, 4, "E4", "Tenor", "Tenor split",
    18, 4, "G4", "Tenor", "Tenor split",
    19, 1.5, "F#4", "Tenor", "Tenor split",
    19, 1.5, "A4", "Tenor", "Tenor split",
    19, 2, "G3", "Tenor", "Tenor split; G4 is at 2.25 Alto",
    19, 2, "Bb3", "Tenor", "Tenor split; Bb4 is soprano",
    19, 2.127, "A4", "Alto 1", "32nd line; G at 2.5 is Alto not soprano",
    19, 2.25, "G4", "Alto 1", NA_character_,
    19, 2.373, "F#4", "Alto 1", NA_character_,
    19, 2.5, "G4", "Alto 1", NA_character_,
    19, 2.127, "A4", "Alto 2", NA_character_,
    19, 2.25, "G4", "Alto 2", NA_character_,
    19, 2.373, "F#4", "Alto 2", NA_character_,
    19, 2.5, "G4", "Alto 2", NA_character_,
    19, 4.5, "Eb4", "Alto 1", "Alto 1 split",
    19, 4.5, "C#4", "Alto 1", "Alto 1 split",
    19, 4.5, "Bb3", "Alto 2", NA_character_,
    19, 4.5, "G3", "Tenor", "Tenor split",
    19, 4.5, "Bb3", "Tenor", "Tenor split",
    20, 1.5, "D4", "Alto 1", NA_character_,
    20, 1.5, "A3", "Alto 2", NA_character_,
    20, 1.5, "A3", "Tenor", "Back to one tenor note",
    20, 4.5, "Eb5", "Alto 1", "Quaver Eb after soprano takes Gb minim",
    20, 4.75, "D5", "Alto 1", NA_character_,
    20, 4.5, "C5", "Alto 2", "Former grouping-soprano terminator; now Alto 2",
    24, 1.5, "C5", "Alto 1", NA_character_,
    24, 4.75, "C4", "Alto 1", "Semiquaver C4",
    25, 1, "C5", "Alto 1", NA_character_,
    25, 1.5, "B4", "Alto 1", NA_character_,
    25, 1, "D4", "Tenor", "D crotchet",
    25, 1, "G3", "Tenor", "Split with D",
    25, 2.5, "Bb4", "Tenor", "Bb-G-E-F during soprano rest",
    25, 2.75, "G4", "Tenor", NA_character_,
    25, 3, "E4", "Tenor", NA_character_,
    25, 3.25, "F4", "Tenor", NA_character_,
    31, 2, "F#4", "Alto 1", "Alto 1 and 2 start together",
    31, 2, "F#4", "Alto 2", NA_character_,
    31, 3, "G4", "Alto 1", "Dotted minim in Alto 1",
    31, 3, "G4", "Alto 2", "Crotchet in Alto 2",
    33, 4, "G4", "Tenor", "G crotchet",
    34, 1, "Ab4", "Alto 1", "Semibreve Ab (higher); no Db on this beat",
    34, 1, "B3", "Alto 2", "Crotchet Cb",
    34, 1, "Ab3", "Tenor", "Lower tenor semibreve Ab (restored 2026-11-17, n9104)",
    37, 1, "B4", "Alto 1", "Crotchet B, two octaves above pedal",
    41, 4.5, "Eb4", "Alto 1", "Corrected from 4.1",
    47, 1, "D5", "Alto 1", NA_character_,
    47, 2.5, "D5", "Alto 1", NA_character_,
    47, 3.5, "F#4", "Alto 1", NA_character_,
    47, 4.5, "Eb5", "Alto 1", NA_character_,
    47, 4.75, "D5", "Alto 1", NA_character_,
    48, 1, "E5", "Alto 1", NA_character_,
    48, 4.5, "D5", "Alto 1", "Split top",
    48, 4.5, "C5", "Alto 1", "Split just below D",
    47, 1, "D5", "Alto 2", "Same as Alto 1 until 4.5",
    47, 2.5, "D5", "Alto 2", NA_character_,
    47, 3.5, "F#4", "Alto 2", NA_character_,
    47, 4.5, "Bb4", "Alto 2", "Dotted quaver Bb",
    48, 1.25, "A4", "Alto 2", NA_character_,
    48, 1.5, "Bb4", "Alto 2", NA_character_,
    48, 1.75, "A4", "Alto 2", NA_character_,
    48, 2, "Bb4", "Alto 2", NA_character_,
    48, 4.5, "A4", "Alto 2", "Split highest",
    48, 4.5, "D4", "Alto 2", "Split middle",
    21, 1, "Bb4", "Alto 2", NA_character_,
    21, 2, "B4", "Alto 2", "Cb",
    21, 2, "Ab4", "Tenor", NA_character_,
    21, 3, "Bb4", "Alto 2", NA_character_,
    21, 3, "F#4", "Tenor", "Gb",
    21, 4, "Ab4", "Alto 2", NA_character_,
    21, 4, "F4", "Tenor", NA_character_,
    22, 1, "F#4", "Alto 2", "Gb",
    22, 1.5, "Eb4", "Tenor", NA_character_,
    22, 2, "F4", "Alto 2", NA_character_,
    22, 2.5, "D4", "Tenor", NA_character_,
    22, 3.5, "F#4", "Alto 2", "Gb",
    22, 3.5, "Eb4", "Tenor", NA_character_,
    22, 4.5, "A4", "Alto 2", NA_character_,
    22, 4.5, "Eb4", "Tenor", NA_character_,
    23, 1, "F4", "Tenor", "Minim F",
    23, 3.5, "G3", "Tenor", NA_character_,
    23, 4.25, "Ab3", "Tenor", NA_character_,
    23, 4.5, "E4", "Alto 2", NA_character_,
    23, 4.5, "Bb3", "Tenor", NA_character_,
    24, 1.5, "F4", "Alto 2", NA_character_,
    24, 1.5, "Ab3", "Tenor", NA_character_,
    24, 4.5, "D4", "Tenor", "Tenor split",
    24, 4.5, "A3", "Tenor", "Tenor split",
    25, 3.5, "C#5", "Alto 1", "Crotchet Db",
    27, 2.5, "G3", "Tenor", NA_character_,
    27, 3, "C4", "Tenor", NA_character_,
    27, 3.5, "Eb4", "Tenor", NA_character_,
    28, 3.25, "G4", "Alto 1", NA_character_,
    28, 3.5, "C5", "Alto 1", NA_character_,
    29, 1.25, "A3", "Tenor", NA_character_,
    29, 1.5, "D4", "Tenor", NA_character_,
    30, 4.25, "Bb4", "Alto 1", NA_character_,
    30, 4.5, "A4", "Alto 1", NA_character_,
    30, 4.75, "G4", "Alto 1", NA_character_,
    31, 1, "D4", "Tenor", "Higher tenor split",
    31, 1.25, "E4", "Alto 1", NA_character_,
    31, 1.5, "F#4", "Alto 1", NA_character_,
    31, 4, "D4", "Alto 2", NA_character_,
    32, 1, "Eb4", "Alto 2", NA_character_,
    32, 2, "G4", "Alto 1", NA_character_,
    32, 2, "E4", "Alto 2", NA_character_,
    32, 3, "Ab4", "Alto 1", NA_character_,
    32, 3, "F4", "Alto 2", NA_character_,
    32, 4, "A4", "Alto 1", NA_character_,
    33, 1, "Bb4", "Alto 1", NA_character_,
    33, 2, "F4", "Alto 2", NA_character_,
    33, 2, "F3", "Tenor", NA_character_,
    33, 3, "Eb4", "Alto 2", NA_character_,
    33, 3, "F#3", "Tenor", "Manual crotchet F#3 (n896; n895 on some performances); Pedal quaver is restored n9109",
    33, 4, "Bb3", "Alto 2", NA_character_,
    34, 3, "C#4", "Alto 2", "Dotted minim Db",
    35, 1, "Bb3", "Tenor", NA_character_,
    35, 2.5, "C#5", "Alto 1", "Db",
    35, 2.5, "G4", "Alto 2", NA_character_,
    35, 3, "A4", "Alto 1", NA_character_,
    35, 3, "F#4", "Alto 2", NA_character_,
    35, 4, "Bb4", "Alto 1", "A#",
    36, 1, "B4", "Alto 1", NA_character_,
    36, 2, "A4", "Alto 1", NA_character_,
    36, 2, "C4", "Tenor", NA_character_,
    36, 2.5, "F#4", "Alto 2", NA_character_,
    36, 3, "G4", "Alto 1", NA_character_,
    36, 3, "E4", "Alto 2", NA_character_,
    36, 3, "B3", "Tenor", NA_character_,
    36, 4, "F#4", "Alto 1", NA_character_,
    36, 4, "F#4", "Alto 2", "Dotted crotchet vs Alto 1 crotchet",
    36, 4, "A3", "Tenor", NA_character_,
    37, 1.5, "E4", "Alto 2", NA_character_,
    37, 1.5, "G3", "Tenor", NA_character_,
    37, 2, "C5", "Alto 1", "Split",
    37, 2, "A4", "Alto 1", "Split",
    37, 2, "Eb4", "Alto 2", "D#",
    37, 2, "F#4", "Tenor", NA_character_,
    37, 3.5, "B4", "Alto 1", NA_character_,
    37, 3.5, "E4", "Alto 2", NA_character_,
    37, 4, "Bb4", "Alto 1", "A# split",
    37, 4, "G4", "Alto 1", "Split",
    37, 4.5, "C#4", "Alto 2", NA_character_,
    37, 4.5, "E3", "Tenor", NA_character_,
    38, 1, "F#3", "Tenor", NA_character_,
    38, 1.5, "B4", "Alto 1", "Split",
    38, 1.5, "F#4", "Alto 1", "Split",
    38, 1.5, "B3", "Alto 2", NA_character_,
    38, 2.5, "A4", "Alto 1", NA_character_,
    38, 2.5, "F#4", "Alto 2", NA_character_,
    38, 2.5, "F#3", "Tenor", NA_character_,
    38, 3, "Ab4", "Alto 1", "G#",
    38, 3, "B3", "Alto 2", NA_character_,
    38, 3, "Ab3", "Tenor", "G#",
    38, 3.5, "E4", "Alto 2", NA_character_,
    38, 4, "D4", "Alto 2", "Minim D",
    38, 4.5, "F3", "Tenor", "Lowest manual semiquaver; Pedal F3 quaver is n9110",
    38, 4.75, "Eb3", "Tenor", "Lowest manual semiquaver",
    39, 1, "D3", "Tenor", "Tenor crotchet D (restored 2026-11-17, n9108); Pedal D3 quaver at 1.5",
    39, 4, "C4", "Tenor", NA_character_,
    40, 1.5, "A4", "Alto 1", NA_character_,
    40, 3.5, "F#4", "Alto 1", NA_character_,
    40, 4, "G4", "Alto 1", NA_character_,
    40, 4.5, "C4", "Tenor", NA_character_,
    41, 1, "D4", "Alto 1", NA_character_,
    41, 3, "Eb4", "Alto 1", NA_character_,
    41, 4.5, "C4", "Tenor", NA_character_,
    42, 1, "A3", "Tenor", NA_character_,
    42, 1.5, "F#3", "Tenor", NA_character_,
    42, 2.5, "Bb3", "Tenor", NA_character_,
    42, 3, "E3", "Tenor", NA_character_,
    42, 3.5, "G3", "Tenor", NA_character_,
    42, 4.5, "Bb3", "Tenor", NA_character_,
    43, 1, "A3", "Tenor", NA_character_,
    44, 1, "F4", "Alto 1", NA_character_,
    44, 1, "D4", "Alto 2", NA_character_,
    44, 1, "B3", "Tenor", NA_character_,
    44, 1.5, "E4", "Alto 1", NA_character_,
    44, 1.5, "C#4", "Alto 2", NA_character_,
    44, 1.5, "Bb3", "Tenor", NA_character_,
    44, 4.5, "Bb4", "Alto 1", "Split 2nd-highest",
    44, 4.5, "E4", "Alto 1", "Split 3rd-highest",
    44, 4.5, "Bb3", "Alto 2", NA_character_,
    44, 4.5, "G3", "Tenor", NA_character_,
    45, 1, "C4", "Alto 2", NA_character_,
    45, 1.5, "Ab4", "Alto 1", NA_character_,
    45, 1.5, "F4", "Alto 1", NA_character_,
    45, 1.5, "Ab3", "Tenor", NA_character_,
    46, 1.5, "F4", "Alto 1", NA_character_,
    46, 2, "C4", "Alto 2", NA_character_,
    46, 2.5, "D4", "Alto 2", NA_character_,
    46, 3, "C4", "Alto 2", NA_character_,
    47, 4.5, "G4", "Alto 2", NA_character_,
    47, 3, "G3", "Tenor", "Lowest manual quaver; Pedal G3 quaver is n9111",
    47, 4.5, "G3", "Tenor", "Lowest manual quaver tied to a semiquaver; Pedal G3 quaver is n9112",
    47, 4.75, "F4", "Alto 2", NA_character_,
    48, 1, "E4", "Alto 2", NA_character_,
    48, 4.5, "A3", "Tenor", "Split",
    48, 4.5, "D3", "Tenor", "Split",
    49, 1, "D4", "Alto 2", "Middle D",
    49, 1, "G3", "Tenor", "2nd-lowest",
    49, 1, "D3", "Tenor", "Lowest",
    18, 3.25, "Eb5", "Soprano", NA_character_,
    21, 2.5, "D5", "Alto 1", NA_character_,
    21, 4.5, "D5", "Alto 1", NA_character_,
    22, 1, "Eb5", "Alto 1", NA_character_,
    22, 2, "F5", "Alto 1", NA_character_,
    22, 3.5, "Eb5", "Alto 1", NA_character_,
    22, 3.75, "D5", "Alto 1", NA_character_,
    22, 4, "Eb5", "Alto 1", NA_character_,
    23, 1, "Bb4", "Alto 2", "Score is Bb not B; original prose said B",
    23, 3.25, "B4", "Alto 1", NA_character_,
    23, 3.5, "C5", "Alto 1", NA_character_,
    23, 4.5, "C#5", "Alto 1", NA_character_,
    30, 2, "Bb3", "Alto 1", "Written Bb3; user: should be Bb4 like A4 at 1.75",
    30, 2.75, "F#3", "Tenor", NA_character_,
    30, 3, "G3", "Tenor", "Shared: upper LH semiquaver and lower LH crotchet tied to a semiquaver (restored 2026-11-17, n9103)",
    34, 2, "Eb4", "Alto 2", NA_character_,
    34, 2, "C4", "Alto 2", NA_character_,
    34, 3, "E4", "Alto 2", NA_character_,
    34, 4, "F4", "Alto 2", NA_character_,
    35, 1, "C#5", "Alto 1", NA_character_,
    35, 1, "G4", "Alto 2", NA_character_,
    36, 4, "C5", "Alto 1", NA_character_,
    37, 1, "G4", "Alto 1", "Split",
    37, 2, "F#3", "Alto 2", "Split",
    37, 3.5, "G4", "Alto 2", NA_character_,
    37, 3.75, "F#4", "Alto 2", NA_character_,
    37, 4, "E4", "Alto 2", NA_character_,
    40, 4.5, "Eb4", "Alto 1", NA_character_,
    43, 4, "G4", "Soprano", NA_character_,
    43, 4.5, "F#4", "Soprano", NA_character_,
    43, 4.875, "G4", "Soprano", NA_character_,
    49, 1, "D5", "Alto 1", "Split",
    49, 1, "Bb4", "Alto 1", "Split"
  )
}

manual_542a_voice_still_holding <- function(held_until, onset_beat) {
  is.finite(held_until) &&
    (held_until - onset_beat) > manual_542a_hold_overlap_min
}

# Notes restored in notes.csv on 2026-11-17 that the highest-note soprano pass
# would otherwise take (an inner voice held while the soprano moves).
manual_542a_pre_soprano_claims <- function() {
  tribble(
    ~bar, ~beat, ~pitch, ~score_voice, ~annotation_note,
    38, 4.5, "D5", "Alto 1", "D5 quaver tied to a minim tied to a semiquaver (n9105), under the soprano"
  )
}

manual_542a_find_pitch <- function(score, bar, beat, pitch, already, tol = 0.14) {
  want_pc <- manual_542a_pitch_class_from_name(pitch)
  want_midi <- if (str_detect(pitch, "\\d$")) {
    which(score$bar_number == bar &
      abs(score$beat_number - beat) <= tol &
      score$pitch_name == pitch)
  } else {
    integer()
  }

  idx <- which(
    score$bar_number == bar &
      abs(score$beat_number - beat) <= tol &
      (score$pitch_score %% 12) == want_pc &
      !score$is_pedal
  )
  if (length(want_midi) > 0) {
    idx <- intersect(idx, want_midi)
    if (length(idx) == 0) {
      idx <- want_midi
    }
  }
  idx <- setdiff(idx, already)
  if (length(idx) == 0) {
    return(integer())
  }
  idx[order(abs(score$beat_number[idx] - beat), score$pitch_score[idx])][[1]]
}

assign_542a_score_voices <- function(score_template, use_iso_run_lookup = TRUE) {
  score <- score_template %>%
    mutate(
      pitch_midi = as.integer(round(pitch_score)),
      score_voice = NA_character_,
      assignment_method = NA_character_,
      annotation_note = NA_character_,
      is_shared_copy = FALSE,
      is_pedal = !is.na(track) & track == 0,
      voice_duration_beat = duration_beat
    )

  score$score_voice[score$is_pedal] <- "Pedal"
  score$assignment_method[score$is_pedal] <- "queens_track0"

  ov <- manual_542a_soprano_duration_overrides()
  for (i in seq_len(nrow(ov))) {
    hit <- which(
      score$bar_number == ov$bar[[i]] &
        abs(score$beat_number - ov$beat[[i]]) < 0.08 &
        score$pitch_name == ov$pitch_name[[i]]
    )
    if (length(hit) > 0) {
      score$voice_duration_beat[hit[[1]]] <- ov$duration_beat[[i]]
      score$annotation_note[hit[[1]]] <- ov$annotation_note[[i]]
    }
  }

  # Inner notes that must not be taken as Soprano by the highest-note pass
  # (2026-11-17: restored notes held while the soprano moves on).
  pre <- manual_542a_pre_soprano_claims()
  for (i in seq_len(nrow(pre))) {
    hit <- manual_542a_find_pitch(score, pre$bar[[i]], pre$beat[[i]], pre$pitch[[i]], integer())
    if (length(hit) == 1 && is.na(score$score_voice[hit])) {
      score$score_voice[hit] <- pre$score_voice[[i]]
      score$assignment_method[hit] <- "explicit_pre_soprano"
      score$annotation_note[hit] <- pre$annotation_note[[i]]
    }
  }

  onsets <- sort(unique(score$onset_beat))
  held_s_until <- -Inf

  for (on in onsets) {
    idx <- which(near(score$onset_beat, on, tol = 1e-8))
    bar <- score$bar_number[idx[[1]]]
    beat <- score$beat_number[idx[[1]]]
    if (held_s_until <= on + 1e-9) {
      held_s_until <- -Inf
    }
    open <- idx[is.na(score$score_voice[idx]) & !score$is_pedal[idx]]
    s_still <- manual_542a_voice_still_holding(held_s_until, on)
    already_s <- any(score$score_voice[idx] == "Soprano", na.rm = TRUE)
    if (
      manual_542a_soprano_active(bar, beat) &&
        length(open) > 0 &&
        !already_s &&
        !s_still
    ) {
      pick <- open[which.max(score$pitch_midi[open])]
      score$score_voice[pick] <- "Soprano"
      score$assignment_method[pick] <- "highest_while_active"
      if (is.na(score$annotation_note[pick])) {
        score$annotation_note[pick] <- NA_character_
      }
    }
    s_idx <- idx[score$score_voice[idx] == "Soprano" & !is.na(score$score_voice[idx])]
    if (length(s_idx) > 0) {
      last_s <- s_idx[which.max(score$pitch_midi[s_idx])]
      held_s_until <- score$onset_beat[last_s] + score$voice_duration_beat[last_s]
    }
  }

  extra <- list()
  unmatched <- list()
  inner <- manual_542a_explicit_inner()
  used_by_voice <- list()

  for (i in seq_len(nrow(inner))) {
    row <- inner[i, ]
    voice <- row$score_voice[[1]]
    already <- used_by_voice[[voice]]
    if (is.null(already)) {
      already <- integer()
    }
    hit <- manual_542a_find_pitch(
      score, row$bar[[1]], row$beat[[1]], row$pitch[[1]], already
    )
    if (length(hit) == 0) {
      unmatched[[length(unmatched) + 1]] <- row
      next
    }
    used_by_voice[[voice]] <- c(already, hit)
    if (is.na(score$score_voice[hit])) {
      score$score_voice[hit] <- voice
      score$assignment_method[hit] <- "explicit_inner"
      if (!is.na(row$annotation_note[[1]])) {
        score$annotation_note[hit] <- row$annotation_note[[1]]
      }
    } else if (identical(score$score_voice[hit], voice)) {
      if (!is.na(row$annotation_note[[1]])) {
        score$annotation_note[hit] <- row$annotation_note[[1]]
      }
    } else {
      copy <- score[hit, ]
      copy$score_voice <- voice
      copy$assignment_method <- "shared_duplicate"
      copy$is_shared_copy <- TRUE
      copy$annotation_note <- row$annotation_note[[1]]
      extra[[length(extra) + 1]] <- copy
    }
  }

  iso_lookup <- if (isTRUE(use_iso_run_lookup)) {
    manual_542a_iso_run_voice_lookup(score_template)
  } else {
    tibble()
  }
  for (i in seq_len(nrow(iso_lookup))) {
    row <- iso_lookup[i, ]
    hit <- which(score$partid == row$template_partid[[1]] & !score$is_shared_copy)
    if (length(hit) != 1L) {
      next
    }
    hit <- hit[[1]]
    voice <- row$score_voice[[1]]
    note <- paste0("iso-run ", row$iso_run_voice[[1]], " (", row$iso_groups[[1]], ")")
    if (is.na(score$score_voice[hit])) {
      score$score_voice[hit] <- voice
      score$assignment_method[hit] <- "iso_run_voice"
      if (is.na(score$annotation_note[hit])) {
        score$annotation_note[hit] <- note
      }
    } else if (!identical(score$score_voice[hit], voice) &&
        identical(score$assignment_method[hit], "iso_run_voice")) {
      copy <- score[hit, ]
      copy$score_voice <- voice
      copy$assignment_method <- "iso_run_voice"
      copy$is_shared_copy <- TRUE
      copy$annotation_note <- note
      extra[[length(extra) + 1]] <- copy
    }
  }

  if (length(extra) > 0) {
    score <- bind_rows(score, bind_rows(extra))
  }
  score <- score %>%
    arrange(onset_beat, desc(pitch_score), score_voice, partid)

  list(
    score = score,
    unmatched_explicit = bind_rows(unmatched)
  )
}

score_542a_voices <- function(score_template = load_542a_score_template()) {
  assigned <- assign_542a_score_voices(score_template)
  list(
    score_notes = assigned$score,
    unmatched_explicit = assigned$unmatched_explicit
  )
}

manual_542a_unvoiced_notes <- function(score_notes) {
  score_notes %>%
    filter(!is_shared_copy, is.na(score_voice)) %>%
    transmute(
      partid,
      bar_number,
      beat_number,
      pitch_name,
      pitch_score,
      duration_beat,
      track,
      onset_beat
    ) %>%
    arrange(onset_beat, desc(pitch_score))
}

manual_542a_voice_output <- function(category, filename) {
  grouping_accents_output("542a", manual_542a_voice_excerpt, category, filename)
}
