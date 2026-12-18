# BWV 542a diminished / half-diminished sonorities (manual list).
# A note is in the chord if its score span overlaps [start, end).
# Point events use a tiny end just after the listed beat. 23/2 extends
# through the following semiquaver so the delayed Ab is included; 23/2.25
# is not a separate chord. 13/4.25 and 17/4.5 are not encoded.
# Source from project root; do not run this file directly.

interpretation_542a_diminished_onset <- function(bar, beat) {
  (bar - 1) * 4 + (beat - 1)
}

interpretation_542a_diminished_chords <- tribble(
  ~chord_bar, ~chord_beat, ~diminished_label, ~diminished_kind, ~diminished_bass, ~end_beat,
  1, 3, "F#dim7/G", "dim7", "G", NA_real_,
  2, 1, "Bdim7/G", "dim7", "G", NA_real_,
  3, 1, "Ahalfdim7", "halfdim7", NA_character_, NA_real_,
  3, 3, "F#dim7/G", "dim7", "G", NA_real_,
  8, 3, "C#dim7/D", "dim7", "D", NA_real_,
  9, 1, "edim7", "halfdim7", NA_character_, NA_real_,
  9, 3.5, "ddim7/B", "dim7", "B", NA_real_,
  10, 3.5, "F#dim7", "dim7", NA_character_, NA_real_,
  11, 3.5, "C#dim7", "dim7", NA_character_, NA_real_,
  14, 4.5, "C#dim7/Bb", "dim7", "Bb", NA_real_,
  15, 1, "C#dim7/D", "dim7", "D", NA_real_,
  15, 4.5, "Bdim7/D", "dim7", "D", NA_real_,
  17, 1.5, "F#dim7", "dim7", NA_character_, NA_real_,
  18, 4, "C#dim/D", "dim", "D", NA_real_,
  20, 4.5, "Adim7", "dim7", NA_character_, NA_real_,
  21, 2.5, "Abdim7", "dim7", NA_character_, NA_real_,
  22, 3, "Bdim7", "dim7", NA_character_, NA_real_,
  22, 4, "cdim", "dim", NA_character_, NA_real_,
  22, 4.5, "Adim7", "dim7", NA_character_, NA_real_,
  23, 2, "Abdim7", "dim", NA_character_, 2.5,
  23, 4.5, "Edim7", "dim7", NA_character_, NA_real_,
  24, 1, "Edim7/Ab", "dim7", "Ab", NA_real_,
  25, 3.5, "Dbdim7", "dim7", NA_character_, NA_real_,
  26, 3.5, "Bdim7", "dim7", NA_character_, NA_real_,
  27, 3, "F#dim", "dim", NA_character_, NA_real_,
  27, 3.5, "F#dim7", "dim7", NA_character_, NA_real_,
  28, 2, "Ehalfdim7", "halfdim7", NA_character_, NA_real_,
  28, 4, "F#dim7", "dim7", NA_character_, NA_real_,
  35, 1, "Gdim7", "dim7", NA_character_, NA_real_,
  35, 2.5, "Gdim7", "dim7", NA_character_, NA_real_,
  35, 3, "D#dim7", "dim7", NA_character_, NA_real_,
  35, 4, "A#dim", "dim", NA_character_, NA_real_,
  36, 2.5, "F#dim7/B", "dim7", "B", NA_real_,
  36, 4, "F#halfdim7", "halfdim7", NA_character_, NA_real_,
  37, 2, "D#dim7/B", "dim7", "B", NA_real_,
  37, 3, "D#dim7", "dim", NA_character_, NA_real_,
  37, 4, "A#dim7", "dim7", NA_character_, NA_real_,
  38, 2.5, "D#dim7", "dim", NA_character_, NA_real_,
  38, 4, "G#dim7", "dim7", NA_character_, NA_real_,
  40, 1.75, "F#dim7", "dim7", NA_character_, NA_real_,
  42, 1.5, "F#dim7", "dim7", NA_character_, NA_real_,
  42, 3, "C#dim", "dim", NA_character_, NA_real_,
  42, 3.5, "C#dim7", "dim7", NA_character_, NA_real_,
  43, 2.5, "C#dim7", "dim7", NA_character_, NA_real_,
  44, 1.5, "C#dim7", "dim7", NA_character_, NA_real_,
  44, 4.5, "Edim7", "dim7", NA_character_, NA_real_,
  45, 1, "C#dim7/C", "dim7", "C", NA_real_,
  46, 1.5, "Bdim7", "dim", NA_character_, NA_real_,
  48, 1, "C#dim7", "dim7", NA_character_, NA_real_
)

interpretation_542a_diminished_chords$start_onset_beat <-
  interpretation_542a_diminished_onset(
    interpretation_542a_diminished_chords$chord_bar,
    interpretation_542a_diminished_chords$chord_beat
  )
interpretation_542a_diminished_chords$end_onset_beat <- ifelse(
  is.finite(interpretation_542a_diminished_chords$end_beat),
  interpretation_542a_diminished_onset(
    interpretation_542a_diminished_chords$chord_bar,
    interpretation_542a_diminished_chords$end_beat
  ),
  interpretation_542a_diminished_chords$start_onset_beat + 1e-6
)
interpretation_542a_diminished_chords$end_beat <- NULL
