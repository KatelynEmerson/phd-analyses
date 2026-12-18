# BWV 542b diminished / half-diminished sonorities (manual list).
# A note is in the chord if its score span overlaps [start, end).
# Point events use a tiny end just after the listed beat. 114/3.5 extends
# through 114/3.75 (same Adim). Bar/beat → notes.csv onset uses bar_offset = 1.5.
# Dropped after filters + check: 72/2, 81/2, 109/1–1.75.
# Source from project root; do not run this file directly.

interpretation_542b_bar_offset <- 1.5

interpretation_542b_diminished_onset <- function(bar, beat) {
  (bar - 1) * 4 + (beat - 1) - interpretation_542b_bar_offset
}

interpretation_542b_diminished_chords <- tribble(
  ~chord_bar, ~chord_beat, ~diminished_label, ~diminished_kind, ~diminished_bass, ~end_beat,
  17, 1, "Ehalfdim7", "halfdim7", NA_character_, NA_real_,
  20, 3, "Adim", "dim", NA_character_, NA_real_,
  20, 4, "F#dim", "dim", NA_character_, NA_real_,
  24, 4, "Edim", "dim", NA_character_, NA_real_,
  58, 2.5, "Edim", "dim", NA_character_, NA_real_,
  59, 4.5, "Bdim", "dim", NA_character_, NA_real_,
  60, 4.5, "F#dim", "dim", NA_character_, NA_real_,
  65, 4.5, "Ehalfdim7", "halfdim7", NA_character_, NA_real_,
  67, 3, "Ahalfdim7", "halfdim7", NA_character_, NA_real_,
  71, 4, "Ddim", "dim", NA_character_, NA_real_,
  87, 2, "Gdim", "dim", NA_character_, NA_real_,
  89, 1.5, "Bdim7", "dim7", "F", NA_real_,
  93, 2.5, "Adim", "dim", NA_character_, NA_real_,
  109, 2, "C#dim", "dim", NA_character_, NA_real_,
  112, 3, "Ahalfdim7", "halfdim7", NA_character_, NA_real_,
  113, 2.5, "F#dim7", "dim7", "A", NA_real_,
  113, 4.5, "F#dim7", "dim7", "A", NA_real_,
  114, 2.5, "F#dim7", "dim7", "A", NA_real_,
  114, 3.5, "Adim", "dim", NA_character_, 4
)

interpretation_542b_diminished_chords$start_onset_beat <-
  interpretation_542b_diminished_onset(
    interpretation_542b_diminished_chords$chord_bar,
    interpretation_542b_diminished_chords$chord_beat
  )
interpretation_542b_diminished_chords$end_onset_beat <- ifelse(
  is.finite(interpretation_542b_diminished_chords$end_beat),
  interpretation_542b_diminished_onset(
    interpretation_542b_diminished_chords$chord_bar,
    interpretation_542b_diminished_chords$end_beat
  ),
  interpretation_542b_diminished_chords$start_onset_beat + 1e-6
)
interpretation_542b_diminished_chords$end_beat <- NULL
