# Mendelssohn I diminished / half-diminished sonorities (manual list).
# A note is in the chord if its score span overlaps [start, end).
# Point events use a tiny end just after the listed beat.
# 15/3 extends through beat 4 so the delayed 7th at 15/3.5 is included.
# 31/3 extends through beat 4 so the C at 31/3.5 is included (adim7).
# Dropped: 34/4, 41/3, 54/4, 110/1, 121/1. 22/3 is ddim. 69/4 is fdim.
# Source from project root; do not run this file directly.

interpretation_mi_diminished_onset <- function(bar, beat) {
  (bar - 1) * 4 + (beat - 1)
}

interpretation_mi_diminished_chords <- tribble(
  ~chord_bar, ~chord_beat, ~diminished_label, ~diminished_kind, ~diminished_bass, ~end_beat,
  1, 2, "edim7", "dim", NA_character_, NA_real_,
  2, 2, "gbdim7", "dim7", NA_character_, NA_real_,
  10, 2.5, "Gdim", "dim", NA_character_, NA_real_,
  15, 3, "edim7", "dim7", NA_character_, 4,
  16, 1, "edim", "dim", NA_character_, NA_real_,
  17, 3, "Bdim63", "dim", "D", NA_real_,
  19, 3, "bdim", "dim", NA_character_, NA_real_,
  20, 1, "ddim7", "dim", NA_character_, NA_real_,
  22, 3, "ddim", "dim", NA_character_, NA_real_,
  23, 3, "cdim", "dim", NA_character_, NA_real_,
  25, 3, "Edim7", "dim7", NA_character_, NA_real_,
  27, 3, "bdim7", "dim7", NA_character_, NA_real_,
  29, 3, "ddim", "dim", NA_character_, NA_real_,
  30, 2.5, "ddim7", "dim7", NA_character_, NA_real_,
  31, 3, "adim7", "dim7", NA_character_, 4,
  32, 3, "bdim7", "dim7", NA_character_, NA_real_,
  33, 1, "bdim7", "dim7", NA_character_, NA_real_,
  33, 3, "bdim7", "dim7", NA_character_, NA_real_,
  34, 1, "bdim7", "dim7", NA_character_, NA_real_,
  34, 3, "bdim", "dim", NA_character_, NA_real_,
  35, 2, "ddim+4", "dim", NA_character_, NA_real_,
  35, 3, "bdim7", "dim7", NA_character_, NA_real_,
  36, 3, "ddim7", "dim7", NA_character_, NA_real_,
  36, 4, "F#dim7", "dim7", NA_character_, NA_real_,
  37, 1.5, "fdim/G", "dim", "G", NA_real_,
  37, 3, "bdim7", "dim", NA_character_, NA_real_,
  37, 4, "f#dim7", "dim7", NA_character_, NA_real_,
  38, 1.5, "fdim/G", "dim", "G", NA_real_,
  38, 4.5, "bdim7", "dim7", NA_character_, NA_real_,
  39, 2.5, "ddim", "dim", NA_character_, NA_real_,
  46, 4, "ddim7", "dim7", NA_character_, NA_real_,
  65, 2.5, "f#dim", "dim", NA_character_, NA_real_,
  65, 4, "F#dim7", "dim7", NA_character_, NA_real_,
  66, 2, "C#dim7", "dim", NA_character_, NA_real_,
  66, 4.5, "ehalfdim7", "halfdim7", NA_character_, NA_real_,
  69, 2, "dhalfdim7", "halfdim7", NA_character_, NA_real_,
  69, 4, "fdim", "dim", NA_character_, NA_real_,
  70, 1, "edim", "dim", NA_character_, NA_real_,
  72, 3, "dhalfdim7", "halfdim7", NA_character_, NA_real_,
  73, 3, "ahalfdim7", "halfdim7", NA_character_, NA_real_,
  74, 3, "ghalfdim7", "halfdim7", NA_character_, NA_real_,
  81, 3, "adim7", "dim7", NA_character_, NA_real_,
  83, 3, "cdim", "dim", NA_character_, NA_real_,
  83, 4, "chalfdim7", "halfdim7", NA_character_, NA_real_,
  85, 1, "chalfdim7", "halfdim7", NA_character_, NA_real_,
  86, 3, "edim7", "dim7", NA_character_, NA_real_,
  88, 2, "edim7", "dim", NA_character_, NA_real_,
  88, 4, "bdim7", "dim7", NA_character_, NA_real_,
  90, 3, "bdim7", "dim7", NA_character_, NA_real_,
  93, 4, "ghalfdim7", "halfdim7", NA_character_, NA_real_,
  94, 4, "edim7", "dim7", NA_character_, NA_real_,
  96, 1, "ghalfdim7", "halfdim7", NA_character_, NA_real_,
  98, 3, "ddim7", "dim", NA_character_, NA_real_,
  105, 4, "bdim7", "dim7", NA_character_, NA_real_,
  109, 3, "Gdim", "dim", NA_character_, NA_real_,
  109, 3.5, "edim7", "dim", NA_character_, NA_real_,
  110, 4, "edim/F", "dim", "F", NA_real_,
  111, 3, "edim7", "dim7", NA_character_, NA_real_,
  112, 1, "edim7", "dim7", NA_character_, NA_real_,
  112, 3, "edim7", "dim7", NA_character_, NA_real_,
  113, 1, "edim7", "dim7", NA_character_, NA_real_,
  113, 3, "edim7", "dim7", NA_character_, NA_real_,
  114, 2, "edim7", "dim7", NA_character_, NA_real_,
  115, 4, "edim", "dim", NA_character_, NA_real_,
  116, 4, "edim7", "dim7", NA_character_, NA_real_,
  117, 3, "edim7", "dim7", NA_character_, NA_real_,
  118, 3, "adim7", "dim7", NA_character_, NA_real_,
  119, 1, "edim7", "dim7", NA_character_, NA_real_,
  119, 3, "edim7", "dim7", NA_character_, NA_real_,
  120, 3, "Ebdim/Db", "dim", "Db", NA_real_,
  127, 1, "edim7", "dim7", NA_character_, NA_real_
)

interpretation_mi_diminished_chords$start_onset_beat <-
  interpretation_mi_diminished_onset(
    interpretation_mi_diminished_chords$chord_bar,
    interpretation_mi_diminished_chords$chord_beat
  )
interpretation_mi_diminished_chords$end_onset_beat <- ifelse(
  is.finite(interpretation_mi_diminished_chords$end_beat),
  interpretation_mi_diminished_onset(
    interpretation_mi_diminished_chords$chord_bar,
    interpretation_mi_diminished_chords$end_beat
  ),
  interpretation_mi_diminished_chords$start_onset_beat + 1e-6
)
interpretation_mi_diminished_chords$end_beat <- NULL
