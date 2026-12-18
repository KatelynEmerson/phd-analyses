# Mendelssohn IV diminished / half-diminished sonorities (manual list).
# Membership is score-span overlap with [start, end). Default window is the
# half-bar beginning at the listed onset (span 2 crotchets), because the
# texture is largely arpeggiated. If the same chord continues in the next
# half-bar, lengthen this window — do not add a second onset. 5/1, 12/1,
# 42/1, and 59/1 therefore span the whole bar; 47/1 spans bars 47–48 (B
# arrives on beat 3 of 47). 51/1 is edim7 (not Eb7); C# arrives 51/3 and
# the window runs through 52. 12/1 is c#dim7 (not cdim7). 78/1 kept with
# three non-chord tones. 76/1 is edim. Dominant 7ths (C7, A7, Ab7, G7, E7)
# from the extra scan are not encoded.
# Source from project root; do not run this file directly.

interpretation_miv_diminished_onset <- function(bar, beat) {
  (bar - 1) * 4 + (beat - 1)
}

interpretation_miv_diminished_chords <- tribble(
  ~chord_bar, ~chord_beat, ~diminished_label, ~diminished_kind, ~diminished_bass, ~span_beats,
  5, 1, "F#dim7", "dim7", NA_character_, 4,
  12, 1, "c#dim7", "dim7", NA_character_, 4,
  28, 1, "c#dim7", "dim7", NA_character_, 2,
  28, 3, "f#dim", "dim", NA_character_, 2,
  30, 1, "f#dim7", "dim7", NA_character_, 2,
  30, 3, "bdim", "dim", NA_character_, 2,
  32, 1, "bdim7", "dim7", NA_character_, 2,
  32, 3, "edim", "dim", NA_character_, 2,
  34, 1, "edim7", "dim7", NA_character_, 2,
  34, 3, "adim", "dim", NA_character_, 2,
  42, 1, "ebdim7", "dim7", NA_character_, 4,
  47, 1, "bdim7", "dim7", NA_character_, 8,
  51, 1, "edim7", "dim7", NA_character_, 8,
  59, 1, "F#dim", "dim", NA_character_, 4,
  75, 1, "ehalfdim7", "halfdim7", NA_character_, 2,
  76, 1, "edim", "dim", NA_character_, 2,
  77, 1, "edim", "dim", NA_character_, 2,
  78, 1, "edim", "dim", NA_character_, 2,
  85, 3, "F#dim7", "dim7", NA_character_, 2,
  87, 3, "g#dim7", "dim7", NA_character_, 2,
  91, 3, "c#dim7", "dim7", NA_character_, 2,
  102, 2.5, "F#dim7", "dim7", NA_character_, 2,
  102, 4.5, "adim7", "dim7", NA_character_, 2,
  103, 2.5, "bdim7", "dim7", NA_character_, 2,
  103, 4.5, "c#dim7", "dim7", NA_character_, 2,
  104, 2.5, "edim7", "dim7", NA_character_, 2,
  104, 4.5, "f#dim7", "dim7", NA_character_, 2,
  105, 2.5, "adim7", "dim7", NA_character_, 2,
  105, 4.5, "bdim7", "dim7", NA_character_, 2,
  106, 2.5, "c#dim7", "dim7", NA_character_, 2,
  106, 4.5, "edim7", "dim7", NA_character_, 2,
  107, 2.5, "f#dim7", "dim7", NA_character_, 2,
  107, 4.5, "f#dim", "dim", NA_character_, 2
)

interpretation_miv_diminished_chords$start_onset_beat <-
  interpretation_miv_diminished_onset(
    interpretation_miv_diminished_chords$chord_bar,
    interpretation_miv_diminished_chords$chord_beat
  )
interpretation_miv_diminished_chords$end_onset_beat <-
  interpretation_miv_diminished_chords$start_onset_beat +
  interpretation_miv_diminished_chords$span_beats
interpretation_miv_diminished_chords$span_beats <- NULL
