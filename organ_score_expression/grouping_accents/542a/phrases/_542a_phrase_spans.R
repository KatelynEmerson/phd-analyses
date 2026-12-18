# BWV 542a whole-texture phrases (one level). Membership is by score onset.
# Gaps between last onset of one span and first onset of the next stay NA.
# Source from project root; do not run this file directly.

interpretation_542a_beats_per_bar <- 4

interpretation_542a_onset <- function(bar, beat) {
  (bar - 1) * interpretation_542a_beats_per_bar + (beat - 1)
}

# First and last *onsets* of each span (not sounding offsets).
interpretation_542a_phrase_spans <- tibble(
  phrase_l1_id = paste0("phrase_", 1:10),
  start_onset_beat = c(
    interpretation_542a_onset(1, 1),
    interpretation_542a_onset(9, 2),
    interpretation_542a_onset(14, 2.625),
    interpretation_542a_onset(15, 2.125),
    interpretation_542a_onset(20, 2.25),
    interpretation_542a_onset(24, 2.25),
    interpretation_542a_onset(25, 2),
    interpretation_542a_onset(31, 2),
    interpretation_542a_onset(35, 2.5),
    interpretation_542a_onset(44, 2.125)
  ),
  end_onset_beat = c(
    interpretation_542a_onset(9, 1.5),
    interpretation_542a_onset(13, 1.5),
    interpretation_542a_onset(15, 1.5),
    interpretation_542a_onset(20, 1.5),
    interpretation_542a_onset(24, 1.5),
    interpretation_542a_onset(25, 1.5),
    interpretation_542a_onset(31, 1.5),
    interpretation_542a_onset(35, 1),
    interpretation_542a_onset(44, 1.5),
    interpretation_542a_onset(49, 1)
  )
)
