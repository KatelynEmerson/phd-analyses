# BWV 542b whole-texture phrases (level 1), from successive cadences.
# Each phrase begins on the last onset of the previous phrase (shared cadence).
# Phrase 1 starts at the first attack (1/2.5). The last cadence (115/1) ends
# phrase_37 only. Membership is by score onset. bar_offset = 1.5.
# Source from project root; do not run this file directly.

interpretation_542b_beats_per_bar <- 4
interpretation_542b_bar_offset <- 1.5

interpretation_542b_onset <- function(bar, beat) {
  (bar - 1) * interpretation_542b_beats_per_bar + (beat - 1) -
    interpretation_542b_bar_offset
}

# Closing cadences. Keys are case-sensitive (gm vs G). `63` = bass is the triad
# third. PAC = top is the root; IAC = top is another triad tone. 57/3 is stored
# as FM 63 IAC. 115/1 key is G (minor or Picardie is a performance choice).
interpretation_542b_cadences <- tibble(
  cadence_bar = c(
    7, 10, 12, 14, 17, 21, 24, 27, 29, 32,
    37, 39, 43, 46, 51, 53, 57, 61, 63, 66,
    68, 70, 72, 76, 80, 82, 84, 86, 89, 91,
    93, 96, 101, 103, 106, 110, 115
  ),
  cadence_beat = c(
    1, 1, 3, 3, 3, 3, 3, 3, 3, 1,
    1, 3, 1, 3, 1, 3, 3, 1, 3, 1,
    1, 1, 3, 1, 1, 3, 3, 1, 3, 3,
    3, 3, 1, 3, 1, 3, 1
  ),
  cadence_key = c(
    "dm", "gm", "gm", "gm", "dm", "gm", "gm", "dm", "gm", "gm",
    "BbM", "BbM", "dm", "dm", "dm", "dm", "FM", "gm", "gm", "DM",
    "gm", "cm", "cm", "cm", "Eb", "Eb", "Bb", "Bb", "cm", "gm",
    "DM", "gm", "gm", "gm", "gm", "gm", "G"
  ),
  cadence_bass_is_third = c(
    TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE,
    FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
    FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE
  ),
  cadence_type = c(
    "PAC", "PAC", "PAC", "PAC", "PAC", "PAC", "IAC", "PAC", "PAC", "IAC",
    "PAC", "PAC", "PAC", "IAC", "PAC", "PAC", "IAC", "PAC", "IAC", "PAC",
    "PAC", "IAC", "IAC", "PAC", "PAC", "IAC", "IAC", "IAC", "IAC", "IAC",
    "IAC", "IAC", "PAC", "PAC", "PAC", "PAC", "PAC"
  )
)
interpretation_542b_cadences$onset_beat <- interpretation_542b_onset(
  interpretation_542b_cadences$cadence_bar,
  interpretation_542b_cadences$cadence_beat
)

interpretation_542b_phrase_spans <- tibble(
  phrase_id = paste0("phrase_", seq_len(nrow(interpretation_542b_cadences))),
  start_onset_beat = c(
    interpretation_542b_onset(1, 2.5),
    head(interpretation_542b_cadences$onset_beat, -1)
  ),
  end_onset_beat = interpretation_542b_cadences$onset_beat,
  cadence_key = interpretation_542b_cadences$cadence_key,
  cadence_bass_is_third = interpretation_542b_cadences$cadence_bass_is_third,
  cadence_type = interpretation_542b_cadences$cadence_type
)
