# BWV 542a cadences (manual). Keys are case-sensitive. `63` = bass is the
# triad third. PAC = top is the root; IAC = top is another triad tone.
# 4/1 and 6/1 are monophonic gm arrivals. 24/1.5 is fm (Ab in the bass).
# 49/1 key is `g`. Source from project root; do not run this file directly.

interpretation_542a_cadences <- tibble(
  cadence_bar = c(4, 6, 9, 14, 15, 16, 20, 24, 25, 31, 45, 49),
  cadence_beat = c(1, 1, 1.5, 1.5, 1.5, 1.5, 1.5, 1.5, 1.5, 1.5, 1.5, 1),
  cadence_key = c(
    "gm", "gm", "DM", "AM", "bm", "cm", "DM", "fm", "GM", "DM", "fm", "g"
  ),
  cadence_bass_is_third = c(
    TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE
  ),
  cadence_type = c(
    "IAC", "PAC", "IAC", "IAC", "IAC", "IAC", "IAC", "PAC", "PAC", "PAC", "IAC", "PAC"
  )
)
interpretation_542a_cadences$onset_beat <- interpretation_542a_onset(
  interpretation_542a_cadences$cadence_bar,
  interpretation_542a_cadences$cadence_beat
)
