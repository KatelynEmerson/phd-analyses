# Mendelssohn IV cadences (manual). Keys are case-sensitive and name the
# sounding chord. `63` = bass is the triad third. cadence_type is PAC
# (top is the root) or IAC (top is another triad tone) only — not HC/IC.
# 8/1 is CM IAC; 15/1 is EM IAC; 122/1 is FM PAC (not 121/1). Interrupted
# arrivals that were not listed as a named chord stay off this table.
# Membership is by score *onset* inside the window (arpeggiated attacks
# after the listed beat still count). Held notes that began earlier do not
# pick up a later cadence. Default window is a half-bar; 122/1 is one bar
# so the F2 pedal is PAC only there, not at 130/134/144.
# Source from project root; do not run this file directly.

interpretation_miv_cadence_onset <- function(bar, beat) {
  (bar - 1) * 4 + (beat - 1)
}

interpretation_miv_cadences <- tribble(
  ~cadence_bar, ~cadence_beat, ~cadence_key, ~cadence_bass_is_third, ~cadence_type,
  8, 1, "CM", FALSE, "IAC",
  15, 1, "EM", FALSE, "IAC",
  23, 1, "DM", FALSE, "IAC",
  39, 1, "DbM", FALSE, "IAC",
  55, 1, "FM", FALSE, "PAC",
  68, 1, "FM", FALSE, "IAC",
  80, 1, "FM", FALSE, "PAC",
  92, 1, "dm", TRUE, "IAC",
  122, 1, "FM", FALSE, "PAC",
  130, 1, "FM", FALSE, "IAC",
  134, 1, "FM", FALSE, "IAC",
  144, 1, "FM", FALSE, "PAC"
)

interpretation_miv_cadences$onset_beat <- interpretation_miv_cadence_onset(
  interpretation_miv_cadences$cadence_bar,
  interpretation_miv_cadences$cadence_beat
)
interpretation_miv_cadences$start_onset_beat <-
  interpretation_miv_cadences$onset_beat
interpretation_miv_cadences$end_onset_beat <-
  interpretation_miv_cadences$start_onset_beat +
  ifelse(interpretation_miv_cadences$cadence_bar == 122, 4, 2)
interpretation_miv_cadences$cadence_join <- "onset"
