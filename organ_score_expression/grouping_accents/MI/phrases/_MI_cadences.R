# Mendelssohn I cadences (manual). Keys are case-sensitive. `63` = bass is
# the triad third. PAC = top is the root; IAC = top is another triad tone.
# Point events use a tiny end after the listed beat. 40/1–3 is a 4–3 over C;
# 46 starts on beat 1; 53/1–3 is cm (winds out to beat 3). 7/1 interrupted cadence,
# 111/1, and 115/1 are not encoded. 62/1 is stored as 60/1. 129/1 is fm.
# Source from project root; do not run this file directly.

interpretation_mi_cadences <- tribble(
  ~cadence_bar, ~cadence_beat, ~cadence_key, ~cadence_bass_is_third, ~cadence_type, ~window_start_beat,
  11, 1, "FM", FALSE, "PAC", NA_real_,
  21, 1, "cm", FALSE, "IAC", NA_real_,
  40, 3, "cm", FALSE, "PAC", 1,
  44, 1, "AbM", FALSE, "PAC", NA_real_,
  46, 2, "abm", FALSE, "IAC", 1,
  50, 1, "AbM", FALSE, "PAC", NA_real_,
  53, 3, "cm", FALSE, "IAC", 1,
  56, 1, "fm", FALSE, "IAC", NA_real_,
  60, 1, "FM", FALSE, "IAC", NA_real_,
  71, 1, "BbM", FALSE, "IAC", NA_real_,
  81, 1, "DbM", FALSE, "IAC", NA_real_,
  86, 1, "bbm", FALSE, "IAC", NA_real_,
  87, 1, "CM", FALSE, "IAC", NA_real_,
  91, 1, "CM", TRUE, "PAC", NA_real_,
  94, 1, "CM", FALSE, "PAC", NA_real_,
  102, 1, "bbm", FALSE, "IAC", NA_real_,
  107, 1, "FM", FALSE, "PAC", NA_real_,
  129, 1, "fm", FALSE, "PAC", NA_real_
)

interpretation_mi_cadences$onset_beat <- interpretation_mi_onset(
  interpretation_mi_cadences$cadence_bar,
  interpretation_mi_cadences$cadence_beat
)
interpretation_mi_cadences$start_onset_beat <- ifelse(
  is.finite(interpretation_mi_cadences$window_start_beat),
  interpretation_mi_onset(
    interpretation_mi_cadences$cadence_bar,
    interpretation_mi_cadences$window_start_beat
  ),
  interpretation_mi_cadences$onset_beat
)
interpretation_mi_cadences$end_onset_beat <-
  interpretation_mi_cadences$onset_beat + 1e-6
interpretation_mi_cadences$window_start_beat <- NULL
