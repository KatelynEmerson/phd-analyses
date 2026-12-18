# Mendelssohn IV whole-texture phrases.
# Membership is by score onset. Shared cadence onsets belong to both adjacent
# phrases (earlier id in phrase_l1_* / phrase_l2_*, later in *b_*).
# Gaps (L2 118/1|118/2, 119/1|119/2, 120/1|120/2, 142/1|143/1) stay NA.
# Phrase-end cadence copies join the existing cadence table only (no extra
# cadence events). Source from project root; do not run this file directly.

interpretation_miv_beats_per_bar <- 4

interpretation_miv_onset <- function(bar, beat) {
  (bar - 1) * interpretation_miv_beats_per_bar + (beat - 1)
}

# Level 1: 15 phrases. Each phrase begins on the last onset of the previous
# one. Phrase 9 closes 76/1 (phrase boundary only; not a cadence event).
# Phrase 12 closes 116/1 (interrupted arrival; not a cadence event).
interpretation_miv_phrase_spans <- tibble(
  phrase_l1_id = paste0("phrase_", 1:15),
  start_onset_beat = c(
    interpretation_miv_onset(1, 1),
    interpretation_miv_onset(8, 1),
    interpretation_miv_onset(15, 1),
    interpretation_miv_onset(23, 1),
    interpretation_miv_onset(31, 1),
    interpretation_miv_onset(39, 1),
    interpretation_miv_onset(55, 1),
    interpretation_miv_onset(62, 1),
    interpretation_miv_onset(68, 1),
    interpretation_miv_onset(76, 1),
    interpretation_miv_onset(84, 1),
    interpretation_miv_onset(112, 1),
    interpretation_miv_onset(116, 1),
    interpretation_miv_onset(122, 1),
    interpretation_miv_onset(130, 1)
  ),
  end_onset_beat = c(
    interpretation_miv_onset(8, 1),
    interpretation_miv_onset(15, 1),
    interpretation_miv_onset(23, 1),
    interpretation_miv_onset(31, 1),
    interpretation_miv_onset(39, 1),
    interpretation_miv_onset(55, 1),
    interpretation_miv_onset(62, 1),
    interpretation_miv_onset(68, 1),
    interpretation_miv_onset(76, 1),
    interpretation_miv_onset(84, 1),
    interpretation_miv_onset(112, 1),
    interpretation_miv_onset(116, 1),
    interpretation_miv_onset(122, 1),
    interpretation_miv_onset(130, 1),
    interpretation_miv_onset(144, 1)
  )
)

interpretation_miv_phrase_exclusions <- tibble(
  onset_beat = numeric(),
  pitch_key = integer(),
  exclude_phrase_id = character()
)

# Level 2: 38 phrases. Draft numbering skipped 4 after 15–19; stored ids are
# consecutive phrase_1–phrase_38 (draft 5 → phrase_4, …, draft 39 → phrase_38).
# Draft 28/29 now share 116/1 (not 115/3 | 116/1).
interpretation_miv_phrase_l2_spans <- tibble(
  phrase_id = paste0("phrase_", 1:38),
  start_onset_beat = c(
    interpretation_miv_onset(1, 1),
    interpretation_miv_onset(8, 1),
    interpretation_miv_onset(15, 1),
    interpretation_miv_onset(19, 1),
    interpretation_miv_onset(23, 1),
    interpretation_miv_onset(27, 1),
    interpretation_miv_onset(31, 1),
    interpretation_miv_onset(35, 1),
    interpretation_miv_onset(39, 1),
    interpretation_miv_onset(43, 1),
    interpretation_miv_onset(47, 1),
    interpretation_miv_onset(51, 1),
    interpretation_miv_onset(55, 1),
    interpretation_miv_onset(59, 1),
    interpretation_miv_onset(62, 1),
    interpretation_miv_onset(64, 1),
    interpretation_miv_onset(66, 1),
    interpretation_miv_onset(68, 1),
    interpretation_miv_onset(72, 1),
    interpretation_miv_onset(76, 1),
    interpretation_miv_onset(80, 1),
    interpretation_miv_onset(84, 1),
    interpretation_miv_onset(90, 1),
    interpretation_miv_onset(92, 1),
    interpretation_miv_onset(98, 1),
    interpretation_miv_onset(104, 1),
    interpretation_miv_onset(112, 1),
    interpretation_miv_onset(116, 1),
    interpretation_miv_onset(118, 2),
    interpretation_miv_onset(119, 2),
    interpretation_miv_onset(120, 2),
    interpretation_miv_onset(122, 1),
    interpretation_miv_onset(126, 1),
    interpretation_miv_onset(130, 1),
    interpretation_miv_onset(132, 1),
    interpretation_miv_onset(134, 1),
    interpretation_miv_onset(136, 1),
    interpretation_miv_onset(143, 1)
  ),
  end_onset_beat = c(
    interpretation_miv_onset(8, 1),
    interpretation_miv_onset(15, 1),
    interpretation_miv_onset(19, 1),
    interpretation_miv_onset(23, 1),
    interpretation_miv_onset(27, 1),
    interpretation_miv_onset(31, 1),
    interpretation_miv_onset(35, 1),
    interpretation_miv_onset(39, 1),
    interpretation_miv_onset(43, 1),
    interpretation_miv_onset(47, 1),
    interpretation_miv_onset(51, 1),
    interpretation_miv_onset(55, 1),
    interpretation_miv_onset(59, 1),
    interpretation_miv_onset(62, 1),
    interpretation_miv_onset(64, 1),
    interpretation_miv_onset(66, 1),
    interpretation_miv_onset(68, 1),
    interpretation_miv_onset(72, 1),
    interpretation_miv_onset(76, 1),
    interpretation_miv_onset(80, 1),
    interpretation_miv_onset(84, 1),
    interpretation_miv_onset(90, 1),
    interpretation_miv_onset(92, 1),
    interpretation_miv_onset(98, 1),
    interpretation_miv_onset(104, 1),
    interpretation_miv_onset(112, 1),
    interpretation_miv_onset(116, 1),
    interpretation_miv_onset(118, 1),
    interpretation_miv_onset(119, 1),
    interpretation_miv_onset(120, 1),
    interpretation_miv_onset(122, 1),
    interpretation_miv_onset(126, 1),
    interpretation_miv_onset(130, 1),
    interpretation_miv_onset(132, 1),
    interpretation_miv_onset(134, 1),
    interpretation_miv_onset(136, 1),
    interpretation_miv_onset(142, 1),
    interpretation_miv_onset(144, 1)
  )
)

interpretation_miv_phrase_l2_exclusions <- tibble(
  onset_beat = numeric(),
  pitch_key = integer(),
  exclude_phrase_id = character()
)
