# Mendelssohn I whole-texture phrases, level 1 (big cadences).
# Membership is by score onset except the 52/3 split (C5 vs C4–C3).
# Shared cadence onsets (11/1, 40/3, 107/1) belong to both adjacent phrases.
# Source from project root; do not run this file directly.

interpretation_mi_beats_per_bar <- 4

interpretation_mi_onset <- function(bar, beat) {
  (bar - 1) * interpretation_mi_beats_per_bar + (beat - 1)
}

# Inclusive first/last onsets. Pitch exclusions are in
# interpretation_mi_phrase_exclusions.
interpretation_mi_phrase_spans <- tibble(
  phrase_l1_id = paste0("phrase_", 1:16),
  start_onset_beat = c(
    interpretation_mi_onset(1, 1),
    interpretation_mi_onset(11, 1),
    interpretation_mi_onset(40, 3),
    interpretation_mi_onset(44, 2),
    interpretation_mi_onset(46, 3),
    interpretation_mi_onset(50, 2),
    interpretation_mi_onset(52, 3),
    interpretation_mi_onset(60, 2),
    interpretation_mi_onset(77, 3),
    interpretation_mi_onset(81, 2),
    interpretation_mi_onset(82, 3),
    interpretation_mi_onset(86, 2),
    interpretation_mi_onset(87, 3),
    interpretation_mi_onset(91, 2),
    interpretation_mi_onset(107, 1),
    interpretation_mi_onset(121, 3)
  ),
  end_onset_beat = c(
    interpretation_mi_onset(11, 1),
    interpretation_mi_onset(40, 3),
    interpretation_mi_onset(44, 1),
    interpretation_mi_onset(46, 2),
    interpretation_mi_onset(50, 1),
    interpretation_mi_onset(52, 3),
    interpretation_mi_onset(60, 1),
    interpretation_mi_onset(77, 1),
    interpretation_mi_onset(81, 1),
    interpretation_mi_onset(82, 1),
    interpretation_mi_onset(86, 1),
    interpretation_mi_onset(87, 1),
    interpretation_mi_onset(91, 1),
    interpretation_mi_onset(107, 1),
    interpretation_mi_onset(121, 1),
    interpretation_mi_onset(129, 1)
  )
)

# At 52/3, C5 closes phrase_6; C4–G3–E3–C3 open phrase_7.
interpretation_mi_phrase_exclusions <- tibble(
  onset_beat = interpretation_mi_onset(52, 3),
  pitch_key = as.integer(c(48, 52, 55, 60, 72)),
  exclude_phrase_id = c(
    "phrase_6", "phrase_6", "phrase_6", "phrase_6",
    "phrase_7"
  )
)

# Level 2: logical subdivisions. Parenthetical L1 copies use the same
# onsets as level 1 (including 50/2–52/3 C5, not 53/3). Shared cadence
# onsets belong to both adjacent L2 phrases. 56/1.5–60/1 then 60/2–71/1
# follow L1’s 60/1 | 60/2 join (not 62/1).
interpretation_mi_phrase_l2_spans <- tibble(
  phrase_id = paste0("phrase_", 1:30),
  start_onset_beat = c(
    interpretation_mi_onset(1, 1),
    interpretation_mi_onset(4, 4),
    interpretation_mi_onset(7, 1),
    interpretation_mi_onset(11, 1),
    interpretation_mi_onset(18, 3),
    interpretation_mi_onset(21, 1),
    interpretation_mi_onset(28, 1),
    interpretation_mi_onset(31, 1),
    interpretation_mi_onset(36, 1),
    interpretation_mi_onset(40, 3),
    interpretation_mi_onset(44, 2),
    interpretation_mi_onset(46, 3),
    interpretation_mi_onset(50, 2),
    interpretation_mi_onset(52, 3),
    interpretation_mi_onset(56, 1.5),
    interpretation_mi_onset(60, 2),
    interpretation_mi_onset(71, 1),
    interpretation_mi_onset(77, 3),
    interpretation_mi_onset(81, 2),
    interpretation_mi_onset(82, 3),
    interpretation_mi_onset(86, 2),
    interpretation_mi_onset(87, 3),
    interpretation_mi_onset(91, 2),
    interpretation_mi_onset(94, 2.5),
    interpretation_mi_onset(102, 1.5),
    interpretation_mi_onset(107, 1),
    interpretation_mi_onset(111, 2),
    interpretation_mi_onset(115, 1),
    interpretation_mi_onset(121, 3),
    interpretation_mi_onset(125, 3)
  ),
  end_onset_beat = c(
    interpretation_mi_onset(4, 4),
    interpretation_mi_onset(7, 1),
    interpretation_mi_onset(11, 1),
    interpretation_mi_onset(18, 3),
    interpretation_mi_onset(21, 1),
    interpretation_mi_onset(28, 1),
    interpretation_mi_onset(31, 1),
    interpretation_mi_onset(36, 1),
    interpretation_mi_onset(40, 3),
    interpretation_mi_onset(44, 1),
    interpretation_mi_onset(46, 2),
    interpretation_mi_onset(50, 1),
    interpretation_mi_onset(52, 3),
    interpretation_mi_onset(56, 1),
    interpretation_mi_onset(60, 1),
    interpretation_mi_onset(71, 1),
    interpretation_mi_onset(77, 1),
    interpretation_mi_onset(81, 1),
    interpretation_mi_onset(82, 1),
    interpretation_mi_onset(86, 1),
    interpretation_mi_onset(87, 1),
    interpretation_mi_onset(91, 1),
    interpretation_mi_onset(94, 1),
    interpretation_mi_onset(102, 1),
    interpretation_mi_onset(107, 1),
    interpretation_mi_onset(111, 1.5),
    interpretation_mi_onset(115, 1),
    interpretation_mi_onset(121, 1),
    interpretation_mi_onset(125, 1),
    interpretation_mi_onset(129, 1)
  )
)

interpretation_mi_phrase_l2_exclusions <- tibble(
  onset_beat = interpretation_mi_onset(52, 3),
  pitch_key = as.integer(c(48, 52, 55, 60, 72)),
  exclude_phrase_id = c(
    "phrase_13", "phrase_13", "phrase_13", "phrase_13",
    "phrase_14"
  )
)
