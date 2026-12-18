# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c("performer", "player", "performers", "dropped_performer", "leave_one_out_most_influential", "largest_departure", "largest_mismatch", "strongest_negative", "strongest_positive", "source_name")
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) return(d)
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------
# Score-based SATB voice labels for BWV 542b.
#
# Musician bar/beat numbers are 1-based (no beat 0). The first note of the
# piece is bar 1 beat 2.5. notes.csv onset_beat 0 is that same attack;
# convert with bar_offset = 1.5 (same convention as 542b subject entries).
# Voice identity is a property of the score note (partid); performances
# inherit it. Do not use how anyone played to decide S/A/T.
# Manual SATB voices are monophonic: a voice that is still holding cannot
# take a new attack. Tiny encoded overlaps (< 0.1 beat) are ignored so
# semiquaver runs can reattack. Bar 66 soprano D+A is an explicit exception.
#
# Not run directly. Source from 542b_voice_spreadsheets.R.

source("grouping_accents/_grouping_accents_helpers.R")

manual_542b_piece <- "542b"
manual_542b_excerpt <- "voices"
manual_542b_beats_per_bar <- 4
manual_542b_bar_offset <- 1.5
manual_542b_organs <- c("E", "Q")
manual_542b_template_performance <- "01_Q_542b_take1_alignment"
# Encoded durations sometimes overlap the next attack by a few ms. Treat a
# voice as still holding only if more than this many beats remain. SATB parts
# are monophonic: a holding voice cannot take a new attack (bar 66 soprano
# D+A is an explicit same-onset exception).
manual_542b_hold_overlap_min <- 0.1

manual_542b_pitch_classes <- c(
  C = 0, "C#" = 1, Db = 1, D = 2, "D#" = 3, Eb = 3,
  E = 4, "E#" = 5, F = 5, "F#" = 6, Gb = 6, G = 7,
  "G#" = 8, Ab = 8, A = 9, "A#" = 10, Bb = 10, B = 11
)

manual_542b_note_names <- c(
  "C", "C#", "D", "Eb", "E", "F",
  "F#", "G", "Ab", "A", "Bb", "B"
)

manual_542b_score_pos <- function(bar, beat) {
  (bar - 1) * manual_542b_beats_per_bar + (beat - 1)
}

manual_542b_onset_from_bar_beat <- function(bar, beat) {
  manual_542b_score_pos(bar, beat) - manual_542b_bar_offset
}

manual_542b_bar_from_onset <- function(onset_beat) {
  floor((onset_beat + manual_542b_bar_offset) / manual_542b_beats_per_bar) + 1
}

manual_542b_beat_from_onset <- function(onset_beat) {
  (onset_beat + manual_542b_bar_offset) %% manual_542b_beats_per_bar + 1
}

manual_542b_pitch_name <- function(pitch_score) {
  midi <- as.integer(round(pitch_score))
  paste0(
    manual_542b_note_names[(midi %% 12) + 1],
    floor(midi / 12) - 1
  )
}

manual_542b_output <- function(category, filename) {
  grouping_accents_output(
    manual_542b_piece,
    manual_542b_excerpt,
    category,
    filename
  )
}

# Half-open musician-beat windows [start, end).
manual_542b_in_windows <- function(bar, beat, windows) {
  if (nrow(windows) == 0) {
    return(FALSE)
  }
  p <- manual_542b_score_pos(bar, beat)
  starts <- manual_542b_score_pos(windows$start_bar, windows$start_beat)
  ends <- manual_542b_score_pos(windows$end_bar, windows$end_beat)
  any(p >= starts - 1e-9 & p < ends - 1e-9)
}

# Soprano is silent (not the top attacking voice) in these windows.
manual_542b_soprano_silent_windows <- function() {
  tribble(
    ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~restart,
    7, 2, 7, 2.5, "D quaver",
    10, 2, 10, 2.5, "Bb quaver",
    14, 4, 14, 4.5, "D semiquaver",
    16, 2, 16, 2.5, "E quaver",
    17, 4, 21, 4.5, "D quaver",
    27, 4, 27, 4.5, "D quaver",
    28, 4, 28, 4.25, "G semiquaver",
    30, 2, 30, 2.25, "D semiquaver",
    39, 3, 39, 3.5, "F quaver",
    57, 4, 58, 1.5, "C quaver",
    59, 1.5, 59, 3.5, "G quaver",
    71, 4, 72, 2.5, "G quaver",
    81, 1, 81, 1.25, "Eb semiquaver",
    82, 1, 82, 1.25, "C semiquaver",
    82, 4.5, 83, 1.5, "Bb quaver",
    83, 4.5, 84, 3.5, "F quaver",
    85, 1.5, 86, 3, "C dotted minim",
    93, 4, 93, 4.5, "D quaver",
    104, 2, 104, 2.5, "D quaver",
    110, 3.5, 110, 4.5, "Eb quaver",
    111, 2, 111, 2.5, "D quaver"
  )
}

# Tenor is absent (not yet entered, or resting) in these windows.
manual_542b_tenor_absent_windows <- function() {
  tribble(
    ~start_bar, ~start_beat, ~end_bar, ~end_beat, ~restart,
    1, 1, 9, 4.5, "D quaver entry",
    17, 4, 17, 4.25, "semiquaver rest",
    18, 4, 18, 4.25, "semiquaver rest",
    19, 4, 19, 4.25, "semiquaver rest",
    29, 4, 36, 4.5, "middle F quaver, not pedal",
    43, 1.5, 65, 2.5, "middle D quaver",
    75, 2, 75, 2.25, "semiquaver rest",
    83, 1.5, 83, 3.5, "middle D quaver",
    84, 3.5, 85, 1.5, "low F",
    86, 2, 86, 2.5, "middle C quaver",
    90, 2, 90, 2.5, "middle G quaver",
    91, 2, 91, 2.5, "middle A quaver",
    92, 2, 92, 2.5, "G, not pedal",
    93, 2, 93, 2.5, "semiquaver C, not pedal",
    106, 2, 106, 4, "tenor D-C-D from 4.25",
    110, 3.5, 110, 4.5, "G quaver, not pedal",
    111, 2, 111, 2.5, "middle D, not soprano D"
  )
}

# Overrides where "highest = soprano / lowest = tenor" is wrong.
manual_542b_explicit_assignments <- function() {
  tribble(
    ~bar, ~beat, ~pitch_score, ~score_voice, ~annotation_note,
    # Bar 12: shared G at beat 3; soprano D quaver at 3.5; alto D quaver at 4.5.
    12, 3.5, 74, "Soprano", "Soprano D quaver; alto holds G crotchet until beat 4.",
    # Bar 21/2.25: tenor Eb semiquaver (tenor still holding C4 in auto pass).
    21, 2.25, 72, "Alto", "Alto C5 semiquaver.",
    21, 2.25, 63, "Tenor", "Tenor Eb semiquaver (overlaps encoded C4 hold).",
    22, 2, 67, "Soprano", "Crossing: soprano G quaver (not the D).",
    22, 2, 62, "Alto", "Crossing: alto D semiquaver.",
    22, 2.25, 74, "Alto", "Crossing: top D belongs to alto.",
    22, 2.5, 79, "Soprano", "Crossing: soprano G quaver continues.",
    22, 2.5, 72, "Alto", "Crossing: alto C semiquaver.",
    22, 2.75, 75, "Alto", "Crossing: alto Eb semiquaver.",
    # Bar 65/4–66/1 crossing and soprano D+A exception.
    65, 4, 70, "Alto", "Crossing: alto Bb dotted quaver.",
    65, 4, 55, "Tenor", "Crossing: tenor G quaver.",
    65, 4.5, 67, "Tenor", "Crossing: tenor G quaver.",
    65, 4.75, 61, "Alto", "Crossing: alto C# semiquaver.",
    66, 1, 74, "Soprano", "Exception: soprano top D crotchet (with A).",
    66, 1, 69, "Soprano", "Exception: soprano A crotchet under top D.",
    66, 1, 62, "Alto", "Crossing: alto middle D crotchet.",
    66, 1, 66, "Tenor", "Crossing: tenor F# (then G-E-F#).",
    66, 1.25, 67, "Tenor", "Crossing: tenor G semiquaver.",
    66, 1.5, 64, "Tenor", "Crossing: tenor E, only semiquaver on beat 1.5.",
    66, 1.75, 66, "Tenor", "Crossing: tenor F# semiquaver.",
    # Bar 104/4: tenor A minim tied into bar 105 beat 1 (n2959, dur 2).
    104, 4, 53, "Alto", "Crossing: alto low F quaver (n2969; minim in the old encoding).",
    104, 4, 57, "Tenor", "Tenor A3 minim tie from beat 4 into bar 105 beat 1 (n2959).",
    104, 4.5, 65, "Alto", "Crossing: alto middle F quaver.",
    # Bar 105/4–106/1: tenor is F# then G, not the lower D/Bb.
    105, 4, 50, "Alto", "Crossing: alto low D quaver.",
    105, 4, 54, "Tenor", "Crossing: tenor F# crotchet.",
    105, 4.5, 62, "Alto", "Crossing: alto middle D semiquaver.",
    105, 4.75, 60, "Alto", "Crossing: alto middle C semiquaver.",
    106, 1, 58, "Alto", "Crossing: alto middle Bb continues.",
    106, 1, 55, "Tenor", "Crossing: tenor G crotchet.",
    # Bar 106 beat 4 (KE's print check, 2026-11-17): alto quavers D3-F#4;
    # tenor semiquaver rest, then D4-C4-D4 (notes.csv onsets moved to 4.25 / 4.5).
    106, 4, 50, "Alto", "Crossing: alto D3 quaver.",
    106, 4.5, 66, "Alto", "Alto F#4 quaver.",
    106, 4.25, 62, "Tenor", "Tenor D4 semiquaver after a semiquaver rest.",
    106, 4.5, 60, "Tenor", "Tenor C4 semiquaver.",
    106, 4.75, 62, "Tenor", "Tenor D4 semiquaver.",
    # Notes restored 2026-11-17 (dropped where same-pitch notes overlap in the score MIDI).
    33, 3, 58, "Alto", "Alto Bb3 minim tied to a semiquaver (n9001).",
    34, 3, 57, "Alto", "Alto A3 minim tied to a semiquaver (n9002).",
    110, 2, 50, "Tenor", "Tenor D3 crotchet (n9003); Pedal D3 quaver at 2.5.",
    # Soprano re-entry (bar 39, not 40): F, Bb-Bb, then A/Ab crotchet.
    39, 3.5, 65, "Soprano", "Soprano resumes on F quaver.",
    39, 4, 70, "Soprano", "Soprano Bb quaver.",
    39, 4.5, 70, "Soprano", "Soprano Bb quaver.",
    40, 1, 69, "Soprano", "Soprano crotchet (A4 in notes.csv; annotated Ab).",
    # Bar 46: alto E2 semiquaver (beat 1) and quaver (beat 3.5).
    46, 1, 40, "Alto", "Alto E2 semiquaver.",
    46, 3.5, 40, "Alto", "Alto E2 quaver.",
    # Bar 106 beat 4: superseded 2026-11-17 by the claims after bar 106 beat 1 above
    # (notes.csv onsets corrected; alto D3 + F#4 quavers, tenor D4-C4-D4 semiquavers).
    # Bar 112: tenor minim A at beat 3; alto G-F#-E semiquavers beat 4.25–4.75.
    112, 3, 57, "Tenor", "Tenor minim A from beat 3.",
    112, 4.25, 67, "Alto", "Alto G semiquaver (tenor holds A minim).",
    112, 4.5, 66, "Alto", "Alto F# semiquaver.",
    112, 4.75, 64, "Alto", "Alto E semiquaver.",
    # Bar 43/2.25: alto G semiquaver; soprano G quaver from beat 2 (n1111).
    43, 2.25, 67, "Alto", "Alto G semiquaver; soprano holds G quaver from beat 2.",
    # Bar 53 beat 2: alto A2 quaver (alignment pitch; score edition may show G2).
    53, 2, 45, "Alto", "Alto A2 quaver.",
    60, 1, 67, "Alto", "Alto G4 quaver from beat 1.",
    # Bar 66 beat 4: alto semiquavers C-Eb-D-C; tenor F4 quaver at 4.5.
    66, 4, 72, "Alto", "Alto C5 semiquaver.",
    66, 4.25, 75, "Alto", "Alto Eb5 semiquaver.",
    66, 4.5, 74, "Alto", "Alto D5 semiquaver.",
    66, 4.75, 72, "Alto", "Alto C5 semiquaver.",
    66, 4.5, 65, "Tenor", "Tenor F4 quaver.",
    # Bar 67 beat 4: alto semiquavers A-C-Bb-A; soprano F# crotchet; tenor D4 quaver at 4.5.
    67, 4, 69, "Alto", "Alto A4 semiquaver.",
    67, 4.25, 72, "Alto", "Alto C5 semiquaver.",
    67, 4.5, 70, "Alto", "Alto Bb4 semiquaver.",
    67, 4.75, 69, "Alto", "Alto A4 semiquaver.",
    67, 4.5, 62, "Tenor", "Tenor D4 quaver.",
    # Bar 72 beat 4: shared C5 quaver (see shared_notes).
    72, 4, 72, "Soprano", "Soprano C5 quaver shares with alto.",
    # Bar 69–71: crossing bars (alto middle, soprano top quavers, tenor semiquavers).
    69, 1.0, 67, "Alto", "Bar 69 alto (n1902).",
    69, 1.5, 66, "Alto", "Bar 69 alto (n1907).",
    69, 2.0, 70, "Alto", "Bar 69 alto (n1910).",
    69, 2.25, 67, "Alto", "Bar 69 alto (n1912).",
    69, 2.5, 69, "Alto", "Bar 69 alto (n1915).",
    69, 2.75, 62, "Alto", "Bar 69 alto (n1918).",
    69, 3.0, 67, "Alto", "Bar 69 alto (n1927).",
    69, 4.0, 67, "Alto", "Bar 69 alto (n1932).",
    69, 4.5, 71, "Alto", "Bar 69 alto (n1937).",
    69, 1.0, 74, "Soprano", "Bar 69 soprano (n1903).",
    69, 1.5, 74, "Soprano", "Bar 69 soprano (n1908).",
    69, 2.0, 74, "Soprano", "Bar 69 soprano (n1913).",
    69, 2.5, 74, "Soprano", "Bar 69 soprano (n1919).",
    69, 3.0, 74, "Soprano", "Bar 69 soprano (n1923).",
    69, 3.5, 75, "Soprano", "Bar 69 soprano (n1928).",
    69, 4.0, 77, "Soprano", "Bar 69 soprano (n1933).",
    69, 4.5, 79, "Soprano", "Bar 69 soprano (n1938).",
    69, 1.0, 58, "Tenor", "Bar 69 tenor (n1899).",
    69, 1.25, 60, "Tenor", "Bar 69 tenor (n1901).",
    69, 1.5, 57, "Tenor", "Bar 69 tenor (n1904).",
    69, 1.75, 58, "Tenor", "Bar 69 tenor (n1906).",
    69, 2.25, 58, "Tenor", "Bar 69 tenor (n1911).",
    69, 2.5, 57, "Tenor", "Bar 69 tenor (n1914).",
    69, 2.75, 60, "Tenor", "Bar 69 tenor (n1917).",
    69, 3.0, 58, "Tenor", "Bar 69 tenor (n1920).",
    69, 3.25, 62, "Tenor", "Bar 69 tenor (n1922).",
    69, 3.5, 60, "Tenor", "Bar 69 tenor (n1924).",
    69, 3.75, 63, "Tenor", "Bar 69 tenor (n1926).",
    69, 4.0, 62, "Tenor", "Bar 69 tenor (n1929).",
    69, 4.25, 65, "Tenor", "Bar 69 tenor (n1931).",
    69, 4.5, 63, "Tenor", "Bar 69 tenor (n1934).",
    69, 4.75, 62, "Tenor", "Bar 69 tenor (n1936).",
    71, 1.0, 72, "Alto", "Bar 71 alto (n1974).",
    71, 1.5, 71, "Alto", "Bar 71 alto (n1979).",
    71, 2.0, 75, "Alto", "Bar 71 alto (n1982).",
    71, 2.25, 72, "Alto", "Bar 71 alto (n1984).",
    71, 2.5, 74, "Alto", "Bar 71 alto (n1987).",
    71, 2.75, 67, "Alto", "Bar 71 alto (n1990).",
    71, 3.0, 72, "Alto", "Bar 71 alto (n1993).",
    71, 3.25, 71, "Alto", "Bar 71 alto (n1996).",
    71, 3.5, 72, "Alto", "Bar 71 alto (n1998).",
    71, 3.75, 75, "Alto", "Bar 71 alto (n2001).",
    71, 4.0, 74, "Alto", "Bar 71 alto (n2004).",
    71, 4.25, 75, "Alto", "Bar 71 alto (n2007).",
    71, 4.5, 74, "Alto", "Bar 71 alto (n2009).",
    71, 4.75, 72, "Alto", "Bar 71 alto (n2012).",
    71, 1.0, 79, "Soprano", "Bar 71 soprano (n1975).",
    71, 1.5, 79, "Soprano", "Bar 71 soprano (n1980).",
    71, 2.0, 79, "Soprano", "Bar 71 soprano (n1985).",
    71, 2.5, 79, "Soprano", "Bar 71 soprano (n1991).",
    71, 3.0, 79, "Soprano", "Bar 71 soprano (n2002).",
    71, 1.0, 63, "Tenor", "Bar 71 tenor (n1971).",
    71, 1.25, 65, "Tenor", "Bar 71 tenor (n1973).",
    71, 1.5, 62, "Tenor", "Bar 71 tenor (n1976).",
    71, 1.75, 63, "Tenor", "Bar 71 tenor (n1978).",
    71, 2.25, 63, "Tenor", "Bar 71 tenor (n1983).",
    71, 2.5, 62, "Tenor", "Bar 71 tenor (n1986).",
    71, 2.75, 65, "Tenor", "Bar 71 tenor (n1989).",
    71, 3.0, 63, "Tenor", "Bar 71 tenor (n1992).",
    71, 3.25, 62, "Tenor", "Bar 71 tenor (n1995).",
    71, 3.5, 63, "Tenor", "Bar 71 tenor (n1997).",
    71, 3.75, 67, "Tenor", "Bar 71 tenor (n2000).",
    71, 4.0, 68, "Tenor", "Bar 71 tenor (n2003).",
    71, 4.25, 67, "Tenor", "Bar 71 tenor (n2006).",
    71, 4.5, 65, "Tenor", "Bar 71 tenor (n2008).",
    71, 4.75, 63, "Tenor", "Bar 71 tenor (n2011).",
    # Bar 86-87. Majority edition (2026-11-17 (5)): soprano Bb5 dotted minim
    # at 87/3; the inner line from 87/3 is alto semiquavers.
    86, 3.0, 84, "Soprano", "Soprano C6 minim+crotchet tie (n2456).",
    87, 2.0, 82, "Soprano", "Bar 87 soprano (n2460).",
    87, 2.5, 80, "Soprano", "Bar 87 soprano (n2465).",
    87, 3.0, 82, "Soprano", "Bar 87 soprano Bb5 dotted minim (n2485).",
    # Superseded 2026-11-17 (5). 87/3 G5 is the alto semiquaver, not soprano.
    # 87, 3.0, 79, "Soprano", "Bar 87 soprano (n2467).",
    # Superseded 2026-11-17 (5). The Ab5 quaver moved to 87/3.25 as alto.
    # 87, 3.5, 80, "Soprano", "Bar 87 soprano (n2472).",
    # Superseded 2026-11-17 (2). Bb5 is the dotted minim at 87/3, not 87/4.
    # 87, 4.0, 82, "Soprano", "Bar 87 soprano (n2485).",
    87, 1.0, 73, "Alto", "Bar 87 alto (n2464).",
    87, 3.0, 79, "Alto", "Bar 87 alto G5 semiquaver (n2467).",
    87, 3.25, 80, "Alto", "Bar 87 alto Ab5 semiquaver (n2472), moved from 87/3.5.",
    87, 3.5, 77, "Alto", "Bar 87 alto (n2468).",
    87, 3.75, 79, "Alto", "Bar 87 alto (n2471).",
    87, 4.0, 75, "Alto", "Bar 87 alto (n2473).",
    87, 4.25, 77, "Alto", "Bar 87 alto (n2475).",
    87, 4.5, 73, "Alto", "Bar 87 alto (n2476).",
    87, 4.75, 75, "Alto", "Bar 87 alto (n2478).",
    87, 1.0, 70, "Tenor", "Bar 87 tenor (n2450).",
    87, 1.25, 72, "Tenor", "Bar 87 tenor (n2452).",
    87, 1.5, 68, "Tenor", "Bar 87 tenor (n2453).",
    87, 1.75, 70, "Tenor", "Bar 87 tenor (n2455).",
    87, 2.0, 67, "Tenor", "Bar 87 tenor (n2457).",
    87, 2.25, 68, "Tenor", "Bar 87 tenor (n2459).",
    87, 2.5, 65, "Tenor", "Bar 87 tenor (n2461).",
    87, 2.75, 67, "Tenor", "Bar 87 tenor (n2463).",
    87, 3.0, 63, "Tenor", "Bar 87 tenor Eb quaver (beats 3-4: Eb-F-G-Eb).",
    87, 3.5, 65, "Tenor", "Bar 87 tenor F quaver (n2470).",
    87, 4.0, 67, "Tenor", "Bar 87 tenor G quaver (n2474).",
    87, 4.5, 63, "Tenor", "Bar 87 tenor Eb quaver (n2477).",
    # Bar 88 majority edition (2026-11-17 (5)): soprano Ab5 dotted minim at
    # 88/3; the inner line from 88/3 is alto semiquavers.
    88, 2.0, 80, "Soprano", "Bar 88 soprano (n2489).",
    88, 2.5, 79, "Soprano", "Bar 88 soprano (n2494).",
    88, 3.0, 80, "Soprano", "Bar 88 soprano Ab5 dotted minim (n2516).",
    # Superseded 2026-11-17 (5). 88/3 F5 is the alto semiquaver, not soprano.
    # 88, 3.0, 77, "Soprano", "Bar 88 soprano (n2496).",
    # Superseded 2026-11-17 (5). The original-edition soprano G5 quaver was removed.
    # 88, 3.5, 79, "Soprano", "Bar 88 soprano (n2502).",
    # Superseded 2026-11-17 (2). Ab5 is the dotted minim at 88/3, not 88/4.
    # 88, 4.0, 80, "Soprano", "Bar 88 soprano (n2516).",
    88, 1.0, 72, "Alto", "Bar 88 alto C5 (n2493).",
    88, 3.0, 77, "Alto", "Bar 88 alto F5 semiquaver (n2496).",
    88, 3.25, 79, "Alto", "Bar 88 alto (n2497).",
    88, 3.5, 75, "Alto", "Bar 88 alto (n2498).",
    88, 3.75, 77, "Alto", "Bar 88 alto (n2501).",
    88, 4.0, 73, "Alto", "Bar 88 alto (n2503).",
    88, 4.25, 75, "Alto", "Bar 88 alto (n2505).",
    88, 4.5, 72, "Alto", "Bar 88 alto (n2506).",
    88, 4.75, 73, "Alto", "Bar 88 alto (n2508).",
    88, 1.0, 68, "Tenor", "Bar 88 tenor (n2479).",
    88, 1.25, 70, "Tenor", "Bar 88 tenor (n2481).",
    88, 1.5, 67, "Tenor", "Bar 88 tenor (n2482).",
    88, 1.75, 68, "Tenor", "Bar 88 tenor (n2484).",
    88, 2.0, 65, "Tenor", "Bar 88 tenor (n2486).",
    88, 2.25, 67, "Tenor", "Bar 88 tenor (n2488).",
    88, 2.5, 63, "Tenor", "Bar 88 tenor (n2490).",
    88, 2.75, 65, "Tenor", "Bar 88 tenor (n2492).",
    88, 3.0, 61, "Tenor", "Bar 88 tenor (n2495).",
    88, 3.5, 63, "Tenor", "Bar 88 tenor (n2500).",
    88, 4.0, 65, "Tenor", "Bar 88 tenor (n2504).",
    88, 4.5, 61, "Tenor", "Bar 88 tenor (n2507).",
    89, 1.0, 71, "Alto", "Bar 89 alto B4 (n2515), terminator of the 88/3 semiquaver run.",
    # Bar 90: alto quavers; tenor crotchet+quavers; soprano semiquavers; shared C beat 2.
    90, 1.0, 67, "Alto", "Bar 90 alto (n2544).",
    90, 1.5, 67, "Alto", "Bar 90 alto (n2549).",
    90, 2.0, 72, "Alto", "Bar 90 alto (n2551).",
    90, 2.5, 71, "Alto", "Bar 90 alto (n2556).",
    90, 3.0, 72, "Alto", "Bar 90 alto (n2561).",
    90, 3.5, 71, "Alto", "Bar 90 alto (n2566).",
    90, 4.0, 67, "Alto", "Bar 90 alto (n2571).",
    90, 4.5, 67, "Alto", "Bar 90 alto (n2576).",
    90, 1.0, 60, "Tenor", "Bar 90 tenor (n2548).",
    90, 2.5, 67, "Tenor", "Bar 90 tenor (n2555).",
    90, 3.0, 67, "Tenor", "Bar 90 tenor (n2560).",
    90, 3.5, 65, "Tenor", "Bar 90 tenor (n2565).",
    90, 4.0, 63, "Tenor", "Bar 90 tenor (n2570).",
    90, 4.5, 55, "Tenor", "Bar 90 tenor (n2575).",
    90, 1.0, 75, "Soprano", "Bar 90 soprano (n2543).",
    90, 1.25, 77, "Soprano", "Bar 90 soprano (n2545).",
    90, 1.5, 74, "Soprano", "Bar 90 soprano (n2546).",
    90, 1.75, 75, "Soprano", "Bar 90 soprano (n2550).",
    90, 2.25, 75, "Soprano", "Bar 90 soprano (n2552).",
    90, 2.5, 74, "Soprano", "Bar 90 soprano (n2553).",
    90, 2.75, 77, "Soprano", "Bar 90 soprano (n2557).",
    90, 3.0, 75, "Soprano", "Bar 90 soprano (n2558).",
    90, 3.25, 77, "Soprano", "Bar 90 soprano (n2562).",
    90, 3.5, 74, "Soprano", "Bar 90 soprano (n2563).",
    90, 3.75, 75, "Soprano", "Bar 90 soprano (n2567).",
    90, 4.0, 72, "Soprano", "Bar 90 soprano (n2568).",
    90, 4.25, 75, "Soprano", "Bar 90 soprano (n2572).",
    90, 4.5, 74, "Soprano", "Bar 90 soprano (n2573).",
    90, 4.75, 77, "Soprano", "Bar 90 soprano (n2577).",
    # Bar 92: alto quavers; soprano semiquavers; shared G beat 2.
    92, 1.0, 74, "Alto", "Bar 92 alto (n2612).",
    92, 1.5, 74, "Alto", "Bar 92 alto (n2615).",
    92, 2.0, 79, "Alto", "Bar 92 alto (n2617).",
    92, 2.5, 78, "Alto", "Bar 92 alto (n2622).",
    92, 3.0, 79, "Alto", "Bar 92 alto (n2627).",
    92, 3.5, 78, "Alto", "Bar 92 alto (n2632).",
    92, 4.0, 74, "Alto", "Bar 92 alto (n2637).",
    92, 4.5, 74, "Alto", "Bar 92 alto (n2642).",
    92, 1.0, 82, "Soprano", "Bar 92 soprano (n2609).",
    92, 1.25, 84, "Soprano", "Bar 92 soprano (n2613).",
    92, 1.5, 81, "Soprano", "Bar 92 soprano (n2614).",
    92, 1.75, 82, "Soprano", "Bar 92 soprano (n2616).",
    92, 2.25, 82, "Soprano", "Bar 92 soprano (n2618).",
    92, 2.5, 81, "Soprano", "Bar 92 soprano (n2619).",
    92, 2.75, 84, "Soprano", "Bar 92 soprano (n2623).",
    92, 3.0, 82, "Soprano", "Bar 92 soprano (n2624).",
    92, 3.25, 84, "Soprano", "Bar 92 soprano (n2628).",
    92, 3.5, 81, "Soprano", "Bar 92 soprano (n2629).",
    92, 3.75, 82, "Soprano", "Bar 92 soprano (n2633).",
    92, 4.0, 79, "Soprano", "Bar 92 soprano (n2634).",
    92, 4.25, 82, "Soprano", "Bar 92 soprano (n2638).",
    92, 4.5, 81, "Soprano", "Bar 92 soprano (n2639).",
    92, 4.75, 84, "Soprano", "Bar 92 soprano (n2643).",
    # Bar 101: no alto; soprano semiquavers; tenor beat 4 D3q-G3s-D3s.
    101, 1.0, 67, "Soprano", "Bar 101 soprano (n2861).",
    101, 1.25, 70, "Soprano", "Bar 101 soprano (n2863).",
    101, 1.5, 74, "Soprano", "Bar 101 soprano (n2865).",
    101, 1.75, 79, "Soprano", "Bar 101 soprano (n2867).",
    101, 2.0, 70, "Soprano", "Bar 101 soprano (n2868).",
    101, 2.25, 74, "Soprano", "Bar 101 soprano (n2870).",
    101, 2.5, 67, "Soprano", "Bar 101 soprano (n2871).",
    101, 2.75, 70, "Soprano", "Bar 101 soprano (n2873).",
    101, 3.0, 62, "Soprano", "Bar 101 soprano (n2875).",
    101, 3.25, 66, "Soprano", "Bar 101 soprano (n2877).",
    101, 3.5, 69, "Soprano", "Bar 101 soprano (n2879).",
    101, 3.75, 72, "Soprano", "Bar 101 soprano (n2881).",
    101, 4.0, 70, "Soprano", "Bar 101 soprano (n2883).",
    101, 4.25, 74, "Soprano", "Bar 101 soprano (n2884).",
    101, 4.5, 67, "Soprano", "Bar 101 soprano (n2886).",
    101, 4.75, 70, "Soprano", "Bar 101 soprano (n2888).",
    101, 1.0, 46, "Tenor", "Bar 101 tenor (n2860).",
    101, 1.25, 48, "Tenor", "Bar 101 tenor (n2862).",
    101, 1.5, 45, "Tenor", "Bar 101 tenor (n2864).",
    101, 1.75, 46, "Tenor", "Bar 101 tenor (n2866).",
    101, 2.0, 43, "Tenor", "Bar 101 tenor (n2869).",
    101, 2.5, 55, "Tenor", "Bar 101 tenor (n2872).",
    101, 3.0, 54, "Tenor", "Bar 101 tenor (n2874).",
    101, 3.25, 55, "Tenor", "Bar 101 tenor (n2876).",
    101, 3.5, 52, "Tenor", "Bar 101 tenor (n2878).",
    101, 3.75, 54, "Tenor", "Bar 101 tenor (n2880).",
    101, 4.0, 50, "Tenor", "Bar 101 tenor (n2882).",
    101, 4.5, 55, "Tenor", "Bar 101 tenor (n2885).",
    101, 4.75, 50, "Tenor", "Bar 101 tenor (n2887).",
    # Bar 105: alto beat 1 D-Eb-C-D semiquavers; beat 2 Bb q + Eb-Bb semiquavers.
    105, 1.0, 62, "Alto", "Bar 105 alto (n2964).",
    105, 1.25, 63, "Alto", "Bar 105 alto (n2966).",
    105, 1.5, 60, "Alto", "Bar 105 alto (n2968).",
    105, 1.75, 62, "Alto", "Bar 105 alto (n2970).",
    105, 2.0, 58, "Alto", "Bar 105 alto Bb3 quaver (n2972).",
    105, 2.5, 63, "Alto", "Bar 105 alto (n2974).",
    105, 2.75, 58, "Alto", "Bar 105 alto (n2976).",
    105, 3.0, 60, "Alto", "Bar 105 alto (n2979).",
    105, 3.5, 57, "Alto", "Bar 105 alto (n2982).",
    105, 4.0, 50, "Alto", "Bar 105 alto (n2984).",
    105, 4.5, 62, "Alto", "Bar 105 alto (n2986).",
    105, 4.75, 60, "Alto", "Bar 105 alto (n2989).",
    105, 1.0, 70, "Soprano", "Bar 105 soprano (n2965).",
    105, 1.25, 72, "Soprano", "Bar 105 soprano (n2967).",
    105, 1.5, 74, "Soprano", "Bar 105 soprano (n2971).",
    105, 2.25, 74, "Soprano", "Bar 105 soprano (n2973).",
    105, 2.5, 72, "Soprano", "Bar 105 soprano (n2975).",
    105, 2.75, 70, "Soprano", "Bar 105 soprano (n2977).",
    105, 3.0, 69, "Soprano", "Bar 105 soprano (n2978).",
    105, 3.25, 70, "Soprano", "Bar 105 soprano (n2980).",
    105, 3.5, 72, "Soprano", "Bar 105 soprano (n2983).",
    105, 4.25, 72, "Soprano", "Bar 105 soprano (n2985).",
    105, 4.5, 70, "Soprano", "Bar 105 soprano (n2987).",
    105, 4.75, 69, "Soprano", "Bar 105 soprano (n2990).",
    105, 2.0, 55, "Tenor", "Bar 105 tenor G3 minim (n2981).",
    105, 4.0, 54, "Tenor", "Bar 105 tenor (n2988).",
    # Bar 110: alto beat 2 A3 dotted quaver + G3 semiquaver; beats 3-4 unchanged.
    110, 1.25, 60, "Alto", "Bar 110 alto (n3109).",
    110, 1.5, 58, "Alto", "Bar 110 alto (n3111).",
    110, 1.75, 60, "Alto", "Bar 110 alto (n3114).",
    110, 2.0, 57, "Alto", "Bar 110 alto A3 dotted quaver (n3116).",
    110, 2.75, 55, "Alto", "Bar 110 alto G3 semiquaver (n3119).",
    110, 3.0, 55, "Alto", "Bar 110 alto (n3124).",
    110, 4.5, 70, "Alto", "Bar 110 alto (n3131).",
    110, 1.0, 70, "Soprano", "Bar 110 soprano (n3107).",
    110, 1.25, 69, "Soprano", "Bar 110 soprano (n3110).",
    110, 1.5, 67, "Soprano", "Bar 110 soprano (n3112).",
    110, 1.75, 69, "Soprano", "Bar 110 soprano (n3115).",
    110, 2.0, 66, "Soprano", "Bar 110 soprano (n3117).",
    110, 2.75, 67, "Soprano", "Bar 110 soprano (n3120).",
    110, 3.0, 67, "Soprano", "Bar 110 soprano (n3125).",
    110, 4.5, 75, "Soprano", "Bar 110 soprano (n3132).",
    110, 1.0, 55, "Tenor", "Bar 110 tenor (n3108).",
    110, 1.5, 48, "Tenor", "Bar 110 tenor (n3113).",
    110, 3.0, 50, "Tenor", "Bar 110 tenor (n3123).",
    110, 4.5, 67, "Tenor", "Bar 110 tenor (n3130).",
  ) %>%
    mutate(onset_beat = manual_542b_onset_from_bar_beat(bar, beat))
}

# Shared score pitches: duplicate into both voices with voice-specific duration.
manual_542b_shared_notes <- function() {
  tribble(
    ~bar, ~beat, ~pitch_score, ~score_voice, ~duration_beat, ~annotation_note,
    12, 3, 67, "Alto", 1, "Shared G: alto crotchet.",
    12, 3, 67, "Soprano", 0.5, "Shared G: soprano quaver, then D at 3.5.",
    # Soprano G quaver beat 2; alto G semiquaver at 2.25 is n1112 (separate attack).
    43, 2, 67, "Soprano", 0.5, "Soprano G quaver from beat 2.",
    # Alto C quaver at 21/4; tenor joins on C at 21/4.25 (separate score attack).
    21, 4, 60, "Alto", 0.5, "Alto C quaver from beat 4.",
    21, 4.25, 60, "Tenor", 0.25, "Tenor C semiquaver joins alto C.",
    # Bar 60 beat 1: alto G4 quaver.
    60, 1, 67, "Alto", 0.5, "Alto G4 quaver from beat 1.",
    # Pedal + left-hand tenor share F3 quaver (bar 66) and D3 quaver (bar 67).
    66, 4, 53, "Tenor", 0.5, "Left-hand tenor F3 quaver shares pedal F3.",
    67, 4, 50, "Tenor", 0.5, "Tenor D3 quaver shares pedal D3.",
    # Bar 72 beat 4: alto and soprano share C5 quaver.
    72, 4, 72, "Alto", 0.5, "Alto C5 quaver shares with soprano.",
    72, 4, 72, "Soprano", 0.5, "Soprano C5 quaver shares with alto.",
    # Superseded 2026-11-17 (5). Majority edition: 87/3 G5 and 88/3 F5 are
    # alto semiquavers only. The soprano there is the dotted minim (Bb5, Ab5),
    # a different pitch, so these are not shared attacks.
    # 87, 3, 79, "Alto", 0.25, "Alto G semiquaver shares soprano G quaver.",
    # 87, 3, 79, "Soprano", 0.5, "Soprano G quaver; alto G semiquaver at beat 3.",
    # 88, 3, 77, "Alto", 0.25, "Alto F semiquaver shares soprano F quaver.",
    # 88, 3, 77, "Soprano", 0.5, "Soprano F quaver; alto F semiquaver at beat 3.",
    # Bar 90 beat 2: alto C quaver; soprano C semiquaver (n2551).
    90, 2, 72, "Alto", 0.5, "Alto C quaver shares soprano C semiquaver.",
    90, 2, 72, "Soprano", 0.25, "Soprano C semiquaver; alto C quaver at beat 2.",
    # Bar 92 beat 2: alto G quaver; soprano G semiquaver (n2617).
    92, 2, 79, "Alto", 0.5, "Alto G quaver shares soprano G semiquaver.",
    92, 2, 79, "Soprano", 0.25, "Soprano G semiquaver; alto G quaver at beat 2."
  ) %>%
    mutate(onset_beat = manual_542b_onset_from_bar_beat(bar, beat))
}

load_542b_score_template <- function(notes_path = "input/notes.csv") {
  df_notes <-
    read_csv(notes_path, show_col_types = FALSE) %>%
    filter(
      piece == manual_542b_piece,
      performance == manual_542b_template_performance
    )

  df_notes %>%
    mutate(
      offset_beat = onset_beat + duration_beat,
      bar_number = manual_542b_bar_from_onset(onset_beat),
      beat_number = manual_542b_beat_from_onset(onset_beat),
      pitch_midi = as.integer(round(pitch_score)),
      pitch_name = manual_542b_pitch_name(pitch_score)
    ) %>%
    distinct(partid, onset_beat, duration_beat, pitch_score, track, .keep_all = TRUE) %>%
    arrange(onset_beat, desc(pitch_score), partid)
}

# Queens track 0 on the score template = pedals. Pedal identity follows the
# template track assignment (partid), not pitch height. Manual notes on other
# tracks assign via SATB auto: highest active → soprano, lowest active → tenor,
# residual → alto (e.g. bar 41 low semiquaver line including E2 → tenor).
manual_542b_pedal_partids <- function(score_template, notes_path = "input/notes.csv") {
  score_template %>%
    filter(!is.na(track), track == 0) %>%
    pull(partid) %>%
    unique()
}

manual_542b_soprano_active <- function(bar, beat) {
  !manual_542b_in_windows(bar, beat, manual_542b_soprano_silent_windows())
}

manual_542b_tenor_active <- function(bar, beat) {
  !manual_542b_in_windows(bar, beat, manual_542b_tenor_absent_windows())
}

manual_542b_voice_still_holding <- function(held_until, onset_beat) {
  is.finite(held_until) &&
    (held_until - onset_beat) > manual_542b_hold_overlap_min
}

manual_542b_apply_explicit <- function(score, explicit) {
  unmatched <- list()

  for (i in seq_len(nrow(explicit))) {
    row <- explicit[i, ]
    hit <- which(
      near(score$onset_beat, row$onset_beat[[1]], tol = 1e-6) &
        score$pitch_midi == row$pitch_score[[1]] &
        is.na(score$score_voice)
    )
    if (length(hit) == 0) {
      unmatched[[length(unmatched) + 1]] <- row
      next
    }
    score$score_voice[hit[[1]]] <- row$score_voice[[1]]
    score$assignment_method[hit[[1]]] <- "explicit"
    score$annotation_note[hit[[1]]] <- row$annotation_note[[1]]
  }

  list(score = score, unmatched_explicit = bind_rows(unmatched))
}

assign_542b_score_voices <- function(
  score_template,
  pedal_partids = manual_542b_pedal_partids(score_template)
) {
  score <- score_template %>%
    mutate(
      score_voice = NA_character_,
      assignment_method = NA_character_,
      annotation_note = NA_character_,
      is_shared_copy = FALSE,
      is_pedal = partid %in% pedal_partids
    )

  score$score_voice[score$is_pedal] <- "Pedal"
  score$assignment_method[score$is_pedal] <- "queens_track0"

  applied <- manual_542b_apply_explicit(score, manual_542b_explicit_assignments())
  score <- applied$score

  onsets <- sort(unique(score$onset_beat))
  held_s_until <- -Inf
  held_s_pitch <- NA_real_
  held_a_until <- -Inf
  held_a_pitch <- NA_real_
  held_t_until <- -Inf
  held_t_pitch <- NA_real_

  for (on in onsets) {
    idx <- which(near(score$onset_beat, on, tol = 1e-8))
    bar <- score$bar_number[idx[[1]]]
    beat <- score$beat_number[idx[[1]]]
    s_on <- manual_542b_soprano_active(bar, beat)
    t_on <- manual_542b_tenor_active(bar, beat)

    if (held_s_until <= on + 1e-9) {
      held_s_until <- -Inf
      held_s_pitch <- NA_real_
    }
    if (held_a_until <= on + 1e-9) {
      held_a_until <- -Inf
      held_a_pitch <- NA_real_
    }
    if (held_t_until <= on + 1e-9) {
      held_t_until <- -Inf
      held_t_pitch <- NA_real_
    }

    open <- idx[is.na(score$score_voice[idx]) & !score$is_pedal[idx]]
    s_still_holding <- manual_542b_voice_still_holding(held_s_until, on)
    a_still_holding <- manual_542b_voice_still_holding(held_a_until, on)
    t_still_holding <- manual_542b_voice_still_holding(held_t_until, on)

    if (s_on && length(open) > 0) {
      already_s <- any(score$score_voice[idx] == "Soprano", na.rm = TRUE)
      if (!already_s && !s_still_holding) {
        pick <- open[which.max(score$pitch_midi[open])]
        score$score_voice[pick] <- "Soprano"
        score$assignment_method[pick] <- "highest_while_active"
        open <- setdiff(open, pick)
      }
    }

    if (t_on && length(open) > 0) {
      already_t <- any(score$score_voice[idx] == "Tenor", na.rm = TRUE)
      if (!already_t && !t_still_holding) {
        pick <- open[which.min(score$pitch_midi[open])]
        score$score_voice[pick] <- "Tenor"
        score$assignment_method[pick] <- "lowest_while_active"
        open <- setdiff(open, pick)
      }
    }

    if (length(open) > 0 && !a_still_holding) {
      score$score_voice[open] <- "Alto"
      score$assignment_method[open] <- "residual"
    }

    s_idx <- idx[score$score_voice[idx] == "Soprano" & !is.na(score$score_voice[idx])]
    if (length(s_idx) > 0) {
      last_s <- s_idx[which.max(score$pitch_midi[s_idx])]
      held_s_pitch <- score$pitch_midi[last_s]
      held_s_until <- score$offset_beat[last_s]
    }
    a_idx <- idx[score$score_voice[idx] == "Alto" & !is.na(score$score_voice[idx])]
    if (length(a_idx) > 0) {
      last_a <- a_idx[which.max(score$offset_beat[a_idx])]
      held_a_pitch <- score$pitch_midi[last_a]
      held_a_until <- score$offset_beat[last_a]
    }
    t_idx <- idx[score$score_voice[idx] == "Tenor" & !is.na(score$score_voice[idx])]
    if (length(t_idx) > 0) {
      last_t <- t_idx[which.min(score$pitch_midi[t_idx])]
      held_t_pitch <- score$pitch_midi[last_t]
      held_t_until <- score$offset_beat[last_t]
    }
  }

  list(
    score = score,
    unmatched_explicit = applied$unmatched_explicit
  )
}

manual_542b_duplicate_shared <- function(score) {
  shared <- manual_542b_shared_notes()
  extra <- list()
  used <- logical(nrow(shared))

  for (i in seq_len(nrow(shared))) {
    row <- shared[i, ]
    hit <- which(
      near(score$onset_beat, row$onset_beat[[1]], tol = 1e-6) &
        score$pitch_midi == row$pitch_score[[1]] &
        !score$is_pedal
    )
    pedal_hit <- which(
      near(score$onset_beat, row$onset_beat[[1]], tol = 1e-6) &
        score$pitch_midi == row$pitch_score[[1]] &
        score$is_pedal
    )
    from_pedal <- length(hit) == 0 && length(pedal_hit) > 0
    if (from_pedal) {
      hit <- pedal_hit[[1]]
    }
    if (length(hit) == 0) {
      next
    }
    used[i] <- TRUE
    src <- score[hit[[1]], ]
    if (from_pedal) {
      pedal_note <- "Pedal shares attack with left-hand tenor."
      score$annotation_note[hit] <- if (is.na(score$annotation_note[hit])) {
        pedal_note
      } else {
        paste(score$annotation_note[hit], pedal_note, sep = " ")
      }
    }
    already <- any(score$score_voice[hit] == row$score_voice[[1]], na.rm = TRUE)
    if (already) {
      same <- if (from_pedal) hit else hit[score$score_voice[hit] == row$score_voice[[1]]]
      score$duration_beat[same[[1]]] <- row$duration_beat[[1]]
      score$offset_beat[same[[1]]] <-
        score$onset_beat[same[[1]]] + row$duration_beat[[1]]
      score$is_shared_copy[same[[1]]] <- TRUE
      note <- row$annotation_note[[1]]
      score$annotation_note[same[[1]]] <- if (is.na(score$annotation_note[same[[1]]])) {
        note
      } else {
        paste(score$annotation_note[same[[1]]], note, sep = " ")
      }
      next
    }
    copy <- src
    copy$score_voice <- row$score_voice[[1]]
    copy$assignment_method <- "shared_duplicate"
    copy$annotation_note <- row$annotation_note[[1]]
    copy$duration_beat <- row$duration_beat[[1]]
    copy$offset_beat <- copy$onset_beat + copy$duration_beat
    copy$is_shared_copy <- TRUE
    if (from_pedal) {
      copy$is_pedal <- FALSE
      copy$score_voice <- row$score_voice[[1]]
    }
    extra[[length(extra) + 1]] <- copy
  }

  bind_rows(score, bind_rows(extra)) %>%
    arrange(onset_beat, desc(pitch_score), score_voice, partid)
}

score_542b_voices <- function(
  score_template = load_542b_score_template(),
  pedal_partids = manual_542b_pedal_partids(score_template)
) {
  assigned <- assign_542b_score_voices(score_template, pedal_partids)
  score <- manual_542b_duplicate_shared(assigned$score)

  list(
    score_notes = score,
    unmatched_explicit = assigned$unmatched_explicit,
    pedal_partids = pedal_partids
  )
}

manual_542b_join_performance_notes <- function(
  score_notes,
  notes_path = "input/notes.csv"
) {
  performance_notes <-
    read_csv(notes_path, show_col_types = FALSE) %>%
    filter(piece == manual_542b_piece)

  score_labels <-
    score_notes %>%
    transmute(
      partid,
      score_voice,
      assignment_method,
      annotation_note,
      is_shared_copy,
      is_pedal,
      template_track = track,
      score_bar_number = bar_number,
      score_beat_number = beat_number,
      score_pitch_name = pitch_name
    )

  performance_notes %>%
    left_join(score_labels, by = "partid", relationship = "many-to-many") %>%
    mutate(
      bar_number = manual_542b_bar_from_onset(onset_beat),
      beat_number = manual_542b_beat_from_onset(onset_beat),
      pitch_name = manual_542b_pitch_name(pitch_score)
    )
}

manual_542b_extra_manual_onsets <- function(score_notes) {
  score_notes %>%
    filter(is.na(score_voice) | score_voice != "Pedal") %>%
    group_by(onset_beat, bar_number, beat_number) %>%
    summarise(
      n_manual_attacks = n(),
      n_distinct_pitches = n_distinct(pitch_midi),
      n_distinct_voices = n_distinct(score_voice),
      pitches = paste(sort(pitch_name), collapse = " "),
      voices = paste(sort(unique(score_voice)), collapse = " "),
      partids = paste(partid, collapse = " "),
      .groups = "drop"
    ) %>%
    filter(n_distinct_pitches > 3) %>%
    arrange(onset_beat)
}

manual_542b_monophony_violations <- function(score_notes) {
  score_notes %>%
    filter(!is.na(score_voice), score_voice != "Pedal") %>%
    group_by(score_voice, onset_beat, bar_number, beat_number) %>%
    filter(n() > 1) %>%
    summarise(
      n_notes = n(),
      pitches = paste(pitch_name, collapse = " "),
      partids = paste(partid, collapse = " "),
      methods = paste(unique(assignment_method), collapse = ";"),
      notes = paste(unique(na.omit(annotation_note)), collapse = " | "),
      .groups = "drop"
    ) %>%
    arrange(onset_beat, score_voice)
}

# New attack in a voice while a previous note of that voice still has more
# than hold_overlap_min beats remaining. Same-onset doubles are excluded
# (bar 66 soprano D+A). Tiny encoded overlaps are ignored.
manual_542b_holding_reattacks <- function(score_notes) {
  manuals <-
    score_notes %>%
    filter(!is.na(score_voice), score_voice != "Pedal") %>%
    arrange(score_voice, onset_beat, desc(pitch_midi))

  rows <- list()
  for (vn in c("Soprano", "Alto", "Tenor")) {
    v <- manuals %>% filter(score_voice == vn)
    if (nrow(v) < 2L) {
      next
    }
    for (i in seq_len(nrow(v))) {
      on <- v$onset_beat[[i]]
      holding <- v %>%
        slice(seq_len(i - 1L)) %>%
        filter(
          onset_beat < on - 1e-8,
          offset_beat > on + manual_542b_hold_overlap_min
        )
      if (nrow(holding) == 0L) {
        next
      }
      held <- holding %>% slice_max(offset_beat, n = 1L, with_ties = FALSE)
      rows[[length(rows) + 1L]] <- tibble(
        score_voice = vn,
        bar_number = v$bar_number[[i]],
        beat_number = v$beat_number[[i]],
        pitch_name = v$pitch_name[[i]],
        duration_beat = v$duration_beat[[i]],
        held_pitch = held$pitch_name[[1]],
        held_from_bar = held$bar_number[[1]],
        held_from_beat = held$beat_number[[1]],
        overlap_beats = held$offset_beat[[1]] - on
      )
    }
  }
  bind_rows(rows)
}

manual_542b_unassigned <- function(score_notes) {
  score_notes %>%
    filter(is.na(score_voice)) %>%
    select(
      partid, bar_number, beat_number, onset_beat, pitch_name, pitch_score, track
    )
}

write_542b_voice_spreadsheets <- function(notes_path = "input/notes.csv") {
  init_output_dirs("grouping_accents")

  score_template <- load_542b_score_template(notes_path)
  pedal_partids <- manual_542b_pedal_partids(score_template, notes_path)
  scored <- score_542b_voices(score_template, pedal_partids)
  score_notes <- scored$score_notes
  performance_notes <- manual_542b_join_performance_notes(score_notes, notes_path)
  extra <- manual_542b_extra_manual_onsets(score_notes)
  mono <- manual_542b_monophony_violations(score_notes)
  holding <- manual_542b_holding_reattacks(score_notes)
  unassigned <- manual_542b_unassigned(score_notes)

  validation <- tibble(
    n_score_notes = nrow(score_notes),
    n_unique_partids = n_distinct(score_notes$partid),
    n_pedal = sum(score_notes$score_voice == "Pedal", na.rm = TRUE),
    n_soprano = sum(score_notes$score_voice == "Soprano", na.rm = TRUE),
    n_alto = sum(score_notes$score_voice == "Alto", na.rm = TRUE),
    n_tenor = sum(score_notes$score_voice == "Tenor", na.rm = TRUE),
    n_unassigned = nrow(unassigned),
    n_extra_manual_onsets = nrow(extra),
    n_monophony_violations = nrow(mono),
    n_holding_reattacks = nrow(holding),
    n_unmatched_explicit = nrow(scored$unmatched_explicit),
    n_performance_rows = nrow(performance_notes),
    n_performance_without_voice = sum(is.na(performance_notes$score_voice))
  )

  adjudication <- bind_rows(
    extra %>%
      transmute(
        kind = "more_than_3_manual_pitches",
        bar_number,
        beat_number,
        detail = paste0(
          n_distinct_pitches, " pitches [", pitches, "]; voices [", voices, "]"
        )
      ),
    mono %>%
      filter(!(score_voice == "Soprano" & near(bar_number, 66) & near(beat_number, 1))) %>%
      transmute(
        kind = "same_voice_two_attacks",
        bar_number,
        beat_number,
        detail = paste0(score_voice, ": ", pitches)
      ),
    holding %>%
      transmute(
        kind = "holding_voice_new_attack",
        bar_number,
        beat_number,
        detail = paste0(
          score_voice, " ", pitch_name,
          " while holding ", held_pitch,
          " from ", held_from_bar, "/",
          format(held_from_beat, scientific = FALSE, trim = TRUE)
        )
      ),
    unassigned %>%
      transmute(
        kind = "unassigned",
        bar_number,
        beat_number,
        detail = paste0(pitch_name, " ", partid)
      ),
    tibble(
      kind = "score_onset_grid",
      bar_number = 106,
      beat_number = 4.25,
      detail = paste(
        "F# alto + C tenor are at score beat 4.25;",
        "tenor middle D semiquaver is at score beat 4.75."
      )
    )
  ) %>%
    arrange(bar_number, beat_number, kind)

  write_csv(score_notes, manual_542b_output("audit", "542b_score_voices.csv"))
  write_csv(
    performance_notes,
    manual_542b_output("audit", "542b_performance_voices.csv")
  )
  write_csv(extra, manual_542b_output("audit", "542b_extra_manual_onsets.csv"))
  write_csv(mono, manual_542b_output("audit", "542b_monophony_violations.csv"))
  write_csv(holding, manual_542b_output("audit", "542b_holding_reattacks.csv"))
  write_csv(unassigned, manual_542b_output("audit", "542b_unassigned_score_notes.csv"))
  write_csv(
    scored$unmatched_explicit,
    manual_542b_output("audit", "542b_unmatched_explicit.csv")
  )
  write_csv(adjudication, manual_542b_output("audit", "542b_voice_adjudication.csv"))
  write_csv(validation, manual_542b_output("summaries", "542b_voice_validation.csv"))

  invisible(
    list(
      score_notes = score_notes,
      performance_notes = performance_notes,
      extra_manual_onsets = extra,
      monophony = mono,
      holding_reattacks = holding,
      unassigned = unassigned,
      unmatched_explicit = scored$unmatched_explicit,
      adjudication = adjudication,
      validation = validation
    )
  )
}
