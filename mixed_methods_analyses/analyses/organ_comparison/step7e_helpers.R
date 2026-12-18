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
# Step 7e helpers (Ch5): reusable per-claim test functions.
# Written 16 Nov 2026. Builds on the repo's own grid/articulation code
# (analyses/_pacing.R, df_interpretation_note_features.parquet) rather than
# reinventing it. Do not copy notes.csv or the parquet; read in place.
#
# Bar/beat convention: BEATS_PER_BAR = 4 for all four movements; the Fugue
# (542b) grid is shifted 1.5 beats (pacing_bar_offset). onset_beat in
# notes.csv / the parquet is a continuous crotchet count from the start of
# the piece (0-indexed). bar_beat_to_onset_beat() is the exact inverse of
# analyses/_pacing.R's pacing_bar_position(), so bar 120 beat 1 of MI, e.g.,
# converts the same way step1/step1b/etc already do.

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})

BEATS_PER_BAR_7E <- 4

movement_to_piece <- c("542a" = "542a", "542b" = "542b", "MI" = "MendelssohnI", "MIV" = "MendelssohnIV")

bar_offset_7e <- function(movement) if_else(as.character(movement) == "542b", 1.5, 0)

# bar: integer bar number (1-indexed, score numbering). beat_in_bar: 1..4 (may be
# fractional, e.g. 1& = 1.5, for an off-beat quaver).
bar_beat_to_onset_beat <- function(movement, bar, beat_in_bar) {
  (bar - 1) * BEATS_PER_BAR_7E + (beat_in_bar - 1) - bar_offset_7e(movement)
}

onset_beat_to_bar_beat <- function(movement, onset_beat) {
  pos <- (onset_beat + bar_offset_7e(movement)) / BEATS_PER_BAR_7E + 1
  bar <- floor(pos)
  beat <- (pos - bar) * BEATS_PER_BAR_7E + 1
  tibble(bar = bar, beat_in_bar = beat)
}

# --- Data loading ----------------------------------------------------------

load_notes_7e <- function(root = Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")) {
  path <- file.path(root, "input", "notes.csv")
  read_csv(
    path,
    col_select = c("performance", "performer", "organ", "piece", "take", "partid",
                   "onset_beat", "duration_beat", "onset_sec", "duration_sec",
                   "pitch_score", "pitch_performance", "track"),
    show_col_types = FALSE
  ) %>%
    filter(take == "take1", organ %in% c("E", "Q")) %>%
    mutate(
      movement = case_when(
        piece == "542a" ~ "542a",
        piece == "542b" ~ "542b",
        piece == "MendelssohnI" ~ "MI",
        piece == "MendelssohnIV" ~ "MIV",
        TRUE ~ NA_character_
      ),
      offset_beat = onset_beat + duration_beat
    ) %>%
    filter(!is.na(movement), is.finite(onset_sec), is.finite(duration_sec)) %>%
    apply_release_rules_7e(root)
}

# --- Chapter 4's release rules (KE, 17 Nov) -----------------------------------
# Chapter 4 (organ_score_expression/input, frozen 17 Nov) marks releases that the MIDI does not observe and merges
# blips into longer presses. Chapter 6 borrows that judgement:
#  - blip merges (df_blip_release_merges.csv): the note keeps its onset and takes the merged press's release;
#  - capture reasons (short_press, shares_key_with_longer, shared_key_longer, restruck_before_end,
#    queens_swell_68_71): the release is unobserved, so offset_sec is NA (joins and silences that need it drop out);
#  - tie reasons (held_into_same_pitch, held_over_unpressed_same_pitch): the player held the key into the next
#    same-pitch note instead of re-striking. That is playing, not noise, so the release is KEPT and the note is
#    marked tied = TRUE; it counts as fully joined (an overlap), as for 06's and 05's F into MI 121.
# A note with both kinds of reason is treated as a capture case.
RELEASE_CAPTURE_REASONS_7E <- c("short_press", "shares_key_with_longer", "shared_key_longer", "restruck_before_end", "queens_swell_68_71")
RELEASE_TIE_REASONS_7E <- c("held_into_same_pitch", "held_over_unpressed_same_pitch")
apply_release_rules_7e <- function(notes, root) {
  fl <- read_csv(file.path(root, "input", "df_release_unobserved_flags.csv"), show_col_types = FALSE,
                        col_select = c("performance", "partid", "release_unobserved_reason")) %>%
    mutate(rs = strsplit(release_unobserved_reason, ";"),
           capture = map_lgl(rs, ~ any(.x %in% RELEASE_CAPTURE_REASONS_7E)),
           tie = map_lgl(rs, ~ any(.x %in% RELEASE_TIE_REASONS_7E)) & !capture) %>%
    group_by(performance, partid) %>% summarise(capture = any(capture), tie = any(tie), .groups = "drop")
  mg <- read_csv(file.path(root, "input", "df_blip_release_merges.csv"), show_col_types = FALSE,
                        col_select = c("performance", "partid", "new_duration_sec")) %>% distinct(performance, partid, .keep_all = TRUE)
  notes %>% left_join(mg, by = c("performance", "partid")) %>% left_join(fl, by = c("performance", "partid")) %>%
    mutate(merged = !is.na(new_duration_sec),
           duration_sec = if_else(merged, new_duration_sec, duration_sec),
           capture = coalesce(capture, FALSE) & !merged,
           tied = coalesce(tie, FALSE),
           offset_sec = if_else(capture, NA_real_, onset_sec + duration_sec)) %>%
    select(-new_duration_sec, -tie)
}

# release_of_7e(x): the release of several notes (a chord, or the notes ending at a point) from those observed,
# provided at least half are observed; otherwise NA.
release_of_7e <- function(x) { if (!length(x) || mean(!is.na(x)) < 0.5) NA_real_ else max(x, na.rm = TRUE) }

load_features_7e <- function(root = Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")) {
  pq <- file.path(root, "input", "df_interpretation_note_features.parquet")
  open_dataset(pq) %>%
    select(performer, movement, organ, take_number, pitch_score, onset_beat,
           score_gap_beat, gap_pct_of_ioi, is_matched, score_voice,
           onset_sec, duration_sec, offset_sec,
           onset_asynchrony_spread_sec, onset_asynchrony_n_pitches,
           offset_asynchrony_spread_sec, offset_asynchrony_n_pitches) %>%
    filter(take_number == 1, organ %in% c("E", "Q")) %>%
    collect()
}

# --- Beat-grid tempo (reuses analyses/_pacing.R) ----------------------------
# Call source("analyses/organ_comparison/_organ_pacing.R") in the caller first; this just wraps it.

beat_grid_7e <- function(notes, pacing_env = globalenv()) {
  get("beat_tempo_from_notes", envir = pacing_env)(notes)
}

# Time from each whole-beat onset to the next onset kept for that player and
# organ, with bar/beat labels. beat_tempo_from_notes() (analyses/_pacing.R)
# supplies duration_seconds and duration_beats (next onset_beat minus this
# one). duration_seconds can cover several written beats wherever the next
# beat captured at both organs is further on. span_beats records that count.
# Bar labels use the same bar_offset and BEATS_PER_BAR as step 1.
beat_lengths_7e <- function(beat_grid) {
  beat_grid %>%
    filter(is.finite(duration_seconds), duration_seconds > 0) %>%
    mutate(
      beat_length_sec = duration_seconds,
      span_beats = duration_beats,
      bar = bar_number,
      beat_in_bar = (bar_position - bar_number) * BEATS_PER_BAR_7E + 1
    )
}

# Beat-length summaries keep one-beat spans only, the same span test as
# step 1 (is_one_beat_span in analyses/_pacing.R). A long one-beat fermata
# stays. A row that runs on to a later captured beat does not.
one_beat_spans_7e <- function(beats) {
  beats %>% filter(is.finite(span_beats), abs(span_beats - 1) < 1e-6)
}

# Player's mean/median beat length for a movement at an organ (their own basic pace).
player_beat_stats_7e <- function(beat_lens, performer_, organ_, movement_) {
  d <- beat_lens %>% filter(performer == performer_, organ == organ_, movement == movement_)
  tibble(mean_beat_sec = mean(d$beat_length_sec), median_beat_sec = median(d$beat_length_sec), n = nrow(d))
}

# --- H: time at a named place (ratio to player's median IOI for that note value) ---

# played IOI for a note = its own onset to its own offset's *next* onset in the
# same voice/track (approximated here as duration_sec, since the analysis
# plan's 'note's IOI' = time to the next onset; for a single named note we use
# the next captured onset in the same track).
# notes_all (optional): see silence_after_7e -- when supplied, "the next
# onset" is the literal next WRITTEN note, and the IOI is NA if that note
# has no captured timing, rather than skipping ahead to whatever note
# eventually got captured (which previously inflated 02's bar 9
# Fantasia "resolution IOI" to 40.7s across an Emmanuel capture gap).
# MAX_PLAUSIBLE_IOI_SEC is a last-resort sanity ceiling for callers that
# don't supply notes_all.
MAX_PLAUSIBLE_IOI_SEC <- 8

note_ioi_7e <- function(notes, performer_, organ_, movement_, onset_beat_, tol = 0.05, notes_all = NULL) {
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  onsets <- d %>% distinct(onset_beat) %>% arrange(onset_beat) %>% pull(onset_beat)
  target <- onsets[which.min(abs(onsets - onset_beat_))]
  if (length(target) == 0 || abs(target - onset_beat_) > tol) return(NA_real_)
  this_onset_sec <- d %>% filter(near(onset_beat, target)) %>% summarise(m = min(onset_sec)) %>% pull(m)

  if (!is.null(notes_all)) {
    d_all <- notes_all %>% filter(performer == performer_, organ == organ_)
    after_all <- d_all %>% filter(onset_beat > target + 1e-6)
    if (nrow(after_all) == 0) return(NA_real_)
    next_beat <- min(after_all$onset_beat, na.rm = TRUE)
    next_rows <- after_all %>% filter(near(onset_beat, next_beat, tol = 1e-6))
    if (!any(is.finite(next_rows$onset_sec))) return(NA_real_)
    next_onset_sec <- min(next_rows$onset_sec, na.rm = TRUE)
    return(next_onset_sec - this_onset_sec)
  }

  next_beat <- onsets[onsets > target][1]
  if (is.na(next_beat)) return(NA_real_)
  next_onset_sec <- d %>% filter(near(onset_beat, next_beat)) %>% summarise(m = min(onset_sec)) %>% pull(m)
  ioi <- next_onset_sec - this_onset_sec
  if (is.finite(ioi) && ioi >= MAX_PLAUSIBLE_IOI_SEC) return(NA_real_)
  ioi
}

time_at_place_ratio_7e <- function(notes, performer_, organ_, movement_, bar, beat_in_bar, written_value_beats) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  ioi <- note_ioi_7e(notes, performer_, organ_, movement_, ob)
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  onsets <- d %>% distinct(onset_beat, duration_beat) %>% arrange(onset_beat)
  onsets <- onsets %>% mutate(next_beat = lead(onset_beat), ioi_beats = next_beat - onset_beat)
  same_val <- onsets %>% filter(near(ioi_beats, written_value_beats, tol = 1e-6))
  med <- median(
    sapply(same_val$onset_beat, function(b) {
      note_ioi_7e(notes, performer_, organ_, movement_, b)
    }),
    na.rm = TRUE
  )
  tibble(ioi_sec = ioi, median_ioi_sec = med, ratio = ioi / med)
}

# --- I: silence before a named onset ----------------------------------------

silence_before_7e <- function(notes, performer_, organ_, movement_, bar, beat_in_bar) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  this_onset_sec <- d %>% filter(near(onset_beat, ob, tol = 0.05)) %>% summarise(m = min(onset_sec)) %>% pull(m)
  if (length(this_onset_sec) == 0 || is.na(this_onset_sec)) return(NA_real_)
  # "the notes sounding just before it" = the notes at the single preceding
  # onset, not any earlier note in the piece (a much earlier long/held note
  # would otherwise give a spurious large overlap).
  prior_onsets <- d %>% filter(onset_beat < ob - 1e-6) %>% distinct(onset_beat) %>% arrange(desc(onset_beat))
  if (nrow(prior_onsets) == 0) return(NA_real_)
  prior_onset <- prior_onsets$onset_beat[[1]]
  prior_notes <- d %>% filter(near(onset_beat, prior_onset, tol = 1e-6))
  latest_release <- release_of_7e(prior_notes$offset_sec)
  this_onset_sec - latest_release
}

# --- I (variant): silence after a named note, to whatever the NEXT real
# onset is (not forced onto an exact beat position -- some bars have an
# off-grid ornamented pickup, e.g. x/2.125, as flagged unresolved on the
# Points sheet for bars 15/16/44; forcing beat 2 exactly gave Inf/no-match
# there). This is the counterpart to note_ioi_7e's own "next onset" search.

# notes_all (optional): the FULL written score for this movement, including
# rows with no captured timing (NA onset_sec/duration_sec). When supplied,
# "the next onset" is the literal next WRITTEN note after this one, and the
# result is NA (not a guess) if that specific note has no timing -- the same
# discipline used for Set M's chorale gap, after a skipped-ahead "next
# captured note" produced a spuriously huge gap (02's bar 9,
# Emmanuel: skipping a short uncaptured stretch gave 39.6s). Without
# notes_all, falls back to the next CAPTURED note (only safe when the
# caller already knows there's no coverage gap to skip over).
silence_after_7e <- function(notes, performer_, organ_, movement_, bar, beat_in_bar, notes_all = NULL) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  this_notes <- d %>% filter(near(onset_beat, ob, tol = 0.05))
  if (nrow(this_notes) == 0) return(NA_real_)
  release_sec <- release_of_7e(this_notes$offset_sec)

  if (!is.null(notes_all)) {
    d_all <- notes_all %>% filter(performer == performer_, organ == organ_)
    after_all <- d_all %>% filter(onset_beat > ob + 0.05)
    if (nrow(after_all) == 0) return(NA_real_)
    next_beat <- min(after_all$onset_beat, na.rm = TRUE)
    next_rows <- after_all %>% filter(near(onset_beat, next_beat, tol = 1e-6))
    if (!any(is.finite(next_rows$onset_sec))) return(NA_real_)
    next_onset_sec <- min(next_rows$onset_sec, na.rm = TRUE)
    return(next_onset_sec - release_sec)
  }

  after <- d %>% filter(onset_beat > ob + 0.05)
  if (nrow(after) == 0) return(NA_real_)
  next_beat <- min(after$onset_beat, na.rm = TRUE)
  next_onset_sec <- min((after %>% filter(near(onset_beat, next_beat, tol = 1e-6)))$onset_sec, na.rm = TRUE)
  next_onset_sec - release_sec
}

# --- J: hold of a named note/chord ------------------------------------------

# MAX_PLAUSIBLE_HOLD_SEC: a sanity ceiling, not a musical judgement. A single
# captured note occasionally gets a wildly inflated duration_sec (a missed
# note-off / stuck-key artifact, usually paired with too few of the chord's
# pitches actually captured) -- seen directly in 06's Emmanuel MI 121
# chord, where only 1 of the normal 4-5 pitches was captured, with
# duration_sec = 24.5s. Anything at or past this ceiling, or with fewer than
# MIN_CHORD_PITCHES notes, is treated as an incomplete/unreliable capture,
# not a real hold, and returned as NA with a reason (see hold_of_7e_checked).
MAX_PLAUSIBLE_HOLD_SEC <- 12
MAX_PLAUSIBLE_OVERLAP_SEC <- 3
MAX_PLAUSIBLE_SILENCE_SEC <- 8
MIN_CHORD_PITCHES <- 3

hold_of_7e <- function(notes, performer_, organ_, movement_, bar, beat_in_bar) {
  res <- hold_of_7e_checked(notes, performer_, organ_, movement_, bar, beat_in_bar)
  res$hold_sec
}

hold_of_7e_checked <- function(notes, performer_, organ_, movement_, bar, beat_in_bar,
                                max_plausible = MAX_PLAUSIBLE_HOLD_SEC, min_pitches = MIN_CHORD_PITCHES) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_, near(onset_beat, ob, tol = 0.05))
  if (nrow(d) == 0) return(tibble(hold_sec = NA_real_, n_pitches = 0L, status = "no notes captured at this onset"))
  onset_sec <- min(d$onset_sec)
  release_sec <- release_of_7e(d$offset_sec)
  if (is.na(release_sec)) return(tibble(hold_sec = NA_real_, n_pitches = dplyr::n_distinct(d$pitch_score), status = "release not observed (Chapter 3 release rules)"))
  hold_sec <- release_sec - onset_sec
  n_pitches <- dplyr::n_distinct(d$pitch_score)
  if (n_pitches < min_pitches) {
    return(tibble(hold_sec = NA_real_, n_pitches = n_pitches,
                  status = sprintf("incomplete capture (only %d pitch(es) of the chord)", n_pitches)))
  }
  if (hold_sec >= max_plausible) {
    return(tibble(hold_sec = NA_real_, n_pitches = n_pitches,
                  status = sprintf("implausible hold (%.1fs) -- likely a stuck-key/missed note-off artifact", hold_sec)))
  }
  tibble(hold_sec = hold_sec, n_pitches = n_pitches, status = "ok")
}

# --- K: articulation at named notes (from the parquet gap_pct_of_ioi) -------

# Same bounds as Chapter 4 / step3_articulation_by_organ.R throughout this
# project (GAP_CUT = 80): only notes abutted directly in the score
# (|score_gap_beat| <= 1e-6) and with a plausible gap value (|gap| <= 80).
# articulation_at_7e previously skipped these, letting outliers like a 144%
# "overlap" at 02's bar 9 Queens' resolution straight through.
ARTICULATION_GAP_CUT_7E <- 80

articulation_at_7e <- function(features, performer_, organ_, movement_, bar, beat_in_bar, voice = NULL, tol = 0.05) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  d <- features %>%
    filter(performer == performer_, organ == organ_, movement == movement_,
           coalesce(is_matched, FALSE), near(onset_beat, ob, tol = tol),
           abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= ARTICULATION_GAP_CUT_7E)
  if (!is.null(voice)) d <- d %>% filter(score_voice == voice)
  d$gap_pct_of_ioi
}

player_median_articulation_7e <- function(features, performer_, organ_, movement_, voice = NULL) {
  d <- features %>%
    filter(performer == performer_, organ == organ_, movement == movement_,
           coalesce(is_matched, FALSE), abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= 80)
  if (!is.null(voice)) d <- d %>% filter(score_voice == voice)
  median(d$gap_pct_of_ioi, na.rm = TRUE)
}

# --- L: tempo shape across named bars (beat length / player's mean beat length) ---

tempo_shape_7e <- function(beat_lens, performer_, organ_, movement_, bar_from, bar_to) {
  stats <- player_beat_stats_7e(beat_lens, performer_, organ_, movement_)
  beat_lens %>%
    filter(performer == performer_, organ == organ_, movement == movement_,
           bar >= bar_from, bar <= bar_to) %>%
    arrange(onset_beat) %>%
    mutate(ratio_to_mean = beat_length_sec / stats$mean_beat_sec) %>%
    select(bar, beat_in_bar, onset_beat, beat_length_sec, ratio_to_mean)
}

# --- Q: onset/offset asynchrony at a named chord ----------------------------

asynchrony_at_7e <- function(features, performer_, organ_, movement_, bar, beat_in_bar, tol = 0.05) {
  ob <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  features %>%
    filter(performer == performer_, organ == organ_, movement == movement_,
           near(onset_beat, ob, tol = tol)) %>%
    summarise(
      onset_spread_sec = first(onset_asynchrony_spread_sec),
      onset_n = first(onset_asynchrony_n_pitches),
      offset_spread_sec = first(offset_asynchrony_spread_sec),
      offset_n = first(offset_asynchrony_n_pitches)
    )
}

player_median_asynchrony_7e <- function(features, performer_, organ_, movement_, which = c("onset", "offset")) {
  which <- match.arg(which)
  col <- if (which == "onset") "onset_asynchrony_spread_sec" else "offset_asynchrony_spread_sec"
  d <- features %>% filter(performer == performer_, organ == organ_, movement == movement_)
  median(d[[col]], na.rm = TRUE)
}

# --- K (variant): articulation of the note(s) that END at a named point ----
# For suspensions: the dissonant note is usually struck in the bar before and
# tied over, so "articulation of the dissonance into its resolution" means
# the note whose WRITTEN end is the resolution onset (x/1&), not a note
# starting at x/1. Written ends come from the score side of notes.csv
# (onset_beat + duration_beat); the gap value from the parquet, with the
# same Chapter 4 bounds as articulation_at_7e.
articulation_ending_at_7e <- function(features, notes_all, performer_, organ_, movement_, bar, beat_in_bar) {
  target <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  ending <- notes_all %>%
    filter(performer == performer_, organ == organ_,
           onset_beat < target - 1e-6,
           abs(onset_beat + duration_beat - target) < 1e-6) %>%
    distinct(onset_beat, pitch_score)
  if (nrow(ending) == 0) return(numeric(0))
  features %>%
    filter(performer == performer_, organ == organ_, movement == movement_,
           coalesce(is_matched, FALSE),
           abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi),
           abs(gap_pct_of_ioi) <= ARTICULATION_GAP_CUT_7E) %>%
    semi_join(ending, by = c("onset_beat", "pitch_score")) %>%
    pull(gap_pct_of_ioi)
}

# --- Standard verdict, per organ then combined -----------------------------
# ok_E / ok_Q: TRUE (holds), FALSE (does not hold), NA (not measurable at
# that organ). KE, 16 Nov: Queens' first; Emmanuel only where the notes
# either side were captured. Where the claim names no organ difference, each
# organ is read on its own and the verdict says which organ(s) it rests on.
# Where it does name a difference, both organs are needed.
verdict_7e <- function(ok_E, ok_Q, organ_difference = FALSE) {
  if (organ_difference) {
    if (is.na(ok_E) && is.na(ok_Q)) return("not measurable")
    if (is.na(ok_E)) return("not measurable at Emmanuel")
    if (is.na(ok_Q)) return("not measurable at Queens'")
    return(if (ok_E && ok_Q) "holds" else "does not hold")
  }
  if (is.na(ok_E) && is.na(ok_Q)) return("not measurable")
  if (is.na(ok_E)) return(if (ok_Q) "holds at Queens' (Emmanuel not measurable)" else "does not hold at Queens' (Emmanuel not measurable)")
  if (is.na(ok_Q)) return(if (ok_E) "holds at Emmanuel (Queens' not measurable)" else "does not hold at Emmanuel (Queens' not measurable)")
  if (ok_E && ok_Q) return("holds at both")
  if (!ok_E && !ok_Q) return("does not hold at either")
  if (ok_Q) "holds at Queens' only" else "holds at Emmanuel only"
}

# NA-safe comparison helper: returns NA if any input is NA.
chk_7e <- function(expr_fn, ...) {
  args <- list(...)
  if (any(vapply(args, function(a) length(a) == 0 || any(is.na(a)), logical(1)))) return(NA)
  isTRUE(expr_fn(...))
}

# --- Lift before a named onset, from the notes WRITTEN to end there ---------
# For tied suspensions (Set N): Chapter 4's gap_pct_of_ioi compares each note
# with the next onset in its track, which for a long tied note is a
# mid-hold run note, not the resolution (values like 2417% at Fantasia 9).
# So: lift = onset of the named note(s) minus the latest captured release
# among the notes whose written end is that onset, in seconds. Negative =
# overlap (legato), 0 = join, positive = a lift (detached). NA if none of
# the ending notes, or none of the named onsets, were captured.
lift_before_7e <- function(notes, notes_all, performer_, organ_, movement_, bar, beat_in_bar) {
  target <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  ending <- notes_all %>%
    filter(performer == performer_, organ == organ_,
           onset_beat < target - 1e-6, abs(onset_beat + duration_beat - target) < 1e-6) %>%
    distinct(onset_beat, pitch_score)
  if (nrow(ending) == 0) return(NA_real_)
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  rel <- d %>% semi_join(ending, by = c("onset_beat", "pitch_score"))
  arr <- d %>% filter(near(onset_beat, target, tol = 1e-6))
  if (nrow(rel) == 0 || nrow(arr) == 0) return(NA_real_)
  min(arr$onset_sec) - release_of_7e(rel$offset_sec)
}

# --- Voice map (score side, same for every performer) -----------------------
voice_map_7e <- function(features, movement_) {
  features %>% filter(movement == movement_, !is.na(score_voice)) %>%
    distinct(onset_beat, pitch_score, score_voice) %>%
    group_by(onset_beat, pitch_score) %>% summarise(score_voice = first(score_voice), .groups = "drop")
}

# --- Joins within each voice: consecutive notes WRITTEN to abut -----------
# lift_sec = next onset - this release (negative = overlap); artic_pct in
# Chapter 4's sign convention = 100 x (release - next onset) / IOI (positive =
# overlap). Only pairs where both notes were captured. Computed per voice from
# the score's voice labels, because Chapter 4's value compares with the next
# onset in the MIDI track, which mixes voices in the manuals.
voice_joins_7e <- function(notes, notes_all, vmap, performer_, organ_, movement_, beat_from, beat_to) {
  # Each note is paired with the note IN ITS VOICE that starts where it is
  # written to end (nearest pitch if several), so a voice holding one note
  # while another moves (e.g. MI 71-75 tenor) still pairs correctly. Same
  # Chapter 4 bounds as articulation_at_7e: |artic_pct| <= 80.
  sc <- notes_all %>% filter(performer == performer_, organ == organ_, onset_beat >= beat_from - 1e-6, onset_beat <= beat_to + 1e-6) %>%
    distinct(onset_beat, duration_beat, pitch_score) %>% inner_join(vmap, by = c("onset_beat", "pitch_score")) %>%
    mutate(end_beat = round(onset_beat + duration_beat, 6), key_on = round(onset_beat, 6))
  cap <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_) %>%
    group_by(onset_beat, pitch_score) %>% summarise(onset_sec = min(onset_sec), offset_sec = release_of_7e(offset_sec), .groups = "drop")
  sc <- sc %>% left_join(cap, by = c("onset_beat", "pitch_score"))
  nxt <- sc %>% transmute(score_voice, key_on, next_onset_beat = onset_beat, next_pitch = pitch_score, next_onset_sec = onset_sec)
  sc %>% inner_join(nxt, by = c("score_voice", "end_beat" = "key_on"), relationship = "many-to-many") %>%
    group_by(score_voice, onset_beat, pitch_score) %>% slice_min(abs(next_pitch - pitch_score), n = 1, with_ties = FALSE) %>% ungroup() %>%
    filter(is.finite(onset_sec), is.finite(offset_sec), is.finite(next_onset_sec)) %>%
    mutate(lift_sec = next_onset_sec - offset_sec, ioi_sec = next_onset_sec - onset_sec,
           artic_pct = 100 * (offset_sec - next_onset_sec) / ioi_sec, interval = next_pitch - pitch_score) %>%
    filter(ioi_sec > 0, abs(artic_pct) <= ARTICULATION_GAP_CUT_7E) %>%
    select(-end_beat, -key_on)
}

# --- Silence before / after a named point, beyond any written rest ----------
# before: the notes whose written end is the latest at or before the target
# (if a note is written to sound across the target, written rest = 0 and the
# notes ending exactly there are used); silence = target onset - their
# latest captured release - written rest x the local beat. If that beat is
# not measurable the silence is not computed.
# A long overlap is normally a key left down (a capture or playing slip) and is rejected (> 3 s). Not when every
# note held more than 3 s into the arrival is a common tone of the arriving chord: that is a tie played on purpose
# (KE, 17 Nov; 06's F5 through MI 121), so the overlap is kept as legato.
overlap_is_held_common_tone_7e <- function(rel, arr, notes_all, performer_, organ_, arrival_beat) {
  sc <- notes_all %>% filter(performer == performer_, organ == organ_, abs(onset_beat - arrival_beat) < 1e-6)
  long <- !is.na(rel$offset_sec) & rel$offset_sec > min(arr$onset_sec) + MAX_PLAUSIBLE_OVERLAP_SEC
  nrow(sc) > 0 && any(long) && all((rel$pitch_score[long] %% 12) %in% (sc$pitch_score %% 12))
}

silence_before_beyond_written_7e <- function(notes, notes_all, performer_, organ_, movement_, bar, beat_in_bar, median_beat_sec) {
  t <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  sc <- notes_all %>% filter(performer == performer_, organ == organ_) %>% distinct(onset_beat, duration_beat, pitch_score) %>%
    mutate(end = onset_beat + duration_beat)
  prior <- sc %>% filter(onset_beat < t - 1e-6, end <= t + 1e-6)
  if (nrow(prior) == 0) return(NA_real_)
  last_end <- max(prior$end)
  ending <- prior %>% filter(abs(end - last_end) < 1e-6)
  written_rest <- if (any(sc$onset_beat < t - 1e-6 & sc$end > t + 1e-6)) 0 else t - last_end
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  rel <- d %>% semi_join(ending, by = c("onset_beat", "pitch_score"))
  arr <- d %>% filter(near(onset_beat, t, tol = 1e-6))
  if (nrow(rel) == 0 || nrow(arr) == 0) return(NA_real_)
  s <- min(arr$onset_sec) - release_of_7e(rel$offset_sec) - written_rest * median_beat_sec
  # an overlap of more than 3 s (a key left down, e.g. 06's Emmanuel 121) or
  # a silence of more than 8 s (a capture gap) is not articulation
  if (is.na(s)) return(NA_real_)   # releases not observed (Chapter 3 rules)
  if (s > MAX_PLAUSIBLE_SILENCE_SEC) return(NA_real_)
  if (s < -MAX_PLAUSIBLE_OVERLAP_SEC && !overlap_is_held_common_tone_7e(rel, arr, notes_all, performer_, organ_, t)) return(NA_real_)
  s
}

# after: from the latest captured release of the notes STARTING at the named
# point to the next written onset (must be captured), minus the written rest
# between the latest written end of those notes and that onset.
silence_after_beyond_written_7e <- function(notes, notes_all, performer_, organ_, movement_, bar, beat_in_bar, median_beat_sec) {
  t <- bar_beat_to_onset_beat(movement_, bar, beat_in_bar)
  sc <- notes_all %>% filter(performer == performer_, organ == organ_) %>% distinct(onset_beat, duration_beat, pitch_score, onset_sec)
  here <- sc %>% filter(abs(onset_beat - t) < 1e-6)
  if (nrow(here) == 0) return(NA_real_)
  nxt <- min(sc$onset_beat[sc$onset_beat > t + 1e-6])
  if (!is.finite(nxt)) return(NA_real_)
  written_rest <- max(0, nxt - max(here$onset_beat + here$duration_beat))
  d <- notes %>% filter(performer == performer_, organ == organ_, movement == movement_)
  rel <- d %>% filter(near(onset_beat, t, tol = 1e-6))
  arr <- d %>% filter(near(onset_beat, nxt, tol = 1e-6))
  if (nrow(rel) == 0 || nrow(arr) == 0) return(NA_real_)
  s <- min(arr$onset_sec) - release_of_7e(rel$offset_sec) - written_rest * median_beat_sec
  if (is.na(s)) return(NA_real_)   # releases not observed (Chapter 3 rules)
  if (s > MAX_PLAUSIBLE_SILENCE_SEC) return(NA_real_)
  if (s < -MAX_PLAUSIBLE_OVERLAP_SEC && !overlap_is_held_common_tone_7e(rel, arr, notes_all, performer_, organ_, nxt)) return(NA_real_)
  s
}

# --- Onsets and spans at named score positions ------------------------------
# onset_at_7e: earliest captured onset at a score position (NA if none).
onset_at_7e <- function(notes, performer_, organ_, movement_, onset_beat_) {
  v <- notes$onset_sec[notes$performer == performer_ & notes$organ == organ_ & notes$movement == movement_ & abs(notes$onset_beat - onset_beat_) < 1e-6]
  if (length(v) == 0) NA_real_ else min(v)
}
# span_ratio_7e: time from one score position to another, divided by its
# written length in beats x the player's basic pace (median beat, step 1b).
# 1 = at basic pace; above 1 = more time.
span_ratio_7e <- function(notes, performer_, organ_, movement_, from_beat, to_beat, beat_sec) {
  a <- onset_at_7e(notes, performer_, organ_, movement_, from_beat)
  b <- onset_at_7e(notes, performer_, organ_, movement_, to_beat)
  if (is.na(a) || is.na(b) || !is.finite(beat_sec)) return(NA_real_)
  (b - a) / ((to_beat - from_beat) * beat_sec)
}
# pedal_lead_7e: pedal onset minus the earliest manual onset at the same score
# position (negative = pedal ahead), for every position with both, in a range.
pedal_lead_7e <- function(notes, vmap, performer_, organ_, movement_, beat_from, beat_to) {
  notes %>% filter(performer == performer_, organ == organ_, movement == movement_,
                   onset_beat >= beat_from - 1e-6, onset_beat <= beat_to + 1e-6) %>%
    inner_join(vmap, by = c("onset_beat", "pitch_score")) %>%
    mutate(is_pedal = score_voice == "Pedal") %>%
    group_by(onset_beat) %>%
    summarise(ped = if (any(is_pedal)) min(onset_sec[is_pedal]) else NA_real_,
              man = if (any(!is_pedal)) min(onset_sec[!is_pedal]) else NA_real_, .groups = "drop") %>%
    filter(!is.na(ped), !is.na(man)) %>% mutate(lead_sec = ped - man)
}

# --- Pedal against hands (KE, 16 Nov) ---------------------------------------
# For claims about pedal against hands, or about the hands' touch in general,
# the manual voices are one stream ('Hands'); the pedal stays separate. Line-
# specific claims (a named voice, chromatic line against repeated notes, a
# suspension into its resolution) keep the score's voices.
hands_vmap_7e <- function(vmap) {
  vmap %>% mutate(score_voice = if_else(score_voice == "Pedal", "Pedal", "Hands")) %>%
    distinct(onset_beat, pitch_score, .keep_all = TRUE)
}

# --- Minimum differences (chapter §6.2.3) ------------------------------------
# 20 ms (Hirsh, 1959) for asynchronies, gaps or overlaps between two notes, and silences.
# A comparison of two times in seconds counts only when the difference in the claimed direction is at least 20 ms.
# Differences in the claimed direction but under 20 ms are kept as notes (KE: 'capture any smaller ones').
# STEP7E_NO_MIN=1 removes only this 20 ms minimum.
MIN_SEC_7E <- if (Sys.getenv("STEP7E_NO_MIN") == "1") 0 else 0.02
# 2% for durations compared as ratios. TIME_RATIO_HI_7E is 1.02, TIME_RATIO_LO_7E is 0.98,
# and MIN_TIME_RATIO_7E is the 0.02 used as |ratio - 1|. STEP7E_NO_TIME_MIN=1 removes only this 2%.
# The literals are kept (not 1 + 0.02) so the default comparisons are the same numbers as before.
MIN_TIME_RATIO_7E <- if (Sys.getenv("STEP7E_NO_TIME_MIN") == "1") 0 else 0.02
TIME_RATIO_HI_7E <- if (Sys.getenv("STEP7E_NO_TIME_MIN") == "1") 1 else 1.02
TIME_RATIO_LO_7E <- if (Sys.getenv("STEP7E_NO_TIME_MIN") == "1") 1 else 0.98
# Local beat: median per-beat length of valid spans. A one-beat span is valid.
# A longer span is valid when every whole beat it skips has no note onset in
# the score (a minim, a tie): its per-beat length is its duration divided by
# span_beats. It is not valid when a skipped beat has a score onset that was
# dropped, by capture or by the same-beats rule. Start at the eight beats
# before the point. If fewer than three valid spans are there, widen backwards
# one beat at a time, up to sixteen. Fewer than three even then: not measurable
# (NA). No movement-median fallback. The window and fallback arguments of
# local_beat_7e are kept so older calls still run; they are not used.
MIN_LOCAL_BEAT_SPANS_7E <- 3L
LOCAL_BEAT_WINDOW_7E <- 8L
LOCAL_BEAT_WINDOW_MAX_7E <- 16L
.near_7e <- new.env(); .near_7e$n <- 0L
# gt_s(a, b): a larger than b by at least the minimum; lt_s(a, b): a smaller than b by at least the minimum.
gt_s <- function(a, b) { if (is.na(a) || is.na(b)) return(NA); d <- a - b; if (d > 0 && d < MIN_SEC_7E) .near_7e$n <- .near_7e$n + 1L; d >= MIN_SEC_7E && d > 0 }
lt_s <- function(a, b) gt_s(b, a)
# near_note_7e(): call inside add(); returns a note if any comparison since the last call was in the claimed
# direction but under 20 ms, and resets the counter.
near_note_7e <- function() { n <- .near_7e$n; .near_7e$n <- 0L
  if (n > 0) sprintf(" [Under 20 ms: %d comparison(s) went the claimed way by less than the minimum.]", n) else "" }

# --- Local tempo for a written duration (KE, 18 Dec) -------------------------
# Valid spans in the window before t, at their per-beat length. A longer span
# counts once, as duration / span_beats, and only when it skips no score onset.
# .lb_log collects the span count and window for the claim row that used them.
# .lb_log$who, when set, keeps only that player's calls (group readings test
# every player, and the row records the claimant).
.lb_log <- new.env(parent = emptyenv())
.lb_log$hits <- list()
.lb_log$who <- NULL

lb_log_add_7e <- function(performer_, organ_, label, n, w) {
  if (!is.null(.lb_log$who) && !identical(as.character(performer_), as.character(.lb_log$who))) return(invisible(NULL))
  if (length(n) != 1L || length(w) != 1L || is.na(n) || is.na(w)) return(invisible(NULL))
  .lb_log$hits[[length(.lb_log$hits) + 1L]] <- list(
    organ = as.character(organ_), label = as.character(label), n = as.integer(n), w = as.integer(w))
  invisible(NULL)
}

lb_log_take_7e <- function() {
  hits <- .lb_log$hits
  .lb_log$hits <- list()
  empty <- list(local_beat_n_spans = NA_character_, local_beat_window = NA_character_)
  if (!length(hits)) return(empty)
  key <- vapply(hits, function(h) paste(h$organ, h$label), character(1))
  hits <- hits[!duplicated(key)]
  list(
    local_beat_n_spans = paste(vapply(hits, function(h) sprintf("%s %s: %d", h$organ, h$label, h$n), character(1)), collapse = "; "),
    local_beat_window = paste(vapply(hits, function(h) sprintf("%s %s: %d", h$organ, h$label, h$w), character(1)), collapse = "; "))
}

# Whole-beat score onsets for one movement, including beats no performance
# captured. A skipped beat is one of these. Loaded once.
.score_beats_7e <- new.env(parent = emptyenv())
score_whole_beats_7e <- function(movement) {
  movement <- as.character(movement)[1]
  if (exists(movement, envir = .score_beats_7e, inherits = FALSE))
    return(get(movement, envir = .score_beats_7e))
  if (!exists("raw", envir = .score_beats_7e, inherits = FALSE)) {
    root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
    raw <- readr::read_csv(file.path(root, "input", "notes.csv"),
      col_select = c("piece", "take", "onset_beat"), show_col_types = FALSE)
    raw <- raw[raw$take == "take1" & is.finite(raw$onset_beat), c("piece", "onset_beat")]
    piece_to_mv <- c("542a" = "542a", "542b" = "542b", "MendelssohnI" = "MI", "MendelssohnIV" = "MIV")
    raw$movement <- unname(piece_to_mv[raw$piece])
    .score_beats_7e$raw <- raw
  }
  raw <- .score_beats_7e$raw
  off <- bar_offset_7e(movement)
  beats <- raw$onset_beat[raw$movement == movement]
  whole <- beats[abs((beats + off) %% 1) < 1e-4 | abs((beats + off) %% 1 - 1) < 1e-4]
  whole <- sort(unique(round(whole + off) - off))
  assign(movement, whole, envir = .score_beats_7e)
  whole
}

# TRUE when a whole beat strictly inside the span has a score onset.
span_skips_score_onset_7e <- function(onset, span_beats, score, off) {
  end <- onset + off + span_beats
  start <- onset + off
  lo <- floor(start + 1e-6) + 1
  hi <- floor(end - 1e-6)
  if (hi < lo || !length(score)) return(FALSE)
  skipped <- seq.int(lo, hi) - off
  i <- findInterval(skipped, score)
  any(i > 0 & abs(score[i] - skipped) < 1e-4)
}

local_beat_detail_7e <- function(bl, performer_, organ_, t) {
  span <- if ("span_beats" %in% names(bl)) bl$span_beats else if ("duration_beats" %in% names(bl)) bl$duration_beats else stop("local beat needs span_beats or duration_beats", call. = FALSE)
  if (!"movement" %in% names(bl)) stop("local beat needs the movement, to know the score's onsets", call. = FALSE)
  mv <- unique(as.character(bl$movement))
  mv <- mv[!is.na(mv)]
  if (length(mv) != 1L) stop("local beat needs one movement", call. = FALSE)
  keep_row <- bl$performer == performer_ & bl$organ == organ_ &
    is.finite(span) & span >= 1 - 1e-6 &
    is.finite(bl$beat_length_sec) & bl$beat_length_sec > 0 &
    bl$onset_beat < t - 1e-6
  score <- score_whole_beats_7e(mv)
  off <- bar_offset_7e(mv)
  onsets <- bl$onset_beat[keep_row]
  spans <- span[keep_row]
  per <- bl$beat_length_sec[keep_row] / spans
  valid <- !vapply(seq_along(onsets), function(i) span_skips_score_onset_7e(onsets[i], spans[i], score, off), logical(1))
  onsets <- onsets[valid]
  per <- per[valid]
  n_found <- 0L
  w_used <- LOCAL_BEAT_WINDOW_MAX_7E
  sec <- NA_real_
  for (w in seq.int(LOCAL_BEAT_WINDOW_7E, LOCAL_BEAT_WINDOW_MAX_7E)) {
    keep <- onsets >= t - w - 1e-6
    n_found <- sum(keep)
    w_used <- w
    if (n_found >= MIN_LOCAL_BEAT_SPANS_7E) {
      sec <- stats::median(per[keep])
      break
    }
  }
  list(local_beat_sec = sec, local_beat_n_spans = as.integer(n_found), local_beat_window = as.integer(w_used))
}

local_beat_7e <- function(bl, performer_, organ_, t, window = LOCAL_BEAT_WINDOW_7E, fallback = NA_real_) {
  local_beat_detail_7e(bl, performer_, organ_, t)$local_beat_sec
}
