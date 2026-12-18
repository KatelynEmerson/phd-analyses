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
library(tidyverse)

# Note-level articulation feature table for regression.
#
# One row per score-aligned note in a performance (from input/notes.csv).
# Score alignment follows the usual bar_offset / beat_number / bar_position
# convention. Articulation outcomes are this note's performed duration versus
# the next same-division onset (not the polyphonic first-onset / last-offset
# collapse used in overlap CSVs).
#
# Articulation DV `gap_pct_of_ioi` is overlap as % of IOI despite the name:
# 100 * (offset_sec - next_onset_sec) / IOI. Positive = over-legato,
# 0 = join, negative = gap. Do not flip it to match the word "gap".
#
# IOI (note inter-onset; never labelled Tempo): raw `note_relative_tempo` is
# still sec/beat / performance median (>1 = slower). The default *signed* IOI DV
# is `log_note_relative_tempo` = -log(that ratio): 0 = in time, >0 faster
# (shorter IOI), <0 slower (longer IOI). IBI / beat-span columns are separate.
#
# Meter groupings (1+3 duple, 1+4 edge, 2+4, 2+3) are named hypotheses, not an
# assumed strong-beat truth. Primary meter remains Beat 1–4.
#
# Chord asynchrony (onset and offset, ≥2 distinct pitches): start flag
# (lowest_first / highest_first / interior / near_synchronous) and time-tolerant
# order (low_to_high / high_to_low / mixed). Inversions closer than
# max(5 ms, 10% of chord spread) are ignored.
#
# Source from project root; the interpretation builder calls this directly.

source("tools/performer_demographics.R")
source("metrical_hierarchy/IBI/_shape_template_helpers.R")

note_articulation_beats_per_bar <- 4

# Default corpus (MII/MIII stay in notes.csv but out of this table).
note_articulation_corpus_pieces <- c("542a", "542b", "MendelssohnI", "MendelssohnIV")

note_articulation_piece_label <- function(piece) {
  case_when(
    piece == "MendelssohnI" ~ "MI",
    piece == "MendelssohnII" ~ "MII",
    piece == "MendelssohnIII" ~ "MIII",
    piece == "MendelssohnIV" ~ "MIV",
    TRUE ~ as.character(piece)
  )
}

note_articulation_bar_offset <- function(piece) {
  if_else(piece == "542b", 1.5, 0)
}

# Round notated durations onto a semiquaver grid for pattern strings / labels.
# 542a 64th / dotted-16th MIDI ticks can sit slightly off that grid;
# demisemiquavers are stored as 0.125.
note_articulation_duration_grid <- function(duration_beat) {
  ifelse(is.finite(duration_beat), round(duration_beat * 16) / 16, NA_real_)
}

note_articulation_duration_label <- function(duration_grid) {
  case_when(
    !is.finite(duration_grid) ~ NA_character_,
    near(duration_grid, 0.0625) ~ "hemidemisemiquaver",
    near(duration_grid, 0.125) ~ "demisemiquaver",
    near(duration_grid, 0.1875) ~ "dotted_demisemiquaver",
    near(duration_grid, 0.25) ~ "semiquaver",
    near(duration_grid, 0.375) ~ "dotted_semiquaver",
    near(duration_grid, 0.5) ~ "quaver",
    near(duration_grid, 0.75) ~ "dotted_quaver",
    near(duration_grid, 1) ~ "crotchet",
    near(duration_grid, 1.5) ~ "dotted_crotchet",
    near(duration_grid, 2) ~ "minim",
    near(duration_grid, 3) ~ "dotted_minim",
    near(duration_grid, 4) ~ "semibreve",
    # nsmall = 4 is the sixteenth-note grid. Without it, format() picks
    # the decimal width from the whole vector, so one piece at a time
    # does not match the four-piece labels.
    TRUE ~ paste0(
      "grid_",
      format(duration_grid, scientific = FALSE, trim = TRUE, nsmall = 4)
    )
  )
}

format_rhythm_token <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, nsmall = 0)
}

add_note_metrical_columns <- function(data, beat_col, prefix) {
  beat_values <- rlang::enquo(beat_col)
  beats_per_bar <- note_articulation_beats_per_bar

  data %>%
    mutate(
      .beat_aligned = !!beat_values + bar_offset,
      "{prefix}_bar_number" := floor(.beat_aligned / beats_per_bar) + 1,
      "{prefix}_beat_number" := .beat_aligned %% beats_per_bar + 1,
      "{prefix}_bar_position" := .beat_aligned / beats_per_bar + 1,
      "{prefix}_metrical_beat" := floor(.data[[paste0(prefix, "_beat_number")]]),
      "{prefix}_position_in_beat" :=
        .data[[paste0(prefix, "_beat_number")]] -
        .data[[paste0(prefix, "_metrical_beat")]],
      "{prefix}_is_on_beat" := near(.data[[paste0(prefix, "_position_in_beat")]], 0),
      "{prefix}_is_downbeat" :=
        .data[[paste0(prefix, "_is_on_beat")]] &
        .data[[paste0(prefix, "_metrical_beat")]] == 1,
      "{prefix}_is_beat_1_or_3" :=
        .data[[paste0(prefix, "_is_on_beat")]] &
        .data[[paste0(prefix, "_metrical_beat")]] %in% c(1, 3),
      "{prefix}_is_beat_1_or_4" :=
        .data[[paste0(prefix, "_is_on_beat")]] &
        .data[[paste0(prefix, "_metrical_beat")]] %in% c(1, 4),
      "{prefix}_is_beat_2_or_4" :=
        .data[[paste0(prefix, "_is_on_beat")]] &
        .data[[paste0(prefix, "_metrical_beat")]] %in% c(2, 4),
      "{prefix}_is_beat_2_or_3" :=
        .data[[paste0(prefix, "_is_on_beat")]] &
        .data[[paste0(prefix, "_metrical_beat")]] %in% c(2, 3),
      # Alias: 1+3 duple hypothesis (not assumed to be the true strong pattern).
      "{prefix}_is_strong_beat" := .data[[paste0(prefix, "_is_beat_1_or_3")]]
    ) %>%
    select(-.beat_aligned)
}

# Score-time distance to the next (or current, if already there) whole Beat k.
beats_to_next_metrical_beat <- function(onset_beat, bar_offset, k) {
  aligned <- onset_beat + bar_offset
  pos <- aligned %% note_articulation_beats_per_bar
  target <- k - 1
  delta <- (target - pos) %% note_articulation_beats_per_bar
  if_else(near(delta, 0) | near(delta, note_articulation_beats_per_bar), 0, delta)
}

note_span_crosses_beat <- function(onset_beat, offset_beat, bar_offset, k) {
  to_onset <- beats_to_next_metrical_beat(onset_beat, bar_offset, k)
  landmark <- onset_beat + to_onset
  to_onset > 1e-9 & landmark <= offset_beat + 1e-9
}

finite_max <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) {
    return(NA_real_)
  }
  max(x)
}

# Time-tolerant chord direction. Pairwise inversions closer than tau are ignored
# (tau = max(5 ms, 10% of chord spread)) so a slightly late inner finger does
# not veto an otherwise ordered roll.
asynchrony_pair_tau_sec <- function(spread_sec, tau_floor = 0.005, tau_frac = 0.10) {
  pmax(tau_floor, tau_frac * spread_sec)
}

asynchrony_tolerant_monotone <- function(
  pitch,
  time,
  tau,
  decreasing = FALSE
) {
  n <- length(pitch)
  if (n < 2) {
    return(FALSE)
  }
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      if (time[j] - time[i] > tau) {
        if (!decreasing && pitch[j] < pitch[i]) {
          return(FALSE)
        }
        if (decreasing && pitch[j] > pitch[i]) {
          return(FALSE)
        }
      } else if (time[i] - time[j] > tau) {
        if (!decreasing && pitch[i] < pitch[j]) {
          return(FALSE)
        }
        if (decreasing && pitch[i] > pitch[j]) {
          return(FALSE)
        }
      }
    }
  }
  TRUE
}

summarise_chord_asynchrony <- function(notes, beat_col, time_col) {
  beat_nm <- rlang::as_name(rlang::enquo(beat_col))
  time_nm <- rlang::as_name(rlang::enquo(time_col))

  members <-
    notes %>%
    filter(is.finite(.data[[time_nm]]), is.finite(pitch_score)) %>%
    group_by(performance, .data[[beat_nm]], pitch_score) %>%
    summarise(event_time = mean(.data[[time_nm]]), .groups = "drop")

  names(members)[names(members) == beat_nm] <- "event_beat"

  chords <-
    members %>%
    group_by(performance, event_beat) %>%
    filter(n() >= 2) %>%
    summarise(
      asynchrony_n_pitches = n(),
      asynchrony_spread_sec = max(event_time) - min(event_time),
      first_time = min(event_time),
      lowest = min(pitch_score),
      highest = max(pitch_score),
      time_lowest = event_time[which.min(pitch_score)][1],
      time_highest = event_time[which.max(pitch_score)][1],
      pitches = list(pitch_score),
      times = list(event_time),
      .groups = "drop"
    ) %>%
    mutate(
      tau = asynchrony_pair_tau_sec(asynchrony_spread_sec),
      asynchrony_start = case_when(
        asynchrony_spread_sec <= 0.005 ~ "near_synchronous",
        time_lowest <= first_time + tau & time_highest <= first_time + tau ~
          "near_synchronous",
        time_lowest <= first_time + tau ~ "lowest_first",
        time_highest <= first_time + tau ~ "highest_first",
        TRUE ~ "interior"
      )
    )

  two <-
    chords %>%
    filter(asynchrony_n_pitches == 2) %>%
    mutate(
      asynchrony_order = case_when(
        asynchrony_spread_sec <= 0.005 ~ "mixed",
        time_highest - time_lowest > tau ~ "low_to_high",
        time_lowest - time_highest > tau ~ "high_to_low",
        TRUE ~ "mixed"
      )
    )

  many <-
    chords %>%
    filter(asynchrony_n_pitches >= 3) %>%
    mutate(
      mono_up = pmap_lgl(
        list(pitches, times, tau),
        function(p, t, tau) asynchrony_tolerant_monotone(p, t, tau, FALSE)
      ),
      mono_down = pmap_lgl(
        list(pitches, times, tau),
        function(p, t, tau) asynchrony_tolerant_monotone(p, t, tau, TRUE)
      ),
      asynchrony_order = case_when(
        asynchrony_spread_sec <= 0.005 ~ "mixed",
        mono_up & !mono_down ~ "low_to_high",
        mono_down & !mono_up ~ "high_to_low",
        TRUE ~ "mixed"
      )
    )

  bind_rows(two, many) %>%
    transmute(
      performance,
      !!beat_nm := event_beat,
      asynchrony_n_pitches,
      asynchrony_spread_sec,
      asynchrony_start,
      asynchrony_order
    )
}

# Release not observed (agreed 2026-11-16): notes whose captured release is not
# that note's own release (the key ran on into a same-pitch note, the Queens'
# Swell 68-71 cluster, or the pitch was re-struck before the written end, as in
# trills). A blip-linked note keeps its onset and, where
# input/df_blip_release_merges.csv names one, takes its release from that
# longer press. Flags come from tools/build_release_unobserved_flags.py, which
# also reads organ_alignment's ppart.csv. Flagged notes keep their onset, IOI
# and row, but their offset is left out of offset asynchrony and articulation.
# Each derived CSV has a sidecar, <csv>.notes_sha256, naming the notes.csv it
# was built from. Compare that hash with the current notes file. File times
# are not used: a clone or a download sets them independently of the bytes.
notes_file_sha256 <- function(path) {
  line <- system(paste("shasum -a 256", shQuote(path)), intern = TRUE)
  if (!is.null(attr(line, "status")) && attr(line, "status") != 0) {
    stop("shasum failed for ", path, call. = FALSE)
  }
  strsplit(line, " ", fixed = TRUE)[[1]][1]
}

assert_notes_hash <- function(csv_path, notes_path, rerun) {
  if (!file.exists(notes_path)) {
    return(invisible(NULL))
  }
  side <- paste0(csv_path, ".notes_sha256")
  if (!file.exists(side)) {
    stop(side, " is missing. Rerun ", rerun, ".", call. = FALSE)
  }
  line <- readLines(side, n = 1, warn = FALSE)
  got <- sub("^notes_sha256:\\s*", "", line)
  current <- notes_file_sha256(notes_path)
  if (!nzchar(got) || !identical(got, current)) {
    stop(
      csv_path, " was not built from ", notes_path, ". Rerun ", rerun, ".",
      call. = FALSE
    )
  }
  invisible(got)
}

read_release_unobserved_flags <- function(
  flags_path = "input/df_release_unobserved_flags.csv",
  notes_path = "input/notes.csv",
  blip_merges_path = "input/df_blip_release_merges.csv"
) {
  if (!file.exists(flags_path)) {
    stop(
      flags_path, " is missing. Run `python3 tools/build_release_unobserved_flags.py` ",
      "from the repo root first (release-not-observed rule, 2026-11-16).",
      call. = FALSE
    )
  }
  if (!file.exists(blip_merges_path)) {
    stop(
      blip_merges_path, " is missing. Run `python3 tools/build_blip_release_merges.py` ",
      "from the repo root first.",
      call. = FALSE
    )
  }
  assert_notes_hash(
    flags_path,
    notes_path,
    "`python3 tools/build_release_unobserved_flags.py`"
  )
  assert_notes_hash(
    blip_merges_path,
    notes_path,
    "`python3 tools/build_blip_release_merges.py`, then `python3 tools/build_release_unobserved_flags.py`"
  )
  read_csv(flags_path, col_types = cols(.default = col_character())) %>%
    select(performance, partid, ppartid, release_unobserved_reason) %>%
    distinct(performance, partid, ppartid, .keep_all = TRUE)
}

read_blip_release_merges <- function(
  merges_path = "input/df_blip_release_merges.csv",
  notes_path = "input/notes.csv"
) {
  if (!file.exists(merges_path)) {
    stop(
      merges_path, " is missing. Run `python3 tools/build_blip_release_merges.py` ",
      "from the repo root first.",
      call. = FALSE
    )
  }
  assert_notes_hash(
    merges_path,
    notes_path,
    "`python3 tools/build_blip_release_merges.py`"
  )
  merges <- read_csv(merges_path, col_types = cols(.default = col_character())) %>%
    transmute(
      performance,
      partid,
      ppartid = blip_ppartid,
      blip_onset_sec = as.numeric(blip_onset_sec),
      new_duration_sec = as.numeric(new_duration_sec)
    )
  if (anyDuplicated(merges[c("performance", "partid", "ppartid")])) {
    stop(merges_path, " has more than one merge for a score note.", call. = FALSE)
  }
  merges
}

apply_blip_release_merges <- function(df, merges) {
  n_before <- nrow(df)
  df <- df %>%
    mutate(
      performance = as.character(performance),
      partid = as.character(partid),
      ppartid = as.character(ppartid)
    ) %>%
    left_join(merges, by = c("performance", "partid", "ppartid"))
  if (nrow(df) != n_before) {
    stop("Blip-release merges matched a score note more than once.", call. = FALSE)
  }
  bad <- df %>%
    filter(!is.na(new_duration_sec), abs(onset_sec - blip_onset_sec) > 1e-4)
  if (nrow(bad) > 0) {
    stop(
      "Blip-release merge onset does not match notes.csv for ",
      nrow(bad), " notes.",
      call. = FALSE
    )
  }
  # The onset stays the blip. Only the release (and the duration it implies) changes.
  df %>%
    mutate(duration_sec = if_else(is.na(new_duration_sec), duration_sec, new_duration_sec)) %>%
    select(-blip_onset_sec, -new_duration_sec)
}

build_note_articulation_features <- function(
  notes_path = "input/notes.csv",
  organs = c("E", "Q"),
  takes = "take1",
  pieces = note_articulation_corpus_pieces,
  release_flags_path = "input/df_release_unobserved_flags.csv",
  blip_merges_path = "input/df_blip_release_merges.csv",
  mag_threshold = NULL,
  return_prev_bar_profiles = FALSE
) {
  release_flags <- read_release_unobserved_flags(
    release_flags_path, notes_path, blip_merges_path
  )
  blip_merges <- read_blip_release_merges(blip_merges_path, notes_path)

  df_raw <-
    read_csv(notes_path, show_col_types = FALSE) %>%
    filter(organ %in% organs) %>%
    filter(if (is.null(takes)) TRUE else take %in% takes) %>%
    filter(if (is.null(pieces)) TRUE else piece %in% pieces) %>%
    apply_blip_release_merges(blip_merges) %>%
    mutate(
      piece_label = note_articulation_piece_label(piece),
      composer = if_else(
        str_starts(piece, "Mendelssohn"),
        "Mendelssohn",
        "Bach"
      ),
      bar_offset = note_articulation_bar_offset(piece),
      offset_beat = onset_beat + duration_beat,
      offset_sec = onset_sec + duration_sec,
      is_matched = is.finite(onset_sec) & is.finite(duration_sec),
      pitch_class = pitch_score %% 12,
      pitch_octave = floor(pitch_score / 12) - 1,
      is_pitch_mismatch =
        is.finite(pitch_score) &
          is.finite(pitch_performance) &
          pitch_score != pitch_performance,
      # Q: track 0 = pedal. E labels captured notes 0 and is not pedal-only.
      is_pedal = organ == "Q" & track == 0,
      track_group = if_else(is.na(track), -99, as.numeric(track)),
      duration_grid = note_articulation_duration_grid(duration_beat),
      duration_label = note_articulation_duration_label(duration_grid),
      containing_beat_start = floor(onset_beat + bar_offset) - bar_offset,
      containing_beat_end = containing_beat_start + 1,
      onset_beat_key = round(onset_beat, 8),
      offset_beat_key = round(offset_beat, 8)
    ) %>%
    add_note_metrical_columns(onset_beat, "onset") %>%
    add_note_metrical_columns(offset_beat, "offset")

  n_before_flags <- nrow(df_raw)
  df_raw <-
    df_raw %>%
    left_join(
      release_flags,
      by = c("performance", "partid", "ppartid"),
      relationship = "many-to-one"
    ) %>%
    mutate(release_observed = is_matched & is.na(release_unobserved_reason))
  stopifnot(nrow(df_raw) == n_before_flags)

  df_onset_asynchrony <-
    summarise_chord_asynchrony(df_raw, onset_beat, onset_sec) %>%
    rename(
      onset_asynchrony_n_pitches = asynchrony_n_pitches,
      onset_asynchrony_spread_sec = asynchrony_spread_sec,
      onset_asynchrony_start = asynchrony_start,
      onset_asynchrony_order = asynchrony_order
    )

  df_offset_asynchrony <-
    summarise_chord_asynchrony(
      df_raw %>% mutate(offset_sec = if_else(release_observed, offset_sec, NA_real_)),
      offset_beat,
      offset_sec
    ) %>%
    rename(
      offset_asynchrony_n_pitches = asynchrony_n_pitches,
      offset_asynchrony_spread_sec = asynchrony_spread_sec,
      offset_asynchrony_start = asynchrony_start,
      offset_asynchrony_order = asynchrony_order
    )

  df_perf_tempo <-
    df_raw %>%
    filter(near((onset_beat + bar_offset) %% 1, 0), is.finite(onset_sec)) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      beat_delta = onset_beat - lag(onset_beat),
      sec_delta = first_onset_sec - lag(first_onset_sec),
      sec_per_beat_observed = sec_delta / beat_delta
    ) %>%
    summarise(
      performance_sec_per_beat = median(
        sec_per_beat_observed[
          is.finite(sec_per_beat_observed) &
            sec_per_beat_observed > 0 &
            near(beat_delta, 1)
        ],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    filter(is.finite(performance_sec_per_beat), performance_sec_per_beat > 0)

  # First-played onset at each whole-beat score time (IBI grid).
  df_whole_beat_onsets <-
    df_raw %>%
    filter(near((onset_beat + bar_offset) %% 1, 0), is.finite(onset_sec)) %>%
    group_by(performance, onset_beat, bar_offset) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      containing_beat_start_key = round(onset_beat, 8),
      bar_number = floor((onset_beat + bar_offset) / note_articulation_beats_per_bar) + 1,
      half_bar_index = floor((onset_beat + bar_offset) / 2),
      span_metrical_beat = floor((onset_beat + bar_offset) %% note_articulation_beats_per_bar) + 1
    )

  df_beat_spans <-
    df_whole_beat_onsets %>%
    arrange(performance, onset_beat) %>%
    group_by(performance) %>%
    mutate(
      next_whole_onset_beat = lead(onset_beat),
      next_whole_onset_sec = lead(first_onset_sec),
      beat_delta = next_whole_onset_beat - onset_beat,
      beat_span_duration_sec = next_whole_onset_sec - first_onset_sec
    ) %>%
    ungroup() %>%
    filter(
      near(beat_delta, 1),
      is.finite(beat_span_duration_sec),
      beat_span_duration_sec > 0
    ) %>%
    arrange(performance, onset_beat) %>%
    group_by(performance) %>%
    mutate(
      prev_beat_span_duration_sec = lag(beat_span_duration_sec),
      next_beat_span_duration_sec = lead(beat_span_duration_sec)
    ) %>%
    ungroup() %>%
    transmute(
      performance,
      containing_beat_start_key,
      span_metrical_beat,
      span_bar_number = bar_number,
      beat_start_sec = first_onset_sec,
      beat_span_duration_sec,
      beat_span_bpm = 60 / beat_span_duration_sec,
      prev_beat_span_duration_sec,
      prev_beat_span_bpm = 60 / prev_beat_span_duration_sec,
      next_beat_span_duration_sec,
      next_beat_span_bpm = 60 / next_beat_span_duration_sec,
      next_whole_onset_sec
    )

  df_half_bar_spans <-
    df_whole_beat_onsets %>%
    arrange(performance, half_bar_index, onset_beat) %>%
    group_by(performance, half_bar_index) %>%
    summarise(
      half_bar_start_beat = min(onset_beat),
      half_bar_start_sec = first_onset_sec[which.min(onset_beat)],
      .groups = "drop"
    ) %>%
    arrange(performance, half_bar_index) %>%
    group_by(performance) %>%
    mutate(
      next_half_bar_start_beat = lead(half_bar_start_beat),
      next_half_bar_start_sec = lead(half_bar_start_sec),
      half_bar_delta_beats = next_half_bar_start_beat - half_bar_start_beat,
      half_bar_span_duration_sec = next_half_bar_start_sec - half_bar_start_sec
    ) %>%
    ungroup() %>%
    filter(
      near(half_bar_delta_beats, 2),
      is.finite(half_bar_span_duration_sec),
      half_bar_span_duration_sec > 0
    ) %>%
    group_by(performance) %>%
    mutate(
      prev_half_bar_span_duration_sec = lag(half_bar_span_duration_sec)
    ) %>%
    ungroup() %>%
    transmute(
      performance,
      half_bar_index,
      half_bar_span_duration_sec,
      half_bar_span_bpm = 120 / half_bar_span_duration_sec,
      prev_half_bar_span_duration_sec
    )

  df_bar_spans <-
    df_whole_beat_onsets %>%
    arrange(performance, bar_number, onset_beat) %>%
    group_by(performance, bar_number) %>%
    summarise(
      bar_start_beat = min(onset_beat),
      bar_start_sec = first_onset_sec[which.min(onset_beat)],
      .groups = "drop"
    ) %>%
    arrange(performance, bar_number) %>%
    group_by(performance) %>%
    mutate(
      next_bar_start_beat = lead(bar_start_beat),
      next_bar_start_sec = lead(bar_start_sec),
      bar_delta_beats = next_bar_start_beat - bar_start_beat,
      bar_span_duration_sec = next_bar_start_sec - bar_start_sec
    ) %>%
    ungroup() %>%
    filter(
      is.finite(bar_span_duration_sec),
      bar_span_duration_sec > 0,
      bar_delta_beats > 0
    ) %>%
    transmute(
      performance,
      bar_number,
      bar_span_beats = bar_delta_beats,
      bar_span_duration_sec,
      bar_span_sec_per_beat = bar_span_duration_sec / bar_delta_beats,
      bar_span_bpm = 60 / bar_span_sec_per_beat
    )

  df_prev_bar_timing <-
    df_beat_spans %>%
    filter(span_metrical_beat %in% 1:4) %>%
    select(
      performance, span_bar_number, span_metrical_beat, beat_span_bpm
    ) %>%
    distinct(performance, span_bar_number, span_metrical_beat, .keep_all = TRUE) %>%
    pivot_wider(
      names_from = span_metrical_beat,
      names_prefix = "bar_beat_",
      values_from = beat_span_bpm
    ) %>%
    filter(
      is.finite(bar_beat_1),
      is.finite(bar_beat_2),
      is.finite(bar_beat_3),
      is.finite(bar_beat_4)
    ) %>%
    mutate(
      bar_mean_bpm = (bar_beat_1 + bar_beat_2 + bar_beat_3 + bar_beat_4) / 4,
      rel_1 = bar_beat_1 - bar_mean_bpm,
      rel_2 = bar_beat_2 - bar_mean_bpm,
      rel_3 = bar_beat_3 - bar_mean_bpm,
      rel_4 = bar_beat_4 - bar_mean_bpm
    )

  # Same rows, in this order, as the matrix passed to assign below.
  # The interpretation build fits choose_mag_threshold() once on the
  # four-piece profiles, then passes that value back in per piece.
  # NULL keeps the old behaviour: fit on the rows of this call.
  if (isTRUE(return_prev_bar_profiles)) {
    return(df_prev_bar_timing)
  }

  prev_bar_shape <- if (nrow(df_prev_bar_timing) > 0) {
    assign_ibi_shape_templates(
      as.matrix(df_prev_bar_timing[, c("rel_1", "rel_2", "rel_3", "rel_4")]),
      mag_threshold = mag_threshold
    )
  } else {
    NULL
  }

  prev_bar_shape_id <- if (!is.null(prev_bar_shape) && nrow(df_prev_bar_timing) > 0) {
    as.character(prev_bar_shape$shape_id)
  } else {
    rep(NA_character_, nrow(df_prev_bar_timing))
  }

  df_prev_bar_timing <-
    df_prev_bar_timing %>%
    mutate(bar_shape_id = prev_bar_shape_id) %>%
    transmute(
      performance,
      onset_bar_number = span_bar_number + 1,
      prev_bar_beat_1_bpm = bar_beat_1,
      prev_bar_beat_2_bpm = bar_beat_2,
      prev_bar_beat_3_bpm = bar_beat_3,
      prev_bar_beat_4_bpm = bar_beat_4,
      prev_bar_duple_contrast =
        ((bar_beat_1 + bar_beat_3) / 2) - ((bar_beat_2 + bar_beat_4) / 2),
      prev_bar_edge_contrast =
        ((bar_beat_1 + bar_beat_4) / 2) - ((bar_beat_2 + bar_beat_3) / 2),
      prev_bar_shape_id = bar_shape_id
    )

  df_onset_groups <-
    df_raw %>%
    group_by(
      performance, performer, organ, take, piece, track_group, onset_beat
    ) %>%
    summarise(
      n_notes_at_track_onset = n(),
      mean_duration_beat_at_onset = mean(duration_beat, na.rm = TRUE),
      mean_pitch_at_onset = mean(pitch_score, na.rm = TRUE),
      first_onset_sec_at_track = suppressWarnings(min(onset_sec, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    mutate(
      first_onset_sec_at_track = if_else(
        is.finite(first_onset_sec_at_track),
        first_onset_sec_at_track,
        NA_real_
      )
    ) %>%
    arrange(performance, track_group, onset_beat) %>%
    group_by(performance, track_group) %>%
    mutate(
      prev_onset_beat = lag(onset_beat),
      next_onset_beat = lead(onset_beat),
      prev_duration_beat = lag(mean_duration_beat_at_onset),
      next_duration_beat = lead(mean_duration_beat_at_onset),
      prev_n_notes_at_onset = lag(n_notes_at_track_onset),
      next_n_notes_at_onset = lead(n_notes_at_track_onset),
      prev_mean_pitch = lag(mean_pitch_at_onset),
      next_mean_pitch = lead(mean_pitch_at_onset),
      prev_onset_sec = lag(first_onset_sec_at_track),
      next_onset_sec = lead(first_onset_sec_at_track),
      onset_group_ioi_sec = next_onset_sec - first_onset_sec_at_track,
      onset_group_delta_beats = next_onset_beat - onset_beat,
      prev_onset_group_ioi_sec = first_onset_sec_at_track - prev_onset_sec,
      prev_onset_group_delta_beats = onset_beat - prev_onset_beat
    ) %>%
    ungroup() %>%
    select(
      performance, track_group, onset_beat,
      n_notes_at_track_onset,
      prev_onset_beat, next_onset_beat,
      prev_duration_beat, next_duration_beat,
      prev_n_notes_at_onset, next_n_notes_at_onset,
      prev_mean_pitch, next_mean_pitch,
      prev_onset_sec, next_onset_sec,
      onset_group_ioi_sec, onset_group_delta_beats,
      prev_onset_group_ioi_sec, prev_onset_group_delta_beats
    )

  df_successor_any <-
    df_raw %>%
    distinct(performance, onset_beat_key) %>%
    transmute(performance, offset_beat_key = onset_beat_key, has_successor_at_offset = TRUE)

  df_successor_track <-
    df_raw %>%
    distinct(performance, track_group, onset_beat_key) %>%
    transmute(
      performance,
      track_group,
      offset_beat_key = onset_beat_key,
      has_same_track_successor_at_offset = TRUE
    )

  df_beat_texture_track <-
    df_raw %>%
    arrange(performance, track_group, containing_beat_start, onset_beat, pitch_score, partid) %>%
    group_by(performance, track_group, containing_beat_start) %>%
    summarise(
      n_notes_in_beat_track = n(),
      n_onset_times_in_beat_track = n_distinct(onset_beat),
      n_semiquavers_in_beat_track = sum(near(duration_grid, 0.25), na.rm = TRUE),
      n_quavers_in_beat_track = sum(near(duration_grid, 0.5), na.rm = TRUE),
      n_crotchets_in_beat_track = sum(near(duration_grid, 1), na.rm = TRUE),
      shortest_duration_in_beat_track = min(duration_beat, na.rm = TRUE),
      mean_duration_in_beat_track = mean(duration_beat, na.rm = TRUE),
      rhythm_pattern = paste(format_rhythm_token(duration_grid), collapse = "+"),
      onset_times_in_beat = paste(
        format_rhythm_token(sort(unique(round(onset_beat - containing_beat_start, 6)))),
        collapse = "+"
      ),
      .groups = "drop"
    )

  df_beat_texture_all <-
    df_raw %>%
    arrange(performance, containing_beat_start, onset_beat, pitch_score, partid) %>%
    group_by(performance, containing_beat_start) %>%
    summarise(
      n_notes_in_beat = n(),
      n_onset_times_in_beat = n_distinct(onset_beat),
      n_semiquavers_in_beat = sum(near(duration_grid, 0.25), na.rm = TRUE),
      n_quavers_in_beat = sum(near(duration_grid, 0.5), na.rm = TRUE),
      shortest_duration_in_beat = min(duration_beat, na.rm = TRUE),
      rhythm_pattern_all = paste(format_rhythm_token(duration_grid), collapse = "+"),
      .groups = "drop"
    )

  df_beat_rank <-
    df_raw %>%
    distinct(performance, track_group, containing_beat_start, onset_beat) %>%
    arrange(performance, track_group, containing_beat_start, onset_beat) %>%
    group_by(performance, track_group, containing_beat_start) %>%
    mutate(
      onset_rank_in_beat = row_number(),
      n_onset_ranks_in_beat = n(),
      position_in_beat_role = case_when(
        n_onset_ranks_in_beat == 1L ~ "single",
        onset_rank_in_beat == 1L ~ "opening",
        onset_rank_in_beat == n_onset_ranks_in_beat ~ "closing",
        TRUE ~ "interior"
      )
    ) %>%
    ungroup()

  df_within_beat_ioi <-
    df_raw %>%
    filter(is.finite(onset_sec)) %>%
    group_by(performance, containing_beat_start, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, containing_beat_start, onset_beat) %>%
    group_by(performance, containing_beat_start) %>%
    mutate(
      subdiv_ioi_sec = lead(first_onset_sec) - first_onset_sec,
      is_first_subdiv = row_number() == 1L,
      is_last_onset_in_beat = row_number() == n()
    ) %>%
    ungroup() %>%
    mutate(
      containing_beat_start_key = round(containing_beat_start, 8)
    ) %>%
    left_join(
      df_beat_spans %>% select(
        performance, containing_beat_start_key,
        beat_start_sec, beat_span_duration_sec, next_whole_onset_sec
      ),
      by = c("performance", "containing_beat_start_key")
    ) %>%
    mutate(
      subdiv_ioi_sec = if_else(
        is_last_onset_in_beat & is.finite(next_whole_onset_sec),
        next_whole_onset_sec - first_onset_sec,
        subdiv_ioi_sec
      )
    ) %>%
    group_by(performance, containing_beat_start) %>%
    summarise(
      first_subdivision_ioi_sec = subdiv_ioi_sec[is_first_subdiv][1],
      last_subdivision_ioi_sec = subdiv_ioi_sec[is_last_onset_in_beat][1],
      n_subdivisions_in_beat = n(),
      .groups = "drop"
    ) %>%
    mutate(
      within_beat_ioi_ratio = if_else(
        is.finite(first_subdivision_ioi_sec) & first_subdivision_ioi_sec > 0,
        last_subdivision_ioi_sec / first_subdivision_ioi_sec,
        NA_real_
      )
    )

  df_notes <-
    df_raw %>%
    group_by(performance, onset_beat) %>%
    mutate(
      n_notes_at_onset = n(),
      n_distinct_pitches_at_onset = n_distinct(pitch_score),
      n_tracks_at_onset = n_distinct(track_group),
      is_lowest_at_onset = pitch_score == min(pitch_score, na.rm = TRUE),
      is_highest_at_onset = pitch_score == max(pitch_score, na.rm = TRUE)
    ) %>%
    ungroup() %>%
    group_by(performance, offset_beat) %>%
    mutate(n_notes_at_offset = n()) %>%
    ungroup() %>%
    left_join(
      df_onset_groups,
      by = c("performance", "track_group", "onset_beat")
    ) %>%
    left_join(df_successor_any, by = c("performance", "offset_beat_key")) %>%
    left_join(
      df_successor_track,
      by = c("performance", "track_group", "offset_beat_key")
    ) %>%
    left_join(
      df_beat_texture_track,
      by = c("performance", "track_group", "containing_beat_start")
    ) %>%
    left_join(
      df_beat_texture_all,
      by = c("performance", "containing_beat_start")
    ) %>%
    left_join(
      df_beat_rank,
      by = c("performance", "track_group", "containing_beat_start", "onset_beat")
    ) %>%
    mutate(
      containing_beat_start_key = round(containing_beat_start, 8),
      half_bar_index = floor((containing_beat_start + bar_offset) / 2)
    ) %>%
    left_join(df_beat_spans, by = c("performance", "containing_beat_start_key")) %>%
    left_join(df_half_bar_spans, by = c("performance", "half_bar_index")) %>%
    left_join(
      df_bar_spans,
      by = c("performance", "onset_bar_number" = "bar_number")
    ) %>%
    left_join(
      df_perf_tempo,
      by = c("performance", "performer", "organ", "take")
    ) %>%
    left_join(
      df_within_beat_ioi,
      by = c("performance", "containing_beat_start")
    ) %>%
    left_join(df_prev_bar_timing, by = c("performance", "onset_bar_number")) %>%
    left_join(df_onset_asynchrony, by = c("performance", "onset_beat")) %>%
    left_join(df_offset_asynchrony, by = c("performance", "offset_beat")) %>%
    mutate(
      has_successor_at_offset = coalesce(has_successor_at_offset, FALSE),
      has_same_track_successor_at_offset =
        coalesce(has_same_track_successor_at_offset, FALSE),
      score_gap_beat = next_onset_beat - offset_beat,
      score_lag_beat = onset_beat - (prev_onset_beat + prev_duration_beat),
      duration_ratio_to_prev = duration_beat / prev_duration_beat,
      duration_ratio_to_next = duration_beat / next_duration_beat,
      interval_from_prev_semitones = pitch_score - prev_mean_pitch,
      interval_to_next_semitones = next_mean_pitch - pitch_score,
      melodic_direction = case_when(
        is.na(interval_from_prev_semitones) ~ NA_character_,
        near(interval_from_prev_semitones, 0) ~ "repeat",
        interval_from_prev_semitones > 0 ~ "up",
        TRUE ~ "down"
      ),
      expected_duration_sec = duration_beat * performance_sec_per_beat,
      duration_ratio = duration_sec / expected_duration_sec,
      performance_bpm = 60 / performance_sec_per_beat,
      # This note's performed IOI (onset to next same-track onset).
      note_delta_beats = next_onset_beat - onset_beat,
      note_ioi_sec = next_onset_sec - onset_sec,
      note_sec_per_beat = if_else(
        is.finite(note_ioi_sec) & note_ioi_sec > 0 &
          is.finite(note_delta_beats) & note_delta_beats > 0,
        note_ioi_sec / note_delta_beats,
        NA_real_
      ),
      note_bpm = 60 / note_sec_per_beat,
      note_relative_tempo = note_sec_per_beat / performance_sec_per_beat,
      # Signed DV: 0 = in time, positive = faster, negative = slower.
      log_note_relative_tempo = -log(if_else(
        is.finite(note_relative_tempo) & note_relative_tempo > 0,
        note_relative_tempo,
        NA_real_
      )),
      prev_note_sec_per_beat = if_else(
        is.finite(prev_onset_group_ioi_sec) & prev_onset_group_ioi_sec > 0 &
          is.finite(prev_onset_group_delta_beats) & prev_onset_group_delta_beats > 0,
        prev_onset_group_ioi_sec / prev_onset_group_delta_beats,
        NA_real_
      ),
      prev_note_bpm = 60 / prev_note_sec_per_beat,
      prev_note_relative_tempo = prev_note_sec_per_beat / performance_sec_per_beat,
      onset_group_sec_per_beat = if_else(
        is.finite(onset_group_ioi_sec) & onset_group_ioi_sec > 0 &
          is.finite(onset_group_delta_beats) & onset_group_delta_beats > 0,
        onset_group_ioi_sec / onset_group_delta_beats,
        NA_real_
      ),
      onset_group_bpm = 60 / onset_group_sec_per_beat,
      onset_group_relative_tempo = onset_group_sec_per_beat / performance_sec_per_beat,
      beat_span_sec_per_beat = beat_span_duration_sec,
      beat_span_relative_tempo = beat_span_duration_sec / performance_sec_per_beat,
      log_beat_span_relative_tempo = log(if_else(
        is.finite(beat_span_relative_tempo) & beat_span_relative_tempo > 0,
        beat_span_relative_tempo,
        NA_real_
      )),
      prev_beat_span_relative_tempo =
        prev_beat_span_duration_sec / performance_sec_per_beat,
      next_beat_span_relative_tempo =
        next_beat_span_duration_sec / performance_sec_per_beat,
      half_bar_span_sec_per_beat = half_bar_span_duration_sec / 2,
      half_bar_span_relative_tempo =
        half_bar_span_sec_per_beat / performance_sec_per_beat,
      bar_span_relative_tempo = bar_span_sec_per_beat / performance_sec_per_beat,
      beat_span_tempo_change =
        beat_span_relative_tempo - prev_beat_span_relative_tempo,
      prev_half_bar_span_relative_tempo =
        (prev_half_bar_span_duration_sec / 2) / performance_sec_per_beat,
      half_bar_span_tempo_change =
        half_bar_span_relative_tempo - prev_half_bar_span_relative_tempo,
      beats_to_next_whole_beat = containing_beat_end - onset_beat,
      beats_to_next_beat_1 = beats_to_next_metrical_beat(onset_beat, bar_offset, 1),
      beats_to_next_beat_2 = beats_to_next_metrical_beat(onset_beat, bar_offset, 2),
      beats_to_next_beat_3 = beats_to_next_metrical_beat(onset_beat, bar_offset, 3),
      beats_to_next_beat_4 = beats_to_next_metrical_beat(onset_beat, bar_offset, 4),
      beats_to_next_barline = beats_to_next_beat_1,
      sec_to_next_whole_beat = next_whole_onset_sec - onset_sec,
      sec_to_next_beat_1 = beats_to_next_beat_1 * performance_sec_per_beat,
      sec_to_next_beat_2 = beats_to_next_beat_2 * performance_sec_per_beat,
      sec_to_next_beat_3 = beats_to_next_beat_3 * performance_sec_per_beat,
      sec_to_next_beat_4 = beats_to_next_beat_4 * performance_sec_per_beat,
      sec_to_next_barline = sec_to_next_beat_1,
      attacks_on_beat = if_else(onset_is_on_beat, onset_metrical_beat, NA_real_),
      releases_into_beat = if_else(offset_is_on_beat, offset_metrical_beat, NA_real_),
      completed_beat_at_offset = if_else(
        offset_is_on_beat,
        if_else(offset_metrical_beat == 1, 4, offset_metrical_beat - 1),
        NA_real_
      ),
      attacks_on_beat_1 = coalesce(onset_is_on_beat & onset_metrical_beat == 1, FALSE),
      attacks_on_beat_2 = coalesce(onset_is_on_beat & onset_metrical_beat == 2, FALSE),
      attacks_on_beat_3 = coalesce(onset_is_on_beat & onset_metrical_beat == 3, FALSE),
      attacks_on_beat_4 = coalesce(onset_is_on_beat & onset_metrical_beat == 4, FALSE),
      releases_into_beat_1 = coalesce(offset_is_on_beat & offset_metrical_beat == 1, FALSE),
      releases_into_beat_2 = coalesce(offset_is_on_beat & offset_metrical_beat == 2, FALSE),
      releases_into_beat_3 = coalesce(offset_is_on_beat & offset_metrical_beat == 3, FALSE),
      releases_into_beat_4 = coalesce(offset_is_on_beat & offset_metrical_beat == 4, FALSE),
      n_beats_spanned = duration_beat,
      n_whole_beats_crossed = pmax(
        0,
        floor(offset_beat + bar_offset) - floor(onset_beat + bar_offset + 1e-9)
      ),
      crosses_barline = onset_bar_number != offset_bar_number,
      crosses_beat_1 = note_span_crosses_beat(onset_beat, offset_beat, bar_offset, 1),
      crosses_beat_2 = note_span_crosses_beat(onset_beat, offset_beat, bar_offset, 2),
      crosses_beat_3 = note_span_crosses_beat(onset_beat, offset_beat, bar_offset, 3),
      crosses_beat_4 = note_span_crosses_beat(onset_beat, offset_beat, bar_offset, 4),
      crosses_beat_1_or_3 = crosses_beat_1 | crosses_beat_3,
      crosses_beat_1_or_4 = crosses_beat_1 | crosses_beat_4,
      crosses_beat_2_or_4 = crosses_beat_2 | crosses_beat_4,
      crosses_beat_2_or_3 = crosses_beat_2 | crosses_beat_3,
      bar_in_pair = (onset_bar_number - 1) %% 2 + 1,
      two_bar_block = ceiling(onset_bar_number / 2),
      two_bar_b13_span = case_when(
        bar_in_pair == 1 & onset_metrical_beat == 3 ~ 1L,
        bar_in_pair == 2 & onset_metrical_beat == 1 ~ 2L,
        bar_in_pair == 2 & onset_metrical_beat == 3 ~ 3L,
        bar_in_pair == 1 & onset_metrical_beat == 1 & onset_bar_number > 1 ~ 4L,
        TRUE ~ NA_integer_
      ),
      next_onset_metrical_beat = if_else(
        is.finite(next_onset_beat),
        floor((next_onset_beat + bar_offset) %% note_articulation_beats_per_bar) + 1,
        NA_real_
      ),
      next_onset_position_in_beat = if_else(
        is.finite(next_onset_beat),
        ((next_onset_beat + bar_offset) %% note_articulation_beats_per_bar + 1) -
          next_onset_metrical_beat,
        NA_real_
      ),
      next_onset_is_on_beat = near(next_onset_position_in_beat, 0),
      next_onset_is_beat_1 = coalesce(next_onset_is_on_beat & next_onset_metrical_beat == 1, FALSE),
      next_onset_is_beat_2 = coalesce(next_onset_is_on_beat & next_onset_metrical_beat == 2, FALSE),
      next_onset_is_beat_3 = coalesce(next_onset_is_on_beat & next_onset_metrical_beat == 3, FALSE),
      next_onset_is_beat_4 = coalesce(next_onset_is_on_beat & next_onset_metrical_beat == 4, FALSE),
      next_duration_grid = note_articulation_duration_grid(next_duration_beat),
      is_dotted_long_short_pair = is.finite(duration_grid) &
        is.finite(next_duration_grid) &
        next_duration_grid > 0 &
        near(duration_grid / next_duration_grid, 3),
      dotted_pair_ends_on_beat_1 = is_dotted_long_short_pair & next_onset_is_beat_1,
      dotted_pair_ends_on_beat_2 = is_dotted_long_short_pair & next_onset_is_beat_2,
      dotted_pair_ends_on_beat_3 = is_dotted_long_short_pair & next_onset_is_beat_3,
      dotted_pair_ends_on_beat_4 = is_dotted_long_short_pair & next_onset_is_beat_4,
      is_leap_into_next = abs(interval_to_next_semitones) > 2,
      is_step_into_next = is.finite(interval_to_next_semitones) &
        abs(interval_to_next_semitones) > 0 &
        abs(interval_to_next_semitones) <= 2,
      interval_into_beat_1 = if_else(next_onset_is_beat_1, interval_to_next_semitones, NA_real_),
      interval_into_beat_2 = if_else(next_onset_is_beat_2, interval_to_next_semitones, NA_real_),
      interval_into_beat_3 = if_else(next_onset_is_beat_3, interval_to_next_semitones, NA_real_),
      interval_into_beat_4 = if_else(next_onset_is_beat_4, interval_to_next_semitones, NA_real_),
      is_leap_into_beat_1 = next_onset_is_beat_1 & is_leap_into_next,
      is_leap_into_beat_2 = next_onset_is_beat_2 & is_leap_into_next,
      is_leap_into_beat_3 = next_onset_is_beat_3 & is_leap_into_next,
      is_leap_into_beat_4 = next_onset_is_beat_4 & is_leap_into_next,
      is_last_onset_before_next_whole_beat =
        position_in_beat_role %in% c("closing", "single"),
      next_beat_1_start = round(onset_beat + beats_to_next_beat_1, 8),
      next_beat_2_start = round(onset_beat + beats_to_next_beat_2, 8),
      next_beat_3_start = round(onset_beat + beats_to_next_beat_3, 8),
      next_beat_4_start = round(onset_beat + beats_to_next_beat_4, 8),
      reference_ioi_sec = next_onset_sec - onset_sec,
      overlap_sec = if_else(release_observed, offset_sec - next_onset_sec, NA_real_),
      relative_duration = duration_sec / reference_ioi_sec,
      overlap_pct = if_else(
        release_observed & is.finite(duration_sec) & duration_sec > 0,
        100 * overlap_sec / duration_sec,
        NA_real_
      ),
      # Analysis sign (not the English of the column name):
      # positive gap_pct_of_ioi = overlap / over-legato; negative = gap.
      # Equal to 100 * overlap_sec / IOI.
      # Release not observed (2026-11-16): no articulation for these notes.
      gap_pct_of_ioi = if_else(
        release_observed & is.finite(reference_ioi_sec) & reference_ioi_sec > 0,
        100 * (offset_sec - next_onset_sec) / reference_ioi_sec,
        NA_real_
      ),
      log_relative_duration = log(if_else(
        is.finite(relative_duration) & relative_duration > 0,
        relative_duration,
        NA_real_
      ))
    ) %>%
    group_by(performance, next_beat_1_start) %>%
    mutate(
      is_last_onset_before_beat_1 = beats_to_next_beat_1 > 1e-6 &
        onset_beat == finite_max(onset_beat[beats_to_next_beat_1 > 1e-6]),
      is_last_offset_before_beat_1 = beats_to_next_beat_1 > 1e-6 &
        offset_beat <= next_beat_1_start + 1e-9 &
        offset_beat == finite_max(offset_beat[offset_beat <= next_beat_1_start + 1e-9])
    ) %>%
    group_by(performance, next_beat_2_start) %>%
    mutate(
      is_last_onset_before_beat_2 = beats_to_next_beat_2 > 1e-6 &
        onset_beat == finite_max(onset_beat[beats_to_next_beat_2 > 1e-6]),
      is_last_offset_before_beat_2 = beats_to_next_beat_2 > 1e-6 &
        offset_beat <= next_beat_2_start + 1e-9 &
        offset_beat == finite_max(offset_beat[offset_beat <= next_beat_2_start + 1e-9])
    ) %>%
    group_by(performance, next_beat_3_start) %>%
    mutate(
      is_last_onset_before_beat_3 = beats_to_next_beat_3 > 1e-6 &
        onset_beat == finite_max(onset_beat[beats_to_next_beat_3 > 1e-6]),
      is_last_offset_before_beat_3 = beats_to_next_beat_3 > 1e-6 &
        offset_beat <= next_beat_3_start + 1e-9 &
        offset_beat == finite_max(offset_beat[offset_beat <= next_beat_3_start + 1e-9])
    ) %>%
    group_by(performance, next_beat_4_start) %>%
    mutate(
      is_last_onset_before_beat_4 = beats_to_next_beat_4 > 1e-6 &
        onset_beat == finite_max(onset_beat[beats_to_next_beat_4 > 1e-6]),
      is_last_offset_before_beat_4 = beats_to_next_beat_4 > 1e-6 &
        offset_beat <= next_beat_4_start + 1e-9 &
        offset_beat == finite_max(offset_beat[offset_beat <= next_beat_4_start + 1e-9])
    ) %>%
    ungroup() %>%
    mutate(
      is_last_onset_before_beat_1 = coalesce(is_last_onset_before_beat_1, FALSE),
      is_last_onset_before_beat_2 = coalesce(is_last_onset_before_beat_2, FALSE),
      is_last_onset_before_beat_3 = coalesce(is_last_onset_before_beat_3, FALSE),
      is_last_onset_before_beat_4 = coalesce(is_last_onset_before_beat_4, FALSE),
      is_last_offset_before_beat_1 = coalesce(is_last_offset_before_beat_1, FALSE),
      is_last_offset_before_beat_2 = coalesce(is_last_offset_before_beat_2, FALSE),
      is_last_offset_before_beat_3 = coalesce(is_last_offset_before_beat_3, FALSE),
      is_last_offset_before_beat_4 = coalesce(is_last_offset_before_beat_4, FALSE),
      pickup_final_note_onset_position = if_else(
        is_last_onset_before_next_whole_beat,
        onset_beat - containing_beat_start,
        NA_real_
      ),
      pickup_final_note_duration_beat = if_else(
        is_last_onset_before_next_whole_beat,
        duration_beat,
        NA_real_
      )
    ) %>%
    arrange(performance, onset_beat, pitch_score, partid) %>%
    group_by(performance) %>%
    mutate(
      note_idx = row_number(),
      transition = if_else(
        is.na(next_onset_beat),
        NA_character_,
        paste0(note_idx, "-", note_idx + 1)
      )
    ) %>%
    ungroup()

  demo <- load_performer_demographics()

  df_notes %>%
    mutate(piece_code = piece, piece = piece_label) %>%
    attach_region_pulse(demo, bar_position_col = "onset_bar_position") %>%
    mutate(piece = piece_code) %>%
    transmute(
      performance, performer, piece, piece_label, composer, organ, take,
      note_idx, transition, partid, ppartid, track, is_pedal,
      pitch_score, pitch_performance, pitch_class, pitch_octave, is_pitch_mismatch,
      onset_beat, duration_beat, offset_beat,
      onset_div, duration_div,
      onset_bar_number, onset_beat_number, onset_bar_position,
      onset_metrical_beat, onset_position_in_beat,
      onset_is_on_beat, onset_is_downbeat,
      onset_is_beat_1_or_3, onset_is_beat_1_or_4,
      onset_is_beat_2_or_4, onset_is_beat_2_or_3,
      onset_is_strong_beat,
      offset_bar_number, offset_beat_number, offset_bar_position,
      offset_metrical_beat, offset_position_in_beat,
      offset_is_on_beat, offset_is_downbeat,
      offset_is_beat_1_or_3, offset_is_beat_1_or_4,
      offset_is_beat_2_or_4, offset_is_beat_2_or_3,
      offset_is_strong_beat,
      duration_grid, duration_label,
      prev_duration_beat, next_duration_beat,
      duration_ratio_to_prev, duration_ratio_to_next,
      prev_onset_beat, next_onset_beat,
      score_gap_beat, score_lag_beat,
      prev_n_notes_at_onset, next_n_notes_at_onset,
      interval_from_prev_semitones, interval_to_next_semitones, melodic_direction,
      containing_beat_start, containing_beat_end,
      position_in_beat_role, onset_rank_in_beat,
      n_notes_in_beat, n_onset_times_in_beat,
      n_semiquavers_in_beat, n_quavers_in_beat, shortest_duration_in_beat,
      n_notes_in_beat_track, n_onset_times_in_beat_track,
      n_semiquavers_in_beat_track, n_quavers_in_beat_track, n_crotchets_in_beat_track,
      shortest_duration_in_beat_track, mean_duration_in_beat_track,
      rhythm_pattern, rhythm_pattern_all, onset_times_in_beat,
      n_notes_at_onset, n_distinct_pitches_at_onset, n_tracks_at_onset,
      n_notes_at_track_onset, n_notes_at_offset,
      is_lowest_at_onset, is_highest_at_onset,
      onset_asynchrony_n_pitches, onset_asynchrony_spread_sec,
      onset_asynchrony_start, onset_asynchrony_order,
      offset_asynchrony_n_pitches, offset_asynchrony_spread_sec,
      offset_asynchrony_start, offset_asynchrony_order,
      has_successor_at_offset, has_same_track_successor_at_offset,
      score_region, pulse_code, pulse_label, regular_organs,
      performance_sec_per_beat, performance_bpm,
      note_delta_beats, note_ioi_sec, note_sec_per_beat, note_bpm,
      note_relative_tempo, log_note_relative_tempo,
      prev_note_sec_per_beat, prev_note_bpm, prev_note_relative_tempo,
      onset_group_delta_beats, onset_group_ioi_sec,
      onset_group_sec_per_beat, onset_group_bpm, onset_group_relative_tempo,
      beat_span_duration_sec, beat_span_bpm, beat_span_relative_tempo,
      log_beat_span_relative_tempo,
      prev_beat_span_duration_sec, prev_beat_span_bpm, prev_beat_span_relative_tempo,
      next_beat_span_duration_sec, next_beat_span_bpm, next_beat_span_relative_tempo,
      half_bar_span_duration_sec, half_bar_span_bpm, half_bar_span_relative_tempo,
      bar_span_beats, bar_span_duration_sec, bar_span_sec_per_beat, bar_span_bpm,
      bar_span_relative_tempo,
      beat_span_tempo_change, half_bar_span_tempo_change,
      beats_to_next_whole_beat, beats_to_next_barline,
      beats_to_next_beat_1, beats_to_next_beat_2,
      beats_to_next_beat_3, beats_to_next_beat_4,
      sec_to_next_whole_beat, sec_to_next_barline,
      sec_to_next_beat_1, sec_to_next_beat_2, sec_to_next_beat_3, sec_to_next_beat_4,
      attacks_on_beat, releases_into_beat, completed_beat_at_offset,
      attacks_on_beat_1, attacks_on_beat_2, attacks_on_beat_3, attacks_on_beat_4,
      releases_into_beat_1, releases_into_beat_2, releases_into_beat_3, releases_into_beat_4,
      is_last_onset_before_next_whole_beat,
      pickup_final_note_onset_position, pickup_final_note_duration_beat,
      is_last_onset_before_beat_1, is_last_onset_before_beat_2,
      is_last_onset_before_beat_3, is_last_onset_before_beat_4,
      is_last_offset_before_beat_1, is_last_offset_before_beat_2,
      is_last_offset_before_beat_3, is_last_offset_before_beat_4,
      n_beats_spanned, n_whole_beats_crossed, crosses_barline,
      crosses_beat_1, crosses_beat_2, crosses_beat_3, crosses_beat_4,
      crosses_beat_1_or_3, crosses_beat_1_or_4,
      crosses_beat_2_or_4, crosses_beat_2_or_3,
      bar_in_pair, two_bar_block, two_bar_b13_span,
      first_subdivision_ioi_sec, last_subdivision_ioi_sec,
      n_subdivisions_in_beat, within_beat_ioi_ratio,
      next_onset_metrical_beat, next_onset_is_on_beat,
      next_onset_is_beat_1, next_onset_is_beat_2,
      next_onset_is_beat_3, next_onset_is_beat_4,
      is_dotted_long_short_pair,
      dotted_pair_ends_on_beat_1, dotted_pair_ends_on_beat_2,
      dotted_pair_ends_on_beat_3, dotted_pair_ends_on_beat_4,
      is_leap_into_next, is_step_into_next,
      interval_into_beat_1, interval_into_beat_2,
      interval_into_beat_3, interval_into_beat_4,
      is_leap_into_beat_1, is_leap_into_beat_2,
      is_leap_into_beat_3, is_leap_into_beat_4,
      prev_bar_beat_1_bpm, prev_bar_beat_2_bpm,
      prev_bar_beat_3_bpm, prev_bar_beat_4_bpm,
      prev_bar_duple_contrast, prev_bar_edge_contrast, prev_bar_shape_id,
      expected_duration_sec,
      is_matched, release_observed, release_unobserved_reason,
      onset_sec, duration_sec, offset_sec, next_onset_sec,
      reference_ioi_sec, relative_duration, log_relative_duration,
      overlap_sec, overlap_pct, gap_pct_of_ioi, duration_ratio
    )
}
