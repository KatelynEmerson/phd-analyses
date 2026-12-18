# Shared score layer for isochronous-run analyses.
#
# An isochronous-run cell is a maximal run of >= 2 consecutive, attack-adjacent
# notes of equal notated duration on one chosen line, immediately followed by an
# attack-adjacent note whose notated duration is >= iso_run_terminator_ratio
# times the run duration. If that terminator is missing or unusable, an
# annotated equal-duration run may still be kept as a cell with no run_end.
# The label describes the score configuration only; it does not assume
# performers treat the terminator as a boundary or an accent.
#
# Roles inside a cell (precedence: run_end, penultimate, run_start, interior):
#   run_start   first note of the equal-duration run
#   interior    equal-duration notes between run_start and penultimate
#               (or every later note when there is no usable terminator)
#   penultimate last note of the equal-duration run (only with a terminator)
#   run_end     the longer terminator
#
# Source from project root; do not run this file directly.

source("grouping_accents/_grouping_accents_helpers.R")
source("tools/playing_technique_colours.R")

iso_run_terminator_ratio <- 1.5
iso_run_min_run_notes <- 2L
iso_run_beat_tolerance <- 1e-6
# Adjacent-note relative IOI above this is treated as a join/alignment failure
# (e.g. template partid attached to a different score note), not as rubato.
iso_run_max_adjacent_relative_ioi <- 8

# SENSITIVITY only (not the primary take-median τ). Local reference = median
# 1-crotchet IBI in surrounding complete bars, excluding this run cell.
iso_run_pm4bar_halfwidth_bars <- 4L
iso_run_pm4bar_min_crotchet_ibis <- 4L

iso_run_role_levels <- c("run_start", "interior", "penultimate", "run_end")

iso_run_role_labels <- c(
  run_start = "Run start",
  interior = "Interior",
  penultimate = "Penultimate",
  run_end = "Terminator"
)

iso_run_role_colours <- c(
  run_start = "#238b45",
  interior = "grey65",
  penultimate = "#3182bd",
  run_end = "#cb181d"
)

iso_run_beat_class_levels <- c("strong (1, 3)", "weak (2, 4)")

# Positive articulation = overlap, negative = gap (repo-wide convention).
iso_run_outcomes <- c(
  log_relative_ioi = "log relative IOI (0 = at tempo, + = lengthened)",
  articulation_pct_of_ioi = "Articulation (% of IOI; + = overlap, - = gap)",
  onset_asynchrony_spread_ms = "Onset asynchrony spread (ms)",
  offset_asynchrony_spread_ms = "Offset asynchrony spread (ms)"
)

iso_run_outcome_short <- c(
  log_relative_ioi = "Timing (log relative IOI)",
  articulation_pct_of_ioi = "Articulation (% of IOI)",
  onset_asynchrony_spread_ms = "Onset asynchrony (ms)",
  offset_asynchrony_spread_ms = "Offset asynchrony (ms)"
)

iso_run_zero_line <- c(
  log_relative_ioi = 0,
  articulation_pct_of_ioi = 0,
  onset_asynchrony_spread_ms = NA_real_,
  offset_asynchrony_spread_ms = NA_real_
)

iso_run_grid <- function(duration_beat) {
  grouping_accents_duration_grid(duration_beat)
}

iso_run_beat_class <- function(beat_in_bar) {
  factor(
    if_else(
      beat_in_bar %in% c(1, 3),
      iso_run_beat_class_levels[[1]],
      iso_run_beat_class_levels[[2]]
    ),
    levels = iso_run_beat_class_levels
  )
}

# Detect cells inside one already-ordered line. Returns integer role codes so the
# caller can keep every note of the line and filter later.
iso_run_mark_line <- function(duration_grid, onset_beat) {
  n <- length(duration_grid)
  cell_idx <- rep(NA_integer_, n)
  role <- rep(NA_character_, n)
  n_run <- rep(NA_integer_, n)
  run_dur <- rep(NA_real_, n)
  term_dur <- rep(NA_real_, n)

  if (n < iso_run_min_run_notes + 1L) {
    return(list(
      cell_idx = cell_idx, role = role, n_run = n_run,
      run_duration = run_dur, terminator_duration = term_dur
    ))
  }

  # Attack-adjacent means the next attack arrives exactly one notated duration
  # later, so a written rest inside a run breaks the run.
  adjacent <- c(
    is.finite(duration_grid[-n]) &
      is.finite(onset_beat[-1]) &
      abs((onset_beat[-1] - onset_beat[-n]) - duration_grid[-n]) <
        iso_run_beat_tolerance,
    FALSE
  )

  found <- 0L
  i <- 1L
  while (i <= n) {
    if (!is.finite(duration_grid[[i]])) {
      i <- i + 1L
      next
    }
    j <- i
    while (
      j < n &&
        adjacent[[j]] &&
        is.finite(duration_grid[[j + 1L]]) &&
        abs(duration_grid[[j + 1L]] - duration_grid[[i]]) < iso_run_beat_tolerance
    ) {
      j <- j + 1L
    }

    run_len <- j - i + 1L
    has_terminator <-
      run_len >= iso_run_min_run_notes &&
        j < n &&
        adjacent[[j]] &&
        is.finite(duration_grid[[j + 1L]]) &&
        duration_grid[[j + 1L]] >=
          iso_run_terminator_ratio * duration_grid[[i]] - iso_run_beat_tolerance

    if (has_terminator) {
      found <- found + 1L
      idx <- i:(j + 1L)
      cell_idx[idx] <- found
      n_run[idx] <- run_len
      run_dur[idx] <- duration_grid[[i]]
      term_dur[idx] <- duration_grid[[j + 1L]]
      role[idx] <- "interior"
      role[[i]] <- "run_start"
      role[[j]] <- "penultimate"
      role[[j + 1L]] <- "run_end"
      # A 2-note run has no interior: note 1 is the start, note 2 the penultimate.
      i <- j + 2L
    } else {
      i <- j + 1L
    }
  }

  list(
    cell_idx = cell_idx, role = role, n_run = n_run,
    run_duration = run_dur, terminator_duration = term_dur
  )
}

iso_run_unterminated_group_ids <- c(
  "struct_09_t_04",
  "q_top_99_101",
  # MIV 22/1.5-22/4.5 arpeggio (G5 down to C#4). Its terminator was the
  # 23/1 A2 tie row, deleted 2026-11-17 because the A2 is tied from 22/3
  # and not re-struck.
  "q_top_22_23"
)

# Annotated groups concatenated on a voice line. If an equal-duration group
# has no usable terminator, mark_line leaves it unlabelled; recover it as a
# cell with run_start / interior only so lead() cannot treat the next group
# as this run's end.
iso_run_assign_unterminated_group_cells <- function(notes) {
  if (!"annotated_group_id" %in% names(notes)) {
    return(notes)
  }

  notes <- notes %>% mutate(.row = row_number())

  keep <-
    notes %>%
    filter(
      is.na(cell_idx),
      annotated_group_id %in% iso_run_unterminated_group_ids
    ) %>%
    group_by(line_key, annotated_group_id) %>%
    arrange(onset_beat, .by_group = TRUE) %>%
    group_modify(function(x, key) {
      n_g <- nrow(x)
      equal <- n_g >= iso_run_min_run_notes &&
        all(
          is.finite(x$duration_grid) &
            abs(x$duration_grid - x$duration_grid[[1]]) < iso_run_beat_tolerance
        )
      adjacent <- equal &&
        all(
          abs(
            x$onset_beat[-1] - x$onset_beat[-n_g] - x$duration_grid[-n_g]
          ) < iso_run_beat_tolerance
        )
      x$unterminated_equal_run <- adjacent
      x
    }) %>%
    ungroup() %>%
    filter(unterminated_equal_run)

  if (nrow(keep) == 0L) {
    return(notes %>% select(-.row))
  }

  ids <-
    keep %>%
    distinct(line_key, annotated_group_id) %>%
    mutate(.ord = match(annotated_group_id, iso_run_unterminated_group_ids)) %>%
    group_by(line_key) %>%
    arrange(.ord, .by_group = TRUE) %>%
    mutate(add_idx = row_number()) %>%
    ungroup() %>%
    select(-.ord)

  max_idx <-
    notes %>%
    group_by(line_key) %>%
    summarise(
      base_idx = {
        m <- suppressWarnings(max(cell_idx, na.rm = TRUE))
        if (!is.finite(m)) 0L else as.integer(m)
      },
      .groups = "drop"
    )

  assign <-
    keep %>%
    inner_join(ids, by = c("line_key", "annotated_group_id")) %>%
    left_join(max_idx, by = "line_key") %>%
    group_by(line_key, annotated_group_id) %>%
    mutate(
      new_idx = first(base_idx) + first(add_idx),
      new_role = if_else(row_number() == 1L, "run_start", "interior"),
      new_n_run = n(),
      new_run_dur = duration_grid[[1]]
    ) %>%
    ungroup()

  notes$cell_idx[assign$.row] <- assign$new_idx
  notes$n_run_notes[assign$.row] <- assign$new_n_run
  notes$run_duration_beat[assign$.row] <- assign$new_run_dur
  notes$terminator_duration_beat[assign$.row] <- NA_real_
  notes$run_role[assign$.row] <- factor(
    assign$new_role,
    levels = iso_run_role_levels
  )

  notes %>% select(-.row)
}

# notes: one row per score note on a chosen line, with onset_beat and
# duration_beat. Rows are re-ordered by onset within each line. Notes sharing a
# score onset inside one line (annotated dyads) keep the longest note so the
# line stays monophonic.
iso_run_detect_cells <- function(notes, line_cols = "line_id") {
  notes %>%
    mutate(
      line_key = do.call(paste, c(across(all_of(line_cols)), sep = "|")),
      duration_grid = iso_run_grid(duration_beat)
    ) %>%
    group_by(line_key) %>%
    arrange(onset_beat, desc(duration_beat), .by_group = TRUE) %>%
    filter(!duplicated(round(onset_beat, 6))) %>%
    group_modify(function(x, key) {
      marks <- iso_run_mark_line(x$duration_grid, x$onset_beat)
      x$cell_idx <- marks$cell_idx
      x$run_role <- factor(marks$role, levels = iso_run_role_levels)
      x$n_run_notes <- marks$n_run
      x$run_duration_beat <- marks$run_duration
      x$terminator_duration_beat <- marks$terminator_duration
      x
    }) %>%
    ungroup() %>%
    iso_run_assign_unterminated_group_cells() %>%
    mutate(
      terminator_ratio = terminator_duration_beat / run_duration_beat,
      cell_id = if_else(
        is.na(cell_idx),
        NA_character_,
        paste0(line_key, "__c", sprintf("%02d", cell_idx))
      )
    ) %>%
    group_by(cell_id) %>%
    mutate(
      cell_note_idx = if_else(is.na(cell_id), NA_integer_, row_number())
    ) %>%
    ungroup()
}

# Score-side entry point. Every note of each line is kept, including notes
# outside any cell, so that IOI and articulation at a terminator are measured
# against the next attack actually on that line rather than the next cell.
iso_run_score_cells <- function(notes, line_cols = "line_id") {
  iso_run_detect_cells(notes, line_cols = line_cols)
}

# Chord asynchrony at composed-simultaneous onsets/offsets, matching the rule
# used by the manual grouping builders.
iso_run_chord_asynchrony <- function(performance_notes, beat_col, time_col, prefix) {
  performance_notes %>%
    transmute(
      performance,
      event_beat = iso_run_grid(.data[[beat_col]]),
      event_time_sec = .data[[time_col]],
      pitch_score
    ) %>%
    filter(is.finite(event_beat), is.finite(event_time_sec), is.finite(pitch_score)) %>%
    group_by(performance, event_beat, pitch_score) %>%
    summarise(event_time_sec = mean(event_time_sec, na.rm = TRUE), .groups = "drop") %>%
    group_by(performance, event_beat) %>%
    filter(n() >= 2L) %>%
    summarise(
      "{prefix}_asynchrony_n_pitches" := n(),
      "{prefix}_asynchrony_spread_sec" :=
        max(event_time_sec, na.rm = TRUE) - min(event_time_sec, na.rm = TRUE),
      "{prefix}_asynchrony_high_minus_low_sec" :=
        mean(event_time_sec[pitch_score == max(pitch_score, na.rm = TRUE)], na.rm = TRUE) -
        mean(event_time_sec[pitch_score == min(pitch_score, na.rm = TRUE)], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rename("{prefix}_event_beat" := event_beat)
}

# First-played 1-crotchet IBIs on the metrical beat grid (bar_offset-aware).
iso_run_crotchet_ibis <- function(
  performance_notes,
  beats_per_bar = 4,
  bar_offset = 0
) {
  performance_notes %>%
    filter(
      is.finite(onset_sec),
      near((onset_beat + bar_offset) %% 1, 0)
    ) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      beat_delta = lead(onset_beat) - onset_beat,
      beat_span_sec = lead(first_onset_sec) - first_onset_sec
    ) %>%
    ungroup() %>%
    filter(
      is.finite(beat_span_sec),
      beat_span_sec > 0,
      near(beat_delta, 1)
    ) %>%
    transmute(
      performance,
      crotchet_bar = floor((onset_beat + bar_offset) / beats_per_bar) + 1,
      crotchet_ibi_sec = beat_span_sec
    )
}

# SENSITIVITY: τ = median crotchet IBI in ±4 complete bars, excluding bars that
# this run cell occupies. Not take-median tempo; not for IBI/metre profiles.
iso_run_attach_pm4bar_local_tempo <- function(
  events,
  performance_notes,
  beats_per_bar = 4,
  bar_offset = 0,
  halfwidth_bars = iso_run_pm4bar_halfwidth_bars,
  min_crotchets = iso_run_pm4bar_min_crotchet_ibis
) {
  ibis <- iso_run_crotchet_ibis(performance_notes, beats_per_bar, bar_offset)
  cell_bars <-
    events %>%
    filter(!is.na(cell_id), is.finite(bar_number)) %>%
    group_by(performance, cell_id) %>%
    summarise(
      cell_bar_min = min(bar_number, na.rm = TRUE),
      cell_bar_max = max(bar_number, na.rm = TRUE),
      .groups = "drop"
    )

  window <-
    events %>%
    mutate(.pm4bar_row = row_number()) %>%
    select(.pm4bar_row, performance, cell_id, bar_number) %>%
    left_join(cell_bars, by = c("performance", "cell_id")) %>%
    inner_join(ibis, by = "performance", relationship = "many-to-many") %>%
    filter(
      is.finite(bar_number),
      is.finite(crotchet_bar),
      crotchet_bar >= bar_number - halfwidth_bars,
      crotchet_bar <= bar_number + halfwidth_bars,
      is.na(cell_bar_min) |
        crotchet_bar < cell_bar_min |
        crotchet_bar > cell_bar_max
    ) %>%
    group_by(.pm4bar_row) %>%
    summarise(
      n_crotchets_pm4bar_window = n(),
      tau_pm4bar_median_crotchet_sec = median(crotchet_ibi_sec, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      tau_pm4bar_median_crotchet_sec = if_else(
        n_crotchets_pm4bar_window >= min_crotchets &
          is.finite(tau_pm4bar_median_crotchet_sec) &
          tau_pm4bar_median_crotchet_sec > 0,
        tau_pm4bar_median_crotchet_sec,
        NA_real_
      )
    )

  events %>%
    mutate(.pm4bar_row = row_number()) %>%
    left_join(window, by = ".pm4bar_row") %>%
    select(-.pm4bar_row) %>%
    mutate(
      n_crotchets_pm4bar_window = coalesce(n_crotchets_pm4bar_window, 0L),
      relative_ioi_pm4bar_excl_cell = if_else(
        is.finite(score_ioi_beat) &
          score_ioi_beat > 0 &
          is.finite(performed_ioi_sec) &
          performed_ioi_sec > 0 &
          is.finite(tau_pm4bar_median_crotchet_sec),
        performed_ioi_sec / (score_ioi_beat * tau_pm4bar_median_crotchet_sec),
        NA_real_
      ),
      relative_ioi_pm4bar_excl_cell = if_else(
        is.finite(relative_ioi_pm4bar_excl_cell) &
          relative_ioi_pm4bar_excl_cell > iso_run_max_adjacent_relative_ioi,
        NA_real_,
        relative_ioi_pm4bar_excl_cell
      ),
      log_relative_ioi_pm4bar_excl_cell = log(
        if_else(
          relative_ioi_pm4bar_excl_cell > 0,
          relative_ioi_pm4bar_excl_cell,
          NA_real_
        )
      ),
      log_relative_ioi_pm4bar_excl_cell = if_else(
        line_ioi_valid,
        log_relative_ioi_pm4bar_excl_cell,
        NA_real_
      ),
      relative_ioi_pm4bar_excl_cell = if_else(
        line_ioi_valid,
        relative_ioi_pm4bar_excl_cell,
        NA_real_
      )
    )
}

# Median duration of consecutive whole-beat spans, used to normalise IOIs.
iso_run_performance_tempo <- function(performance_notes) {
  performance_notes %>%
    filter(is.finite(onset_sec), near(onset_beat %% 1, 0)) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      beat_delta = lead(onset_beat) - onset_beat,
      beat_span_sec = lead(first_onset_sec) - first_onset_sec
    ) %>%
    summarise(
      performance_sec_per_beat = median(
        beat_span_sec[
          is.finite(beat_span_sec) & beat_span_sec > 0 & near(beat_delta, 1)
        ],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    filter(is.finite(performance_sec_per_beat), performance_sec_per_beat > 0)
}

# Performed duration of the whole beat containing each note, for local tempo.
iso_run_beat_spans <- function(performance_notes, beats_per_bar = 4, bar_offset = 0) {
  performance_notes %>%
    filter(is.finite(onset_sec), near(onset_beat %% 1, 0)) %>%
    group_by(performance, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance) %>%
    mutate(
      beat_delta = lead(onset_beat) - onset_beat,
      beat_span_sec = lead(first_onset_sec) - first_onset_sec
    ) %>%
    ungroup() %>%
    transmute(
      performance,
      containing_beat_start = onset_beat,
      beat_span_bpm = if_else(
        is.finite(beat_span_sec) & beat_span_sec > 0 & near(beat_delta, 1),
        60 / beat_span_sec,
        NA_real_
      )
    )
}

# Line-wise IOI and articulation, plus chord asynchrony and local tempo.
#
# perf_line_notes: one row per performance x line-note, carrying performance,
# performer, organ, take, line_id, score_onset_beat, score_duration_beat,
# onset_sec and duration_sec. IOI and articulation are measured to the next note
# of the same line, so a terminator is compared with whatever follows it on that
# line (Drake & Palmer's group-final interval).
iso_run_attach_performance_metrics <- function(
  perf_line_notes,
  performance_notes,
  beats_per_bar = 4,
  bar_offset = 0
) {
  tempo <- iso_run_performance_tempo(performance_notes)
  beat_spans <- iso_run_beat_spans(performance_notes, beats_per_bar, bar_offset)

  poly <- performance_notes %>%
    mutate(offset_beat = onset_beat + duration_beat, offset_sec = onset_sec + duration_sec)
  onset_async <- iso_run_chord_asynchrony(poly, "onset_beat", "onset_sec", "onset")
  offset_async <- iso_run_chord_asynchrony(poly, "offset_beat", "offset_sec", "offset")

  events <-
    perf_line_notes %>%
    left_join(tempo, by = c("performance", "performer", "organ", "take")) %>%
    mutate(
      offset_sec = if_else(
        is.finite(onset_sec) & is.finite(duration_sec), onset_sec + duration_sec, NA_real_
      ),
      score_offset_beat = score_onset_beat + score_duration_beat,
      containing_beat_start = floor(score_onset_beat),
      onset_event_beat = iso_run_grid(score_onset_beat),
      offset_event_beat = iso_run_grid(score_offset_beat)
    ) %>%
    arrange(performance, line_id, score_onset_beat) %>%
    group_by(performance, line_id) %>%
    mutate(
      next_score_onset_beat = lead(score_onset_beat),
      next_onset_sec = lead(onset_sec),
      score_ioi_beat = next_score_onset_beat - score_onset_beat,
      performed_ioi_sec = next_onset_sec - onset_sec
    ) %>%
    ungroup() %>%
    mutate(
      score_ioi_beat = if_else(score_ioi_beat > 0, score_ioi_beat, NA_real_),
      performed_ioi_sec = if_else(
        is.finite(score_ioi_beat) & performed_ioi_sec > 0, performed_ioi_sec, NA_real_
      )
    ) %>%
    left_join(beat_spans, by = c("performance", "containing_beat_start")) %>%
    left_join(onset_async, by = c("performance", "onset_event_beat")) %>%
    left_join(offset_async, by = c("performance", "offset_event_beat")) %>%
    mutate(
      expected_ioi_sec = score_ioi_beat * performance_sec_per_beat,
      relative_ioi = if_else(
        is.finite(expected_ioi_sec) & expected_ioi_sec > 0,
        performed_ioi_sec / expected_ioi_sec,
        NA_real_
      ),
      ioi_implausible = is.finite(relative_ioi) &
        relative_ioi > iso_run_max_adjacent_relative_ioi &
        is.finite(score_ioi_beat) &
        is.finite(score_duration_beat) &
        score_ioi_beat <=
          iso_run_grid(score_duration_beat) + iso_run_beat_tolerance
    )

  n_implausible <- sum(events$ioi_implausible, na.rm = TRUE)
  if (n_implausible > 0L) {
    message(
      "Cleared ", n_implausible,
      " adjacent-note IOIs with relative_ioi > ",
      iso_run_max_adjacent_relative_ioi,
      " (score-position join failsafe)."
    )
  }

  events %>%
    mutate(
      log_relative_ioi = log(if_else(relative_ioi > 0, relative_ioi, NA_real_)),
      articulation_gap_sec = next_onset_sec - offset_sec,
      overlap_sec = -articulation_gap_sec,
      articulation_pct_of_ioi = if_else(
        is.finite(performed_ioi_sec) & performed_ioi_sec > 0,
        100 * overlap_sec / performed_ioi_sec,
        NA_real_
      ),
      relative_duration_to_ioi = if_else(
        is.finite(performed_ioi_sec) & performed_ioi_sec > 0,
        duration_sec / performed_ioi_sec,
        NA_real_
      ),
      onset_asynchrony_spread_ms = 1000 * onset_asynchrony_spread_sec,
      onset_asynchrony_high_minus_low_ms = 1000 * onset_asynchrony_high_minus_low_sec,
      offset_asynchrony_spread_ms = 1000 * offset_asynchrony_spread_sec,
      offset_asynchrony_high_minus_low_ms = 1000 * offset_asynchrony_high_minus_low_sec,
      has_score_rest_after = is.finite(score_ioi_beat) &
        score_ioi_beat > iso_run_grid(score_duration_beat) + iso_run_beat_tolerance,
      # A chosen line should not re-attack before the current note has ended.
      # Where it does, the annotation has crossed between real voices and the
      # outgoing interval is not a line measurement.
      # Interior / start / penultimate IOI is the interval to the next attack
      # of this run. A score rest means that attack is missing; do not jump to
      # the next annotated group. Terminators may look ahead across a rest.
      line_ioi_valid = is.finite(score_ioi_beat) &
        score_ioi_beat >= iso_run_grid(score_duration_beat) - iso_run_beat_tolerance &
        (
          coalesce(as.character(run_role), "") == "run_end" |
            !has_score_rest_after
        ) &
        !coalesce(ioi_implausible, FALSE),
      bar_number = floor((score_onset_beat + bar_offset) / beats_per_bar) + 1,
      beat_number = (score_onset_beat + bar_offset) %% beats_per_bar + 1,
      metric_row_complete = is.finite(onset_sec) &
        is.finite(duration_sec) &
        is.finite(next_onset_sec) &
        line_ioi_valid
    ) %>%
    mutate(
      across(
        c(
          relative_ioi, log_relative_ioi, articulation_pct_of_ioi,
          overlap_sec, relative_duration_to_ioi
        ),
        ~ if_else(line_ioi_valid, .x, NA_real_)
      )
    ) %>%
    select(-ioi_implausible)
}

iso_run_event_columns <- c(
  "piece", "excerpt", "analysis_label",
  "performance", "performer", "organ", "take",
  "line_id", "voice", "section",
  "cell_id", "cell_idx", "cell_note_idx", "run_role",
  "n_run_notes", "run_duration_beat", "terminator_duration_beat",
  "terminator_ratio",
  "score_onset_beat", "score_duration_beat", "score_pitch", "score_ioi_beat",
  "bar_number", "beat_number", "beat_in_bar", "beat_class", "on_whole_beat",
  "is_syncopation", "has_score_rest_after", "line_ioi_valid",
  "performed_ioi_sec", "performance_sec_per_beat",
  "relative_ioi", "log_relative_ioi", "articulation_pct_of_ioi",
  "overlap_sec", "relative_duration_to_ioi",
  "onset_asynchrony_spread_ms", "onset_asynchrony_high_minus_low_ms",
  "offset_asynchrony_spread_ms", "offset_asynchrony_high_minus_low_ms",
  "beat_span_bpm", "metric_row_complete"
)

# Put a piece-specific table into the shared event schema.
iso_run_finalise_events <- function(events, piece, excerpt, analysis_label) {
  missing <- setdiff(iso_run_event_columns, names(events))
  for (col in missing) {
    events[[col]] <- NA
  }

  events %>%
    mutate(
      piece = .env$piece,
      excerpt = .env$excerpt,
      analysis_label = .env$analysis_label,
      run_role = factor(as.character(run_role), levels = iso_run_role_levels),
      beat_in_bar = floor(beat_number),
      beat_class = iso_run_beat_class(beat_in_bar),
      on_whole_beat = near(beat_number %% 1, 0),
      is_syncopation = coalesce(as.logical(is_syncopation), FALSE),
      has_score_rest_after = coalesce(as.logical(has_score_rest_after), FALSE),
      line_ioi_valid = coalesce(as.logical(line_ioi_valid), FALSE),
      log_run_notes = log(n_run_notes),
      log_score_ioi_beat = log(score_ioi_beat)
    ) %>%
    filter(!is.na(run_role)) %>%
    select(
      all_of(c(iso_run_event_columns, intersect("score_partid", names(events)))),
      log_run_notes,
      log_score_ioi_beat
    )
}

iso_run_output <- function(piece, excerpt, category, filename) {
  grouping_accents_output(piece, excerpt, category, filename)
}
