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
# Match 542b subject-entry template notes to take-1 performances, tag the
# two Drake & Palmer shorts-then-long cells, and compute line-wise timing
# and articulation metrics.
# Not run directly. Source from 542b_subject_grouping_positions.R.

source("grouping_accents/_grouping_accents_helpers.R")

beats_per_bar <- 4
bar_offset <- 1.5
min_played_fraction <- 0.5
subject_542b_organs <- c("E", "Q")
subject_542b_semi <- 0.25
subject_542b_quaver <- 0.5

subject_542b_pattern_labels <- c(
  ssss_q = "4 semis + quaver",
  ss_q = "2 semis + quaver",
  opening_run_q = "Entry 9 opening run + quaver"
)

subject_542b_role_levels <- c(
  "group_first",
  "interior",
  "penultimate",
  "group_end"
)
subject_542b_role_colours <- c(
  group_first = "#238b45",
  interior = "grey70",
  penultimate = "#6baed6",
  group_end = "#cb181d"
)
subject_542b_asynchrony_deadband_sec <- 0.02

ensure_542b_subject_template <- function() {
  dest <- "input/df_542b_all_subject_entries_template.csv"
  if (file.exists(dest)) {
    return(dest)
  }
  src <- "../fugue_analyses/input/df_542b_all_subject_entries_template.csv"
  if (file.exists(src)) {
    ok <- file.copy(src, dest, overwrite = FALSE)
    if (isTRUE(ok)) {
      return(dest)
    }
  }
  stop(
    "Missing input/df_542b_all_subject_entries_template.csv. ",
    "Copy it from fugue_analyses/input/."
  )
}

load_542b_all_subject_template <- function() {
  read_csv(ensure_542b_subject_template(), show_col_types = FALSE) %>%
    mutate(
      entry_id = as.integer(entry_id),
      note_idx = as.integer(note_idx),
      q_track = as.integer(q_track),
      pitch_score = as.integer(round(pitch_score))
    ) %>%
    rename(
      entry_bar_number = bar_number,
      entry_beat_number = beat_number
    ) %>%
    add_542b_subject_bar_positions()
}

add_542b_subject_bar_positions <- function(data) {
  data %>%
    mutate(
      bar_number = floor((onset_beat + bar_offset) / beats_per_bar) + 1,
      beat_number = (onset_beat + bar_offset) %% beats_per_bar + 1,
      bar_position = (onset_beat + bar_offset) / beats_per_bar + 1
    )
}

subject_542b_is_semi <- function(duration_grid) {
  is.finite(duration_grid) & near(duration_grid, subject_542b_semi)
}

subject_542b_is_quaver <- function(duration_grid) {
  is.finite(duration_grid) & near(duration_grid, subject_542b_quaver)
}

# Entry 9's first group is the opening shorts-then-long span, not only the
# last four semis + quaver. with_G: bar 43 ends A5–G5 semis, so the cell
# starts at bar 43 beat 4.5. without_G: bar 43's subject note is a pickup
# quaver (A5 in the template), so the cell starts on the bar 44 downbeat.
# Both end on the quaver at bar 44 beat 4.
entry9_opening_groups <- function(events) {
  e9 <- events %>%
    filter(entry_id == 9L) %>%
    arrange(variant, note_idx)

  if (nrow(e9) == 0L) {
    return(
      tibble(
        entry_id = integer(),
        variant = character(),
        group_id = character(),
        group_pattern = character(),
        cell_idx = integer(),
        n_cell_notes = integer(),
        start_note_idx = integer(),
        end_note_idx = integer(),
        opening_rule = character()
      )
    )
  }

  e9 %>%
    group_by(variant) %>%
    group_modify(function(x, key) {
      bar43 <- x %>% filter(bar_number == 43)
      bar44 <- x %>% filter(bar_number == 44)
      ends_with_ag_semis <-
        nrow(bar43) >= 2L &&
        subject_542b_is_semi(bar43$duration_grid[[1]]) &&
        subject_542b_is_semi(bar43$duration_grid[[2]]) &&
        identical(as.integer(bar43$pitch_score[[1]]), 81L) &&
        identical(as.integer(bar43$pitch_score[[2]]), 79L)

      if (isTRUE(ends_with_ag_semis)) {
        start_note_idx <- min(bar43$note_idx)
        opening_rule <- "bar43_AG_semis_start_43_4.5"
      } else {
        start_note_idx <- min(bar44$note_idx)
        opening_rule <- "bar43_pickup_quaver_start_44_1"
      }

      terminator <-
        bar44 %>%
        filter(
          near(beat_number, 4),
          subject_542b_is_quaver(duration_grid)
        ) %>%
        slice(1L)

      if (nrow(terminator) == 0L || !is.finite(start_note_idx)) {
        return(
          tibble(
            start_note_idx = integer(),
            end_note_idx = integer(),
            n_cell_notes = integer(),
            opening_rule = character()
          )
        )
      }

      tibble(
        start_note_idx = as.integer(start_note_idx),
        end_note_idx = as.integer(terminator$note_idx[[1]]),
        n_cell_notes = as.integer(terminator$note_idx[[1]] - start_note_idx + 1L),
        opening_rule = opening_rule
      )
    }) %>%
    ungroup() %>%
    mutate(
      entry_id = 9L,
      group_pattern = "opening_run_q",
      cell_idx = 1L,
      group_id = paste("e09", variant, "opening_run_q", "01", sep = "_")
    ) %>%
    select(
      entry_id, variant, group_id, group_pattern, cell_idx,
      n_cell_notes, start_note_idx, end_note_idx, opening_rule
    )
}

add_542b_subject_grouping_patterns <- function(events) {
  terminators <-
    events %>%
    arrange(entry_id, variant, note_idx) %>%
    group_by(entry_id, variant) %>%
    mutate(
      prev_d1 = lag(duration_grid, 1L),
      prev_d2 = lag(duration_grid, 2L),
      prev_d3 = lag(duration_grid, 3L),
      prev_d4 = lag(duration_grid, 4L),
      is_ssss_q_end = subject_542b_is_quaver(duration_grid) &
        subject_542b_is_semi(prev_d1) &
        subject_542b_is_semi(prev_d2) &
        subject_542b_is_semi(prev_d3) &
        subject_542b_is_semi(prev_d4),
      is_ss_q_end = subject_542b_is_quaver(duration_grid) &
        subject_542b_is_semi(prev_d1) &
        subject_542b_is_semi(prev_d2) &
        !is_ssss_q_end &
        (is.na(prev_d3) | !subject_542b_is_semi(prev_d3))
    ) %>%
    ungroup() %>%
    filter(is_ssss_q_end | is_ss_q_end) %>%
    mutate(
      group_pattern = if_else(is_ssss_q_end, "ssss_q", "ss_q"),
      n_cell_notes = if_else(is_ssss_q_end, 5L, 3L),
      end_note_idx = note_idx,
      start_note_idx = note_idx - n_cell_notes + 1L
    ) %>%
    group_by(entry_id, variant, group_pattern) %>%
    mutate(cell_idx = row_number()) %>%
    ungroup() %>%
    mutate(
      group_id = paste(
        sprintf("e%02d", entry_id),
        variant,
        group_pattern,
        sprintf("%02d", cell_idx),
        sep = "_"
      )
    ) %>%
    select(
      entry_id, variant, group_id, group_pattern, cell_idx,
      n_cell_notes, start_note_idx, end_note_idx
    ) %>%
    mutate(opening_rule = NA_character_)

  opening <- entry9_opening_groups(events)
  if (nrow(opening) > 0L) {
    terminators <-
      bind_rows(
        terminators %>%
          anti_join(
            opening %>% select(entry_id, variant, end_note_idx),
            by = c("entry_id", "variant", "end_note_idx")
          ),
        opening
      ) %>%
      arrange(entry_id, variant, start_note_idx) %>%
      group_by(entry_id, variant, group_pattern) %>%
      mutate(cell_idx = row_number()) %>%
      ungroup() %>%
      mutate(
        group_id = paste(
          sprintf("e%02d", entry_id),
          variant,
          group_pattern,
          sprintf("%02d", cell_idx),
          sep = "_"
        )
      )
  }

  cell_notes <-
    terminators %>%
    rowwise() %>%
    mutate(note_idx = list(start_note_idx:end_note_idx)) %>%
    unnest(cols = "note_idx") %>%
    mutate(
      cell_note_idx = as.integer(note_idx - start_note_idx + 1L),
      group_role = case_when(
        cell_note_idx == n_cell_notes ~ "group_end",
        cell_note_idx == n_cell_notes - 1L ~ "penultimate",
        cell_note_idx == 1L ~ "group_first",
        TRUE ~ "interior"
      )
    ) %>%
    ungroup()

  events %>%
    left_join(
      cell_notes,
      by = c("entry_id", "variant", "note_idx")
    ) %>%
    mutate(
      group_role = factor(group_role, levels = subject_542b_role_levels),
      group_pattern_label = unname(subject_542b_pattern_labels[group_pattern]),
      in_grouping_cell = !is.na(group_pattern),
      duration_expansion_outside_pattern = duration_expansion & !in_grouping_cell
    )
}

score_542b_subject_grouping_roles <- function(df_template = load_542b_all_subject_template()) {
  add_grouping_accent_roles(df_template) %>%
    add_542b_subject_grouping_patterns() %>%
    mutate(
      division = if_else(q_track == 0L, "pedals", "manuals"),
      entry_label = paste0(
        "Entry ", sprintf("%02d", entry_id),
        " · bar ", entry_bar_number, " · ", voice
      )
    )
}

inventory_542b_subject_grouping_cells <- function(
  df_roles = score_542b_subject_grouping_roles()
) {
  df_roles %>%
    filter(in_grouping_cell) %>%
    arrange(entry_id, variant, group_id, note_idx) %>%
    group_by(
      entry_id, variant, voice, division, n_notes, group_id,
      group_pattern, group_pattern_label, cell_idx, n_cell_notes
    ) %>%
    summarise(
      start_note_idx = first(note_idx),
      end_note_idx = last(note_idx),
      start_bar = first(bar_number),
      start_beat = first(beat_number),
      end_bar = last(bar_number),
      end_beat = last(beat_number),
      terminator_beat = last(beat_number),
      pitches = paste(pitch_name, collapse = " "),
      duration_grids = paste(
        format(duration_grid, scientific = FALSE, trim = TRUE),
        collapse = " "
      ),
      helper_group_end_on_terminator = last(group_end),
      opening_rule = first(opening_rule),
      .groups = "drop"
    )
}

choose_542b_entry9_variant <- function(df_notes, takes = "take1") {
  filtered <- df_notes %>%
    filter(
      piece == "542b",
      organ %in% c("E", "Q"),
      near(onset_beat, 170.25),
      pitch_score == 79,
      !is.na(onset_sec)
    )

  if (!is.null(takes)) {
    filtered <- filtered %>% filter(take %in% takes)
  }

  filtered %>%
    distinct(performance) %>%
    mutate(entry9_variant = "with_G")
}

match_542b_all_subject_notes <- function(
  df_notes,
  df_template,
  takes = "take1",
  keep_unmatched = TRUE
) {
  df_bars <- df_notes %>%
    filter(piece == "542b", organ %in% subject_542b_organs)

  if (!is.null(takes)) {
    df_bars <- df_bars %>% filter(take %in% takes)
  }

  df_bars <-
    df_bars %>%
    mutate(pitch_score = as.integer(round(pitch_score))) %>%
    add_542b_subject_bar_positions()

  df_entry9 <- choose_542b_entry9_variant(df_bars, takes = takes)

  df_template_by_perf <-
    df_bars %>%
    distinct(performance, performer, organ, take) %>%
    left_join(df_entry9, by = "performance") %>%
    mutate(entry9_variant = if_else(is.na(entry9_variant), "without_G", entry9_variant)) %>%
    crossing(df_template) %>%
    filter(
      (entry_id != 9 & variant == "default") |
        (entry_id == 9 & variant == entry9_variant)
    )

  join_fun <- if (isTRUE(keep_unmatched)) left_join else inner_join

  df_matched <-
    df_template_by_perf %>%
    join_fun(
      df_bars %>%
        select(-any_of(c("bar_number", "beat_number", "bar_position"))),
      by = c("performance", "performer", "organ", "take", "onset_beat", "pitch_score"),
      suffix = c("_template", "")
    ) %>%
    mutate(is_matched = is.finite(onset_sec)) %>%
    filter(
      !is_matched |
        if_else(
          organ == "Q" & q_track == 0,
          !is.na(track) & track == 0,
          organ == "E" | is.na(track) | track != 0
        )
    ) %>%
    distinct(performance, entry_id, note_idx, .keep_all = TRUE)

  if ("duration_beat_template" %in% names(df_matched)) {
    df_matched <- df_matched %>% mutate(duration_beat = duration_beat_template)
  }

  df_matched
}

build_542b_subject_grouping_bundle <- function(
  takes = "take1",
  df_notes = NULL
) {
  if (is.null(df_notes)) {
    df_notes <- read_csv("input/notes.csv", show_col_types = FALSE)
  }
  df_template <- load_542b_all_subject_template()
  df_roles <- score_542b_subject_grouping_roles(df_template)
  df_inventory <- inventory_542b_subject_grouping_cells(df_roles)

  df_matched <- match_542b_all_subject_notes(
    df_notes,
    df_template,
    takes = takes,
    keep_unmatched = TRUE
  )

  df_entry_coverage <- coverage_542b_subject_entries(df_matched)

  df_notes_roles <-
    df_matched %>%
    inner_join(
      df_entry_coverage %>%
        filter(keep_entry) %>%
        select(performance, entry_id),
      by = c("performance", "entry_id")
    ) %>%
    left_join(
      df_roles %>%
        select(
          entry_id, variant, note_idx,
          group_end, penultimate, group_start,
          duration_expansion, duration_run_length, is_last_in_duration_run,
          duration_grid, group_id, group_pattern, group_pattern_label,
          cell_idx, n_cell_notes, start_note_idx, end_note_idx,
          cell_note_idx, group_role, in_grouping_cell,
          duration_expansion_outside_pattern, division, entry_label,
          opening_rule
        ),
      by = c("entry_id", "variant", "note_idx")
    ) %>%
    mutate(
      offset_sec = if_else(
        is.finite(onset_sec) & is.finite(duration_sec),
        onset_sec + duration_sec,
        NA_real_
      )
    )

  df_cell_coverage <- coverage_542b_subject_cells(df_notes_roles)
  df_metrics <- metrics_542b_subject_grouping(
    df_notes_roles,
    df_notes,
    takes = takes
  )
  df_asynchrony <- asynchrony_542b_subject_grouping(
    df_metrics,
    df_notes,
    takes = takes
  )

  list(
    notes = df_notes,
    roles = df_roles,
    inventory = df_inventory,
    entry_coverage = df_entry_coverage,
    cell_coverage = df_cell_coverage,
    notes_roles = df_notes_roles,
    metrics = df_metrics,
    asynchrony = df_asynchrony
  )
}

build_542b_subject_grouping_notes <- function(
  takes = "take1",
  df_notes = NULL
) {
  build_542b_subject_grouping_bundle(takes = takes, df_notes = df_notes)$notes_roles
}

coverage_542b_subject_entries <- function(df_matched) {
  df_matched %>%
    group_by(performance, performer, organ, take, entry_id, variant, n_notes) %>%
    summarise(
      n_matched = sum(is_matched, na.rm = TRUE),
      n_played = sum(is.finite(onset_sec)),
      played_fraction = n_played / first(n_notes),
      .groups = "drop"
    ) %>%
    mutate(keep_entry = played_fraction >= min_played_fraction)
}

coverage_542b_subject_cells <- function(df_notes_roles) {
  df_notes_roles %>%
    filter(in_grouping_cell) %>%
    group_by(
      performance, performer, organ, take, entry_id, variant,
      group_id, group_pattern, group_pattern_label, cell_idx, n_cell_notes
    ) %>%
    summarise(
      n_played = sum(is.finite(onset_sec)),
      played_fraction = n_played / first(n_cell_notes),
      n_complete_metrics = sum(
        is.finite(onset_sec) & is.finite(duration_sec),
        na.rm = TRUE
      ),
      .groups = "drop"
    )
}

subject_542b_performance_tempo <- function(df_notes, takes = "take1") {
  tempo_notes <- df_notes %>%
    filter(piece == "542b", organ %in% subject_542b_organs)

  if (!is.null(takes)) {
    tempo_notes <- tempo_notes %>% filter(take %in% takes)
  }

  tempo_notes %>%
    filter(is.finite(onset_sec), near(onset_beat %% 1, 0)) %>%
    group_by(performance, performer, organ, take, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    arrange(performance, onset_beat) %>%
    group_by(performance, performer, organ, take) %>%
    mutate(
      next_beat = lead(onset_beat),
      next_beat_sec = lead(first_onset_sec),
      beat_delta = next_beat - onset_beat,
      beat_span_sec = next_beat_sec - first_onset_sec
    ) %>%
    summarise(
      ref_onset_beat = first(onset_beat),
      ref_onset_sec = first(first_onset_sec),
      performance_sec_per_beat = median(
        beat_span_sec[
          is.finite(beat_span_sec) &
            beat_span_sec > 0 &
            near(beat_delta, 1)
        ],
        na.rm = TRUE
      ),
      .groups = "drop"
    ) %>%
    filter(is.finite(performance_sec_per_beat), performance_sec_per_beat > 0)
}

# IOI and articulation along the subject line (group-final IOI is to the
# next subject note, which sits outside the grouping cell).
metrics_542b_subject_grouping <- function(
  df_notes_roles,
  df_notes,
  takes = "take1"
) {
  tempo <- subject_542b_performance_tempo(df_notes, takes = takes)

  df_notes_roles %>%
    left_join(tempo, by = c("performance", "performer", "organ", "take")) %>%
    arrange(performance, entry_id, variant, note_idx) %>%
    group_by(performance, performer, organ, take, entry_id, variant) %>%
    mutate(
      next_note_idx = lead(note_idx),
      next_onset_beat = lead(onset_beat),
      next_onset_sec = lead(onset_sec),
      next_pitch_score = lead(pitch_score),
      score_ioi_beat = next_onset_beat - onset_beat,
      performed_ioi_sec = next_onset_sec - onset_sec,
      entry_anchor_i = which(is.finite(onset_sec))[1],
      expected_onset_sec = onset_sec[entry_anchor_i] +
        (onset_beat - onset_beat[entry_anchor_i]) * performance_sec_per_beat,
      onset_dev_sec = onset_sec - expected_onset_sec,
      expected_offset_sec = expected_onset_sec +
        duration_beat * performance_sec_per_beat,
      offset_dev_sec = offset_sec - expected_offset_sec,
      next_expected_onset_sec = onset_sec[entry_anchor_i] +
        (next_onset_beat - onset_beat[entry_anchor_i]) * performance_sec_per_beat,
      next_onset_dev_sec = next_onset_sec - next_expected_onset_sec,
      expected_ioi_sec = score_ioi_beat * performance_sec_per_beat,
      relative_ioi = performed_ioi_sec / expected_ioi_sec,
      log_relative_ioi = log(if_else(relative_ioi > 0, relative_ioi, NA_real_)),
      dev_ioi_sec = performed_ioi_sec - expected_ioi_sec,
      articulation_gap_sec = next_onset_sec - offset_sec,
      overlap_sec = -articulation_gap_sec,
      articulation_pct_of_ioi = 100 * overlap_sec / performed_ioi_sec,
      relative_duration_to_ioi = duration_sec / performed_ioi_sec
    ) %>%
    ungroup() %>%
    mutate(
      metric_row_complete = is.finite(onset_sec) &
        is.finite(duration_sec) &
        (is.na(next_note_idx) | is.finite(next_onset_sec))
    )
}

subject_542b_alignment_label <- function(delta_sec, deadband = subject_542b_asynchrony_deadband_sec) {
  case_when(
    !is.finite(delta_sec) ~ NA_character_,
    abs(delta_sec) < deadband ~ "aligned",
    delta_sec >= deadband ~ "grouping_later",
    TRUE ~ "grouping_earlier"
  )
}

subject_542b_mates_shift_label <- function(dev_sec, deadband = subject_542b_asynchrony_deadband_sec) {
  case_when(
    !is.finite(dev_sec) ~ NA_character_,
    dev_sec >= deadband ~ "mates_late",
    dev_sec <= -deadband ~ "mates_early",
    TRUE ~ "mates_on_time"
  )
}

subject_542b_space_label <- function(alignment, mates_shift) {
  case_when(
    is.na(alignment) | is.na(mates_shift) ~ NA_character_,
    alignment == "aligned" & mates_shift == "mates_late" ~
      "chord_together_late",
    alignment == "aligned" & mates_shift == "mates_early" ~
      "chord_together_early",
    alignment == "aligned" & mates_shift == "mates_on_time" ~
      "chord_together_on_time",
    alignment == "grouping_later" & mates_shift == "mates_on_time" ~
      "grouping_late_alone",
    alignment == "grouping_earlier" & mates_shift == "mates_on_time" ~
      "grouping_early_alone",
    alignment == "grouping_later" & mates_shift == "mates_late" ~
      "both_late_grouping_later",
    alignment == "grouping_earlier" & mates_shift == "mates_early" ~
      "both_early_grouping_earlier",
    alignment == "grouping_later" & mates_shift == "mates_early" ~
      "grouping_late_mates_early",
    alignment == "grouping_earlier" & mates_shift == "mates_late" ~
      "grouping_early_mates_late",
    TRUE ~ paste(alignment, mates_shift, sep = "_")
  )
}

subject_542b_polyphonic_pitches <- function(df_notes, takes = "take1") {
  poly <- df_notes %>%
    filter(
      piece == "542b",
      organ %in% subject_542b_organs,
      is.finite(onset_sec),
      is.finite(pitch_score)
    )

  if (!is.null(takes)) {
    poly <- poly %>% filter(take %in% takes)
  }

  poly %>%
    mutate(
      pitch_score = as.integer(round(pitch_score)),
      offset_sec = onset_sec + duration_sec,
      offset_beat = onset_beat + duration_beat,
      offset_grid = grouping_accents_duration_grid(offset_beat)
    ) %>%
    group_by(performance, performer, organ, take, onset_beat, pitch_score) %>%
    summarise(
      onset_sec = mean(onset_sec, na.rm = TRUE),
      offset_sec = mean(offset_sec, na.rm = TRUE),
      offset_grid = grouping_accents_duration_grid(mean(offset_beat, na.rm = TRUE)),
      .groups = "drop"
    )
}

# Compare each grouping-cell note with other pitches composed to start or
# release at the same score time, and with pitches composed to start when the
# next subject note starts (did the texture wait after a long IOI?).
asynchrony_542b_subject_grouping <- function(
  df_metrics,
  df_notes,
  takes = "take1"
) {
  poly <- subject_542b_polyphonic_pitches(df_notes, takes = takes)

  grouping_notes <-
    df_metrics %>%
    filter(in_grouping_cell, is.finite(onset_sec), is.finite(pitch_score)) %>%
    mutate(
      pitch_score = as.integer(round(pitch_score)),
      next_pitch_score = as.integer(round(next_pitch_score)),
      offset_grid = grouping_accents_duration_grid(onset_beat + duration_beat)
    ) %>%
    mutate(
      row_id = row_number()
    )

  onset_mates <-
    grouping_notes %>%
    select(row_id, performance, onset_beat, pitch_score) %>%
    inner_join(
      poly %>% select(performance, onset_beat, pitch_score, onset_sec),
      by = c("performance", "onset_beat"),
      suffix = c("_subj", ""),
      relationship = "many-to-many"
    ) %>%
    filter(pitch_score != pitch_score_subj) %>%
    group_by(row_id) %>%
    summarise(
      n_onset_mates = n(),
      onset_mates_mean_sec = mean(onset_sec, na.rm = TRUE),
      onset_mates_min_sec = min(onset_sec, na.rm = TRUE),
      onset_mates_max_sec = max(onset_sec, na.rm = TRUE),
      onset_mate_pitches = paste(sort(pitch_score), collapse = " "),
      .groups = "drop"
    )

  offset_mates <-
    grouping_notes %>%
    select(row_id, performance, offset_grid, pitch_score) %>%
    inner_join(
      poly %>% select(performance, offset_grid, pitch_score, offset_sec),
      by = c("performance", "offset_grid"),
      suffix = c("_subj", ""),
      relationship = "many-to-many"
    ) %>%
    filter(pitch_score != pitch_score_subj) %>%
    group_by(row_id) %>%
    summarise(
      n_offset_mates = n(),
      offset_mates_mean_sec = mean(offset_sec, na.rm = TRUE),
      offset_mates_min_sec = min(offset_sec, na.rm = TRUE),
      offset_mates_max_sec = max(offset_sec, na.rm = TRUE),
      offset_mate_pitches = paste(sort(pitch_score), collapse = " "),
      .groups = "drop"
    )

  next_mates <-
    grouping_notes %>%
    filter(is.finite(next_onset_beat), is.finite(next_pitch_score)) %>%
    select(row_id, performance, next_onset_beat, next_pitch_score) %>%
    inner_join(
      poly %>% select(performance, onset_beat, pitch_score, onset_sec),
      by = c("performance", "next_onset_beat" = "onset_beat"),
      relationship = "many-to-many"
    ) %>%
    filter(pitch_score != next_pitch_score) %>%
    group_by(row_id) %>%
    summarise(
      n_next_mates = n(),
      next_mates_mean_sec = mean(onset_sec, na.rm = TRUE),
      next_mates_min_sec = min(onset_sec, na.rm = TRUE),
      next_mates_max_sec = max(onset_sec, na.rm = TRUE),
      next_mate_pitches = paste(sort(pitch_score), collapse = " "),
      .groups = "drop"
    )

  grouping_notes %>%
    left_join(onset_mates, by = "row_id") %>%
    left_join(offset_mates, by = "row_id") %>%
    left_join(next_mates, by = "row_id") %>%
    mutate(
      n_onset_mates = coalesce(n_onset_mates, 0L),
      n_offset_mates = coalesce(n_offset_mates, 0L),
      n_next_mates = coalesce(n_next_mates, 0L),
      has_onset_mates = n_onset_mates >= 1L,
      has_offset_mates = n_offset_mates >= 1L,
      has_next_mates = n_next_mates >= 1L & is.finite(next_onset_sec),
      grouping_minus_mates_onset_sec = onset_sec - onset_mates_mean_sec,
      mates_onset_dev_sec = onset_mates_mean_sec - expected_onset_sec,
      grouping_minus_mates_offset_sec = offset_sec - offset_mates_mean_sec,
      mates_offset_dev_sec = offset_mates_mean_sec - expected_offset_sec,
      next_minus_mates_onset_sec = next_onset_sec - next_mates_mean_sec,
      next_mates_dev_sec = next_mates_mean_sec - next_expected_onset_sec,
      grouping_minus_mates_onset_pct_ioi =
        100 * grouping_minus_mates_onset_sec / performed_ioi_sec,
      grouping_minus_mates_offset_pct_ioi =
        100 * grouping_minus_mates_offset_sec / performed_ioi_sec,
      grouping_minus_mates_onset_pct_expected_ioi =
        100 * grouping_minus_mates_onset_sec / expected_ioi_sec,
      grouping_minus_mates_offset_pct_expected_ioi =
        100 * grouping_minus_mates_offset_sec / expected_ioi_sec,
      next_minus_mates_onset_pct_ioi =
        100 * next_minus_mates_onset_sec / performed_ioi_sec,
      next_minus_mates_onset_pct_expected_ioi =
        100 * next_minus_mates_onset_sec / expected_ioi_sec,
      onset_alignment = subject_542b_alignment_label(grouping_minus_mates_onset_sec),
      onset_mates_shift = subject_542b_mates_shift_label(mates_onset_dev_sec),
      onset_space = subject_542b_space_label(onset_alignment, onset_mates_shift),
      offset_alignment = subject_542b_alignment_label(grouping_minus_mates_offset_sec),
      offset_mates_shift = subject_542b_mates_shift_label(mates_offset_dev_sec),
      offset_space = subject_542b_space_label(offset_alignment, offset_mates_shift),
      next_alignment = subject_542b_alignment_label(next_minus_mates_onset_sec),
      next_mates_shift = subject_542b_mates_shift_label(next_mates_dev_sec),
      next_space = subject_542b_space_label(next_alignment, next_mates_shift)
    ) %>%
    select(-row_id)
}
