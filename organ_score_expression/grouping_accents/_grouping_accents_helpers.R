# Shared helpers for chosen-excerpt grouping accents (Drake & Palmer
# duration-run positions on a single line).
# Source from project root; do not run this file directly.

source("tools/output_paths.R")

grouping_accents_expand_ratio <- 2
grouping_accents_rest_gap_beat <- 0.125
grouping_accents_ioi_separator_ratio <- 2
grouping_accents_kth_leap_semitones <- 5
grouping_accents_excerpt_542b_subjects <- "542b/subjects"

# Optional per-group KTH labels. Fill in each piece's override tibble.
grouping_accents_empty_kth_overrides <- function() {
  tibble(
    group_id = character(),
    phrase_id = character(),
    phrase_level = integer(),
    is_movement_final = logical(),
    punctuation_split_after = character(),
    disable_auto_punctuation_split = logical()
  )
}

grouping_accents_kth_override_column_names <- function() {
  c(
    "phrase_id",
    "phrase_level",
    "is_movement_final",
    "punctuation_split_after",
    "disable_auto_punctuation_split"
  )
}

grouping_accents_kth_column_names <- function() {
  c(
    grouping_accents_kth_override_column_names(),
    "phrase_position",
    "is_phrase_start",
    "is_phrase_end",
    "is_phrase_edge",
    "punctuation_id",
    "punctuation_index",
    "is_punctuation_start",
    "is_punctuation_final",
    "interval_from_previous",
    "interval_to_next",
    "is_ascent",
    "ascent_continues",
    "is_leap_into",
    "is_repetition",
    "duration_ratio_previous",
    "is_double_duration_short",
    "is_double_duration_long",
    "is_duration_expansion",
    "is_equal_run_interior",
    "kth_context"
  )
}

grouping_accents_parse_integer_list <- function(text) {
  if (length(text) == 0L || is.na(text[[1]]) || !nzchar(text[[1]])) {
    return(integer())
  }
  parts <- strsplit(as.character(text[[1]]), "[,; ]+")[[1]]
  parts <- parts[nzchar(parts)]
  as.integer(parts)
}

grouping_accents_attach_kth_overrides <- function(definitions, overrides) {
  override_cols <- grouping_accents_kth_override_column_names()
  definitions %>%
    select(-any_of(override_cols)) %>%
    left_join(overrides, by = "group_id") %>%
    mutate(
      phrase_id = as.character(phrase_id),
      phrase_level = as.integer(phrase_level),
      is_movement_final = coalesce(as.logical(is_movement_final), FALSE),
      punctuation_split_after = as.character(punctuation_split_after),
      disable_auto_punctuation_split = coalesce(
        as.logical(disable_auto_punctuation_split),
        FALSE
      )
    )
}

grouping_accents_kth_context_label <- function(...) {
  flags <- list(...)
  n <- length(flags[[1]])
  label_names <- names(flags)
  vapply(seq_len(n), function(i) {
    kept <- label_names[vapply(flags, function(col) isTRUE(col[[i]]), logical(1))]
    if (length(kept) == 0L) "" else paste(kept, collapse = ";")
  }, character(1))
}

# Score-layer KTH rule contexts. Does not change which notes are in a group.
# punctuation_id splits a chain after a 2:1 expansion, before a leap of
# grouping_accents_kth_leap_semitones (unless that leap is onto the long note
# of a 2:1 pair), and after note_order values in punctuation_split_after.
add_kth_rule_context <- function(events) {
  override_cols <- grouping_accents_kth_override_column_names()
  missing_overrides <- setdiff(override_cols, names(events))
  for (col in missing_overrides) {
    events[[col]] <- if (col %in% c("is_movement_final", "disable_auto_punctuation_split")) {
      FALSE
    } else if (identical(col, "phrase_level")) {
      NA_integer_
    } else {
      NA_character_
    }
  }

  if (!"duration_grid" %in% names(events)) {
    events$duration_grid <- grouping_accents_duration_grid(events$duration_beat)
  }

  events %>%
    group_by(group_id) %>%
    arrange(note_order, .by_group = TRUE) %>%
    mutate(
      interval_from_previous = pitch_score - lag(pitch_score),
      interval_to_next = lead(pitch_score) - pitch_score,
      is_ascent = is.finite(interval_from_previous) & interval_from_previous > 0,
      ascent_continues = is.finite(interval_to_next) & interval_to_next > 0,
      is_repetition = is.finite(pitch_score) &
        is.finite(lag(pitch_score)) &
        pitch_score == lag(pitch_score),
      duration_ratio_previous = duration_grid / lag(duration_grid),
      is_double_duration_long = is.finite(duration_ratio_previous) &
        near(duration_ratio_previous, 2),
      is_duration_expansion = is.finite(duration_ratio_previous) &
        duration_ratio_previous >= grouping_accents_expand_ratio,
      is_double_duration_short = lead(is_double_duration_long, default = FALSE),
      is_leap_into = is.finite(interval_from_previous) &
        abs(interval_from_previous) >= grouping_accents_kth_leap_semitones &
        !is_duration_expansion,
      punctuation_manual_start = note_order %in% (
        grouping_accents_parse_integer_list(punctuation_split_after[[1]]) + 1L
      ),
      punctuation_start_raw = note_order == 1L |
        punctuation_manual_start |
        (
          !coalesce(disable_auto_punctuation_split[[1]], FALSE) &
            (is_leap_into | lag(is_duration_expansion, default = FALSE))
        ),
      punctuation_index = cumsum(punctuation_start_raw),
      punctuation_id = paste0(group_id, "__p", sprintf("%02d", punctuation_index))
    ) %>%
    group_by(group_id, punctuation_id) %>%
    mutate(
      is_punctuation_start = note_order == min(note_order),
      is_punctuation_final = note_order == max(note_order)
    ) %>%
    group_by(group_id) %>%
    mutate(
      is_equal_run_interior = is.finite(duration_grid) &
        is.finite(lag(duration_grid)) &
        is.finite(lead(duration_grid)) &
        near(duration_grid, lag(duration_grid)) &
        near(duration_grid, lead(duration_grid)) &
        !is_punctuation_start &
        !is_punctuation_final
    ) %>%
    ungroup() %>%
    group_by(phrase_id) %>%
    mutate(
      phrase_onset_min = if_else(is.na(phrase_id[[1]]), NA_real_, min(onset_beat, na.rm = TRUE)),
      phrase_onset_max = if_else(is.na(phrase_id[[1]]), NA_real_, max(onset_beat, na.rm = TRUE)),
      phrase_position = if_else(
        is.na(phrase_id) |
          !is.finite(phrase_onset_min) |
          !is.finite(phrase_onset_max) |
          near(phrase_onset_min, phrase_onset_max),
        NA_real_,
        (onset_beat - phrase_onset_min) / (phrase_onset_max - phrase_onset_min)
      ),
      is_phrase_start = !is.na(phrase_id) & near(onset_beat, phrase_onset_min),
      is_phrase_end = !is.na(phrase_id) & near(onset_beat, phrase_onset_max),
      is_phrase_edge = is_phrase_start | is_phrase_end
    ) %>%
    ungroup() %>%
    mutate(
      is_phrase_start = coalesce(is_phrase_start, FALSE),
      is_phrase_end = coalesce(is_phrase_end, FALSE),
      is_phrase_edge = coalesce(is_phrase_edge, FALSE),
      kth_context = grouping_accents_kth_context_label(
        punctuation_final = is_punctuation_final,
        double_duration_long = is_double_duration_long,
        double_duration_short = is_double_duration_short,
        duration_expansion = is_duration_expansion,
        equal_run_interior = is_equal_run_interior,
        ascent = is_ascent | ascent_continues,
        repetition = is_repetition,
        phrase_edge = is_phrase_edge,
        movement_final = coalesce(is_movement_final, FALSE) &
          coalesce(is_group_end, FALSE)
      )
    ) %>%
    select(-punctuation_start_raw, -punctuation_manual_start, -phrase_onset_min, -phrase_onset_max)
}

# Snap notated duration onto 1/16 of a crotchet (hemidemisemiquaver grid).
grouping_accents_duration_grid <- function(duration_beat) {
  ifelse(is.finite(duration_beat), round(duration_beat * 16) / 16, NA_real_)
}

grouping_accents_output <- function(piece, excerpt, category, filename) {
  output_path(
    "grouping_accents",
    category,
    filename,
    topic = file.path(piece, excerpt)
  )
}

grouping_paper_fig <- function(filename) {
  paper_fig("grouping_accents", filename)
}

grouping_paper_summary <- function(filename) {
  paper_summary("grouping_accents", filename)
}

grouping_paper_model <- function(filename) {
  paper_model("grouping_accents", filename)
}

# Tracked manuscript copies under figures/ (not gitignored output/).
tracked_manuscript_fig <- function(family, filename) {
  stopifnot(family %in% c("isochronous_runs", "combined"))
  dest <- file.path("figures", family)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  file.path(dest, filename)
}

# Roles are scored along one sequential line (one entry, one voice).
# group_end: long terminator (>= 2x previous) or last of a run of >= 2 equal
#   values before a rest/gap or enlarged IOI (and not merely the note before
#   a long terminator).
# penultimate: attack immediately before a long terminator.
# group_start: first attack of the line, or the attack after a group_end.
add_grouping_accent_roles <- function(
  events,
  group_cols = c("entry_id", "variant")
) {
  events %>%
    arrange(across(all_of(c(group_cols, "note_idx")))) %>%
    group_by(across(all_of(group_cols))) %>%
    mutate(
      duration_grid = grouping_accents_duration_grid(duration_beat),
      previous_onset_beat = lag(onset_beat),
      next_onset_beat = lead(onset_beat),
      previous_duration_grid = lag(duration_grid),
      next_duration_grid = lead(duration_grid),
      previous_ioi_beat = onset_beat - previous_onset_beat,
      next_ioi_beat = next_onset_beat - onset_beat,
      offset_beat = onset_beat + duration_beat,
      rest_gap_beat = pmax(0, next_ioi_beat - duration_grid),
      duration_ratio_previous = duration_grid / previous_duration_grid,
      duration_expansion = is.finite(duration_ratio_previous) &
        duration_ratio_previous >= grouping_accents_expand_ratio,
      ioi_separator_after = is.finite(next_ioi_beat) &
        is.finite(previous_ioi_beat) &
        next_ioi_beat >=
          grouping_accents_ioi_separator_ratio * previous_ioi_beat,
      has_rest_gap_after = is.finite(rest_gap_beat) &
        rest_gap_beat >= grouping_accents_rest_gap_beat,
      duration_run_id = cumsum(
        is.na(duration_grid) |
          is.na(lag(duration_grid)) |
          duration_grid != lag(duration_grid) |
          row_number() == 1L
      )
    ) %>%
    group_by(across(all_of(c(group_cols, "duration_run_id")))) %>%
    mutate(
      duration_run_length = n(),
      is_last_in_duration_run = row_number() == n()
    ) %>%
    group_by(across(all_of(group_cols))) %>%
    mutate(
      group_end = duration_expansion |
        (
          is_last_in_duration_run &
            duration_run_length >= 2L &
            (has_rest_gap_after | ioi_separator_after) &
            !lead(duration_expansion, default = FALSE)
        ),
      penultimate = lead(duration_expansion, default = FALSE),
      group_start = row_number() == 1L |
        lag(group_end, default = FALSE)
    ) %>%
    ungroup()
}

# Restored score rows use partids n9001-n9399 (notes.csv changelog).
grouping_is_restored_partid <- function(partid) {
  !is.na(partid) & str_detect(as.character(partid), "^n9[0-3][0-9]{2}$")
}

# A restored row may enter only the line of its own voice. Pedal claims stay
# on pedal lines. Manual claims stay on that manual line. Middle/Bottom are
# the lower manual strand (tenor/bass), not an alto claim.
grouping_line_accepts_score_voice <- function(line_voice, score_voice) {
  line <- as.character(line_voice)[1]
  sv <- as.character(score_voice)
  if (identical(line, "Pedal")) {
    return(!is.na(sv) & sv == "Pedal")
  }
  if (line %in% c("Soprano", "Top")) {
    return(!is.na(sv) & sv == "Soprano")
  }
  if (line %in% c("Alto", "Lower alto", "Alto 1", "Alto 2")) {
    return(!is.na(sv) & sv %in% c("Alto", "Alto 1", "Alto 2"))
  }
  if (line %in% c("Tenor", "Middle", "Bottom", "Bass")) {
    return(!is.na(sv) & sv %in% c("Tenor", "Bass"))
  }
  rep(FALSE, length(sv))
}

grouping_drop_other_voice_restored <- function(data, line_voice) {
  if (is.null(data) || !nrow(data) || !"partid" %in% names(data)) {
    return(data)
  }
  restored <- grouping_is_restored_partid(data$partid)
  if (!any(restored, na.rm = TRUE)) {
    return(data)
  }
  if (!"score_voice" %in% names(data)) {
    if (identical(as.character(line_voice)[1], "Pedal")) {
      return(data)
    }
    return(data[!restored, , drop = FALSE])
  }
  ok <- !restored | grouping_line_accepts_score_voice(line_voice, data$score_voice)
  ok[is.na(ok)] <- FALSE
  data[ok, , drop = FALSE]
}

# Voice claims, attached once so line selection can see them. Explicit partid
# lists are not rewritten here.
grouping_attach_claimed_voice <- function(score_template, piece) {
  assign_fn <- switch(
    piece,
    `542a` = {
      if (!exists("assign_542a_score_voices", mode = "function")) {
        source("grouping_accents/542a/voices/_542a_voice_data.R")
      }
      assign_542a_score_voices
    },
    MendelssohnI = {
      if (!exists("assign_mi_score_voices", mode = "function")) {
        source("grouping_accents/MI/voices/_MI_voice_data.R")
      }
      assign_mi_score_voices
    },
    MendelssohnIV = {
      if (!exists("assign_miv_score_voices", mode = "function")) {
        source("grouping_accents/MIV/voices/_MIV_voice_data.R")
      }
      assign_miv_score_voices
    },
    stop("No voice assigner for piece: ", piece, call. = FALSE)
  )
  assigned <- if (identical(piece, "542a")) {
    assign_fn(score_template, use_iso_run_lookup = FALSE)
  } else {
    assign_fn(score_template)
  }
  if (is.list(assigned) && !is.data.frame(assigned)) {
    assigned <- assigned$score
  }
  if ("is_shared_copy" %in% names(assigned)) {
    assigned <- assigned %>% filter(!is_shared_copy)
  }
  voices <- assigned %>%
    filter(!is.na(partid)) %>%
    group_by(partid) %>%
    summarise(
      score_voice = {
        keep <- score_voice[!is.na(score_voice)]
        if (length(unique(keep)) == 1L) unique(keep) else NA_character_
      },
      .groups = "drop"
    )
  score_template %>%
    select(-any_of("score_voice")) %>%
    left_join(voices, by = "partid")
}

# Copy Q-selected grouping notes onto another organ's score grid. The written
# onset and pitch come from the Q grouping; the organ's own `partid` is used.
# Do not reuse Q IDs on E. When two notes share the onset and pitch, prefer
# the row with the same restored/original status as the Q note, then duration.
grouping_accents_transfer_q_notes_to_organ_template <- function(
  q_notes,
  organ_template,
  organ = "E",
  q_partid_col = "template_partid"
) {
  if (!q_partid_col %in% names(q_notes)) {
    stop("Q grouping notes must have a ", q_partid_col, " column.", call. = FALSE)
  }

  annotated <-
    q_notes %>%
    mutate(
      map_row = row_number(),
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      q_template_partid = .data[[q_partid_col]]
    )

  grid <-
    organ_template %>%
    filter(!is.na(partid), is.finite(onset_beat), is.finite(pitch_score)) %>%
    transmute(
      organ_partid = partid,
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      organ_duration_beat = duration_beat,
      organ_track = track
    ) %>%
    distinct(organ_partid, onset_key, pitch_key, .keep_all = TRUE)

  mapped <-
    annotated %>%
    left_join(
      grid,
      by = c("onset_key", "pitch_key"),
      relationship = "many-to-many"
    ) %>%
    group_by(map_row) %>%
    mutate(
      n_organ_candidates = sum(!is.na(organ_partid)),
      duration_distance = abs(organ_duration_beat - duration_beat),
      .same_restored = !is.na(organ_partid) &
        grouping_is_restored_partid(organ_partid) ==
          grouping_is_restored_partid(q_template_partid)
    ) %>%
    arrange(desc(.same_restored), duration_distance, organ_partid, .by_group = TRUE) %>%
    slice(1L) %>%
    ungroup() %>%
    mutate(
      template_organ = organ,
      template_partid = organ_partid,
      track = coalesce(organ_track, track),
      organ_matched = !is.na(organ_partid)
    ) %>%
    select(
      -map_row, -onset_key, -pitch_key, -organ_partid,
      -organ_duration_beat, -organ_track, -duration_distance, -.same_restored
    )

  n_unmatched <- sum(!mapped$organ_matched)
  if (n_unmatched > 0) {
    by_voice <-
      mapped %>%
      filter(!organ_matched) %>%
      count(voice, name = "n")
    miss_txt <- paste0(by_voice$voice, "=", by_voice$n, collapse = "; ")
    message(
      organ, " template from Q groupings: ", nrow(mapped), " notes, ",
      n_unmatched, " unmatched (", miss_txt, ")."
    )
  }

  mapped
}
