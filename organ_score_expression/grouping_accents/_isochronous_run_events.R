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
# Per-piece adapters that put every excerpt into the shared isochronous-run
# event schema. Each adapter supplies chosen score lines plus take-1 E/Q
# performances; cell detection, IOI, articulation, asynchrony, and tempo
# normalisation all come from _isochronous_run_helpers.R so the five analyses
# stay directly comparable.
#
# Source from project root; do not run this file directly.

source("grouping_accents/_isochronous_run_helpers.R")

iso_run_organs <- c("E", "Q")
iso_run_takes <- "take1"

iso_run_piece_settings <- list(
  `542a` = list(
    notes_piece = "542a", piece = "542a", excerpt = "isochronous_runs",
    slug = "542a", beats_per_bar = 4, bar_offset = 0,
    label = "BWV 542a fantasia, annotated lines"
  ),
  `542b_subjects` = list(
    notes_piece = "542b", piece = "542b", excerpt = "subjects/isochronous_runs",
    slug = "542b_subjects", beats_per_bar = 4, bar_offset = 1.5,
    label = "BWV 542b fugue, subject entries"
  ),
  `542b_voices` = list(
    notes_piece = "542b", piece = "542b", excerpt = "voices/isochronous_runs",
    slug = "542b_voices", beats_per_bar = 4, bar_offset = 1.5,
    label = "BWV 542b fugue, whole piece by voice"
  ),
  MI = list(
    notes_piece = "MendelssohnI", piece = "MI", excerpt = "isochronous_runs",
    slug = "MI", beats_per_bar = 4, bar_offset = 0,
    label = "Mendelssohn I, annotated lines"
  ),
  MIV = list(
    notes_piece = "MendelssohnIV", piece = "MIV", excerpt = "isochronous_runs",
    slug = "MIV", beats_per_bar = 4, bar_offset = 0,
    label = "Mendelssohn IV, annotated lines"
  )
)

iso_run_pm4bar_excerpt <- function(key) {
  switch(
    key,
    `542a` = "SENSITIVITY_pm4bar_local_tempo",
    MI = "SENSITIVITY_pm4bar_local_tempo",
    MIV = "SENSITIVITY_pm4bar_local_tempo",
    `542b_subjects` = "subjects/SENSITIVITY_pm4bar_local_tempo",
    `542b_voices` = "voices/SENSITIVITY_pm4bar_local_tempo",
    stop("Unknown iso-run key: ", key)
  )
}

iso_run_load_performance_notes <- function(
  notes_piece,
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }
  df_notes %>%
    filter(
      piece == notes_piece,
      organ %in% iso_run_organs,
      take %in% iso_run_takes
    ) %>%
    mutate(pitch_score = as.integer(round(pitch_score)))
}

# One performed attack per score note per performance. notes.csv keeps
# unmatched score notes with NA onset_sec, and a few partids appear on more
# than one row, which would otherwise create zero-length line IOIs.
iso_run_performance_notes_by_partid <- function(performance_notes) {
  performance_notes %>%
    filter(!is.na(partid)) %>%
    arrange(performance, partid, desc(is.finite(onset_sec)), onset_sec) %>%
    distinct(performance, partid, .keep_all = TRUE)
}

# One score grid per organ. Prefer the piece's official score templates
# (Q groupings selected on Q; E IDs from E). Fall back to each organ's
# first alphabetical take-1 performance if templates are not supplied.
iso_run_organ_score_grid <- function(performance_notes) {
  templates <-
    performance_notes %>%
    distinct(organ, performance) %>%
    group_by(organ) %>%
    summarise(template_performance = sort(performance)[[1]], .groups = "drop")

  performance_notes %>%
    inner_join(templates, by = c("organ", "performance" = "template_performance")) %>%
    filter(!is.na(partid), is.finite(onset_beat), is.finite(pitch_score)) %>%
    transmute(
      organ,
      organ_partid = partid,
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      organ_duration_beat = duration_beat,
      organ_track = track
    ) %>%
    distinct(organ, organ_partid, onset_key, pitch_key, .keep_all = TRUE)
}

iso_run_organ_score_grid_from_templates <- function(organ_templates) {
  bind_rows(lapply(names(organ_templates), function(org) {
    organ_templates[[org]] %>%
      filter(!is.na(partid), is.finite(onset_beat), is.finite(pitch_score)) %>%
      transmute(
        organ = org,
        organ_partid = partid,
        onset_key = round(onset_beat, 6),
        pitch_key = as.integer(round(pitch_score)),
        organ_duration_beat = duration_beat,
        organ_track = track
      ) %>%
      distinct(organ, organ_partid, onset_key, pitch_key, .keep_all = TRUE)
  }))
}

# Q (or other annotation template) already chose the written note. Copy that
# onset + pitch onto each organ's own grid and take that organ's partid.
# Do not reuse Q IDs on E. Pedal notes that E never captured stay unmatched.
# If several organ notes share the same onset and pitch, keep the closest
# notated duration to the annotated note.
iso_run_map_annotated_notes_to_organs <- function(score_cells, organ_grid) {
  annotated <-
    score_cells %>%
    mutate(
      map_row = row_number(),
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score))
    )

  organs <- unique(organ_grid$organ)
  mapped <- bind_rows(lapply(organs, function(this_organ) {
    annotated %>%
      mutate(organ = this_organ) %>%
      left_join(
        organ_grid %>% filter(organ == this_organ) %>% select(-organ),
        by = c("onset_key", "pitch_key"),
        relationship = "many-to-many"
      ) %>%
      group_by(map_row) %>%
      mutate(
        n_organ_candidates = sum(!is.na(organ_partid)),
        duration_distance = abs(organ_duration_beat - duration_beat)
      ) %>%
      arrange(duration_distance, organ_partid, .by_group = TRUE) %>%
      slice(1L) %>%
      ungroup()
  }))

  n_annotated <- nrow(annotated)
  missing <-
    mapped %>%
    filter(is.na(organ_partid)) %>%
    count(organ, voice, name = "n_unmatched")

  if (nrow(missing) > 0) {
    miss_txt <- paste0(
      missing$organ, "/", missing$voice, "=", missing$n_unmatched,
      collapse = "; "
    )
    message(
      "Organ score lookup: ", n_annotated, " annotated notes. Unmatched ",
      "(often E pedal, no separate track): ", miss_txt
    )
  }

  mapped
}

# Attach performed times by written onset + pitch, never by template partid.
# Partids are not stable across 542a (and possibly other) performances, so
# joining 01 n-ids onto 15/14/etc. attached the wrong note and
# produced 10x+ relative IOIs. A complete score × performance grid keeps holes
# as NA instead of letting lead() jump to a later matched note.
iso_run_attach_performances_by_score_position <- function(
  score_cells,
  performance_notes
) {
  score_keep <- c(
    "line_id", "voice", "section", "template_partid", "annotated_group_id",
    "onset_beat", "duration_beat", "pitch_score",
    "cell_id", "cell_idx", "cell_note_idx", "run_role",
    "n_run_notes", "run_duration_beat", "terminator_duration_beat",
    "terminator_ratio", "is_syncopation"
  )
  score_keep <- intersect(score_keep, names(score_cells))

  score_rows <-
    score_cells %>%
    select(all_of(score_keep)) %>%
    mutate(
      .score_row = row_number(),
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score))
    )

  perfs <-
    performance_notes %>%
    distinct(performance, performer, organ, take)

  perf_notes <-
    iso_run_performance_notes_by_partid(performance_notes) %>%
    mutate(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score))
    ) %>%
    select(
      performance, organ, onset_key, pitch_key,
      matched_partid = partid,
      matched_onset_beat = onset_beat,
      matched_duration_beat = duration_beat,
      matched_pitch = pitch_score,
      onset_sec, duration_sec
    )

  joined <-
    score_rows %>%
    cross_join(perfs) %>%
    left_join(
      perf_notes,
      by = c("performance", "organ", "onset_key", "pitch_key"),
      relationship = "many-to-many"
    ) %>%
    mutate(
      score_position_ok = is.na(matched_onset_beat) |
        (
          abs(matched_onset_beat - onset_beat) < iso_run_beat_tolerance &
            as.integer(round(matched_pitch)) == pitch_key
        ),
      duration_distance = abs(matched_duration_beat - duration_beat),
      .same_partid = !is.na(template_partid) & !is.na(matched_partid) &
        template_partid == matched_partid,
      .same_restored = !is.na(matched_partid) &
        grouping_is_restored_partid(template_partid) ==
          grouping_is_restored_partid(matched_partid)
    )

  n_bad <- sum(!joined$score_position_ok, na.rm = TRUE)
  if (n_bad > 0L) {
    message(
      "Rejected ", n_bad,
      " performance-note matches whose onset/pitch did not match the score note."
    )
    joined <- joined %>%
      mutate(
        onset_sec = if_else(score_position_ok, onset_sec, NA_real_),
        duration_sec = if_else(score_position_ok, duration_sec, NA_real_)
      )
  }

  if ("template_partid" %in% names(joined)) {
    n_id_shift <- sum(
      joined$score_position_ok &
        is.finite(joined$onset_sec) &
        !is.na(joined$template_partid) &
        !is.na(joined$matched_partid) &
        joined$template_partid != joined$matched_partid,
      na.rm = TRUE
    )
    if (n_id_shift > 0L) {
      message(
        "Score-position join: ", n_id_shift,
        " notes used a different partid than the annotation template ",
        "(expected when n-ids shift across performances)."
      )
    }
  }

  extra <- setdiff(
    c("template_partid", "annotated_group_id", "is_syncopation"),
    names(joined)
  )
  for (col in extra) {
    joined[[col]] <- if (identical(col, "is_syncopation")) FALSE else NA_character_
  }

  joined %>%
    group_by(.score_row, performance) %>%
    arrange(
      desc(score_position_ok),
      desc(.same_partid),
      desc(.same_restored),
      duration_distance,
      matched_partid,
      .by_group = TRUE
    ) %>%
    slice(1L) %>%
    ungroup() %>%
    transmute(
      line_id, voice, section,
      template_partid,
      annotated_group_id,
      performance, performer, organ, take,
      score_onset_beat = onset_beat,
      score_duration_beat = duration_beat,
      score_pitch = pitch_score,
      score_partid = matched_partid,
      cell_id, cell_idx, cell_note_idx, run_role,
      n_run_notes, run_duration_beat, terminator_duration_beat, terminator_ratio,
      is_syncopation,
      onset_sec, duration_sec
    )
}

# Shared tail for 542b voices (and any other line whose score IDs may drift).
iso_run_build_from_partid_lines <- function(
  score_lines,
  performance_notes,
  settings
) {
  score_cells <- iso_run_score_cells(score_lines, line_cols = "line_id")
  perf_line_notes <- iso_run_attach_performances_by_score_position(
    score_cells,
    performance_notes
  )

  iso_run_attach_performance_metrics(
    perf_line_notes,
    performance_notes,
    beats_per_bar = settings$beats_per_bar,
    bar_offset = settings$bar_offset
  ) %>%
    iso_run_finalise_events(settings$piece, settings$excerpt, settings$label)
}

# Annotated lines (542a / MI / MIV): detect runs on the Q-informed score, then
# attach each organ's performances by written onset and pitch.
iso_run_build_from_annotated_lines <- function(
  score_lines,
  performance_notes,
  settings,
  organ_templates = NULL
) {
  score_cells <- iso_run_score_cells(score_lines, line_cols = "line_id")
  perf_line_notes <- iso_run_attach_performances_by_score_position(
    score_cells,
    performance_notes
  )

  iso_run_attach_performance_metrics(
    perf_line_notes,
    performance_notes,
    beats_per_bar = settings$beats_per_bar,
    bar_offset = settings$bar_offset
  ) %>%
    iso_run_finalise_events(settings$piece, settings$excerpt, settings$label)
}

# ---- 542a, MI, MIV: analyst-annotated lines -------------------------------
#
# The manual builders annotate long chosen lines (chains, trills, cadences,
# pedal spans). Runs are detected inside each annotated line rather than
# treating a whole chain as one cell.

iso_run_manual_sources <- list(
  `542a` = list(
    file = "grouping_accents/542a/_542a_manual_grouping_data.R",
    score_fn = "score_542a_manual_grouping_notes",
    sync_fn = "score_542a_syncopation_events",
    sync_attach_fn = "manual_542a_attach_syncopation_flags",
    template_fn = "load_542a_score_template"
  ),
  MI = list(
    file = "grouping_accents/MI/_MI_manual_grouping_data.R",
    score_fn = "score_mi_manual_grouping_notes",
    sync_fn = "score_mi_syncopation_events",
    sync_attach_fn = "manual_mi_attach_syncopation_flags",
    template_fn = "load_mi_score_template"
  ),
  MIV = list(
    file = "grouping_accents/MIV/_MIV_manual_grouping_data.R",
    score_fn = "score_miv_manual_grouping_notes",
    sync_fn = "score_miv_syncopation_events",
    sync_attach_fn = "manual_miv_attach_syncopation_flags",
    template_fn = "load_miv_score_template"
  )
)

iso_run_events_manual <- function(
  key = c("542a", "MI", "MIV"),
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  key <- match.arg(key)
  src <- iso_run_manual_sources[[key]]
  settings <- iso_run_piece_settings[[key]]
  source(src$file)

  score_template_q <- get(src$template_fn)(notes_path, organ = "Q")
  score_template_e <- get(src$template_fn)(notes_path, organ = "E")
  score_notes <- get(src$score_fn)(score_template = score_template_q)
  sync_events <- get(src$sync_fn)(score_template = score_template_q)
  score_notes <- get(src$sync_attach_fn)(score_notes, sync_events)

  # Annotated groups are concatenated within each voice. A group stops at its
  # terminator, so group-level lines would leave almost every terminator
  # without a successor and therefore without an outgoing interval.
  # Runs are labelled on the Q grouping score. E IDs come from the E
  # template looked up at the same written onset and pitch.
  score_lines <-
    score_notes %>%
    filter(!is.na(template_partid)) %>%
    transmute(
      line_id = voice,
      voice,
      section,
      annotated_group_id = group_id,
      template_partid,
      onset_beat,
      duration_beat,
      pitch_score,
      is_syncopation = coalesce(is_syncopation, FALSE)
    )

  performance_notes <- iso_run_load_performance_notes(
    settings$notes_piece, notes_path, df_notes
  )

  iso_run_build_from_annotated_lines(
    score_lines,
    performance_notes,
    settings,
    organ_templates = list(Q = score_template_q, E = score_template_e)
  )
}

# ---- 542b whole fugue: SATB voices ----------------------------------------

iso_run_events_542b_voices <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  settings <- iso_run_piece_settings[["542b_voices"]]
  source("grouping_accents/542b/voices/_542b_voice_data.R")

  scored <- score_542b_voices(load_542b_score_template(notes_path))

  score_lines <-
    scored$score_notes %>%
    filter(!is.na(score_voice)) %>%
    transmute(
      line_id = score_voice,
      voice = score_voice,
      section = "voice",
      template_partid = partid,
      onset_beat,
      duration_beat,
      pitch_score = pitch_midi,
      is_syncopation = FALSE
    )

  performance_notes <- iso_run_load_performance_notes(
    settings$notes_piece, notes_path, df_notes
  )

  iso_run_build_from_partid_lines(score_lines, performance_notes, settings)
}

# ---- 542b fugue subject entries -------------------------------------------
#
# Subject notes are matched by score onset and pitch (not partid), because the
# same 34-note template recurs in 18 entries across manuals and pedals.

iso_run_events_542b_subjects <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  settings <- iso_run_piece_settings[["542b_subjects"]]
  source("grouping_accents/542b/subjects/_542b_subject_grouping_data.R")

  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }
  performance_notes <- iso_run_load_performance_notes(
    settings$notes_piece, notes_path, df_notes
  )

  df_template <- load_542b_all_subject_template()

  score_lines <-
    df_template %>%
    transmute(
      line_id = paste0(sprintf("e%02d", entry_id), "_", variant),
      entry_id,
      variant,
      note_idx,
      voice,
      section = "subject_entry",
      onset_beat,
      duration_beat,
      pitch_score,
      is_syncopation = FALSE
    )

  score_cells <- iso_run_score_cells(score_lines, line_cols = "line_id")

  df_matched <- match_542b_all_subject_notes(
    df_notes, df_template, takes = iso_run_takes, keep_unmatched = FALSE
  )

  perf_line_notes <-
    score_cells %>%
    select(
      line_id, entry_id, variant, note_idx, voice, section,
      score_onset_beat = onset_beat,
      score_duration_beat = duration_beat,
      score_pitch = pitch_score,
      cell_id, cell_idx, cell_note_idx, run_role,
      n_run_notes, run_duration_beat, terminator_duration_beat, terminator_ratio,
      is_syncopation
    ) %>%
    inner_join(
      df_matched %>%
        filter(is.finite(onset_sec)) %>%
        distinct(performance, entry_id, note_idx, .keep_all = TRUE) %>%
        select(
          performance, performer, organ, take,
          entry_id, variant, note_idx, onset_sec, duration_sec,
          score_partid = partid
        ),
      by = c("entry_id", "variant", "note_idx"),
      relationship = "many-to-many"
    )

  iso_run_attach_performance_metrics(
    perf_line_notes,
    performance_notes,
    beats_per_bar = settings$beats_per_bar,
    bar_offset = settings$bar_offset
  ) %>%
    iso_run_finalise_events(settings$piece, settings$excerpt, settings$label)
}

iso_run_build_events <- function(
  key = c("542a", "MI", "MIV", "542b_subjects", "542b_voices"),
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  key <- match.arg(key)
  switch(
    key,
    `542a` = iso_run_events_manual("542a", notes_path, df_notes),
    MI = iso_run_events_manual("MI", notes_path, df_notes),
    MIV = iso_run_events_manual("MIV", notes_path, df_notes),
    `542b_subjects` = iso_run_events_542b_subjects(notes_path, df_notes),
    `542b_voices` = iso_run_events_542b_voices(notes_path, df_notes)
  )
}
