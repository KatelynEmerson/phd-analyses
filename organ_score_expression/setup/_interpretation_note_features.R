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

# Interpretation feature table.
#
# The wide table keeps the analysis grain fixed at one row per score note in one
# performance. It is stored as Parquet so later regressions can read selected
# columns. Score-derived annotations (manual or automatic) are stored in a
# separate narrow CSV, then summarised onto the wide table without dropping or
# duplicating notes. Outcomes remain NA where a performed value is unavailable.
#
# The rebuild fits the previous-bar IBI shape threshold once on the pieces in
# the call (all four by default), then builds one piece at a time. Each stage
# is cached under input/cache/ and reused when its fingerprint matches.

interpretation_note_features_path <- "input/df_interpretation_note_features.parquet"
interpretation_note_annotations_path <- "input/df_interpretation_note_annotations.csv"

# Default corpus for this repo. notes.csv may still contain MII/MIII; drop them.
interpretation_corpus_pieces <- c("542a", "542b", "MendelssohnI", "MendelssohnIV")

read_interpretation_note_features <- function(columns = NULL) {
  if (is.null(columns)) {
    return(arrow::read_parquet(interpretation_note_features_path))
  }
  arrow::read_parquet(
    interpretation_note_features_path,
    col_select = tidyselect::all_of(columns)
  )
}

# Articulation on this table uses the next onset on the same organ division.
# Keep a note only when that next onset is composed at this note's offset
# (score_gap_beat = next_onset_beat - offset_beat). Composed overlaps and
# rests are a different score situation and are left out. 1e-6 beats is
# subtraction dust, well below a demisemiquaver.
interpretation_abutted_score_gap_tol <- 1e-6

filter_interpretation_abutted_articulation <- function(features) {
  features %>%
    filter(
      is.finite(score_gap_beat),
      abs(score_gap_beat) <= interpretation_abutted_score_gap_tol
    )
}

# Source from project root; prefer setup/df_interpretation_note_features.R.

source("setup/_note_articulation_features.R")
source("grouping_accents/_isochronous_run_events.R")
source("grouping_accents/542a/phrases/_542a_phrase_spans.R")
source("grouping_accents/542a/phrases/_542a_cadences.R")
source("grouping_accents/542a/chords/_542a_diminished_chords.R")
source("grouping_accents/MI/chords/_MI_diminished_chords.R")
source("grouping_accents/MIV/chords/_MIV_diminished_chords.R")
source("grouping_accents/542b/chords/_542b_diminished_chords.R")
source("grouping_accents/MI/phrases/_MI_phrase_spans.R")
source("grouping_accents/MI/phrases/_MI_cadences.R")
source("grouping_accents/MIV/phrases/_MIV_cadences.R")
source("grouping_accents/MIV/phrases/_MIV_phrase_spans.R")
source("grouping_accents/542b/phrases/_542b_phrase_spans.R")

interpretation_iso_run_keys <- c("542a", "MI", "MIV", "542b_subjects", "542b_voices")

interpretation_piece_from_iso_key <- function(key) {
  settings <- iso_run_piece_settings[[key]]
  if (is.null(settings)) {
    return(NA_character_)
  }
  settings$notes_piece
}

interpretation_annotation_method <- function(key) {
  case_when(
    key %in% c("542a", "MI", "MIV") ~ "manual_line_annotations_run_detected",
    key == "542b_subjects" ~ "automatic_subject_template_run_detected",
    key == "542b_voices" ~ "automatic_voice_run_detected",
    TRUE ~ "unknown"
  )
}

interpretation_annotation_source <- function(key) {
  case_when(
    key == "542a" ~ "manual_542a",
    key == "MI" ~ "manual_MI",
    key == "MIV" ~ "manual_MIV",
    key == "542b_subjects" ~ "auto_542b_subjects",
    key == "542b_voices" ~ "auto_542b_voices",
    TRUE ~ key
  )
}

interpretation_role_label <- function(run_role) {
  case_when(
    run_role == "run_start" ~ "group_start",
    run_role == "interior" ~ "interior",
    run_role == "penultimate" ~ "penultimate",
    run_role == "run_end" ~ "terminator",
    TRUE ~ NA_character_
  )
}

interpretation_collapse_unique <- function(x) {
  x <- sort(unique(as.character(x[!is.na(x) & nzchar(as.character(x))])))
  if (length(x) == 0) {
    return(NA_character_)
  }
  paste(x, collapse = ";")
}

interpretation_first_non_missing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(NA)
  }
  x[[1]]
}

interpretation_unique_numeric <- function(x) {
  x <- unique(as.numeric(x[!is.na(x)]))
  if (length(x) == 0) {
    return(NA_real_)
  }
  if (length(x) > 1) {
    return(NA_real_)
  }
  x[[1]]
}

interpretation_unique_logical <- function(x) {
  x <- unique(x[!is.na(x)])
  if (length(x) == 0) {
    return(NA)
  }
  if (length(x) > 1) {
    return(NA)
  }
  x[[1]]
}

interpretation_unique_character <- function(x) {
  x <- unique(as.character(x[!is.na(x) & nzchar(as.character(x))]))
  if (length(x) == 0) {
    return(NA_character_)
  }
  if (length(x) > 1) {
    return(NA_character_)
  }
  x[[1]]
}

# |ΔMIDI| along each score_voice stream, plus the signed step to the next
# attack (positive = ascending). Previous/next are the
# adjacent attacks in that voice only when they abut or overlap in the
# score (next onset ≤ previous offset). A gap after the previous offset is
# a rest: from_prev on the re-entry and to_next on the exit are NA.
# Same-onset doubles in one voice (rare) leave the interval NA. Shared
# Pedal+Soprano notes keep one interval per voice copy on the annotation table.
# A gap after the previous offset counts as a rest. Tiny encoding slack
# (well below a demisemiquaver, 0.125) is ignored.
interpretation_score_voice_rest_gap <- 0.1
# Bisesi, MacRitchie & Parncutt (2019) window and product, equal peak/valley
# weights: I1 = pitch − local mean; I2 = incoming leap (semitones). Combined
# score is I1 × |I2| / N so the sign is peak (+) vs valley (−) and leap size
# enters only as distance. Their 0.7 / 0.2 down-weights, CS<1 cutoff, cap at 5,
# and stepwise-middle zero are not applied. Local mean = same-voice attacks
# from the barline two bars before this onset, else the last 10 previous.
interpretation_bisesi_n <- 2.5
interpretation_bisesi_window_notes <- 10L

interpretation_piece_bar_offset <- function(piece) {
  if_else(as.character(piece) == "542b", 1.5, 0)
}

interpretation_local_mean_pitch <- function(onset, pitch, bar_number, bar_offset) {
  n <- length(onset)
  out <- rep(NA_real_, n)
  if (n == 0L) {
    return(out)
  }
  for (i in seq_len(n)) {
    t0 <- (bar_number[i] - 3) * 4 - bar_offset[i]
    prev <- which(onset < onset[i] & onset >= t0)
    if (length(prev) < interpretation_bisesi_window_notes) {
      hist <- which(onset < onset[i])
      if (length(hist) > interpretation_bisesi_window_notes) {
        hist <- hist[(length(hist) - interpretation_bisesi_window_notes + 1):length(hist)]
      }
      prev <- hist
    }
    if (length(prev) > 0) {
      out[i] <- mean(pitch[prev], na.rm = TRUE)
    }
  }
  out
}

add_interpretation_score_voice_intervals <- function(voice_annotations) {
  if (nrow(voice_annotations) == 0) {
    return(voice_annotations)
  }

  attacks <-
    voice_annotations %>%
    group_by(performance, organ, take, score_voice, score_onset_beat) %>%
    summarise(
      piece = dplyr::first(piece),
      n_pitches = n_distinct(score_pitch),
      attack_pitch = if_else(
        n_distinct(score_pitch) == 1L,
        as.integer(min(score_pitch)),
        NA_integer_
      ),
      attack_offset_beat = max(score_onset_beat + score_duration_beat, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    group_by(performance, organ, take, score_voice) %>%
    arrange(score_onset_beat, .by_group = TRUE) %>%
    mutate(
      prev_pitch = lag(attack_pitch),
      next_pitch = lead(attack_pitch),
      rest_before = !is.na(lag(attack_offset_beat)) &
        (score_onset_beat - lag(attack_offset_beat) > interpretation_score_voice_rest_gap),
      rest_after = !is.na(lead(score_onset_beat)) &
        (lead(score_onset_beat) - attack_offset_beat > interpretation_score_voice_rest_gap),
      score_voice_interval_from_prev_semitones = if_else(
        rest_before | is.na(prev_pitch) | is.na(attack_pitch),
        NA_real_,
        abs(as.numeric(attack_pitch) - as.numeric(prev_pitch))
      ),
      score_voice_interval_to_next_semitones = if_else(
        rest_after | is.na(next_pitch) | is.na(attack_pitch),
        NA_real_,
        abs(as.numeric(next_pitch) - as.numeric(attack_pitch))
      ),
      score_voice_interval_to_next_signed_semitones = if_else(
        rest_after | is.na(next_pitch) | is.na(attack_pitch),
        NA_real_,
        as.numeric(next_pitch) - as.numeric(attack_pitch)
      ),
      step_from_prev = if_else(
        rest_before | is.na(prev_pitch) | is.na(attack_pitch),
        NA_real_,
        sign(as.numeric(attack_pitch) - as.numeric(prev_pitch))
      ),
      lag_step = lag(step_from_prev),
      score_voice_direction_change = if_else(
        is.na(step_from_prev) | is.na(lag_step) |
          near(step_from_prev, 0) | near(lag_step, 0),
        as.logical(NA),
        step_from_prev != lag_step
      ),
      score_voice_direction_change_kind = if_else(
        is.na(score_voice_direction_change) | !score_voice_direction_change,
        as.character(NA),
        if_else(
          lag_step > 0,
          "ascent_to_descent",
          "descent_to_ascent"
        )
      ),
      score_voice_is_higher_than_prev = if_else(
        is.na(step_from_prev) | near(step_from_prev, 0),
        as.logical(NA),
        step_from_prev > 0
      ),
      bar_offset_beat = interpretation_piece_bar_offset(piece),
      bar_number = floor((score_onset_beat + bar_offset_beat) / 4) + 1,
      score_voice_local_mean_pitch = interpretation_local_mean_pitch(
        score_onset_beat,
        as.numeric(attack_pitch),
        bar_number,
        bar_offset_beat
      ),
      i1 = as.numeric(attack_pitch) - score_voice_local_mean_pitch,
      i2 = if_else(
        rest_before | is.na(prev_pitch) | is.na(attack_pitch),
        NA_real_,
        as.numeric(attack_pitch) - as.numeric(prev_pitch)
      ),
      score_voice_melodic_accent_cs1 = i1,
      score_voice_melodic_accent_cs2 = i2,
      score_voice_melodic_accent_cs = if_else(
        is.na(i1) | is.na(i2),
        NA_real_,
        i1 * abs(i2) / interpretation_bisesi_n
      ),
      score_voice_melodic_accent_salience = score_voice_melodic_accent_cs
    ) %>%
    ungroup() %>%
    select(
      performance, organ, take, score_voice, score_onset_beat,
      score_voice_interval_from_prev_semitones,
      score_voice_interval_to_next_semitones,
      score_voice_interval_to_next_signed_semitones,
      score_voice_direction_change,
      score_voice_direction_change_kind,
      score_voice_is_higher_than_prev,
      score_voice_local_mean_pitch,
      score_voice_melodic_accent_cs1,
      score_voice_melodic_accent_cs2,
      score_voice_melodic_accent_cs,
      score_voice_melodic_accent_salience
    )

  voice_annotations %>%
    left_join(
      attacks,
      by = c("performance", "organ", "take", "score_voice", "score_onset_beat")
    )
}

# Filter keys for the single wide spreadsheet (performer × movement × organ × take).
interpretation_attach_filter_columns <- function(features) {
  features %>%
    mutate(
      movement = coalesce(piece_label, note_articulation_piece_label(piece)),
      take_number = as.integer(str_remove(as.character(take), "^take"))
    ) %>%
    select(
      annotation_row_grain,
      performer, movement, organ, take_number,
      piece, piece_label, composer, take, performance,
      everything()
    )
}

write_interpretation_note_features <- function(features, annotations) {
  features <- interpretation_attach_filter_columns(features)
  arrow::write_parquet(
    features,
    interpretation_note_features_path,
    compression = "zstd"
  )
  # Previous layout wrote a ~1.2 GB CSV. Drop it so a rebuild cannot leave
  # a stale copy beside the Parquet table.
  leftover_csv <- "input/df_interpretation_note_features.csv"
  if (file.exists(leftover_csv)) {
    unlink(leftover_csv)
  }
  write_csv(annotations, interpretation_note_annotations_path)
  invisible(features)
}

build_interpretation_iso_run_annotations <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL,
  keys = interpretation_iso_run_keys
) {
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }

  bind_rows(lapply(keys, function(key) {
    events <- iso_run_build_events(key, notes_path = notes_path, df_notes = df_notes)

    events %>%
      filter(!is.na(run_role)) %>%
      transmute(
        annotation_family = "isochronous_run",
        annotation_key = key,
        annotation_source = interpretation_annotation_source(key),
        annotation_method = interpretation_annotation_method(key),
        piece = interpretation_piece_from_iso_key(key),
        performance,
        performer,
        organ,
        take,
        score_onset_beat = round(score_onset_beat, 8),
        score_duration_beat = round(score_duration_beat, 8),
        score_pitch = as.integer(round(score_pitch)),
        score_row_key = if_else(
          is.na(score_partid),
          NA_character_,
          interpretation_score_row_key(score_partid)
        ),
        line_id,
        voice,
        section,
        cell_id,
        cell_idx,
        cell_note_idx,
        iso_run_role_raw = as.character(run_role),
        iso_run_role = interpretation_role_label(as.character(run_role)),
        iso_run_n_run_notes = n_run_notes,
        iso_run_duration_beat = run_duration_beat,
        iso_run_terminator_duration_beat = terminator_duration_beat,
        iso_run_terminator_ratio = terminator_ratio,
        iso_run_is_syncopation = coalesce(is_syncopation, FALSE)
      )
  }))
}

# Score notes restored on 2026-11-17 carry partids n9001-n9399 (notes.csv
# changelog). Where one shares an onset and pitch with an original note (Pedal
# and manual on one pitch, or Swell and Great), annotations keyed only by
# onset, duration and pitch would land on both rows. score_row_key keeps them
# apart: "orig" for original rows, the partid for restored ones.
interpretation_score_row_key <- function(partid) {
  if_else(!is.na(partid) & str_detect(partid, "^n9[0-3][0-9]{2}$"), partid, "orig")
}

# Restored rows that share an onset and pitch with an original row in the same
# performance. A run line keeps a restored row only when that row is the
# line's own voice; score_row_key stops the two rows sharing one annotation.
interpretation_partnered_restored <- function(df) {
  df %>%
    mutate(.restored = interpretation_score_row_key(partid) != "orig") %>%
    group_by(performance, .ok = round(onset_beat, 6), .pk = as.integer(round(pitch_score))) %>%
    mutate(partnered_restored = .restored & any(!.restored)) %>%
    ungroup() %>%
    select(-.restored, -.ok, -.pk)
}

summarise_interpretation_annotations <- function(annotations) {
  annotations %>%
    group_by(
      performance, organ, take,
      score_onset_beat, score_duration_beat, score_pitch, score_row_key
    ) %>%
    summarise(
      in_isochronous_run = TRUE,
      iso_run_role = interpretation_collapse_unique(iso_run_role),
      iso_run_role_raw = interpretation_collapse_unique(iso_run_role_raw),
      iso_run_annotation_source = interpretation_collapse_unique(annotation_source),
      iso_run_annotation_method = interpretation_collapse_unique(annotation_method),
      iso_run_annotation_key = interpretation_collapse_unique(annotation_key),
      iso_run_line_id = interpretation_collapse_unique(line_id),
      iso_run_voice = interpretation_collapse_unique(voice),
      iso_run_section = interpretation_collapse_unique(section),
      iso_run_cell_id = interpretation_collapse_unique(cell_id),
      iso_run_cell_idx = interpretation_collapse_unique(cell_idx),
      iso_run_cell_note_idx = interpretation_collapse_unique(cell_note_idx),
      iso_run_n_run_notes = interpretation_first_non_missing(iso_run_n_run_notes),
      iso_run_duration_beat = interpretation_first_non_missing(iso_run_duration_beat),
      iso_run_terminator_duration_beat =
        interpretation_first_non_missing(iso_run_terminator_duration_beat),
      iso_run_terminator_ratio =
        interpretation_first_non_missing(iso_run_terminator_ratio),
      iso_run_is_syncopation = any(iso_run_is_syncopation %in% TRUE),
      n_iso_run_annotations = n(),
      .groups = "drop"
    )
}

# Cache: input/cache/<stage>.rds plus <stage>.fingerprint (md5 of the files
# that stage reads or sources, and the arguments that change its rows).
interpretation_cache_dir <- "input/cache"

# Iso annotation order in the narrow CSV. 542b is subjects then voices.
interpretation_iso_piece_order <- c(
  "542a", "MendelssohnI", "MendelssohnIV", "542b"
)

interpretation_phrase_chord_files <- function(notes_piece) {
  switch(
    notes_piece,
    `542a` = c(
      "grouping_accents/542a/phrases/_542a_phrase_spans.R",
      "grouping_accents/542a/phrases/_542a_cadences.R",
      "grouping_accents/542a/chords/_542a_diminished_chords.R"
    ),
    `542b` = c(
      "grouping_accents/542b/phrases/_542b_phrase_spans.R",
      "grouping_accents/542b/chords/_542b_diminished_chords.R"
    ),
    MendelssohnI = c(
      "grouping_accents/MI/phrases/_MI_phrase_spans.R",
      "grouping_accents/MI/phrases/_MI_cadences.R",
      "grouping_accents/MI/chords/_MI_diminished_chords.R"
    ),
    MendelssohnIV = c(
      "grouping_accents/MIV/phrases/_MIV_phrase_spans.R",
      "grouping_accents/MIV/phrases/_MIV_cadences.R",
      "grouping_accents/MIV/chords/_MIV_diminished_chords.R"
    ),
    stop("No phrase or chord files for piece: ", notes_piece, call. = FALSE)
  )
}

# attach_interpretation_phrases() and attach_interpretation_diminished_chords()
# evaluate every piece's lists, whichever piece the features stage is building.
interpretation_all_phrase_chord_files <- function() {
  unique(unlist(
    lapply(interpretation_corpus_pieces, interpretation_phrase_chord_files),
    use.names = FALSE
  ))
}

interpretation_iso_files <- function(notes_piece, notes_path) {
  extra <- switch(
    notes_piece,
    `542a` = "grouping_accents/542a/_542a_manual_grouping_data.R",
    MendelssohnI = "grouping_accents/MI/_MI_manual_grouping_data.R",
    MendelssohnIV = "grouping_accents/MIV/_MIV_manual_grouping_data.R",
    `542b` = c(
      "grouping_accents/542b/subjects/_542b_subject_grouping_data.R",
      "grouping_accents/542b/voices/_542b_voice_data.R",
      "input/df_542b_all_subject_entries_template.csv"
    ),
    stop("No iso-run files for piece: ", notes_piece, call. = FALSE)
  )
  c(
    "setup/_interpretation_note_features.R",
    "grouping_accents/_isochronous_run_events.R",
    "grouping_accents/_isochronous_run_helpers.R",
    "grouping_accents/_grouping_accents_helpers.R",
    "tools/output_paths.R",
    "tools/playing_technique_colours.R",
    notes_path,
    extra
  )
}

interpretation_voice_files <- function(notes_path) {
  c(
    "setup/_interpretation_note_features.R",
    notes_path,
    "grouping_accents/542a/voices/_542a_voice_data.R",
    "grouping_accents/542a/_542a_manual_grouping_data.R",
    "grouping_accents/542b/voices/_542b_voice_data.R",
    "grouping_accents/MI/voices/_MI_voice_data.R",
    "grouping_accents/MI/_MI_manual_grouping_data.R",
    "grouping_accents/MI/voices/_MI_voice_claims.R",
    "grouping_accents/MIV/voices/_MIV_voice_data.R",
    "grouping_accents/MIV/_MIV_manual_grouping_data.R",
    "grouping_accents/MIV/voices/_MIV_voice_claims.R",
    "grouping_accents/_grouping_accents_helpers.R",
    "tools/output_paths.R"
  )
}

interpretation_fmt_args <- function(parts) {
  paste(vapply(names(parts), function(nm) {
    value <- parts[[nm]]
    if (is.null(value)) {
      shown <- "NULL"
    } else {
      shown <- paste(as.character(value), collapse = ",")
    }
    paste0(nm, "=", shown)
  }, character(1)), collapse = ";")
}

interpretation_fingerprint_text <- function(files, args) {
  files <- unique(files)
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop(
      "Missing cache fingerprint input: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  sums <- unname(tools::md5sum(files))
  paste(
    c(paste("args", args, sep = "\t"), paste(files, sums, sep = "\t")),
    collapse = "\n"
  )
}

interpretation_parse_fingerprint <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) {
    return(stats::setNames(character(), character()))
  }
  parts <- strsplit(lines, "\t", fixed = TRUE)
  keys <- vapply(parts, function(p) p[[1]], character(1))
  vals <- vapply(parts, function(p) paste(p[-1], collapse = "\t"), character(1))
  stats::setNames(vals, keys)
}

interpretation_fingerprint_why <- function(old_text, new_text) {
  old <- interpretation_parse_fingerprint(old_text)
  new <- interpretation_parse_fingerprint(new_text)
  shared <- intersect(names(old), names(new))
  changed <- shared[old[shared] != new[shared]]
  added <- setdiff(names(new), names(old))
  removed <- setdiff(names(old), names(new))
  bits <- c(
    if (length(changed)) paste0("changed: ", paste(changed, collapse = ", ")),
    if (length(added)) paste0("added: ", paste(added, collapse = ", ")),
    if (length(removed)) paste0("removed: ", paste(removed, collapse = ", "))
  )
  if (length(bits) == 0) "fingerprint changed" else paste(bits, collapse = "; ")
}

interpretation_resolve_stage <- function(
  stage,
  fingerprint,
  force,
  force_stages,
  build,
  keep = FALSE
) {
  dir.create(interpretation_cache_dir, recursive = TRUE, showWarnings = FALSE)
  rds <- file.path(interpretation_cache_dir, paste0(stage, ".rds"))
  fp_path <- file.path(interpretation_cache_dir, paste0(stage, ".fingerprint"))
  reason <- NULL
  if (isTRUE(force)) {
    reason <- "force = TRUE"
  } else if (length(force_stages) > 0 && stage %in% force_stages) {
    reason <- "named in force_stages"
  } else if (!file.exists(rds) || !file.exists(fp_path)) {
    reason <- "no cached stage"
  } else {
    old <- paste(readLines(fp_path, warn = FALSE), collapse = "\n")
    if (!identical(old, fingerprint)) {
      reason <- interpretation_fingerprint_why(old, fingerprint)
    }
  }
  if (is.null(reason)) {
    message(stage, ": REUSED (fingerprint matched)")
    value <- if (isTRUE(keep)) readRDS(rds) else NULL
    return(list(
      result = "REUSED",
      why = "fingerprint matched",
      value = value,
      rds = rds
    ))
  }
  message(stage, ": REBUILT (", reason, ")")
  value <- build()
  saveRDS(value, rds)
  writeLines(fingerprint, fp_path)
  if (!isTRUE(keep)) {
    rm(value)
    gc(verbose = FALSE)
    value <- NULL
  }
  list(result = "REBUILT", why = reason, value = value, rds = rds)
}

interpretation_print_stage_log <- function(log) {
  cat("\nstage\tresult\twhy\n")
  for (i in seq_len(nrow(log))) {
    cat(log$stage[[i]], log$result[[i]], log$why[[i]], sep = "\t")
    cat("\n")
  }
}

# Previous-bar profiles for every requested piece in one call, then the
# existing 2-means threshold. One call keeps the same bars, in the same
# order, as today's full build_note_articulation_features().
build_interpretation_ibi_shape_fit <- function(
  notes_path,
  organs,
  takes,
  pieces,
  release_flags_path,
  blip_merges_path
) {
  profiles <- build_note_articulation_features(
    notes_path = notes_path,
    organs = organs,
    takes = takes,
    pieces = pieces,
    release_flags_path = release_flags_path,
    blip_merges_path = blip_merges_path,
    return_prev_bar_profiles = TRUE
  )
  gc(verbose = FALSE)
  x <- as.matrix(profiles[, c("rel_1", "rel_2", "rel_3", "rel_4")])
  n_bars <- nrow(x)
  rm(profiles)
  assigned <- assign_ibi_shape_templates(x)
  rm(x)
  list(
    mag_threshold = unname(assigned$mag_threshold),
    n_bars = as.integer(n_bars),
    pieces = as.character(pieces)
  )
}

build_interpretation_piece_base <- function(
  notes_piece,
  notes_path,
  organs,
  takes,
  mag_threshold,
  release_flags_path,
  blip_merges_path
) {
  build_note_articulation_features(
    notes_path = notes_path,
    organs = organs,
    takes = takes,
    pieces = notes_piece,
    release_flags_path = release_flags_path,
    blip_merges_path = blip_merges_path,
    mag_threshold = mag_threshold
  ) %>%
    mutate(
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat = round(duration_beat, 8),
      score_pitch = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid)
    ) %>%
    interpretation_partnered_restored()
}

build_interpretation_piece_iso <- function(notes_piece, notes_path, keys) {
  df_notes <- read_csv(notes_path, show_col_types = FALSE)
  df_notes <- df_notes[df_notes$piece == notes_piece, , drop = FALSE]
  out <- build_interpretation_iso_run_annotations(
    notes_path = notes_path,
    df_notes = df_notes,
    keys = keys
  )
  rm(df_notes)
  out
}

build_interpretation_voice_annotations <- function(notes_path) {
  df_notes <- read_csv(notes_path, show_col_types = FALSE)
  voice_annotations <- bind_rows(
    build_interpretation_542a_voice_annotations(
      notes_path = notes_path,
      df_notes = df_notes
    ),
    build_interpretation_542b_voice_annotations(
      notes_path = notes_path,
      df_notes = df_notes
    ),
    build_interpretation_mi_voice_annotations(
      notes_path = notes_path,
      df_notes = df_notes
    ),
    build_interpretation_miv_voice_annotations(
      notes_path = notes_path,
      df_notes = df_notes
    )
  ) %>%
    add_interpretation_score_voice_intervals()
  rm(df_notes)
  voice_annotations
}

build_interpretation_piece_features <- function(
  base_features,
  iso_annotations,
  voice_annotations
) {
  annotation_summary <- summarise_interpretation_annotations(
    iso_annotations %>% filter(annotation_family == "isochronous_run")
  )

  wide <-
    base_features %>%
    left_join(
      annotation_summary,
      by = c(
        "performance", "organ", "take",
        "score_onset_beat", "score_duration_beat", "score_pitch",
        "score_row_key"
      )
    ) %>%
    mutate(
      in_isochronous_run = coalesce(in_isochronous_run, FALSE),
      iso_run_role = if_else(in_isochronous_run, iso_run_role, "not_in_run"),
      iso_run_is_syncopation = coalesce(iso_run_is_syncopation, FALSE),
      n_iso_run_annotations = coalesce(n_iso_run_annotations, 0L),
      annotation_row_grain = "one_score_note_per_performance"
    )

  wide <- attach_interpretation_score_voices(wide, voice_annotations)
  wide <- attach_interpretation_phrases(wide)
  wide <- attach_interpretation_diminished_chords(wide)
  interpretation_attach_filter_columns(wide)
}

build_interpretation_note_features <- function(
  notes_path = "input/notes.csv",
  organs = c("E", "Q"),
  takes = "take1",
  pieces = interpretation_corpus_pieces,
  iso_run_keys = interpretation_iso_run_keys,
  release_flags_path = "input/df_release_unobserved_flags.csv",
  blip_merges_path = "input/df_blip_release_merges.csv",
  force = FALSE,
  force_stages = character()
) {
  if (is.null(force_stages)) {
    force_stages <- character()
  }
  force_stages <- as.character(force_stages)
  if (is.null(pieces)) {
    pieces <- interpretation_corpus_pieces
  }
  pieces <- as.character(pieces)

  log_rows <- list()
  record <- function(stage, result, why) {
    log_rows[[length(log_rows) + 1]] <<- tibble(
      stage = stage,
      result = result,
      why = why
    )
  }

  full_corpus <- setequal(pieces, interpretation_corpus_pieces)
  default_organs <- identical(sort(as.character(organs)), c("E", "Q"))
  default_takes <- identical(as.character(takes), "take1")
  default_paths <- identical(notes_path, "input/notes.csv") &&
    identical(release_flags_path, "input/df_release_unobserved_flags.csv") &&
    identical(blip_merges_path, "input/df_blip_release_merges.csv")
  fit_pieces <- if (full_corpus) interpretation_corpus_pieces else pieces
  fit_stage <- if (full_corpus && default_organs && default_takes && default_paths) {
    "ibi_shape_fit"
  } else {
    "ibi_shape_fit_custom"
  }

  fit_args <- interpretation_fmt_args(list(
    notes = notes_path,
    flags = release_flags_path,
    merges = blip_merges_path,
    organs = organs,
    takes = takes,
    pieces = fit_pieces
  ))
  fit_files <- c(
    "setup/_interpretation_note_features.R",
    "setup/_note_articulation_features.R",
    "metrical_hierarchy/IBI/_shape_template_helpers.R",
    notes_path,
    release_flags_path,
    blip_merges_path
  )
  fit <- interpretation_resolve_stage(
    stage = fit_stage,
    fingerprint = interpretation_fingerprint_text(fit_files, fit_args),
    force = force,
    force_stages = force_stages,
    keep = TRUE,
    build = function() {
      build_interpretation_ibi_shape_fit(
        notes_path = notes_path,
        organs = organs,
        takes = takes,
        pieces = fit_pieces,
        release_flags_path = release_flags_path,
        blip_merges_path = blip_merges_path
      )
    }
  )
  record(fit_stage, fit$result, fit$why)
  message(sprintf(
    "%s: mag_threshold = %.16g, n_bars = %d",
    fit_stage, fit$value$mag_threshold, fit$value$n_bars
  ))

  voice_args <- interpretation_fmt_args(list(notes = notes_path))
  voices <- interpretation_resolve_stage(
    stage = "voices",
    fingerprint = interpretation_fingerprint_text(
      interpretation_voice_files(notes_path),
      voice_args
    ),
    force = force,
    force_stages = force_stages,
    keep = FALSE,
    build = function() build_interpretation_voice_annotations(notes_path)
  )
  record("voices", voices$result, voices$why)
  rm(voices)
  gc(verbose = FALSE)

  for (notes_piece in pieces) {
    message(sprintf(
      "base_%s: mag_threshold = %.16g (pooled, n_bars = %d)",
      notes_piece, fit$value$mag_threshold, fit$value$n_bars
    ))
    base_stage <- paste0("base_", notes_piece)
    base_args <- interpretation_fmt_args(list(
      notes = notes_path,
      flags = release_flags_path,
      merges = blip_merges_path,
      organs = organs,
      takes = takes,
      pieces = notes_piece
    ))
    base_files <- c(
      "setup/_interpretation_note_features.R",
      "setup/_note_articulation_features.R",
      "tools/performer_demographics.R",
      "input/performers_spreadsheet.csv",
      "metrical_hierarchy/IBI/_shape_template_helpers.R",
      notes_path,
      release_flags_path,
      blip_merges_path,
      fit$rds
    )
    base <- interpretation_resolve_stage(
      stage = base_stage,
      fingerprint = interpretation_fingerprint_text(base_files, base_args),
      force = force,
      force_stages = force_stages,
      keep = FALSE,
      build = function() {
        build_interpretation_piece_base(
          notes_piece = notes_piece,
          notes_path = notes_path,
          organs = organs,
          takes = takes,
          mag_threshold = fit$value$mag_threshold,
          release_flags_path = release_flags_path,
          blip_merges_path = blip_merges_path
        )
      }
    )
    record(base_stage, base$result, base$why)
    base_rds <- base$rds
    rm(base)

    keys <- iso_run_keys[vapply(iso_run_keys, function(key) {
      identical(interpretation_piece_from_iso_key(key), notes_piece)
    }, logical(1))]
    iso_stage <- paste0("iso_", notes_piece)
    iso_args <- interpretation_fmt_args(list(
      notes = notes_path,
      pieces = notes_piece,
      keys = keys
    ))
    iso <- interpretation_resolve_stage(
      stage = iso_stage,
      fingerprint = interpretation_fingerprint_text(
        interpretation_iso_files(notes_piece, notes_path),
        iso_args
      ),
      force = force,
      force_stages = force_stages,
      keep = FALSE,
      build = function() {
        build_interpretation_piece_iso(
          notes_piece = notes_piece,
          notes_path = notes_path,
          keys = keys
        )
      }
    )
    record(iso_stage, iso$result, iso$why)
    iso_rds <- iso$rds
    rm(iso)

    feat_stage <- paste0("features_", notes_piece)
    feat_args <- interpretation_fmt_args(list(
      pieces = notes_piece,
      keys = keys
    ))
    feat_files <- c(
      "setup/_interpretation_note_features.R",
      "setup/_note_articulation_features.R",
      base_rds,
      iso_rds,
      file.path(interpretation_cache_dir, "voices.rds"),
      interpretation_all_phrase_chord_files()
    )
    features <- interpretation_resolve_stage(
      stage = feat_stage,
      fingerprint = interpretation_fingerprint_text(feat_files, feat_args),
      force = force,
      force_stages = force_stages,
      keep = FALSE,
      build = (function(notes_piece, base_rds, iso_rds) {
        function() {
          base_features <- readRDS(base_rds)
          iso_annotations <- readRDS(iso_rds)
          voice_annotations <- readRDS(
            file.path(interpretation_cache_dir, "voices.rds")
          )
          voice_annotations <- voice_annotations %>%
            filter(.data$piece == notes_piece)
          out <- build_interpretation_piece_features(
            base_features,
            iso_annotations,
            voice_annotations
          )
          rm(base_features, iso_annotations, voice_annotations)
          out
        }
      })(notes_piece, base_rds, iso_rds)
    )
    record(feat_stage, features$result, features$why)
    rm(features)
    gc(verbose = FALSE)
  }

  feature_parts <- lapply(pieces, function(notes_piece) {
    readRDS(file.path(
      interpretation_cache_dir, paste0("features_", notes_piece, ".rds")
    ))
  })
  features <- bind_rows(feature_parts) %>%
    arrange(performance, onset_beat, pitch_score, partid)
  rm(feature_parts)

  iso_pieces <- interpretation_iso_piece_order[
    interpretation_iso_piece_order %in% pieces
  ]
  iso_pieces <- c(iso_pieces, setdiff(pieces, iso_pieces))
  annotations <- bind_rows(lapply(iso_pieces, function(notes_piece) {
    readRDS(file.path(
      interpretation_cache_dir, paste0("iso_", notes_piece, ".rds")
    ))
  }))
  annotations <- bind_rows(
    annotations,
    readRDS(file.path(interpretation_cache_dir, "voices.rds"))
  )

  log_df <- bind_rows(log_rows)
  interpretation_print_stage_log(log_df)

  list(
    features = features,
    annotations = annotations,
    stages = log_df,
    mag_threshold = fit$value$mag_threshold,
    n_bars = fit$value$n_bars
  )
}

build_interpretation_542a_voice_annotations <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  source("grouping_accents/542a/voices/_542a_voice_data.R")
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }

  scored <- score_542a_voices(load_542a_score_template(notes_path, organ = "Q"))
  voice_score <-
    scored$score_notes %>%
    filter(!is.na(score_voice)) %>%
    transmute(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid),
      score_duration_beat = round(duration_beat, 8),
      score_voice,
      score_voice_method = assignment_method,
      score_voice_note = annotation_note
    )

  df_notes %>%
    filter(piece == "542a", organ %in% c("E", "Q"), take == "take1") %>%
    mutate(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid)
    ) %>%
    inner_join(
      voice_score,
      by = c("onset_key", "pitch_key", "score_row_key"),
      relationship = "many-to-many"
    ) %>%
    transmute(
      annotation_family = "score_voice",
      annotation_key = "542a_voices",
      annotation_source = "manual_542a_voices",
      annotation_method = score_voice_method,
      piece = "542a",
      performance,
      performer,
      organ,
      take,
      score_onset_beat = round(onset_beat, 8),
      # The performance row's length, not the template's. 542a 33/3 F#3 is a
      # crotchet on the template and a quaver as n895 (and some n896).
      score_duration_beat = round(duration_beat, 8),
      score_pitch = pitch_key,
      score_row_key,
      score_voice,
      score_voice_note
    )
}

build_interpretation_542b_voice_annotations <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  source("grouping_accents/542b/voices/_542b_voice_data.R")
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }

  scored <- score_542b_voices(load_542b_score_template(notes_path))
  voice_score <-
    scored$score_notes %>%
    filter(!is.na(score_voice)) %>%
    transmute(
      partid,
      score_voice,
      score_voice_method = assignment_method,
      score_voice_note = annotation_note
    )

  # 542b partids match the 01 Q score template on both E and Q. Shared
  # attacks (one partid, two voices) stay as two annotation rows; the wide
  # table keeps an interval only when those voices agree.
  df_notes %>%
    filter(piece == "542b", organ %in% c("E", "Q"), take == "take1") %>%
    inner_join(voice_score, by = "partid", relationship = "many-to-many") %>%
    transmute(
      annotation_family = "score_voice",
      annotation_key = "542b_voices",
      annotation_source = "score_542b_voices",
      annotation_method = score_voice_method,
      piece = "542b",
      performance,
      performer,
      organ,
      take,
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat = round(duration_beat, 8),
      score_pitch = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid),
      score_voice,
      score_voice_note
    )
}

build_interpretation_mi_voice_annotations <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  source("grouping_accents/MI/voices/_MI_voice_data.R")
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }

  scored <- score_mi_voices(load_mi_score_template(notes_path, organ = "Q"))
  voice_score <-
    scored$score_notes %>%
    filter(!is.na(score_voice)) %>%
    transmute(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid),
      score_duration_beat = round(duration_beat, 8),
      score_voice,
      score_voice_method = assignment_method,
      score_voice_note = annotation_note
    )

  df_notes %>%
    filter(piece == "MendelssohnI", organ %in% c("E", "Q"), take == "take1") %>%
    mutate(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid)
    ) %>%
    inner_join(
      voice_score,
      by = c("onset_key", "pitch_key", "score_row_key"),
      relationship = "many-to-many"
    ) %>%
    transmute(
      annotation_family = "score_voice",
      annotation_key = "MI_voices",
      annotation_source = "manual_mi_voices",
      annotation_method = score_voice_method,
      piece = "MendelssohnI",
      performance,
      performer,
      organ,
      take,
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat,
      score_pitch = pitch_key,
      score_row_key,
      score_voice,
      score_voice_note
    )
}

build_interpretation_miv_voice_annotations <- function(
  notes_path = "input/notes.csv",
  df_notes = NULL
) {
  source("grouping_accents/MIV/voices/_MIV_voice_data.R")
  if (is.null(df_notes)) {
    df_notes <- read_csv(notes_path, show_col_types = FALSE)
  }

  scored <- score_miv_voices(load_miv_score_template(notes_path, organ = "Q"))
  voice_score <-
    scored$score_notes %>%
    filter(!is.na(score_voice)) %>%
    transmute(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid),
      score_duration_beat = round(duration_beat, 8),
      score_voice,
      score_voice_method = assignment_method,
      score_voice_note = annotation_note
    )

  df_notes %>%
    filter(piece == "MendelssohnIV", organ %in% c("E", "Q"), take == "take1") %>%
    mutate(
      onset_key = round(onset_beat, 6),
      pitch_key = as.integer(round(pitch_score)),
      score_row_key = interpretation_score_row_key(partid)
    ) %>%
    inner_join(
      voice_score,
      by = c("onset_key", "pitch_key", "score_row_key"),
      relationship = "many-to-many"
    ) %>%
    transmute(
      annotation_family = "score_voice",
      annotation_key = "MIV_voices",
      annotation_source = "manual_miv_voices",
      annotation_method = score_voice_method,
      piece = "MendelssohnIV",
      performance,
      performer,
      organ,
      take,
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat,
      score_pitch = pitch_key,
      score_row_key,
      score_voice,
      score_voice_note
    )
}

summarise_interpretation_score_voices <- function(voice_annotations) {
  voice_annotations %>%
    group_by(
      performance, organ, take,
      score_onset_beat, score_duration_beat, score_pitch, score_row_key
    ) %>%
    summarise(
      score_voice = interpretation_collapse_unique(score_voice),
      score_voice_method = interpretation_collapse_unique(annotation_method),
      n_score_voices = n_distinct(score_voice),
      score_voice_interval_from_prev_semitones = interpretation_unique_numeric(
        score_voice_interval_from_prev_semitones
      ),
      score_voice_interval_to_next_semitones = interpretation_unique_numeric(
        score_voice_interval_to_next_semitones
      ),
      score_voice_interval_to_next_signed_semitones = interpretation_unique_numeric(
        score_voice_interval_to_next_signed_semitones
      ),
      score_voice_direction_change = interpretation_unique_logical(
        score_voice_direction_change
      ),
      score_voice_direction_change_kind = interpretation_unique_character(
        score_voice_direction_change_kind
      ),
      score_voice_is_higher_than_prev = interpretation_unique_logical(
        score_voice_is_higher_than_prev
      ),
      score_voice_local_mean_pitch = interpretation_unique_numeric(
        score_voice_local_mean_pitch
      ),
      score_voice_melodic_accent_cs1 = interpretation_unique_numeric(
        score_voice_melodic_accent_cs1
      ),
      score_voice_melodic_accent_cs2 = interpretation_unique_numeric(
        score_voice_melodic_accent_cs2
      ),
      score_voice_melodic_accent_cs = interpretation_unique_numeric(
        score_voice_melodic_accent_cs
      ),
      score_voice_melodic_accent_salience = interpretation_unique_numeric(
        score_voice_melodic_accent_salience
      ),
      .groups = "drop"
    )
}

attach_interpretation_score_voices <- function(features, voice_annotations) {
  voice_summary <- summarise_interpretation_score_voices(voice_annotations)
  features %>%
    mutate(
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat = round(duration_beat, 8),
      score_pitch = as.integer(round(pitch_score))
    ) %>%
    left_join(
      voice_summary,
      by = c(
        "performance", "organ", "take",
        "score_onset_beat", "score_duration_beat", "score_pitch", "score_row_key"
      )
    ) %>%
    mutate(
      n_score_voices = coalesce(n_score_voices, 0L)
    ) %>%
    select(-score_onset_beat, -score_duration_beat, -score_pitch)
}

interpretation_all_phrase_spans <- function() {
  bind_rows(
    interpretation_542a_phrase_spans %>%
      mutate(piece = "542a") %>%
      rename(phrase_id = phrase_l1_id),
    interpretation_mi_phrase_spans %>%
      mutate(piece = "MendelssohnI") %>%
      rename(phrase_id = phrase_l1_id),
    interpretation_542b_phrase_spans %>%
      mutate(piece = "542b") %>%
      select(piece, phrase_id, start_onset_beat, end_onset_beat),
    interpretation_miv_phrase_spans %>%
      mutate(piece = "MendelssohnIV") %>%
      rename(phrase_id = phrase_l1_id)
  )
}

interpretation_all_phrase_cadences <- function() {
  bind_rows(
    interpretation_542a_phrase_spans %>%
      mutate(piece = "542a") %>%
      rename(phrase_id = phrase_l1_id) %>%
      left_join(
        interpretation_542a_cadences %>%
          transmute(
            end_onset_beat = onset_beat,
            cadence_key,
            cadence_bass_is_third,
            cadence_type
          ),
        by = "end_onset_beat"
      ) %>%
      select(piece, phrase_id, cadence_key, cadence_bass_is_third, cadence_type),
    interpretation_542b_phrase_spans %>%
      transmute(
        piece = "542b",
        phrase_id,
        cadence_key,
        cadence_bass_is_third,
        cadence_type
      ),
    interpretation_mi_phrase_spans %>%
      mutate(piece = "MendelssohnI") %>%
      rename(phrase_id = phrase_l1_id) %>%
      left_join(
        interpretation_mi_cadences %>%
          transmute(
            end_onset_beat = onset_beat,
            cadence_key,
            cadence_bass_is_third,
            cadence_type
          ),
        by = "end_onset_beat"
      ) %>%
      select(piece, phrase_id, cadence_key, cadence_bass_is_third, cadence_type),
    interpretation_miv_phrase_spans %>%
      mutate(piece = "MendelssohnIV") %>%
      rename(phrase_id = phrase_l1_id) %>%
      left_join(
        interpretation_miv_cadences %>%
          transmute(
            end_onset_beat = onset_beat,
            cadence_key,
            cadence_bass_is_third,
            cadence_type
          ),
        by = "end_onset_beat"
      ) %>%
      select(piece, phrase_id, cadence_key, cadence_bass_is_third, cadence_type)
  )
}

interpretation_join_phrase_cadence_slot <- function(features, id_col, prefix) {
  lookup <- interpretation_all_phrase_cadences()
  by <- c("piece", "phrase_id")
  names(by) <- c("piece", id_col)
  features %>%
    left_join(lookup, by = by) %>%
    rename(
      !!paste0(prefix, "cadence_key") := cadence_key,
      !!paste0(prefix, "cadence_bass_is_third") := cadence_bass_is_third,
      !!paste0(prefix, "cadence_type") := cadence_type
    )
}

interpretation_attach_cadence_events <- function(features) {
  point <- bind_rows(
    interpretation_542a_cadences %>%
      transmute(
        piece = "542a",
        onset_key = round(onset_beat, 8),
        cadence_key,
        cadence_bass_is_third,
        cadence_type
      ),
    interpretation_542b_cadences %>%
      transmute(
        piece = "542b",
        onset_key = round(onset_beat, 8),
        cadence_key,
        cadence_bass_is_third,
        cadence_type
      )
  )
  features <- features %>%
    mutate(onset_key = round(as.numeric(onset_beat), 8)) %>%
    left_join(point, by = c("piece", "onset_key")) %>%
    select(-onset_key)

  windows <- bind_rows(
    interpretation_mi_cadences %>%
      mutate(piece = "MendelssohnI", cadence_join = "overlap"),
    interpretation_miv_cadences %>%
      mutate(piece = "MendelssohnIV")
  )
  n <- nrow(features)
  piece <- as.character(features$piece)
  idx <- which(piece %in% unique(windows$piece))
  if (length(idx) == 0L) {
    return(features)
  }
  on <- as.numeric(features$onset_beat[idx])
  off <- on + as.numeric(features$duration_beat[idx])
  piece_idx <- piece[idx]
  hits <- lapply(seq_len(nrow(windows)), function(j) {
    in_piece <- piece_idx == windows$piece[[j]]
    if (identical(windows$cadence_join[[j]], "onset")) {
      sel <- in_piece &
        on >= windows$start_onset_beat[[j]] &
        on < windows$end_onset_beat[[j]]
    } else {
      sel <- in_piece &
        on < windows$end_onset_beat[[j]] &
        off > windows$start_onset_beat[[j]]
    }
    if (!any(sel)) {
      return(NULL)
    }
    tibble(
      i = idx[sel],
      cadence_key = windows$cadence_key[[j]],
      cadence_bass_is_third = windows$cadence_bass_is_third[[j]],
      cadence_type = windows$cadence_type[[j]]
    )
  })
  hits <- bind_rows(hits)
  if (nrow(hits) == 0L) {
    return(features)
  }
  summed <- hits %>%
    group_by(i) %>%
    summarise(
      cadence_key = interpretation_collapse_unique(cadence_key),
      cadence_bass_is_third = interpretation_unique_logical(cadence_bass_is_third),
      cadence_type = interpretation_collapse_unique(cadence_type),
      .groups = "drop"
    )
  features$cadence_key[summed$i] <- summed$cadence_key
  features$cadence_bass_is_third[summed$i] <- summed$cadence_bass_is_third
  features$cadence_type[summed$i] <- summed$cadence_type
  features
}

interpretation_all_phrase_exclusions <- function() {
  bind_rows(
    interpretation_mi_phrase_exclusions %>%
      mutate(piece = "MendelssohnI"),
    interpretation_miv_phrase_exclusions %>%
      mutate(piece = "MendelssohnIV")
  )
}

interpretation_all_phrase_l2_spans <- function() {
  bind_rows(
    interpretation_mi_phrase_l2_spans %>%
      mutate(piece = "MendelssohnI"),
    interpretation_miv_phrase_l2_spans %>%
      mutate(piece = "MendelssohnIV")
  )
}

interpretation_all_phrase_l2_exclusions <- function() {
  bind_rows(
    interpretation_mi_phrase_l2_exclusions %>%
      mutate(piece = "MendelssohnI"),
    interpretation_miv_phrase_l2_exclusions %>%
      mutate(piece = "MendelssohnIV")
  )
}

interpretation_assign_phrase_slots <- function(
  piece,
  onset,
  pitch_key,
  spans,
  exclusions,
  level_label
) {
  n <- length(onset)
  id1 <- rep(NA_character_, n)
  id2 <- rep(NA_character_, n)
  start1 <- rep(NA_real_, n)
  end1 <- rep(NA_real_, n)
  start2 <- rep(NA_real_, n)
  end2 <- rep(NA_real_, n)
  if (nrow(spans) == 0L) {
    return(list(
      id1 = id1, id2 = id2,
      start1 = start1, end1 = end1,
      start2 = start2, end2 = end2
    ))
  }
  for (i in seq_len(nrow(spans))) {
    sp <- spans[i, ]
    hit <- piece == sp$piece &
      onset >= sp$start_onset_beat &
      onset <= sp$end_onset_beat
    if (nrow(exclusions) > 0) {
      ex <- exclusions %>% filter(exclude_phrase_id == sp$phrase_id)
      if (nrow(ex) > 0) {
        for (j in seq_len(nrow(ex))) {
          hit <- hit & !(
            piece == ex$piece[j] &
              near(onset, ex$onset_beat[j]) &
              pitch_key == ex$pitch_key[j]
          )
        }
      }
    }
    idx <- which(hit)
    two <- idx[!is.na(id1[idx]) & !is.na(id2[idx])]
    if (length(two) > 0) {
      stop(
        "A note matched more than two ",
        level_label,
        " phrases: ",
        sp$phrase_id,
        call. = FALSE
      )
    }
    use2 <- idx[!is.na(id1[idx])]
    use1 <- setdiff(idx, use2)
    id1[use1] <- sp$phrase_id
    start1[use1] <- sp$start_onset_beat
    end1[use1] <- sp$end_onset_beat
    id2[use2] <- sp$phrase_id
    start2[use2] <- sp$start_onset_beat
    end2[use2] <- sp$end_onset_beat
  }
  list(
    id1 = id1, id2 = id2,
    start1 = start1, end1 = end1,
    start2 = start2, end2 = end2
  )
}

interpretation_summarise_phrase_extrema <- function(events) {
  events <- events %>%
    filter(!is.na(phrase_id), is.finite(pitch_key)) %>%
    distinct(piece, phrase_id, onset_beat, pitch_key)
  # 542a and 542b have no level-2 phrases. An empty summarise makes
  # max() return double -Inf and the joined column becomes double.
  # The four-piece table keeps these columns integer.
  if (nrow(events) == 0L) {
    return(tibble(
      piece = character(),
      phrase_id = character(),
      max_pitch = integer(),
      min_pitch = integer(),
      second_max_pitch = integer(),
      second_min_pitch = integer(),
      n_primary_peak_attacks = integer(),
      n_primary_valley_attacks = integer(),
      n_secondary_peak_attacks = integer(),
      n_secondary_valley_attacks = integer(),
      range_semitones = integer()
    ))
  }
  events %>%
    group_by(piece, phrase_id) %>%
    summarise(
      max_pitch = max(pitch_key),
      min_pitch = min(pitch_key),
      second_max_pitch = {
        u <- sort(unique(pitch_key), decreasing = TRUE)
        if (length(u) < 2L) NA_integer_ else as.integer(u[[2]])
      },
      second_min_pitch = {
        u <- sort(unique(pitch_key))
        if (length(u) < 2L) NA_integer_ else as.integer(u[[2]])
      },
      n_primary_peak_attacks = sum(pitch_key == max(pitch_key)),
      n_primary_valley_attacks = sum(pitch_key == min(pitch_key)),
      n_secondary_peak_attacks = {
        u <- sort(unique(pitch_key), decreasing = TRUE)
        if (length(u) < 2L) NA_integer_ else sum(pitch_key == u[[2]])
      },
      n_secondary_valley_attacks = {
        u <- sort(unique(pitch_key))
        if (length(u) < 2L) NA_integer_ else sum(pitch_key == u[[2]])
      },
      .groups = "drop"
    ) %>%
    mutate(range_semitones = max_pitch - min_pitch)
}

interpretation_join_phrase_slot <- function(
  features,
  extrema,
  id_col,
  start_col,
  end_col,
  prefix
) {
  by <- c("piece", "phrase_id")
  names(by) <- c("piece", id_col)
  joined <-
    features %>%
    left_join(extrema, by = by)
  onset <- as.numeric(joined$onset_beat)
  pitch_key <- as.integer(round(joined$pitch_score))
  id <- joined[[id_col]]
  start_beat <- joined[[start_col]]
  end_beat <- joined[[end_col]]
  span_len <- end_beat - start_beat
  joined[[paste0(prefix, "is_start")]] <- if_else(
    is.na(id), as.logical(NA), near(onset, start_beat)
  )
  joined[[paste0(prefix, "is_end")]] <- if_else(
    is.na(id), as.logical(NA), near(onset, end_beat)
  )
  joined[[paste0(prefix, "position")]] <- if_else(
    is.na(id) | !is.finite(span_len) | near(span_len, 0),
    NA_real_,
    (onset - start_beat) / span_len
  )
  joined[[paste0(prefix, "max_pitch")]] <- joined$max_pitch
  joined[[paste0(prefix, "min_pitch")]] <- joined$min_pitch
  joined[[paste0(prefix, "second_max_pitch")]] <- joined$second_max_pitch
  joined[[paste0(prefix, "second_min_pitch")]] <- joined$second_min_pitch
  joined[[paste0(prefix, "n_primary_peak_attacks")]] <-
    joined$n_primary_peak_attacks
  joined[[paste0(prefix, "n_primary_valley_attacks")]] <-
    joined$n_primary_valley_attacks
  joined[[paste0(prefix, "n_secondary_peak_attacks")]] <-
    joined$n_secondary_peak_attacks
  joined[[paste0(prefix, "n_secondary_valley_attacks")]] <-
    joined$n_secondary_valley_attacks
  joined[[paste0(prefix, "range_semitones")]] <- joined$range_semitones
  joined[[paste0(prefix, "is_primary_peak")]] <- if_else(
    is.na(id) | is.na(pitch_key) | is.na(joined$max_pitch),
    as.logical(NA),
    pitch_key == joined$max_pitch
  )
  joined[[paste0(prefix, "is_secondary_peak")]] <- if_else(
    is.na(id) | is.na(pitch_key) | is.na(joined$second_max_pitch),
    as.logical(NA),
    pitch_key == joined$second_max_pitch
  )
  joined[[paste0(prefix, "is_primary_valley")]] <- if_else(
    is.na(id) | is.na(pitch_key) | is.na(joined$min_pitch),
    as.logical(NA),
    pitch_key == joined$min_pitch
  )
  joined[[paste0(prefix, "is_secondary_valley")]] <- if_else(
    is.na(id) | is.na(pitch_key) | is.na(joined$second_min_pitch),
    as.logical(NA),
    pitch_key == joined$second_min_pitch
  )
  joined[[paste0(prefix, "rel_height")]] <- if_else(
    is.na(id) |
      is.na(pitch_key) |
      is.na(joined$range_semitones) |
      near(joined$range_semitones, 0),
    NA_real_,
    (pitch_key - joined$min_pitch) / joined$range_semitones
  )
  joined[[paste0(prefix, "semitones_below_peak")]] <- if_else(
    is.na(id) | is.na(pitch_key) | is.na(joined$max_pitch),
    NA_real_,
    as.numeric(joined$max_pitch - pitch_key)
  )
  joined %>%
    select(
      -max_pitch, -min_pitch, -second_max_pitch, -second_min_pitch,
      -n_primary_peak_attacks, -n_primary_valley_attacks,
      -n_secondary_peak_attacks, -n_secondary_valley_attacks,
      -range_semitones
    )
}

attach_interpretation_phrases <- function(features) {
  onset <- as.numeric(features$onset_beat)
  pitch_key <- as.integer(round(features$pitch_score))
  piece <- as.character(features$piece)

  l1 <- interpretation_assign_phrase_slots(
    piece, onset, pitch_key,
    interpretation_all_phrase_spans(),
    interpretation_all_phrase_exclusions(),
    "level-1"
  )
  l2 <- interpretation_assign_phrase_slots(
    piece, onset, pitch_key,
    interpretation_all_phrase_l2_spans(),
    interpretation_all_phrase_l2_exclusions(),
    "level-2"
  )

  assigned <-
    features %>%
    mutate(
      phrase_l1_id = l1$id1,
      phrase_l1b_id = l1$id2,
      phrase_l1_span_start = l1$start1,
      phrase_l1_span_end = l1$end1,
      phrase_l1b_span_start = l1$start2,
      phrase_l1b_span_end = l1$end2,
      phrase_l2_id = l2$id1,
      phrase_l2b_id = l2$id2,
      phrase_l2_span_start = l2$start1,
      phrase_l2_span_end = l2$end1,
      phrase_l2b_span_start = l2$start2,
      phrase_l2b_span_end = l2$end2,
      pitch_key = pitch_key
    )

  extrema_from <- function(id_a, id_b) {
    bind_rows(
      assigned %>%
        filter(!is.na(.data[[id_a]])) %>%
        transmute(
          piece,
          phrase_id = .data[[id_a]],
          onset_beat,
          pitch_key
        ),
      assigned %>%
        filter(!is.na(.data[[id_b]])) %>%
        transmute(
          piece,
          phrase_id = .data[[id_b]],
          onset_beat,
          pitch_key
        )
    )
  }

  extrema_l1 <- interpretation_summarise_phrase_extrema(
    extrema_from("phrase_l1_id", "phrase_l1b_id")
  )
  extrema_l2 <- interpretation_summarise_phrase_extrema(
    extrema_from("phrase_l2_id", "phrase_l2b_id")
  )

  assigned %>%
    interpretation_join_phrase_slot(
      extrema_l1,
      "phrase_l1_id",
      "phrase_l1_span_start",
      "phrase_l1_span_end",
      "phrase_l1_"
    ) %>%
    interpretation_join_phrase_slot(
      extrema_l1,
      "phrase_l1b_id",
      "phrase_l1b_span_start",
      "phrase_l1b_span_end",
      "phrase_l1b_"
    ) %>%
    interpretation_join_phrase_slot(
      extrema_l2,
      "phrase_l2_id",
      "phrase_l2_span_start",
      "phrase_l2_span_end",
      "phrase_l2_"
    ) %>%
    interpretation_join_phrase_slot(
      extrema_l2,
      "phrase_l2b_id",
      "phrase_l2b_span_start",
      "phrase_l2b_span_end",
      "phrase_l2b_"
    ) %>%
    interpretation_join_phrase_cadence_slot("phrase_l1_id", "phrase_l1_") %>%
    interpretation_join_phrase_cadence_slot("phrase_l1b_id", "phrase_l1b_") %>%
    interpretation_attach_cadence_events() %>%
    select(
      -pitch_key,
      -phrase_l1_span_start, -phrase_l1_span_end,
      -phrase_l1b_span_start, -phrase_l1b_span_end,
      -phrase_l2_span_start, -phrase_l2_span_end,
      -phrase_l2b_span_start, -phrase_l2b_span_end
    )
}

attach_interpretation_diminished_chords <- function(features) {
  empty <- function(n) {
    tibble(
      in_diminished_chord = rep(FALSE, n),
      diminished_label = rep(NA_character_, n),
      diminished_kind = rep(NA_character_, n),
      diminished_bass = rep(NA_character_, n),
      n_diminished_chords = rep(0L, n),
      diminished_window_start_beat = rep(NA_real_, n),
      diminished_window_end_beat = rep(NA_real_, n),
      diminished_first_onset_beat = rep(NA_real_, n),
      diminished_last_offset_beat = rep(NA_real_, n),
      diminished_is_first_onset = rep(FALSE, n),
      diminished_is_last_offset = rep(FALSE, n)
    )
  }
  n <- nrow(features)
  out <- empty(n)
  ev <- bind_rows(
    interpretation_542a_diminished_chords %>% mutate(piece = "542a"),
    interpretation_mi_diminished_chords %>% mutate(piece = "MendelssohnI"),
    interpretation_miv_diminished_chords %>% mutate(piece = "MendelssohnIV"),
    interpretation_542b_diminished_chords %>% mutate(piece = "542b")
  )
  piece <- as.character(features$piece)
  idx <- which(piece %in% unique(ev$piece))
  if (length(idx) == 0L) {
    return(bind_cols(features, out))
  }
  on <- as.numeric(features$onset_beat[idx])
  off <- on + as.numeric(features$duration_beat[idx])
  piece_idx <- piece[idx]
  tpl <- tibble(piece = piece_idx, on = on, off = off) %>% distinct()
  ev$first_onset_beat <- NA_real_
  ev$last_offset_beat <- NA_real_
  for (j in seq_len(nrow(ev))) {
    sub <- tpl %>%
      filter(
        piece == ev$piece[[j]],
        on < ev$end_onset_beat[[j]],
        off > ev$start_onset_beat[[j]]
      )
    attacks <- sub %>%
      filter(on >= ev$start_onset_beat[[j]] - 1e-9, on < ev$end_onset_beat[[j]])
    if (nrow(attacks) > 0L) {
      ev$first_onset_beat[[j]] <- min(attacks$on)
    }
    if (nrow(sub) > 0L) {
      ev$last_offset_beat[[j]] <- max(sub$off)
    }
  }
  hits <- lapply(seq_len(nrow(ev)), function(j) {
    sel <- piece_idx == ev$piece[[j]] &
      on < ev$end_onset_beat[[j]] &
      off > ev$start_onset_beat[[j]]
    if (!any(sel)) {
      return(NULL)
    }
    first_on <- ev$first_onset_beat[[j]]
    last_off <- ev$last_offset_beat[[j]]
    tibble(
      i = idx[sel],
      diminished_label = ev$diminished_label[[j]],
      diminished_kind = ev$diminished_kind[[j]],
      diminished_bass = ev$diminished_bass[[j]],
      window_start = ev$start_onset_beat[[j]],
      window_end = ev$end_onset_beat[[j]],
      first_onset = first_on,
      last_offset = last_off,
      is_first = is.finite(first_on) & abs(on[sel] - first_on) <= 1e-6,
      is_last = is.finite(last_off) & abs(off[sel] - last_off) <= 1e-6
    )
  })
  hits <- bind_rows(hits)
  if (nrow(hits) == 0L) {
    return(bind_cols(features, out))
  }
  summed <- hits %>%
    group_by(i) %>%
    summarise(
      diminished_label = interpretation_collapse_unique(diminished_label),
      diminished_kind = interpretation_collapse_unique(diminished_kind),
      diminished_bass = interpretation_collapse_unique(diminished_bass),
      n_diminished_chords = n(),
      diminished_window_start_beat = min(window_start, na.rm = TRUE),
      diminished_window_end_beat = max(window_end, na.rm = TRUE),
      diminished_first_onset_beat = suppressWarnings(min(first_onset, na.rm = TRUE)),
      diminished_last_offset_beat = suppressWarnings(max(last_offset, na.rm = TRUE)),
      diminished_is_first_onset = any(is_first %in% TRUE),
      diminished_is_last_offset = any(is_last %in% TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      diminished_first_onset_beat = if_else(
        is.finite(diminished_first_onset_beat),
        diminished_first_onset_beat,
        NA_real_
      ),
      diminished_last_offset_beat = if_else(
        is.finite(diminished_last_offset_beat),
        diminished_last_offset_beat,
        NA_real_
      )
    )
  out$in_diminished_chord[summed$i] <- TRUE
  out$diminished_label[summed$i] <- summed$diminished_label
  out$diminished_kind[summed$i] <- summed$diminished_kind
  out$diminished_bass[summed$i] <- summed$diminished_bass
  out$n_diminished_chords[summed$i] <- as.integer(summed$n_diminished_chords)
  out$diminished_window_start_beat[summed$i] <- summed$diminished_window_start_beat
  out$diminished_window_end_beat[summed$i] <- summed$diminished_window_end_beat
  out$diminished_first_onset_beat[summed$i] <- summed$diminished_first_onset_beat
  out$diminished_last_offset_beat[summed$i] <- summed$diminished_last_offset_beat
  out$diminished_is_first_onset[summed$i] <- summed$diminished_is_first_onset
  out$diminished_is_last_offset[summed$i] <- summed$diminished_is_last_offset
  bind_cols(features, out)
}

attach_interpretation_542a_phrases <- function(features) {
  attach_interpretation_phrases(features)
}


