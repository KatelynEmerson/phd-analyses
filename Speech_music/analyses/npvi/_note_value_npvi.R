# Written-duration run nPVI on performed IOI, from notes.csv. Voices are not
# used. Line: one note per score onset, the highest written pitch
# (pitch_score), so the line may move between voices.
# A note of the target written value d at score onset b has
#   IOI = performed onset at score time b + d  -  its own performed onset,
# where the onset at b + d is the line note there (any voice). Offsets are not
# used. Other onsets between b and b + d (another voice entering) are skipped.
# The note is dropped if nothing in the score begins at b + d (a rest in the
# whole texture, or the end of the piece) or if either onset was not captured.
# A run is a chain of such notes, each beginning where the previous one's
# written value ends. Only notes of the target value are in a run; a note of
# another value, a dropped note, or a gap ends it. The last note of a run is
# kept, since its IOI still spans one written value. nPVI is Grabe & Low on
# those IOIs inside each run. A performance score is the pair-weighted mean of
# its run nPVIs (= mean over all pairs).
# This is not the voice-wise note-IOI nPVI in performer_npvi.R, which mixes
# written durations.

NOTE_VALUES <- tibble::tribble(
  ~duration_beat, ~note_value,
  0.0625, "hemidemisemiquaver",
  0.125, "demisemiquaver",
  0.25, "semiquaver",
  0.5, "quaver",
  0.75, "dotted_quaver",
  1, "crotchet",
  1.5, "dotted_crotchet",
  2, "minim",
  3, "dotted_minim",
  4, "semibreve"
)

NOTE_VALUE_PIECES <- c(
  "542a" = "542a",
  "542b" = "542b",
  "MI" = "MendelssohnI",
  "MIV" = "MendelssohnIV"
)

# A figure is drawn when at least this many notes sit in runs of length >= 2.
# 542b semiquaver, quaver, and crotchet are always drawn.
MIN_NOTES_ENTERING <- 200L

NPVI_LANGUAGE_COLOURS <- c(
  English = "#2F86F0",
  French = "#E15759",
  German = "#B07AA1",
  Korean = "#4E79A7",
  Swedish = "#59A14F",
  Italian = "#F28E2B",
  Mandarin = "#EDC948",
  Chinese = "#EDC948"
)

same_written_duration <- function(duration_beat, target) {
  is.finite(duration_beat) & abs(duration_beat - target) < 1e-6
}

collapse_highest_pitch <- function(notes) {
  # Highest *written* pitch at each score onset, so a wrong note cannot change
  # which note forms the line. Among tied pitches (unisons), prefer a captured
  # note, then the shorter written value. An uncaptured top note keeps its row
  # with NA onset_sec, so it ends any run instead of being skipped over.
  notes %>%
    filter(
      is.finite(.data$duration_beat),
      .data$duration_beat > 0,
      is.finite(.data$onset_beat),
      is.finite(.data$pitch_score)
    ) %>%
    group_by(
      .data$performance, .data$performer, .data$organ, .data$piece, .data$take,
      .data$onset_beat
    ) %>%
    arrange(
      desc(.data$pitch_score), !is.finite(.data$onset_sec), .data$duration_beat,
      .by_group = TRUE
    ) %>%
    slice(1) %>%
    ungroup() %>%
    arrange(.data$performance, .data$onset_beat)
}

beat_key <- function(x) {
  round(x * 1e6)
}

line_iois_for_duration <- function(onsets, target) {
  line <- onsets %>%
    mutate(onset_key = paste(.data$performance, beat_key(.data$onset_beat)))
  target_rows <- line %>%
    filter(same_written_duration(.data$duration_beat, target)) %>%
    mutate(end_key = paste(.data$performance, beat_key(.data$onset_beat + .data$duration_beat)))
  at_end <- match(target_rows$end_key, line$onset_key)
  target_rows <- target_rows %>%
    mutate(
      has_onset_at_end = !is.na(at_end),
      end_onset_sec = line$onset_sec[at_end],
      ioi_sec = .data$end_onset_sec - .data$onset_sec,
      ioi_ok = .data$has_onset_at_end & is.finite(.data$ioi_sec) & .data$ioi_sec > 0
    )
  ok <- target_rows %>% filter(.data$ioi_ok)
  # Chain valid notes: a note's predecessor is the valid note whose written
  # value ends at its onset. Pointer jumping finds each chain's first note.
  up <- match(ok$onset_key, ok$end_key)
  repeat {
    nxt <- up[up]
    step <- !is.na(up) & !is.na(nxt)
    if (!any(step)) break
    up[step] <- nxt[step]
  }
  root <- ifelse(is.na(up), seq_along(up), up)
  ok <- ok %>%
    mutate(run_id = root) %>%
    arrange(.data$performance, .data$run_id, .data$onset_beat)
  list(target_rows = target_rows, ok = ok)
}

run_npvi_for_duration <- function(onsets, target, note_value, movement) {
  line <- line_iois_for_duration(onsets, target)
  runs <- line$ok %>%
    group_by(.data$performance, .data$run_id) %>%
    summarize(
      n_notes = n(),
      performer = first(.data$performer),
      organ = first(.data$organ),
      nPVI_run = npvi_from_durations(.data$ioi_sec),
      .groups = "drop"
    )
  # Pair weights are computed before summarize. Naming the summed note
  # count `n_notes` inside summarize would mask the per-run lengths.
  by_performance <- runs %>%
    mutate(n_pairs_run = pmax(0L, .data$n_notes - 1L)) %>%
    group_by(.data$performance, .data$performer, .data$organ) %>%
    summarize(
      n_runs = n(),
      # Before n_notes: once n_notes is summed, later expressions would see
      # the total, not the per-run lengths (this gave NA before 2026-10-26).
      n_notes_entering = sum(.data$n_notes[.data$n_pairs_run > 0L]),
      n_notes = sum(.data$n_notes),
      n_pairs = sum(.data$n_pairs_run),
      nPVI = {
        ok <- is.finite(.data$nPVI_run) & .data$n_pairs_run > 0L
        if (!any(ok)) {
          NA_real_
        } else {
          stats::weighted.mean(.data$nPVI_run[ok], w = .data$n_pairs_run[ok])
        }
      },
      .groups = "drop"
    ) %>%
    mutate(
      movement = movement,
      note_value = note_value,
      duration_beat = target
    )
  target_rows <- line$target_rows
  counts <- tibble(
    movement = movement,
    note_value = note_value,
    duration_beat = target,
    # Target-value notes on the top line, before the IOI checks.
    n_notes_on_line = nrow(target_rows),
    # Nothing in the score begins where the written value ends (a rest in the
    # whole texture, or the end of the piece).
    n_dropped_no_onset_at_end = sum(!target_rows$has_onset_at_end),
    # An onset exists there, but this or that onset was not captured (or IOI <= 0).
    n_dropped_missing_onset = sum(target_rows$has_onset_at_end & !target_rows$ioi_ok),
    n_notes_class = sum(runs$n_notes),
    n_notes_entering = sum(runs$n_notes[runs$n_notes >= 2L]),
    n_pairs = sum(pmax(0L, runs$n_notes - 1L)),
    n_runs = nrow(runs),
    n_performances = n_distinct(by_performance$performance),
    n_performances_finite = sum(is.finite(by_performance$nPVI))
  )
  list(by_performance = by_performance, counts = counts)
}

# Sounding length: how long the note sounds (onset to offset). Not the
# chapter performed-note measure, which uses IOI. The line is the highest
# performed pitch among notes with a sounding duration. A run is consecutive
# line notes of one written value; another written value ends it. nPVI is
# Grabe & Low on duration_sec. Written only under
# output/speech_music/sounding_length/.

collapse_sounding_length_line <- function(notes) {
  notes %>%
    filter(
      is.finite(.data$duration_sec),
      .data$duration_sec > 0,
      is.finite(.data$duration_beat),
      is.finite(.data$onset_beat),
      is.finite(.data$pitch_performance)
    ) %>%
    group_by(
      .data$performance, .data$performer, .data$organ, .data$piece, .data$take,
      .data$onset_beat
    ) %>%
    arrange(desc(.data$pitch_performance), .by_group = TRUE) %>%
    slice(1) %>%
    ungroup() %>%
    arrange(.data$performance, .data$onset_beat, .data$pitch_performance)
}

run_sounding_length_npvi <- function(onsets, target, note_value, movement) {
  runs <- onsets %>%
    group_by(.data$performance) %>%
    mutate(
      is_value = same_written_duration(.data$duration_beat, target),
      new_run = .data$is_value &
        (row_number() == 1L | !lag(.data$is_value, default = FALSE)),
      run_id = cumsum(.data$new_run)
    ) %>%
    filter(.data$is_value) %>%
    group_by(.data$performance, .data$run_id) %>%
    summarize(
      n_notes = n(),
      performer = first(.data$performer),
      organ = first(.data$organ),
      nPVI_run = npvi_from_durations(.data$duration_sec),
      .groups = "drop"
    )
  runs %>%
    mutate(n_pairs_run = pmax(0L, .data$n_notes - 1L)) %>%
    group_by(.data$performance, .data$performer, .data$organ) %>%
    summarize(
      n_runs = n(),
      n_notes = sum(.data$n_notes),
      n_pairs = sum(.data$n_pairs_run),
      nPVI = {
        ok <- is.finite(.data$nPVI_run) & .data$n_pairs_run > 0L
        if (!any(ok)) {
          NA_real_
        } else {
          stats::weighted.mean(.data$nPVI_run[ok], w = .data$n_pairs_run[ok])
        }
      },
      .groups = "drop"
    ) %>%
    mutate(
      movement = movement,
      note_value = note_value,
      duration_beat = target
    )
}

sounding_length_by_performance <- function(notes) {
  rows <- list()
  for (movement in names(NOTE_VALUE_PIECES)) {
    onsets <- notes %>%
      filter(
        .data$organ %in% c("E", "Q"),
        .data$take == "take1",
        .data$piece == NOTE_VALUE_PIECES[[movement]]
      ) %>%
      collapse_sounding_length_line()
    for (i in seq_len(nrow(NOTE_VALUES))) {
      note_value <- NOTE_VALUES$note_value[[i]]
      rows[[paste(movement, note_value)]] <- run_sounding_length_npvi(
        onsets,
        NOTE_VALUES$duration_beat[[i]],
        note_value,
        movement
      )
    }
  }
  bind_rows(rows)
}

plot_note_value_npvi <- function(perf, movement, note_value) {
  label <- gsub("_", " ", note_value)
  perf %>%
    mutate(
      native_language_group = factor(
        .data$native_language_group,
        levels = names(NPVI_LANGUAGE_COLOURS)
      ),
      performer = reorder(.data$performer, .data$nPVI, FUN = mean)
    ) %>%
    ggplot(aes(
      x = .data$performer,
      y = .data$nPVI,
      colour = .data$native_language_group,
      shape = .data$organ
    )) +
    geom_point(size = 2.2, alpha = 0.9, position = position_dodge(width = 0.35)) +
    scale_colour_manual(values = NPVI_LANGUAGE_COLOURS, na.value = "grey40") +
    scale_shape_organ() +
    labs(
      title = paste0("nPVI: ", movement, " ", label, "s"),
      subtitle = paste(
        paste0("Adjacent runs of written ", label, "s only."),
        "Highest pitch at each onset. Take 1.",
        "Pair-weighted mean of run nPVIs on performed IOI.",
        "E and Q are dodged."
      ),
      x = "Performer",
      y = "nPVI",
      colour = "Native language",
      shape = "Organ"
    ) +
    theme_bw(base_size = 11) +
    theme(
      axis.text.x = element_text(size = 8, angle = 45, hjust = 1),
      plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm")
    )
}
