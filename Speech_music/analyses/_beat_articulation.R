# Beat-join articulation from notes.csv, matching
# fugue_analyses/542b/articulation/542b_articulation_before_beat_by_performer_organ_take.R
# Metric: overlap at the whole-beat boundary as % of the labelled IBI.
# Positive = overlap / over-legato; negative = gap. Do not copy notes.csv.

MAX_ARTICULATION_GAP_PCT <- 200
MAX_ARTICULATION_MAD <- 6
MIN_FINAL_NOTE_DURATION_SEC <- 0.03
MIN_BEAT_DURATION_SEC <- 0.05
MIN_MISSING_MIDI_BEATS <- 4L

excluded_missing_whole_beats <- function(notes, min_missing = MIN_MISSING_MIDI_BEATS) {
  notes %>%
    filter(near((onset_beat + bar_offset) %% 1, 0), is.finite(onset_sec)) %>%
    distinct(performance, onset_beat, bar_offset) %>%
    group_by(performance) %>%
    group_modify(function(d, ...) {
      off <- d$bar_offset[[1]]
      beats <- sort(unique(d$onset_beat))
      if (length(beats) < 2) {
        return(tibble(beat_pos = numeric()))
      }
      excluded <- numeric()
      for (i in seq_len(length(beats) - 1L)) {
        if (beats[[i + 1]] <= beats[[i]] + 1) {
          next
        }
        skipped <- seq(beats[[i]] + 1, beats[[i + 1]] - 1, by = 1)
        if (length(skipped) >= min_missing) {
          excluded <- c(excluded, skipped)
        }
      }
      tibble(beat_pos = unique(excluded), bar_offset = off)
    }) %>%
    ungroup() %>%
    select(performance, beat_pos)
}

beat_join_articulation_from_notes <- function(notes) {
  notes <- notes %>%
    filter(
      organ %in% c("E", "Q"),
      take == "take1",
      piece %in% vapply(TEMPO_MAP_SPECS, `[[`, character(1), "notes_piece")
    ) %>%
    mutate(
      movement = dplyr::recode(
        piece,
        MendelssohnI = "MI",
        MendelssohnIV = "MIV"
      ),
      bar_offset = pacing_bar_offset(movement),
      offset_beat = onset_beat + duration_beat,
      offset_sec = onset_sec + duration_sec
    ) %>%
    filter(movement %in% names(TEMPO_MAP_SPECS), is.finite(onset_sec), is.finite(duration_sec))

  y_lim <- tibble(
    movement = names(TEMPO_MAP_SPECS),
    y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
  )
  excluded <- excluded_missing_whole_beats(notes)

  performed_onsets <- notes %>%
    group_by(performance, performer, organ, take, movement, bar_offset, onset_beat) %>%
    summarise(first_onset_sec = min(onset_sec, na.rm = TRUE), .groups = "drop")

  beat_durations <- performed_onsets %>%
    filter(near((onset_beat + bar_offset) %% 1, 0)) %>%
    group_by(performance, performer, organ, take, movement) %>%
    arrange(onset_beat, .by_group = TRUE) %>%
    mutate(
      beat_duration_sec = first_onset_sec - lag(first_onset_sec),
      delta_beats = onset_beat - lag(onset_beat),
      local_bpm = 60 * delta_beats / beat_duration_sec
    ) %>%
    ungroup() %>%
    left_join(y_lim, by = "movement") %>%
    filter(
      near(delta_beats, 1),
      is.finite(beat_duration_sec),
      beat_duration_sec >= MIN_BEAT_DURATION_SEC,
      is.finite(local_bpm),
      local_bpm > 0,
      local_bpm <= y_max
    ) %>%
    select(performance, performer, organ, take, movement, onset_beat, beat_duration_sec)

  releasing <- notes %>%
    group_by(performance, performer, organ, take, movement, bar_offset, offset_beat) %>%
    summarise(
      release_sec = max(offset_sec, na.rm = TRUE),
      first_onset_sec = min(onset_sec, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(played_duration_sec = release_sec - first_onset_sec) %>%
    filter(near((offset_beat + bar_offset) %% 1, 0))

  next_onsets <- performed_onsets %>%
    select(
      performance, performer, organ, take, movement,
      next_onset_beat = onset_beat,
      first_next_onset_sec = first_onset_sec
    )

  composed_onsets <- notes %>%
    distinct(performance, next_onset_beat = onset_beat)

  boundary <- releasing %>%
    inner_join(composed_onsets, by = c("performance", "offset_beat" = "next_onset_beat")) %>%
    left_join(
      next_onsets,
      by = c(
        "performance", "performer", "organ", "take", "movement",
        "offset_beat" = "next_onset_beat"
      )
    ) %>%
    mutate(
      beat_start = offset_beat - 1,
      target_bar_number = floor((offset_beat + bar_offset) / BEATS_PER_BAR) + 1,
      beat_entered = floor((offset_beat + bar_offset) %% BEATS_PER_BAR) + 1,
      bar_position = target_bar_number + (beat_entered - 1) / BEATS_PER_BAR,
      overlap_sec = release_sec - first_next_onset_sec
    ) %>%
    filter(target_bar_number > 1 | beat_entered >= 2) %>%
    left_join(
      beat_durations %>% rename(offset_beat = onset_beat),
      by = c("performance", "performer", "organ", "take", "movement", "offset_beat")
    ) %>%
    anti_join(excluded %>% rename(beat_start = beat_pos), by = c("performance", "beat_start")) %>%
    anti_join(excluded %>% rename(offset_beat = beat_pos), by = c("performance", "offset_beat")) %>%
    mutate(articulation_pct_of_beat = 100 * overlap_sec / beat_duration_sec) %>%
    filter(
      is.finite(articulation_pct_of_beat),
      beat_duration_sec > 0,
      played_duration_sec >= MIN_FINAL_NOTE_DURATION_SEC
    )

  boundary %>%
    group_by(performance) %>%
    mutate(
      articulation_median = median(articulation_pct_of_beat, na.rm = TRUE),
      articulation_mad = mad(articulation_pct_of_beat, na.rm = TRUE),
      articulation_mad = if_else(articulation_mad > 0, articulation_mad, 1),
      keep_articulation =
        abs(articulation_pct_of_beat) <= MAX_ARTICULATION_GAP_PCT &
        abs(articulation_pct_of_beat - articulation_median) / articulation_mad <=
        MAX_ARTICULATION_MAD
    ) %>%
    ungroup() %>%
    filter(keep_articulation) %>%
    group_by(
      performer, organ, take, performance, movement,
      target_bar_number, bar_position
    ) %>%
    summarise(
      y = mean(articulation_pct_of_beat, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(family = "articulation", event_beat = (bar_position - 1) * BEATS_PER_BAR)
}

plot_before_beat_articulation_map <- function(df, piece, organ_code, x_max) {
  organ_lab <- unname(organ_id_labels[[organ_code]])
  mean_df <- df %>%
    filter(is.finite(y)) %>%
    group_by(bar_position) %>%
    summarise(y = mean(y), .groups = "drop")
  ggplot(df, aes(bar_position, y)) +
    geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4) +
    geom_segment(
      aes(xend = bar_position, y = 0, yend = y),
      linewidth = 0.3,
      alpha = 0.7,
      colour = "steelblue"
    ) +
    geom_point(size = 0.5, alpha = 0.8, colour = "steelblue") +
    geom_line(
      data = mean_df,
      aes(bar_position, y),
      inherit.aes = FALSE,
      colour = "grey20",
      linetype = "dotted",
      linewidth = 0.7
    ) +
    facet_wrap(~performer, ncol = 1) +
    scale_x_continuous(
      limits = c(1, x_max),
      breaks = seq(1, floor(x_max), by = 10),
      name = "Bar number (four beats per bar)"
    ) +
    labs(
      title = paste0(piece, " (", organ_lab, ", take1): articulation at the end of each beat span"),
      subtitle = paste(
        "notes.csv; first onset / last release; + = overlap, − = gap;",
        "% of labelled IBI; duration- and MAD-filtered; MIDI gaps excluded.",
        "Dotted: mean of players on this organ."
      ),
      y = "Gap / overlap at end of beat (% of labelled IBI)"
    ) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "none")
}
