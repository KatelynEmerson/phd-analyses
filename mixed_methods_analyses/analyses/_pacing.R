# Through-piece pacing. Tempo maps follow fugue_analyses beat-level IBI:
# notes.csv, mean onset_sec at each whole-beat score time, BPM =
# one beat / duration_seconds * 60, y clipped to a musical range.
# Beat-join articulation is also from notes.csv. Asynchrony comes from the parquet.
# Do not copy notes.csv.

MIN_IBI_SPANS <- 40L
N_PROGRESS_BINS <- 20L
PACING_LOESS_SPAN <- 0.4
BEATS_PER_BAR <- 4

TEMPO_MAP_SPECS <- list(
  "542a" = list(notes_piece = "542a", y_max = 95, x_max = 49),
  "542b" = list(notes_piece = "542b", y_max = 160, x_max = 115),
  MI = list(notes_piece = "MendelssohnI", y_max = 250, x_max = 130),
  MIV = list(notes_piece = "MendelssohnIV", y_max = 700, x_max = 145)
)

TEMPO_MAP_LANGUAGE_COLOURS <- c(
  English = "#2166ac",
  French = "#b2182b",
  German = "#4daf4a",
  Italian = "#984ea3",
  Korean = "#ff7f00",
  Mandarin = "#a65628",
  Swedish = "#f781bf"
)

pacing_bar_offset <- function(movement) {
  if_else(as.character(movement) == "542b", 1.5, 0)
}

pacing_bar_position <- function(beat, movement) {
  (beat + pacing_bar_offset(movement)) / BEATS_PER_BAR + 1
}

notes_csv_path <- function() {
  path <- file.path(score_expression_root(), "input", "notes.csv")
  if (!file.exists(path)) {
    stop(
      "Missing notes.csv at ", path,
      ". Read it from organ_score_expression; do not copy it into this repo.",
      call. = FALSE
    )
  }
  path
}

beat_tempo_from_notes <- function(notes) {
  notes %>%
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
      bar_offset = pacing_bar_offset(movement)
    ) %>%
    filter(movement %in% names(TEMPO_MAP_SPECS)) %>%
    group_by(
      performance, performer, organ, piece, take, movement, bar_offset, onset_beat
    ) %>%
    # Simultaneous composed onsets at a beat are collapsed to their mean
    # performed onset before beat-to-beat tempo is computed.
    summarise(onset_sec = mean(onset_sec, na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(onset_sec)) %>%
    filter_whole_beat_onsets() %>%
    group_by(performance, performer, organ, piece, take, movement, bar_offset) %>%
    arrange(onset_beat, .by_group = TRUE) %>%
    mutate(
      duration_seconds = lead(onset_sec) - onset_sec,
      duration_beats = lead(onset_beat) - onset_beat,
      beats_per_minute = duration_beats / duration_seconds * 60,
      bar_position = (onset_beat + bar_offset) / BEATS_PER_BAR + 1,
      bar_number = floor((onset_beat + bar_offset) / BEATS_PER_BAR) + 1
    ) %>%
    ungroup() %>%
    filter(
      is.finite(duration_seconds),
      duration_seconds > 0,
      is.finite(beats_per_minute)
    )
}

is_one_beat_span <- function(duration_beats) {
  is.finite(duration_beats) & abs(duration_beats - 1) < 1e-6
}

# A crotchet shorter than 100 ms is not a played beat. MIV's ceiling is
# 700 BPM (86 ms), so this floor is what removes the remaining capture
# spikes, of 87–98 ms, that the ceiling would still draw.
MIN_RETAINED_IBI_SEC <- 0.1

retained_one_beat_span <- function(duration_beats, bpm, duration_seconds, y_max) {
  is_one_beat_span(duration_beats) &
    is.finite(bpm) & bpm > 0 & bpm <= y_max &
    is.finite(duration_seconds) & duration_seconds >= MIN_RETAINED_IBI_SEC
}

ibi_from_beat_tempo <- function(beat_tempo) {
  beat_tempo %>%
    transmute(
      performer, movement, organ, performance,
      event_beat = onset_beat,
      bar_position,
      family = "ibi",
      y = beats_per_minute,
      duration_seconds,
      duration_beats
    )
}

ibi_for_summaries <- function(ibi) {
  y_max <- tibble(
    movement = names(TEMPO_MAP_SPECS),
    y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
  )
  ibi %>%
    left_join(y_max, by = "movement") %>%
    filter(retained_one_beat_span(duration_beats, y, duration_seconds, y_max)) %>%
    select(-y_max)
}

beat_tempo_summary <- function(beat_tempo) {
  ibi_raw <- ibi_from_beat_tempo(beat_tempo)
  tempo_points <- ibi_for_summaries(ibi_raw)
  y_max <- tibble(
    movement = names(TEMPO_MAP_SPECS),
    y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
  )
  tempo_clip <- ibi_raw %>%
    left_join(y_max, by = "movement") %>%
    group_by(performance, performer, organ, movement) %>%
    summarise(
      n_above_map_limit = sum(
        is_one_beat_span(duration_beats) & is.finite(y) & y > 0 &
          !retained_one_beat_span(duration_beats, y, duration_seconds, y_max)
      ),
      .groups = "drop"
    )

  tempo_points %>%
    group_by(performance, performer, organ, movement) %>%
    summarise(
      n_tempo_map_points = n(),
      # mean_tempo_beatwise is the arithmetic mean of beat-to-beat BPM.
      # mean_tempo is 60 / mean retained IBI, the gross-rate analogue.
      # Tempo CV divides the SD by mean_tempo_beatwise, the mean of the same BPM values.
      mean_tempo_beatwise = mean(y),
      mean_tempo = 60 / mean(duration_seconds),
      sd_tempo_bpm = if (n() >= 2L) stats::sd(y) else NA_real_,
      cv_tempo_pct = if (n() >= 2L) 100 * stats::sd(y) / mean(y) else NA_real_,
      # Main tempo variability measure: CV of the retained IBIs themselves
      # (scale-free, so movements with different basic tempi can be averaged).
      # sd_tempo_bpm and cv_tempo_pct (BPM-based) stay for the appendix.
      mean_ibi_ms = 1000 * mean(duration_seconds),
      sd_ibi_ms = if (n() >= 2L) 1000 * stats::sd(duration_seconds) else NA_real_,
      cv_ibi_pct = if (n() >= 2L) 100 * stats::sd(duration_seconds) / mean(duration_seconds) else NA_real_,
      .groups = "drop"
    ) %>%
    left_join(tempo_clip, by = c("performance", "performer", "organ", "movement"))
}

plot_notes_ibi_map <- function(df, piece, organ_code, y_max, x_max) {
  organ_lab <- unname(organ_id_labels[[organ_code]])
  df <- df %>%
    filter(is.na(duration_seconds) | duration_seconds >= MIN_RETAINED_IBI_SEC)
  mean_df <- df %>%
    filter(is.finite(y), y > 0, y <= y_max) %>%
    group_by(bar_position) %>%
    summarise(y = mean(y), .groups = "drop")
  ggplot(df, aes(bar_position, y, group = performance, colour = native_language_group)) +
    geom_line(linewidth = 0.4) +
    geom_point(size = 0.4) +
    geom_line(
      data = mean_df,
      aes(bar_position, y),
      inherit.aes = FALSE,
      colour = "grey20",
      linetype = "dotted",
      linewidth = 0.7
    ) +
    facet_wrap(~performer, ncol = 5) +
    scale_x_continuous(
      limits = c(1, x_max),
      breaks = tempo_map_bar_axis_breaks(x_max),
      name = "Bar number"
    ) +
    scale_y_continuous(limits = c(0, y_max), name = "Tempo (BPM)") +
    scale_colour_manual(values = TEMPO_MAP_LANGUAGE_COLOURS, na.value = "grey50") +
    labs(
      title = paste0(
        "All performers, ", piece, " ", organ_lab, " take 1: beat-level tempo map"
      ),
      subtitle = paste(
        "Whole-beat mean onset from notes.csv.",
        "BPM = one beat / Δseconds × 60. Y clipped at", y_max, "BPM.",
        "Dotted: mean of players on this organ."
      ),
      colour = "Native language"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      legend.position = "bottom"
    )
}

PACING_EXTRA_COLS <- c(
  "containing_beat_start",
  "beat_span_bpm",
  "beat_span_duration_sec",
  "onset_bar_position",
  "offset_bar_position",
  "onset_bar_number"
)

pacing_read_columns <- function() {
  unique(c(NOTE_FEATURE_COLS, ASYNC_FEATURE_COLS, PACING_EXTRA_COLS))
}

piece_progress <- function(beat, max_beat) {
  out <- as.numeric(beat / max_beat)
  bad <- !is.finite(max_beat) | max_beat <= 0
  out[bad] <- NA_real_
  out
}

articulation_pacing_rows <- function(notes) {
  notes %>%
    filter_v1_abutted() %>%
    filter(is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= GAP_OUTLIER_CUT) %>%
    transmute(
      performer, movement, organ, performance,
      event_beat = onset_beat,
      bar_position = onset_bar_position,
      family = "articulation",
      y = gap_pct_of_ioi
    )
}

offset_pacing_rows <- function(notes) {
  spec <- performer_ols_families$offset_asynchrony
  asynchrony_v1_sample(notes, spec) %>%
    transmute(
      performer, movement, organ, performance,
      event_beat = offset_beat,
      bar_position = offset_bar_position,
      family = "offset_asynchrony",
      y = spread_pct_crotchet
    )
}

onset_pacing_rows <- function(notes) {
  spec <- performer_ols_families$onset_asynchrony
  asynchrony_v1_sample(notes, spec) %>%
    transmute(
      performer, movement, organ, performance,
      event_beat = onset_beat,
      bar_position = onset_bar_position,
      family = "onset_asynchrony",
      y = spread_pct_crotchet
    )
}

add_piece_progress <- function(df, max_beats) {
  df %>%
    left_join(max_beats, by = "movement") %>%
    mutate(progress = piece_progress(event_beat, max_beat)) %>%
    select(-max_beat)
}

eligible_ibi_slices <- function(ibi) {
  ibi %>%
    count(performer, movement, organ, performance, name = "n") %>%
    mutate(eligible = n >= MIN_IBI_SPANS)
}

curve_shape_one <- function(progress, y) {
  ok <- is.finite(progress) & is.finite(y)
  progress <- progress[ok]
  y <- y[ok]
  n <- length(y)
  empty <- tibble(
    n_points = n,
    slope = NA_real_,
    first10 = NA_real_,
    last10 = NA_real_,
    end_minus_start = NA_real_,
    mid = NA_real_,
    arch = NA_real_,
    peak_progress = NA_real_,
    y_mean = if (n == 0L) NA_real_ else mean(y)
  )
  if (n < 8L) {
    return(empty)
  }
  slope <- unname(stats::coef(stats::lm(y ~ progress))[[2]])
  n_first <- sum(progress <= 0.10)
  n_last <- sum(progress >= 0.90)
  n_mid <- sum(progress >= 0.45 & progress <= 0.55)
  first10 <- if (n_first >= 3L) mean(y[progress <= 0.10]) else NA_real_
  last10 <- if (n_last >= 3L) mean(y[progress >= 0.90]) else NA_real_
  mid <- if (n_mid >= 3L) mean(y[progress >= 0.45 & progress <= 0.55]) else NA_real_
  peak_progress <- tryCatch(
    {
      grid <- seq(min(progress), max(progress), length.out = 51L)
      sm <- stats::predict(
        stats::loess(y ~ progress, span = PACING_LOESS_SPAN, degree = 1),
        newdata = data.frame(progress = grid)
      )
      if (!any(is.finite(sm))) {
        NA_real_
      } else {
        grid[[which.max(sm)]]
      }
    },
    error = function(e) NA_real_
  )
  tibble(
    n_points = n,
    slope = slope,
    first10 = first10,
    last10 = last10,
    end_minus_start = last10 - first10,
    mid = mid,
    arch = mid - 0.5 * (first10 + last10),
    peak_progress = peak_progress,
    y_mean = mean(y)
  )
}

pacing_curve_summaries <- function(df) {
  df %>%
    group_by(family, movement, performer, organ, performance) %>%
    group_modify(~ curve_shape_one(.x$progress, .x$y)) %>%
    ungroup()
}

piece_mean_curve <- function(df) {
  keys <- c("family", "movement", "organ")
  extra <- intersect(c("event_beat", "bar_position", "bin", "bin_mid"), names(df))
  df %>%
    group_by(across(all_of(c(keys, extra)))) %>%
    summarise(y = mean(y, na.rm = TRUE), n = n(), .groups = "drop")
}

progress_bin_means <- function(df) {
  df %>%
    filter(is.finite(progress), is.finite(y)) %>%
    mutate(
      bin = pmin(
        N_PROGRESS_BINS,
        pmax(1L, floor(progress * N_PROGRESS_BINS) + 1L)
      ),
      bin_mid = (bin - 0.5) / N_PROGRESS_BINS
    ) %>%
    group_by(family, movement, performer, organ, performance, bin, bin_mid) %>%
    summarise(
      y = mean(y),
      bar_position = mean(bar_position, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
}

piece_z <- function(df) {
  df %>%
    group_by(family, movement) %>%
    mutate(
      y_z = {
        s <- stats::sd(y, na.rm = TRUE)
        m <- mean(y, na.rm = TRUE)
        if (!is.finite(s) || s < 1e-12) {
          rep(0, n())
        } else {
          as.numeric((y - m) / s)
        }
      }
    ) %>%
    ungroup()
}

ibi_shape_pca <- function(piece_df) {
  if (nrow(piece_df) == 0) {
    return(NULL)
  }
  piece <- as.character(piece_df$movement[[1]])
  grid <- sort(unique(piece_df$event_beat[is.finite(piece_df$event_beat)]))
  if (length(grid) < 8L) {
    return(NULL)
  }
  slices <- piece_df %>%
    distinct(performer, organ, performance)
  mat <- matrix(NA_real_, nrow = nrow(slices), ncol = length(grid))
  for (i in seq_len(nrow(slices))) {
    one <- piece_df %>%
      filter(performance == slices$performance[[i]]) %>%
      arrange(event_beat)
    if (nrow(one) < 8L) {
      next
    }
    approx_y <- stats::approx(
      x = one$event_beat,
      y = one$y,
      xout = grid,
      rule = 1,
      ties = "ordered"
    )$y
    mat[i, ] <- approx_y - mean(approx_y, na.rm = TRUE)
  }
  keep <- rowSums(is.finite(mat)) >= 0.8 * ncol(mat)
  if (sum(keep) < 3L) {
    return(NULL)
  }
  mat_k <- mat[keep, , drop = FALSE]
  col_ok <- colSums(is.finite(mat_k)) >= 3L
  mat_k <- mat_k[, col_ok, drop = FALSE]
  grid_k <- grid[col_ok]
  for (j in seq_len(ncol(mat_k))) {
    miss <- !is.finite(mat_k[, j])
    if (any(miss)) {
      mat_k[miss, j] <- mean(mat_k[!miss, j])
    }
  }
  pca <- stats::prcomp(mat_k, center = TRUE, scale. = FALSE)
  n_pc <- min(3L, ncol(pca$x))
  scores <- slices[keep, , drop = FALSE] %>%
    mutate(movement = piece)
  for (k in seq_len(n_pc)) {
    scores[[paste0("PC", k)]] <- pca$x[, k]
  }
  loadings <- tibble(
    movement = piece,
    event_beat = grid_k,
    bar_position = pacing_bar_position(grid_k, piece)
  )
  for (k in seq_len(n_pc)) {
    loadings[[paste0("PC", k)]] <- pca$rotation[, k]
  }
  variance <- tibble(
    movement = piece,
    PC = paste0("PC", seq_len(n_pc)),
    prop_var = as.numeric(summary(pca)$importance[2, seq_len(n_pc)])
  )
  list(scores = scores, loadings = loadings, variance = variance)
}

pacing_family_lab <- function(family) {
  recode(
    family,
    ibi = "Tempo (IBI)",
    articulation = "Articulation",
    onset_asynchrony = "Onset asynchrony",
    offset_asynchrony = "Offset asynchrony",
    ioi = "IOI residual"
  )
}

pacing_ylab <- function(family) {
  recode(
    family,
    ibi = "Beat-span tempo (BPM)",
    articulation = "Gap, % of IOI (positive = over-legato)",
    onset_asynchrony = "Onset spread (% of median crotchet)",
    offset_asynchrony = "Offset spread (% of median crotchet)",
    ioi = "IOI residual (log note IOI)"
  )
}

plot_pacing_map <- function(df, mean_df, family_name, piece) {
  ylab <- pacing_ylab(family_name)
  title <- paste(piece, pacing_family_lab(family_name))
  subtitle <- if (identical(family_name, "ibi")) {
    "Crotchet IBI (beat_span_bpm) on the whole-beat grid. Spans < 100 ms dropped (collapsed adjacent beats). Grey: mean of remaining players on that organ. Not note IOI."
  } else if (identical(family_name, "articulation")) {
    "Abutted notes, |gap| ≤ 80, 20 score-progress bins. Grey: mean of all players on that organ. Positive = over-legato."
  } else {
    "Chord grain, no spread cut, 20 score-progress bins. Dotted: mean by organ. Positive = more rolled."
  }
  ggplot(df, aes(bar_position, y, group = performance, colour = organ)) +
    geom_line(
      data = mean_df,
      aes(bar_position, y, group = organ, colour = organ),
      inherit.aes = FALSE,
      linetype = "dotted",
      linewidth = 0.7
    ) +
    geom_line(linewidth = 0.35, alpha = 0.85) +
    scale_colour_organ() +
    facet_wrap(~performer, ncol = 5) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Bar position",
      y = ylab
    ) +
    theme_bw(base_size = 10) +
    theme(
      strip.background = element_rect(fill = "grey95"),
      legend.position = "bottom",
      axis.text = element_text(size = 7)
    )
}

ols_residual_rows <- function(raw, piece, family_name) {
  spec <- performer_ols_families[[family_name]]
  sample_df <- family_sample(raw, spec)
  if (nrow(sample_df) == 0) {
    return(NULL)
  }
  chord_grain <- isTRUE(spec$chord_grain)
  event_beat_col <- if (chord_grain) spec$beat_col else "onset_beat"
  bar_col <- if (identical(family_name, "offset_asynchrony")) {
    "offset_bar_position"
  } else {
    "onset_bar_position"
  }
  scales <- predictor_scales(sample_df, chord_grain)
  eligibility <- sample_df %>%
    count(performer, name = "n") %>%
    mutate(eligible = n >= MIN_PERFORMER_N)
  players <- eligibility$performer[eligibility$eligible]
  bind_rows(lapply(players, function(player) {
    one <- sample_df %>% filter(performer == player)
    n_organs <- n_distinct(one$organ)
    prepared <- prepare_mf(
      one, spec$dv, scales,
      include_organ = n_organs >= 2,
      chord_grain = chord_grain
    )
    fitted <- tryCatch(
      stats::lm(
        v1_formula(
          include_movement = FALSE,
          chord_grain = chord_grain,
          drop_terms = prepared$drop_terms,
          lhs = "y"
        ),
        data = prepared$mf
      ),
      error = function(e) e
    )
    if (inherits(fitted, "error")) {
      return(NULL)
    }
    tibble(
      performer = player,
      movement = piece,
      organ = prepared$mf$organ,
      performance = prepared$mf$performance,
      family = family_name,
      event_beat = prepared$mf[[event_beat_col]],
      bar_position = prepared$mf[[bar_col]],
      y = as.numeric(stats::residuals(fitted))
    )
  }))
}
