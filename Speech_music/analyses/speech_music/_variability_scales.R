# Within- and between-window overall variability (Section 3.2 check),
# added 2026-10-26. Sourced by analyses/speech_music/speech_performance_reliability.R
# after analyses/speech_music/_note_ioi_cv.R (uses boot_r_ci(), loo_range(), cor_pair(),
# average_group_targets(), timing_group_specs, speech_rows, speech_recordings,
# speech_perf_speech, beat_tempo, perf_averaged).
#
# Question: §3.2.4 interprets the prose syllable-CV / IBI-CV link as
# phrase-level shaping. Whole-passage CV mixes slow changes (differences
# between phrases or bars) with fast ones (unevenness inside them). This
# splits each CV into two parts, using one fixed window per domain chosen
# from the material, not tuned to the data:
#   speech: pause-delimited phrases, i.e. exactly the runs that syllable nPVI
#           uses (summarise_speech_recording() in analyses/_speech.R: a real
#           pause, a blank row, or unlabelled time ends a phrase;
#           unpronounced syllables and empty pause slots are skipped);
#   music:  bars (bar numbers as in the tempo maps), using the same retained
#           one-beat IBIs as mean tempo and IBI CV (ibi_for_summaries()).
# For each recording or performance, with windows of at least two events:
#   within_cv_pct  = 100 x pooled within-window SD / grand mean
#   between_cv_pct = 100 x SD of window means / grand mean
# Both are relative to the same grand mean, so they are scale-free and can be
# averaged across movements, like IBI CV. Speech also gets
#   final_lengthening_pct = 100 x (mean phrase-final syllable duration /
#                                  mean phrase-internal syllable duration - 1)
# over phrases of at least two syllables. Phrase-final lengthening sits
# inside the within-phrase part, so it is reported separately.
# Organs are averaged within performer after each value is taken.
#
# Outputs (output/speech_music/summaries/):
#   variability_scales_speech.csv        one row per reader x sample
#   variability_scales_performance.csv   one row per performance
#   variability_scales_consistency.csv   prose-poetry and movement-pair r
#   speech_performance_variability_scales.csv  speech vs playing r

MIN_WINDOW_EVENTS <- 2L

window_cv_parts <- function(d, w) {
  counts <- table(w)
  keep <- as.character(w) %in% names(counts)[counts >= MIN_WINDOW_EVENTS]
  d <- d[keep]
  w <- as.character(w[keep])
  n_windows <- length(unique(w))
  if (n_windows < 2L) {
    return(tibble(
      n_events = length(d), n_windows = n_windows,
      within_cv_pct = NA_real_, between_cv_pct = NA_real_
    ))
  }
  gm <- mean(d)
  wm <- tapply(d, w, mean)
  within_sd <- sqrt(sum((d - wm[w])^2) / (length(d) - n_windows))
  between_sd <- stats::sd(as.numeric(wm))
  tibble(
    n_events = length(d),
    n_windows = n_windows,
    within_cv_pct = 100 * within_sd / gm,
    between_cv_pct = 100 * between_sd / gm
  )
}

# Same run rules as summarise_speech_recording(); returns pronounced
# syllables with their phrase (run) id.
speech_phrase_rows <- function(df) {
  df <- dplyr::arrange(df, .data$position)
  lab <- df$syllable
  dur <- df$syllable_duration
  text <- is_text_label(lab)
  dash <- is_dash_label(lab)
  pronounced <- text & is.finite(dur) & dur >= UNPRONOUNCED_MAX_SEC
  unpronounced <- text & !pronounced
  has_times <- is.finite(df$tmin) & is.finite(df$tmax)
  empty_pause_slot <- dash & (!has_times | dur < UNPRONOUNCED_MAX_SEC)
  skip <- unpronounced | empty_pause_slot
  run_id <- integer(nrow(df))
  current <- 0L
  open <- FALSE
  last_end <- NA_real_
  for (i in seq_len(nrow(df))) {
    if (pronounced[i]) {
      if (open && is.finite(last_end) && df$tmin[i] - last_end > 1e-6) {
        open <- FALSE
      }
      if (!open) {
        current <- current + 1L
        open <- TRUE
      }
      run_id[i] <- current
      last_end <- df$tmax[i]
    } else if (skip[i]) {
      if (has_times[i] && (!is.finite(last_end) || df$tmax[i] > last_end)) {
        last_end <- df$tmax[i]
      }
    } else {
      open <- FALSE
    }
  }
  tibble(dur = dur[pronounced], run_id = run_id[pronounced])
}

speech_scale_summary <- function(df) {
  rows <- speech_phrase_rows(df)
  parts <- window_cv_parts(rows$dur, rows$run_id)
  multi <- rows %>%
    group_by(run_id) %>%
    filter(n() >= 2L) %>%
    mutate(is_final = row_number() == n()) %>%
    ungroup()
  final_pct <- if (nrow(multi) && any(multi$is_final) && any(!multi$is_final)) {
    100 * (mean(multi$dur[multi$is_final]) / mean(multi$dur[!multi$is_final]) - 1)
  } else {
    NA_real_
  }
  bind_cols(
    parts,
    tibble(
      n_pronounced_check = nrow(rows),
      cv_all_check = 100 * stats::sd(rows$dur) / mean(rows$dur),
      final_lengthening_pct = final_pct
    )
  )
}

message("Within- and between-window variability…")
chosen_recordings <- speech_recordings %>%
  filter(corpus %in% c("prose", "poetry")) %>%
  distinct(corpus, performer, recording_id)

speech_scales <- speech_rows %>%
  semi_join(chosen_recordings, by = c("corpus", "performer", "recording_id")) %>%
  group_by(corpus, performer, recording_id) %>%
  group_modify(~ speech_scale_summary(.x)) %>%
  ungroup() %>%
  mutate(sample = if_else(corpus == "prose", "Prose", "Poetry")) %>%
  left_join(
    speech_samples %>%
      filter(as.character(sample) %in% c("Prose", "Poetry")) %>%
      transmute(performer, sample = as.character(sample), native_language_group, n_pronounced, cv_syllable_duration_pct),
    by = c("performer", "sample")
  )
# Checks: same syllables and same whole-reading CV as the main speech table.
stopifnot(nrow(speech_scales) == 60L)
stopifnot(all(speech_scales$n_pronounced_check == speech_scales$n_pronounced))
stopifnot(isTRUE(all.equal(speech_scales$cv_all_check, speech_scales$cv_syllable_duration_pct)))

write_piece_csv(
  speech_scales %>%
    select(
      sample, performer, native_language_group, n_events, n_windows,
      cv_syllable_duration_pct, within_cv_pct, between_cv_pct, final_lengthening_pct
    ) %>%
    arrange(sample, performer),
  output_path("speech_music", "summaries", "variability_scales_speech.csv")
)

bar_ibis <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo)) %>%
  mutate(bar = floor(bar_position + 1e-9))

perf_scales <- bar_ibis %>%
  group_by(performance, performer, organ, movement) %>%
  group_modify(~ bind_cols(
    window_cv_parts(.x$duration_seconds, .x$bar),
    tibble(cv_all_check = 100 * stats::sd(.x$duration_seconds) / mean(.x$duration_seconds))
  )) %>%
  ungroup() %>%
  left_join(perf %>% select(performance, cv_ibi_pct), by = "performance")
# Check: the same IBIs as IBI CV.
stopifnot(isTRUE(all.equal(perf_scales$cv_all_check, perf_scales$cv_ibi_pct)))

write_piece_csv(
  perf_scales %>%
    select(performance, performer, organ, movement, n_events, n_windows, cv_ibi_pct, within_cv_pct, between_cv_pct) %>%
    arrange(movement, performer, organ),
  output_path("speech_music", "summaries", "variability_scales_performance.csv")
)

perf_scales_averaged <- perf_scales %>%
  group_by(performer, movement) %>%
  summarise(across(c(cv_ibi_pct, within_cv_pct, between_cv_pct), mean), .groups = "drop")

# Within-domain consistency.
speech_scale_long <- speech_scales %>%
  select(performer, sample, cv_syllable_duration_pct, within_cv_pct, between_cv_pct, final_lengthening_pct) %>%
  pivot_longer(-c(performer, sample), names_to = "measure", values_to = "value")
speech_consistency <- speech_scale_long %>%
  pivot_wider(names_from = sample, values_from = value) %>%
  group_by(measure) %>%
  summarise(cor_pair(Prose, Poetry), .groups = "drop") %>%
  mutate(domain = "speech", pair = "Prose–Poetry", .before = 1)
perf_consistency <- map_dfr(c("cv_ibi_pct", "within_cv_pct", "between_cv_pct"), function(m) {
  wide <- perf_scales_averaged %>%
    select(performer, movement, value = all_of(m)) %>%
    pivot_wider(names_from = movement, values_from = value)
  movements <- intersect(MOVEMENT_LEVELS, names(wide))
  map_dfr(combn(movements, 2, simplify = FALSE), function(p) {
    cor_pair(wide[[p[[1]]]], wide[[p[[2]]]]) %>%
      mutate(domain = "performance", pair = paste(p[[1]], p[[2]], sep = "–"), measure = m, .before = 1)
  })
})
write_piece_csv(
  bind_rows(speech_consistency, perf_consistency),
  output_path("speech_music", "summaries", "variability_scales_consistency.csv")
)

# Speech vs playing, four-movement averages (all four required).
perf_scale_all4 <- map_dfr(c("cv_ibi_pct", "within_cv_pct", "between_cv_pct"), function(m) {
  average_group_targets(perf_scales_averaged, timing_group_specs["all4"], m) %>%
    transmute(performer, performance_measure = m, performance_value = value)
})
set.seed(20261026)
speech_perf_scales <- speech_scale_long %>%
  rename(speech_measure = measure, speech_value = value) %>%
  inner_join(perf_scale_all4, by = "performer", relationship = "many-to-many") %>%
  filter(is.finite(speech_value), is.finite(performance_value)) %>%
  group_by(sample, speech_measure, performance_measure) %>%
  summarise(
    cor_pair(speech_value, performance_value),
    boot_r_ci(speech_value, performance_value),
    loo_range(speech_value, performance_value),
    .groups = "drop"
  ) %>%
  arrange(sample, speech_measure, performance_measure)
write_piece_csv(
  speech_perf_scales,
  output_path("speech_music", "summaries", "speech_performance_variability_scales.csv")
)
