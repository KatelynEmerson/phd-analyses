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
# Within-speech and within-performance agreement.
# Does not build a performer-level organist score and does not apply a cutoff.
#
# Speaking rate: pronounced syllables / wall time from the first to the last
# pronounced syllable. Pauses stay in the wall time and are not counted.
# A text syllable under 1 ms was not noticeably pronounced (elision,
# contraction, omitted word or sentence). It is not counted in speaking rate,
# not used for syllable variability, and is skipped in nPVI (it does not end
# a run). Syllable variability and nPVI use pronounced syllables only.
# Main speech variability: syllable-duration CV = 100 * SD / mean of pronounced
# syllable durations (a syllable-based Varco). The instantaneous-rate SD
# (60 / duration) stays as an appendix measure; its CV is written to the
# measure table only.
# Methods or the appendix must state every filter, why it is there, and what it removes.
# That includes each tempo-map cap and how many beats the cap drops.
# A real pause ("-" of at least 1 ms) ends a speech nPVI run; an empty "-"
# slot (under 1 ms or no times) is skipped. A missing whole-beat onset ends an
# IBI nPVI run.
# Mean tempo is 60 / mean retained IBI (one-beat spans inside the map limit).
# mean_tempo_beatwise is the arithmetic mean of those spans' BPM values.
# Tempo SD is the SD of the same beat-to-beat BPM values.
# Main tempo variability: IBI CV = 100 * SD / mean of the same retained IBIs
# (scale-free, so it can be averaged across movements). Tempo SD in BPM stays
# as an appendix measure; the BPM-based CV is written to the measure table only.
# Emmanuel and Queens' CVs are averaged within performer, as for the other measures.
# Those points are the notes.csv whole-beat spans inside the map y-limit
# (542a 95, 542b 160, MI 250, MIV 700) and at least 100 ms long. A shorter
# span is a capture error, not a played crotchet. Points outside either
# limit are the ones the maps clip. Note speeds are not used.
# Never mix written note durations inside an nPVI. Performed-note nPVI is the
# within-duration run nPVI (analyses/npvi/note_value_npvi.R). The voice-wise
# note-IOI nPVI mixes composed length with performed variability and is not used.
#
# Run from the project root:
#   Rscript analyses/speech_music/speech_performance_reliability.R

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("analyses/_piece_labels.R")
source("analyses/_speech.R")
source("analyses/_performance_timing.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/_pacing.R")
source("analyses/npvi/_note_value_npvi.R")

assert_pins()
assert_speech_pin()

stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))

MEASURES_SPEECH <- c(
  "speaking_rate", "sd_instantaneous_rate_per_min", "cv_syllable_duration_pct", "nPVI"
)
MEASURES_PERF <- c("mean_tempo", "sd_tempo_bpm", "cv_ibi_pct", "ibi_nPVI")
# Only scale-free measures are averaged across movements (any group). Mean
# tempo is averaged as within-movement z-scores (mean_tempo_z, below); tempo SD
# in BPM is not averaged at all, because a raw BPM average is dominated by the
# faster movement (2026-10-26).
PERF_MEASURES_WITH_ALL4 <- c("cv_ibi_pct", "ibi_nPVI")
SPEECH_MEASURE_LABELS <- c(
  speaking_rate = "Speaking rate",
  sd_instantaneous_rate_per_min = "Syllable-rate SD",
  cv_syllable_duration_pct = "Syllable-duration CV (%)",
  nPVI = "Speech nPVI"
)
PERF_MEASURE_LABELS <- c(
  mean_tempo = "Beat mean tempo",
  sd_tempo_bpm = "Beat tempo SD",
  cv_ibi_pct = "IBI CV (%)",
  ibi_nPVI = "Beat IBI nPVI"
)
MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")

MOVEMENT_SUBSETS <- list(
  all = c("542a", "542b", "MI", "MIV"),
  no_fantasia = c("542b", "MI", "MIV"),
  no_fugue = c("542a", "MI", "MIV"),
  no_mi = c("542a", "542b", "MIV"),
  no_miv = c("542a", "542b", "MI"),
  bach = c("542a", "542b"),
  mendelssohn = c("MI", "MIV"),
  fugue_miv = c("542b", "MIV"),
  fugue_mi = c("542b", "MI"),
  fantasia_mi = c("542a", "MI"),
  fantasia_miv = c("542a", "MIV")
)

# Speech label helpers, pair_weighted_npvi(), and summarise_speech_recording()
# live in analyses/_speech.R so every speech script applies the same rules.

cor_pair <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  n <- sum(ok)
  tibble(
    n = n,
    r_pearson = if (n < 3L) NA_real_ else stats::cor(x[ok], y[ok]),
    rho_spearman = if (n < 3L) {
      NA_real_
    } else {
      suppressWarnings(stats::cor(x[ok], y[ok], method = "spearman"))
    }
  )
}

# Performer sum of squares / total sum of squares after the context mean
# is removed. Complete cases on every context in the supplied table.
performer_variance_share <- function(df, value_col, context_col, id_col) {
  contexts <- unique(df[[context_col]])
  wide_n <- df %>%
    filter(is.finite(.data[[value_col]])) %>%
    distinct(.data[[id_col]], .data[[context_col]]) %>%
    count(.data[[id_col]], name = "n_contexts")
  keep <- wide_n %>% filter(.data$n_contexts == length(contexts)) %>% pull(.data[[id_col]])
  d <- df %>%
    filter(.data[[id_col]] %in% keep, is.finite(.data[[value_col]])) %>%
    group_by(.data[[context_col]]) %>%
    mutate(.centered = .data[[value_col]] - mean(.data[[value_col]])) %>%
    ungroup()
  if (n_distinct(d[[id_col]]) < 3L || nrow(d) < 3L) {
    return(tibble(
      n_performers = n_distinct(d[[id_col]]),
      n_observations = nrow(d),
      variance_share = NA_real_
    ))
  }
  fit <- stats::aov(
    stats::reformulate(id_col, response = ".centered"),
    data = d
  )
  ss <- summary(fit)[[1]][, "Sum Sq"]
  tibble(
    n_performers = n_distinct(d[[id_col]]),
    n_observations = nrow(d),
    variance_share = ss[[1]] / sum(ss)
  )
}

context_means <- function(df, value_col, context_col) {
  df %>%
    filter(is.finite(.data[[value_col]])) %>%
    group_by(.data[[context_col]]) %>%
    summarise(
      n = n(),
      mean_value = mean(.data[[value_col]]),
      sd_value = stats::sd(.data[[value_col]]),
      .groups = "drop"
    )
}

demo <- load_performer_demographics() %>%
  distinct(performer, native_language_group, native_language_full, gender)

message("Reading speech syllables…")
speech_rows <- load_speech_syllables() %>% filter(!is_redo)

speech_recordings <- speech_rows %>%
  group_by(corpus, performer, recording_id) %>%
  group_modify(~ summarise_speech_recording(.x)) %>%
  ungroup() %>%
  group_by(corpus, performer) %>%
  slice_max(n_text_syllables, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  left_join(demo, by = "performer") %>%
  mutate(l1_corpus = l1_corpus_for(native_language_group))

prose <- speech_recordings %>% filter(corpus == "prose") %>% mutate(sample = "Prose")
poetry <- speech_recordings %>% filter(corpus == "poetry") %>% mutate(sample = "Poetry")
l1 <- speech_recordings %>%
  filter(!is.na(l1_corpus), corpus == l1_corpus) %>%
  mutate(
    sample = "L1",
    l1_is_english_prose = native_language_group == "English"
  )

speech_samples <- bind_rows(
  prose %>% mutate(l1_is_english_prose = FALSE),
  poetry %>% mutate(l1_is_english_prose = FALSE),
  l1
) %>%
  mutate(
    sample = factor(sample, levels = c("L1", "Prose", "Poetry")),
    l1_is_english_prose = if_else(sample == "L1", l1_is_english_prose, FALSE)
  )

write_piece_csv(
  speech_samples %>%
    select(
      sample, corpus, performer, native_language_group, l1_is_english_prose,
      n_text_syllables, n_pronounced, n_unpronounced, wall_sec, speaking_rate,
      mean_instantaneous_rate_per_min, sd_instantaneous_rate_per_min,
      cv_instantaneous_rate_pct, mean_syllable_duration_ms, sd_syllable_duration_ms,
      cv_syllable_duration_pct, nPVI
    ),
  output_path("speech_music", "summaries", "speech_sample_measure_table.csv")
)

pair_counts <- speech_samples %>%
  select(
    sample, performer, native_language_group,
    n_text_syllables, n_pronounced, n_unpronounced, n_dash_breaks, n_real_pauses,
    n_empty_pause_slots, n_gap_breaks, n_zero_duration_dash,
    n_blank_timestamp_dash,
    n_runs, n_pairs, n_runs_with_pairs
  )
pair_summary <- pair_counts %>%
  group_by(sample) %>%
  summarise(
    performer = "ALL",
    native_language_group = NA_character_,
    n_text_syllables = sum(n_text_syllables),
    n_pronounced = sum(n_pronounced),
    n_unpronounced = sum(n_unpronounced),
    n_dash_breaks = sum(n_dash_breaks),
    n_real_pauses = sum(n_real_pauses),
    n_empty_pause_slots = sum(n_empty_pause_slots),
    n_gap_breaks = sum(n_gap_breaks),
    n_zero_duration_dash = sum(n_zero_duration_dash),
    n_blank_timestamp_dash = sum(n_blank_timestamp_dash),
    n_runs = sum(n_runs),
    n_pairs = sum(n_pairs),
    n_runs_with_pairs = sum(n_runs_with_pairs),
    .groups = "drop"
  )
write_piece_csv(
  bind_rows(pair_counts, pair_summary),
  output_path("speech_music", "summaries", "speech_npvi_pair_counts.csv")
)

speech_wide <- function(measure) {
  speech_samples %>%
    select(sample, performer, native_language_group, value = all_of(measure)) %>%
    mutate(sample = as.character(sample)) %>%
    pivot_wider(names_from = sample, values_from = value)
}

speech_pairs <- list(
  list(a = "Prose", b = "Poetry", speaker_set = "all_speakers", english = "include"),
  list(a = "L1", b = "Prose", speaker_set = "non_english_l1", english = "drop"),
  list(a = "L1", b = "Poetry", speaker_set = "non_english_l1", english = "drop")
)

speech_cor <- map_dfr(MEASURES_SPEECH, function(measure) {
  wide <- speech_wide(measure)
  map_dfr(speech_pairs, function(pair) {
    d <- wide
    if (pair$english == "drop") {
      d <- d %>% filter(native_language_group != "English")
    }
    cor_pair(d[[pair$a]], d[[pair$b]]) %>%
      mutate(
        measure = measure,
        sample_a = pair$a,
        sample_b = pair$b,
        speaker_set = pair$speaker_set,
        .before = 1
      )
  })
})
write_piece_csv(
  speech_cor,
  output_path("speech_music", "summaries", "speech_within_sample_correlations.csv")
)

speech_reliability_one <- function(measure, samples, speaker_set, english) {
  d <- speech_samples %>%
    filter(as.character(sample) %in% samples) %>%
    mutate(sample = as.character(sample))
  if (english == "drop") {
    d <- d %>% filter(native_language_group != "English", sample != "L1" | !l1_is_english_prose)
    d <- d %>% filter(native_language_group != "English")
  }
  share <- performer_variance_share(d, measure, "sample", "performer")
  means <- context_means(d, measure, "sample") %>%
    mutate(measure = measure, speaker_set = speaker_set)
  list(share = share %>% mutate(measure = measure, speaker_set = speaker_set), means = means)
}

speech_rel_specs <- list(
  list(samples = c("Prose", "Poetry"), speaker_set = "prose_poetry", english = "include"),
  list(samples = c("Prose", "Poetry", "L1"), speaker_set = "prose_poetry_l1_non_english", english = "drop")
)

speech_rel <- map(MEASURES_SPEECH, function(measure) {
  map(speech_rel_specs, function(spec) {
    speech_reliability_one(measure, spec$samples, spec$speaker_set, spec$english)
  })
})
write_piece_csv(
  map_dfr(speech_rel, function(x) map_dfr(x, "share")),
  output_path("speech_music", "summaries", "speech_reliability_summary.csv")
)
write_piece_csv(
  map_dfr(speech_rel, function(x) map_dfr(x, "means")),
  output_path("speech_music", "summaries", "speech_sample_means.csv")
)

cv_check <- speech_recordings %>% filter(is.finite(cv_instantaneous_rate_pct))
stopifnot(nrow(cv_check) > 0)
stopifnot(isTRUE(all.equal(
  cv_check$cv_instantaneous_rate_pct,
  100 * cv_check$sd_instantaneous_rate_per_min / cv_check$mean_instantaneous_rate_per_min
)))
cv_dur_check <- speech_recordings %>% filter(is.finite(cv_syllable_duration_pct))
stopifnot(nrow(cv_dur_check) > 0)
stopifnot(isTRUE(all.equal(
  cv_dur_check$cv_syllable_duration_pct,
  100 * cv_dur_check$sd_syllable_duration_ms / cv_dur_check$mean_syllable_duration_ms
)))

speech_plot_df <- map_dfr(MEASURES_SPEECH, function(measure_name) {
  wide <- speech_wide(measure_name)
  map_dfr(speech_pairs, function(pair) {
    d <- wide
    if (pair$english == "drop") {
      d <- d %>% filter(native_language_group != "English")
    }
    pair_label <- paste(pair$a, "vs", pair$b)
    speaker_set <- pair$speaker_set
    x_name <- pair$a
    y_name <- pair$b
    d %>%
      transmute(
        performer,
        measure = measure_name,
        pair = pair_label,
        speaker_set = speaker_set,
        x = .data[[x_name]],
        y = .data[[y_name]]
      )
  })
}) %>%
  filter(is.finite(x), is.finite(y)) %>%
  mutate(measure = factor(
    measure,
    levels = names(SPEECH_MEASURE_LABELS),
    labels = unname(SPEECH_MEASURE_LABELS)
  ))

speech_plot <- ggplot(speech_plot_df, aes(x, y)) +
  geom_point(alpha = 0.8, size = 1.8) +
  geom_text(
    data = speech_plot_df %>%
      filter(
        measure %in% c("Syllable-rate SD"),
        performer == "30"
      ),
    aes(label = performer),
    size = 2.4 + 1 / ggplot2::.pt,
    family = "Times New Roman",
    vjust = -0.7,
    show.legend = FALSE
  ) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.4, colour = "grey35", formula = y ~ x) +
  # facet_wrap, not facet_grid: each panel needs its own x and y range
  # (facet_grid shares x down a column, which squashed the CV and nPVI rows).
  facet_wrap(vars(measure, pair), scales = "free", ncol = 3) +
  labs(
    title = "Within-speech agreement",
    subtitle = "Prose vs Poetry: all speakers. L1 pairs: non-English L1 only. Duration CV is SD / mean of pronounced syllable durations, in percent.",
    x = "First sample",
    y = "Second sample"
  ) +
  theme_bw(base_size = 11, base_family = "Times New Roman") +
  theme(
    axis.text = element_text(size = 9),
    strip.text = element_text(size = 9),
    plot.title = element_text(size = 13),
    plot.subtitle = element_text(size = 11),
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("speech_music", "figures", "scatters", "speech_within_sample_scatters.png"),
  speech_plot,
  width = 11,
  height = 10.5,
  dpi = 150,
  bg = "white",
  stamp_family = "Times New Roman", stamp_size = 9
)

message("Reading notes.csv…")
notes_raw <- read_csv(
  notes_csv_path(),
  col_select = c(
    "performance", "performer", "organ", "piece", "take",
    "onset_beat", "onset_sec", "duration_beat", "duration_sec", "pitch_performance", "pitch_score"
  ),
  show_col_types = FALSE
)
beat_tempo <- beat_tempo_from_notes(notes_raw)
perf <- beat_tempo_summary(beat_tempo)

# Beat nPVI applies the same limits as mean tempo and IBI CV
# (retained_one_beat_span() in analyses/_pacing.R): a one-beat span faster
# than the movement's ceiling, or shorter than 100 ms, is treated like a
# missing beat and ends the run (2026-10-26; the 100 ms floor, 2026-10-27).
beat_y_max <- tibble(
  movement = names(TEMPO_MAP_SPECS),
  y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
)
beat_spans <- beat_tempo %>%
  left_join(beat_y_max, by = "movement") %>%
  mutate(
    one_beat = is.finite(duration_beats) & abs(duration_beats - 1) < 1e-6,
    within_limit = retained_one_beat_span(
      duration_beats, beats_per_minute, duration_seconds, y_max
    ),
    duration_seconds = if_else(one_beat, duration_seconds, NA_real_)
  )
stopifnot(!anyNA(beat_spans$y_max))

ibi_npvi_one <- function(df) {
  df <- df %>% arrange(onset_beat)
  valid <- df$one_beat & df$within_limit & is.finite(df$duration_seconds) & df$duration_seconds > 0
  run_id <- integer(nrow(df))
  current <- 0L
  open <- FALSE
  for (i in seq_len(nrow(df))) {
    if (isTRUE(valid[i])) {
      continues <- open &&
        i > 1L &&
        isTRUE(valid[i - 1L]) &&
        abs(df$onset_beat[i] - (df$onset_beat[i - 1L] + 1)) < 1e-6
      if (!continues) {
        current <- current + 1L
      }
      open <- TRUE
      run_id[i] <- current
    } else {
      open <- FALSE
    }
  }
  npvi <- pair_weighted_npvi(df$duration_seconds, run_id)
  tibble(
    n_one_beat_spans = sum(df$one_beat & is.finite(df$duration_seconds) & df$duration_seconds > 0),
    n_beat_npvi_above_limit = sum(df$one_beat & !df$within_limit & is.finite(df$duration_seconds)),
    n_missing_beat_breaks = sum(!df$one_beat & is.finite(df$duration_beats)),
    n_ibi_runs = npvi$n_runs,
    n_ibi_pairs = npvi$n_pairs,
    ibi_nPVI = npvi$nPVI
  )
}

ibi_scores <- beat_spans %>%
  group_by(performance, performer, organ, movement) %>%
  group_modify(~ ibi_npvi_one(.x)) %>%
  ungroup()

perf <- perf %>%
  left_join(
    ibi_scores %>% select(performance, performer, organ, movement, ibi_nPVI, n_one_beat_spans, n_missing_beat_breaks, n_ibi_runs, n_ibi_pairs),
    by = c("performance", "performer", "organ", "movement")
  )

if (any(perf$mean_tempo > perf$mean_tempo_beatwise + 1e-6, na.rm = TRUE)) {
  stop("mean_tempo exceeds mean_tempo_beatwise", call. = FALSE)
}
cv_tempo_check <- perf %>% filter(is.finite(cv_tempo_pct))
stopifnot(nrow(cv_tempo_check) > 0)
stopifnot(isTRUE(all.equal(
  cv_tempo_check$cv_tempo_pct,
  100 * cv_tempo_check$sd_tempo_bpm / cv_tempo_check$mean_tempo_beatwise
)))
cv_ibi_check <- perf %>% filter(is.finite(cv_ibi_pct))
stopifnot(nrow(cv_ibi_check) > 0)
stopifnot(isTRUE(all.equal(
  cv_ibi_check$cv_ibi_pct,
  100 * cv_ibi_check$sd_ibi_ms / cv_ibi_check$mean_ibi_ms
)))

write_piece_csv(
  perf %>%
    select(
      performer, movement, organ, performance,
      n_tempo_map_points, mean_tempo, mean_tempo_beatwise, sd_tempo_bpm, cv_tempo_pct,
      mean_ibi_ms, sd_ibi_ms, cv_ibi_pct,
      n_one_beat_spans, n_missing_beat_breaks, n_ibi_runs, n_ibi_pairs, ibi_nPVI,
      n_above_map_limit
    ) %>%
    arrange(movement, organ, performer),
  output_path("speech_music", "summaries", "performance_movement_measure_table.csv")
)

write_piece_csv(
  perf %>%
    group_by(movement) %>%
    summarise(
      n_performances = n(),
      n_one_beat_spans = sum(n_one_beat_spans, na.rm = TRUE),
      n_missing_beat_breaks = sum(n_missing_beat_breaks, na.rm = TRUE),
      n_ibi_runs = sum(n_ibi_runs, na.rm = TRUE),
      n_ibi_pairs = sum(n_ibi_pairs, na.rm = TRUE),
      n_tempo_map_points = sum(n_tempo_map_points, na.rm = TRUE),
      n_above_map_limit = sum(n_above_map_limit, na.rm = TRUE),
      .groups = "drop"
    ),
  output_path("speech_music", "summaries", "performance_ibi_npvi_counts.csv")
)

perf_averaged <- perf %>%
  group_by(performer, movement) %>%
  summarise(
    n_organs = n_distinct(organ),
    across(all_of(c(MEASURES_PERF, "mean_tempo_beatwise")), ~ mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(across(
    all_of(c(MEASURES_PERF, "mean_tempo_beatwise")),
    ~ if_else(is.nan(.x), NA_real_, .x)
  ))

movement_pairs <- function(movements) {
  if (length(movements) < 2L) {
    return(list())
  }
  combn(movements, 2, simplify = FALSE)
}

perf_cor_level <- function(df, id_cols, level_name) {
  map_dfr(MEASURES_PERF, function(measure) {
    map_dfr(names(MOVEMENT_SUBSETS), function(subset_name) {
      movements <- MOVEMENT_SUBSETS[[subset_name]]
      wide <- df %>%
        filter(movement %in% movements) %>%
        select(all_of(id_cols), movement, value = all_of(measure)) %>%
        pivot_wider(names_from = movement, values_from = value)
      map_dfr(movement_pairs(movements), function(pair) {
        cor_pair(wide[[pair[[1]]]], wide[[pair[[2]]]]) %>%
          mutate(
            level = level_name,
            measure = measure,
            subset = subset_name,
            movement_a = pair[[1]],
            movement_b = pair[[2]],
            .before = 1
          )
      })
    })
  })
}

perf_cor <- bind_rows(
  perf_cor_level(perf, c("performer", "organ"), "organ_slices"),
  perf_cor_level(perf_averaged, "performer", "organ_averaged")
)
write_piece_csv(
  perf_cor,
  output_path("speech_music", "summaries", "performance_movement_correlations.csv")
)

# Within-duration run nPVI. A change of written value ends the run.
message("Within-duration note nPVI…")
nv_rows <- list()
for (movement in names(NOTE_VALUE_PIECES)) {
  onsets <- notes_raw %>%
    filter(
      organ %in% c("E", "Q"),
      take == "take1",
      piece == NOTE_VALUE_PIECES[[movement]]
    ) %>%
    collapse_highest_pitch()
  for (i in seq_len(nrow(NOTE_VALUES))) {
    target <- NOTE_VALUES$duration_beat[[i]]
    note_value <- NOTE_VALUES$note_value[[i]]
    out <- run_npvi_for_duration(onsets, target, note_value, movement)
    nv_rows[[paste(movement, note_value)]] <- out$by_performance
  }
}
nv_long <- bind_rows(nv_rows) %>%
  filter(is.finite(nPVI), n_pairs > 0)
nv_averaged <- nv_long %>%
  group_by(performer, movement, note_value) %>%
  summarise(
    nPVI = mean(nPVI),
    n_pairs = sum(n_pairs),
    .groups = "drop"
  )

nv_cor_level <- function(df, id_cols, level_name) {
  map_dfr(NOTE_VALUES$note_value, function(val) {
    d <- df %>% filter(note_value == val)
    movements <- intersect(MOVEMENT_LEVELS, unique(d$movement))
    if (length(movements) < 2L) {
      return(tibble())
    }
    wide <- d %>%
      select(all_of(id_cols), movement, nPVI) %>%
      pivot_wider(names_from = movement, values_from = nPVI)
    map_dfr(combn(movements, 2, simplify = FALSE), function(pair) {
      if (!all(pair %in% names(wide))) {
        return(tibble())
      }
      cor_pair(wide[[pair[[1]]]], wide[[pair[[2]]]]) %>%
        mutate(
          level = level_name,
          note_value = val,
          movement_a = pair[[1]],
          movement_b = pair[[2]],
          .before = 1
        )
    })
  })
}
nv_cor <- bind_rows(
  nv_cor_level(nv_long, c("performer", "organ"), "organ_slices"),
  nv_cor_level(nv_averaged, "performer", "organ_averaged")
)
write_piece_csv(
  nv_cor,
  output_path("speech_music", "summaries", "note_value_movement_correlations.csv")
)

# Section 3 scout: conservative speech-performance pairings only.
# Primary table averages organs within performer. The organ table is only a
# sensitivity check because organ-specific note cells can move around.
speech_perf_speech <- speech_samples %>%
  filter(as.character(sample) %in% c("L1", "Prose", "Poetry")) %>%
  select(
    performer,
    sample,
    native_language_group,
    l1_is_english_prose,
    speaking_rate,
    sd_instantaneous_rate_per_min,
    cv_syllable_duration_pct,
    speech_nPVI = nPVI
  ) %>%
  pivot_longer(
    c(speaking_rate, sd_instantaneous_rate_per_min, cv_syllable_duration_pct, speech_nPVI),
    names_to = "speech_measure",
    values_to = "speech_value"
  ) %>%
  mutate(sample = as.character(sample))

average_group_targets <- function(df, group_specs, value_col, group_cols = character()) {
  map_dfr(names(group_specs), function(group_name) {
    movements <- group_specs[[group_name]]
    df %>%
      filter(movement %in% movements) %>%
      select(performer, all_of(group_cols), movement, value = all_of(value_col)) %>%
      pivot_wider(names_from = movement, values_from = value) %>%
      filter(if_all(all_of(movements), is.finite)) %>%
      mutate(
        movement_group = group_name,
        value = rowMeans(pick(all_of(movements)))
      ) %>%
      select(performer, all_of(group_cols), movement_group, value)
  })
}

timing_group_specs <- list(
  all4 = c("542a", "542b", "MI", "MIV"),
  mendelssohn = c("MI", "MIV"),
  fugue_miv = c("542b", "MIV"),
  bach = c("542a", "542b")
)

note_group_specs <- tribble(
  ~movement_group, ~note_value, ~movements,
  "mendelssohn", "quaver", list(c("MI", "MIV")),
  "mendelssohn", "crotchet", list(c("MI", "MIV")),
  "fugue_miv", "quaver", list(c("542b", "MIV")),
  "bach", "semiquaver", list(c("542a", "542b"))
)

timing_targets_movement <- perf_averaged %>%
  pivot_longer(all_of(MEASURES_PERF), names_to = "performance_measure", values_to = "performance_value") %>%
  transmute(
    performer,
    level = "organ_averaged",
    target_type = "movement",
    movement_group = movement,
    movement = movement,
    note_value = NA_character_,
    performance_measure,
    performance_value
  )

timing_targets_group <- map_dfr(PERF_MEASURES_WITH_ALL4, function(measure) {
  groups <- timing_group_specs[c("all4", "mendelssohn", "fugue_miv", "bach")]
  average_group_targets(perf_averaged, groups, measure) %>%
    transmute(
      performer,
      level = "organ_averaged",
      target_type = "movement_group",
      movement_group,
      movement = NA_character_,
      note_value = NA_character_,
      performance_measure = measure,
      performance_value = value
    )
})

note_targets_movement <- nv_averaged %>%
  transmute(
    performer,
    level = "organ_averaged",
    target_type = "movement",
    movement_group = movement,
    movement = movement,
    note_value,
    performance_measure = "note_nPVI",
    performance_value = nPVI
  )

note_targets_group <- pmap_dfr(note_group_specs, function(movement_group, note_value, movements) {
  movements <- unlist(movements, use.names = FALSE)
  average_group_targets(
    nv_averaged %>% filter(note_value == .env$note_value),
    set_names(list(movements), movement_group),
    "nPVI"
  ) %>%
    transmute(
      performer,
      level = "organ_averaged",
      target_type = "movement_group",
      movement_group,
      movement = NA_character_,
      note_value = note_value,
      performance_measure = "note_nPVI",
      performance_value = value
    )
})

# Mean tempo cannot be averaged across movements (their basic tempi differ),
# so it is z-scored within each movement across performers and the z-scores
# are averaged over each movement group (all four, Mendelssohn, Fugue + MIV,
# Bach): each performer's tempo relative to the group. Every movement in a
# group is required.
tempo_z_targets <- perf_averaged %>%
  group_by(movement) %>%
  mutate(
    mean_tempo_z = (mean_tempo - mean(mean_tempo, na.rm = TRUE)) /
      stats::sd(mean_tempo, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  average_group_targets(timing_group_specs[c("all4", "mendelssohn", "fugue_miv", "bach")], "mean_tempo_z") %>%
  transmute(
    performer,
    level = "organ_averaged",
    target_type = "movement_group",
    movement_group,
    movement = NA_character_,
    note_value = NA_character_,
    performance_measure = "mean_tempo_z",
    performance_value = value
  )

speech_perf_targets <- bind_rows(
  timing_targets_movement,
  timing_targets_group,
  tempo_z_targets,
  note_targets_movement,
  note_targets_group
)

conservative_pairs <- tribble(
  ~speech_measure, ~performance_measure,
  "speaking_rate", "mean_tempo",
  "speaking_rate", "mean_tempo_z",
  "sd_instantaneous_rate_per_min", "sd_tempo_bpm",
  "cv_syllable_duration_pct", "cv_ibi_pct",
  "speech_nPVI", "ibi_nPVI",
  "speech_nPVI", "note_nPVI"
)

section3_correlations <- speech_perf_speech %>%
  inner_join(conservative_pairs, by = "speech_measure", relationship = "many-to-many") %>%
  inner_join(
    speech_perf_targets,
    by = c("performer", "performance_measure"),
    relationship = "many-to-many"
  ) %>%
  filter(sample != "L1" | native_language_group != "English") %>%
  group_by(
    sample, speech_measure, level, target_type, movement_group, movement,
    note_value, performance_measure
  ) %>%
  summarise(cor_pair(speech_value, performance_value), .groups = "drop") %>%
  arrange(performance_measure, sample, target_type, movement_group, note_value)

write_piece_csv(
  section3_correlations,
  output_path("speech_music", "summaries", "speech_performance_conservative_correlations.csv")
)

organ_timing_targets <- perf %>%
  pivot_longer(all_of(MEASURES_PERF), names_to = "performance_measure", values_to = "performance_value") %>%
  transmute(
    performer,
    organ,
    target_type = "movement",
    movement_group = movement,
    movement = movement,
    note_value = NA_character_,
    performance_measure,
    performance_value
  )

organ_timing_group <- map_dfr(PERF_MEASURES_WITH_ALL4, function(measure) {
  groups <- timing_group_specs[c("all4", "mendelssohn", "fugue_miv", "bach")]
  average_group_targets(perf, groups, measure, "organ") %>%
    transmute(
      performer,
      organ,
      target_type = "movement_group",
      movement_group,
      movement = NA_character_,
      note_value = NA_character_,
      performance_measure = measure,
      performance_value = value
    )
})

organ_note_targets <- nv_long %>%
  transmute(
    performer,
    organ,
    target_type = "movement",
    movement_group = movement,
    movement = movement,
    note_value,
    performance_measure = "note_nPVI",
    performance_value = nPVI
  )

organ_note_group <- pmap_dfr(note_group_specs, function(movement_group, note_value, movements) {
  movements <- unlist(movements, use.names = FALSE)
  average_group_targets(
    nv_long %>% filter(note_value == .env$note_value),
    set_names(list(movements), movement_group),
    "nPVI",
    "organ"
  ) %>%
    transmute(
      performer,
      organ,
      target_type = "movement_group",
      movement_group,
      movement = NA_character_,
      note_value = note_value,
      performance_measure = "note_nPVI",
      performance_value = value
    )
})

organ_tempo_z_group <- perf %>%
  group_by(organ, movement) %>%
  mutate(
    mean_tempo_z = (mean_tempo - mean(mean_tempo, na.rm = TRUE)) /
      stats::sd(mean_tempo, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  average_group_targets(timing_group_specs[c("all4", "mendelssohn", "fugue_miv", "bach")], "mean_tempo_z", "organ") %>%
  transmute(
    performer,
    organ,
    target_type = "movement_group",
    movement_group,
    movement = NA_character_,
    note_value = NA_character_,
    performance_measure = "mean_tempo_z",
    performance_value = value
  )

organ_section3 <- speech_perf_speech %>%
  inner_join(conservative_pairs, by = "speech_measure", relationship = "many-to-many") %>%
  inner_join(
    bind_rows(organ_timing_targets, organ_timing_group, organ_tempo_z_group, organ_note_targets, organ_note_group),
    by = c("performer", "performance_measure"),
    relationship = "many-to-many"
  ) %>%
  filter(sample != "L1" | native_language_group != "English") %>%
  group_by(
    sample, speech_measure, organ, target_type, movement_group, movement,
    note_value, performance_measure
  ) %>%
  summarise(cor_pair(speech_value, performance_value), .groups = "drop")

organ_section3_sensitivity <- organ_section3 %>%
  select(
    sample, speech_measure, target_type, movement_group, movement, note_value,
    performance_measure, organ, n, r_pearson, rho_spearman
  ) %>%
  pivot_wider(
    names_from = organ,
    values_from = c(n, r_pearson, rho_spearman),
    names_sep = "_"
  ) %>%
  mutate(
    r_pearson_diff_E_minus_Q = r_pearson_E - r_pearson_Q,
    abs_r_pearson_diff = abs(r_pearson_diff_E_minus_Q),
    same_pearson_sign = sign(r_pearson_E) == sign(r_pearson_Q)
  ) %>%
  arrange(desc(abs_r_pearson_diff))

write_piece_csv(
  organ_section3_sensitivity,
  output_path("speech_music", "summaries", "speech_performance_organ_sensitivity.csv")
)

# Main speech-performance pairings, one level each (the chapter's main text).
# Per-movement and composer-level results stay in the conservative grid above.
# Note nPVI uses each matched written value; beat nPVI is the time-scale check.
main_pair_specs <- bind_rows(
  tribble(
    ~pair_id, ~pair_label, ~speech_measure, ~performance_measure, ~movement_group, ~note_value,
    "rate_tempo_z", "Speaking rate vs mean tempo (z, all four)", "speaking_rate", "mean_tempo_z", "all4", NA_character_,
    "cv_cv", "Syllable-duration CV vs IBI CV (all four)", "cv_syllable_duration_pct", "cv_ibi_pct", "all4", NA_character_,
    "npvi_beat", "Syllable nPVI vs beat nPVI (all four; check)", "speech_nPVI", "ibi_nPVI", "all4", NA_character_
  ),
  note_group_specs %>%
    transmute(
      pair_id = paste0("npvi_note_", movement_group, "_", note_value),
      pair_label = paste0("Syllable nPVI vs ", movement_group, " ", note_value, " note nPVI"),
      speech_measure = "speech_nPVI",
      performance_measure = "note_nPVI",
      movement_group,
      note_value
    )
) %>%
  tidyr::crossing(sample = c("Prose", "Poetry"))

main_points <- speech_perf_speech %>%
  inner_join(main_pair_specs, by = c("sample", "speech_measure"), relationship = "many-to-many") %>%
  inner_join(
    speech_perf_targets %>% filter(target_type == "movement_group"),
    by = c("performer", "performance_measure", "movement_group", "note_value")
  ) %>%
  filter(is.finite(speech_value), is.finite(performance_value)) %>%
  group_by(pair_id, sample) %>%
  mutate(
    speech_z = as.numeric(scale(speech_value)),
    performance_z = as.numeric(scale(performance_value)),
    speech_side = if_else(speech_value >= median(speech_value), "high", "low"),
    performance_side = if_else(performance_value >= median(performance_value), "high", "low"),
    follows_pattern = speech_side == performance_side,
    abs_residual_z = abs(resid(stats::lm(performance_z ~ speech_z)))
  ) %>%
  ungroup() %>%
  arrange(pair_id, sample, desc(abs_residual_z))

write_piece_csv(
  main_points %>%
    select(
      pair_id, pair_label, sample, performer, native_language_group,
      speech_measure, speech_value, speech_z, performance_measure,
      movement_group, note_value, performance_value, performance_z,
      speech_side, performance_side, follows_pattern, abs_residual_z
    ),
  output_path("speech_music", "summaries", "speech_performance_main_points.csv")
)

main_leave_one_out <- main_points %>%
  group_by(pair_id, pair_label, sample) %>%
  group_modify(~ {
    map_dfr(unique(.x$performer), function(drop_one) {
      d <- .x %>% filter(performer != drop_one)
      cor_pair(d$speech_value, d$performance_value) %>%
        mutate(dropped_performer = drop_one, .before = 1)
    })
  }) %>%
  ungroup()

write_piece_csv(
  main_leave_one_out,
  output_path("speech_music", "summaries", "speech_performance_main_leave_one_out.csv")
)

# Percentile bootstrap 95% interval for Pearson r (performers resampled).
boot_r_ci <- function(x, y, n_boot = 2000L) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  n <- length(x)
  if (n < 4L) {
    return(tibble(boot_ci_low = NA_real_, boot_ci_high = NA_real_))
  }
  rs <- replicate(n_boot, {
    i <- sample.int(n, n, replace = TRUE)
    suppressWarnings(stats::cor(x[i], y[i]))
  })
  q <- stats::quantile(rs, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble(boot_ci_low = q[[1]], boot_ci_high = q[[2]])
}

set.seed(20261024)
main_summary <- main_points %>%
  group_by(pair_id, pair_label, sample) %>%
  summarise(
    cor_pair(speech_value, performance_value),
    boot_r_ci(speech_value, performance_value),
    n_follow = sum(follows_pattern),
    largest_departure = performer[which.max(abs_residual_z)],
    .groups = "drop"
  ) %>%
  left_join(
    main_leave_one_out %>%
      group_by(pair_id, sample) %>%
      summarise(
        leave_one_out_min_r = min(r_pearson, na.rm = TRUE),
        leave_one_out_max_r = max(r_pearson, na.rm = TRUE),
        leave_one_out_most_influential = dropped_performer[which.max(abs(r_pearson - mean(r_pearson, na.rm = TRUE)))],
        .groups = "drop"
      ),
    by = c("pair_id", "sample")
  )

write_piece_csv(
  main_summary,
  output_path("speech_music", "summaries", "speech_performance_main_summary.csv")
)

# English speaking rate partly reflects English proficiency for non-native
# readers, so rate vs tempo is repeated for native English speakers only.
native_english_rate <- speech_perf_speech %>%
  filter(
    speech_measure == "speaking_rate",
    sample %in% c("Prose", "Poetry"),
    native_language_group == "English"
  ) %>%
  inner_join(
    speech_perf_targets %>%
      filter(performance_measure %in% c("mean_tempo", "mean_tempo_z")),
    by = "performer",
    relationship = "many-to-many"
  ) %>%
  group_by(sample, performance_measure, target_type, movement_group) %>%
  summarise(cor_pair(speech_value, performance_value), .groups = "drop") %>%
  arrange(sample, performance_measure, movement_group)

write_piece_csv(
  native_english_rate,
  output_path("speech_music", "summaries", "speech_rate_tempo_native_english.csv")
)

main_plot <- ggplot(
  main_points,
  aes(speech_z, performance_z, colour = native_language_group, label = performer)
) +
  geom_hline(yintercept = 0, colour = "grey80") +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_point(size = 1.8, alpha = 0.85) +
  geom_text(size = 2 + 1 / ggplot2::.pt, family = "Times New Roman", check_overlap = TRUE, vjust = -0.7, show.legend = FALSE) +
  geom_smooth(
    aes(group = 1), method = "lm", se = FALSE, linewidth = 0.35,
    colour = "grey35", formula = y ~ x
  ) +
  facet_wrap(vars(sample, pair_label), scales = "free", ncol = 2) +
  labs(
    title = "Main speech-performance pairings, by organist",
    subtitle = "Organ-averaged performance values. Z-scores within each panel. Colour: native language.",
    x = "Speech measure, z-scored",
    y = "Performance measure, z-scored",
    colour = "Native language"
  ) +
  theme_bw(base_size = 10, base_family = "Times New Roman") +
  theme(
    axis.text = element_text(size = 8.2),
    legend.text = element_text(size = 8.2),
    strip.text = element_text(size = 8.2),
    plot.title = element_text(size = 11.8),
    plot.subtitle = element_text(size = 10),
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("speech_music", "figures", "main_pairings", "main_pairings_by_organist.png"),
  main_plot,
  width = 12,
  height = 22,
  dpi = 150,
  bg = "white",
  stamp_family = "Times New Roman", stamp_size = 9
)

perf_reliability <- function(df, id_col, level_name) {
  map_dfr(MEASURES_PERF, function(measure) {
    map_dfr(names(MOVEMENT_SUBSETS), function(subset_name) {
      movements <- MOVEMENT_SUBSETS[[subset_name]]
      d <- df %>%
        filter(movement %in% movements) %>%
        transmute(
          id = .data[[id_col]],
          movement = factor(movement, levels = movements),
          value = .data[[measure]]
        )
      if (level_name == "organ_slices") {
        d <- df %>%
          filter(movement %in% movements) %>%
          transmute(
            id = paste(performer, organ, sep = "|"),
            movement = factor(movement, levels = movements),
            value = .data[[measure]]
          )
      }
      share <- performer_variance_share(d, "value", "movement", "id")
      share %>%
        mutate(level = level_name, measure = measure, subset = subset_name, .before = 1)
    })
  })
}

# organ_slices ids are performer|organ, so pass a dummy id col and let the
# function rebuild ids. organ_averaged uses performer.
perf_rel <- bind_rows(
  perf_reliability(perf, "performer", "organ_slices"),
  perf_reliability(perf_averaged, "performer", "organ_averaged")
)
write_piece_csv(
  perf_rel,
  output_path("speech_music", "summaries", "performance_reliability_summary.csv")
)

perf_means <- bind_rows(
  perf %>%
    group_by(movement) %>%
    summarise(
      level = "organ_slices",
      n = n(),
      across(all_of(c(MEASURES_PERF, "mean_tempo_beatwise")), ~ mean(.x, na.rm = TRUE)),
      .groups = "drop"
    ),
  perf_averaged %>%
    group_by(movement) %>%
    summarise(
      level = "organ_averaged",
      n = n(),
      across(all_of(c(MEASURES_PERF, "mean_tempo_beatwise")), ~ mean(.x, na.rm = TRUE)),
      .groups = "drop"
    )
)
write_piece_csv(
  perf_means,
  output_path("speech_music", "summaries", "performance_movement_means.csv")
)

profile_df <- perf_averaged %>%
  pivot_longer(all_of(MEASURES_PERF), names_to = "measure", values_to = "value") %>%
  filter(is.finite(value)) %>%
  mutate(
    measure = factor(
      measure,
      levels = names(PERF_MEASURE_LABELS),
      labels = unname(PERF_MEASURE_LABELS)
    ),
    movement = factor(
      piece_display_label(movement),
      levels = piece_display_label(MOVEMENT_LEVELS)
    )
  )

profile_plot <- ggplot(profile_df, aes(movement, value, group = performer)) +
  geom_line(alpha = 0.25, colour = "grey40") +
  stat_summary(aes(group = 1), fun = mean, geom = "line", linewidth = 1, colour = "black") +
  facet_wrap(vars(measure), scales = "free_y", ncol = 2) +
  labs(
    title = "Performer profiles across movements",
    subtitle = "Grey: one player, organs averaged when both exist. Black: unweighted mean of players.",
    x = NULL,
    y = NULL
  ) +
  theme_bw(base_size = 12, base_family = "Times New Roman") +
  theme(
    axis.text = element_text(size = 9.8),
    strip.text = element_text(size = 9.8),
    plot.title = element_text(size = 14.2),
    plot.subtitle = element_text(size = 12),
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("speech_music", "figures", "profiles", "performance_movement_profiles.png"),
  profile_plot,
  width = 10,
  height = 8,
  dpi = 150,
  bg = "white",
  stamp_family = "Times New Roman", stamp_size = 9
)

subset_r <- perf_cor %>%
  filter(level == "organ_averaged") %>%
  mutate(
    pair = paste(piece_display_label(movement_a), piece_display_label(movement_b), sep = "–"),
    measure = factor(measure, levels = names(PERF_MEASURE_LABELS), labels = unname(PERF_MEASURE_LABELS)),
    subset = factor(subset, levels = names(MOVEMENT_SUBSETS))
  )

subset_plot <- ggplot(subset_r, aes(pair, r_pearson, group = 1)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_point(size = 2) +
  facet_grid(measure ~ subset) +
  labs(
    title = "Movement-pair Pearson correlations",
    subtitle = "Organ-averaged. Each panel is one subset. No cutoff is applied.",
    x = NULL,
    y = "Pearson r"
  ) +
  theme_bw(base_size = 9, base_family = "Times New Roman") +
  theme(
    axis.text = element_text(size = 7.4),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 7.4),
    strip.text = element_text(size = 7.4),
    plot.title = element_text(size = 10.6),
    plot.subtitle = element_text(size = 9),
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("speech_music", "figures", "correlations", "performance_subset_pearson.png"),
  subset_plot,
  width = 16,
  height = 10.5,
  dpi = 150,
  bg = "white",
  stamp_family = "Times New Roman", stamp_size = 9
)

source("analyses/speech_music/_note_npvi_sensitivity.R")
source("analyses/speech_music/_note_ioi_cv.R")
source("analyses/speech_music/_variability_scales.R")
source("analyses/speech_music/_articulation_rate.R")

message("Reader tables and figures…")
source("analyses/speech_music/_reader_outputs.R")
source("analyses/speech_music/_story_figures.R")

message(
  "Speech performers: ", n_distinct(speech_samples$performer),
  "; performance slices: ", nrow(perf),
  "; organ-averaged players: ", n_distinct(perf_averaged$performer)
)
message("Wrote output/speech_music/")
