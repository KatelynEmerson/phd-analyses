# Note-IOI CV: the like-for-like check for Section 3.2 (overall variability).
# Sourced by analyses/speech_music/speech_performance_reliability.R after
# analyses/speech_music/_note_npvi_sensitivity.R (uses partial_cor_pair() and
# MIN_PERFORMERS_SENSITIVITY from there, and boot_r_ci(), cor_pair(),
# average_group_targets(), timing_group_specs, note_group_specs, nv_long,
# nv_averaged, perf_averaged, speech_perf_speech and notes_raw from the main
# script).
#
# Why: in the speech–music literature the syllable is paired with the note,
# not the beat (Patel & Daniele, 2003, Cognition, p. B37: vowels are the core
# of syllables, "which can in turn be compared to musical tones";
# Pfordresher et al., 2021, Front. Psychol. 12:611867, p. 2, fn 1: syllables
# are "roughly analogous to notes and chords in music"). The stress foot is
# the speech analogue of the beat (Cummins & Port, 1998, p. 150). IBI CV
# stays the main tempo-variability measure; note-IOI CV is the closer
# like-for-like comparison for syllable-duration CV.
#
# IOIs are exactly those of note nPVI: line_iois_for_duration() in
# analyses/npvi/_note_value_npvi.R (take 1; highest written pitch per score
# onset, voices ignored; IOI = performed onset at b + d minus the note's own
# onset; dropped if nothing begins at b + d or an onset was not captured).
#
# Measures, per performance (performer x organ x movement):
#   note_value = a written value: the IOIs of that value that sit in runs of
#     two or more, i.e. the same notes as note nPVI (checked below).
#     cv_pct = 100 x SD / mean of those IOIs: overall tempo variability at
#     the note level, with the written rhythm held fixed.
#   note_value = "all_values": every valid line IOI of every written value,
#     no run rule.
#     cv_pct = 100 x SD / mean of the raw IOIs. Like syllable-duration CV,
#       which carries the text's long and short syllables, it carries the
#       score's mix of note values. Everyone plays the same score, so
#       differences between players still come from the playing.
#     cv_norm_pct = 100 x SD / mean of IOI / written value (ms per crotchet):
#       note-level tempo variability with the written rhythm removed. Within
#       one written value it equals cv_pct, so it is kept for all_values only.
#   ms_per_crotchet = sum(IOI) / sum(written value), the player's tempo over
#     these notes. In correlations it is z-scored within movement x value
#     (tempo_z) and averaged like the measure; the partial r holds it
#     constant.
# Performances with fewer than MIN_IOI_NOTE_CV IOIs in a cell are dropped.
# Emmanuel and Queens' are averaged within performer after each CV is taken,
# as for IBI CV. Per-organ results are a check, not the reported result.
#
# Short notes: the roughly 40 ms floor in raw neighbour differences
# (note_npvi_raw_difference_by_value.csv) should inflate CV for fast values
# as it does nPVI. note_ioi_cv_scale_overlap.csv gives, per movement x value,
# r(CV, tempo) and r(SD in ms, tempo) across players, plus the overlap of note
# CV with IBI CV and with note nPVI.
#
# Outputs (output/speech_music/summaries/):
#   note_ioi_cv_by_performance.csv     one row per performance x value
#   note_ioi_cv_organ_averaged.csv     one row per performer x movement x value
#   note_ioi_cv_movement_correlations.csv  within-performance agreement
#   note_ioi_cv_scale_overlap.csv      tempo dependence and overlap checks
#   speech_note_ioi_cv_correlations.csv    syllable-duration CV vs note CV
#   speech_note_ioi_cv_organ.csv       the same, Emmanuel vs Queens'

MIN_IOI_NOTE_CV <- 5L

summarise_note_cv <- function(d, movement, note_value) {
  if (nrow(d) == 0L) {
    return(tibble())
  }
  d %>%
    mutate(ms_per_crotchet_note = 1000 * .data$ioi_sec / .data$duration_beat) %>%
    group_by(.data$performance, .data$performer, .data$organ) %>%
    summarise(
      n_ioi = n(),
      mean_ioi_ms = 1000 * mean(.data$ioi_sec),
      sd_ioi_ms = if (n() >= 2L) 1000 * stats::sd(.data$ioi_sec) else NA_real_,
      ms_per_crotchet = 1000 * sum(.data$ioi_sec) / sum(.data$duration_beat),
      mean_norm = mean(.data$ms_per_crotchet_note),
      sd_norm = if (n() >= 2L) stats::sd(.data$ms_per_crotchet_note) else NA_real_,
      .groups = "drop"
    ) %>%
    mutate(
      cv_pct = 100 * .data$sd_ioi_ms / .data$mean_ioi_ms,
      cv_norm_pct = 100 * .data$sd_norm / .data$mean_norm,
      movement = movement,
      note_value = note_value
    ) %>%
    select(-"mean_norm", -"sd_norm") %>%
    filter(.data$n_ioi >= MIN_IOI_NOTE_CV)
}

message("Note-IOI CV…")
note_cv_rows <- list()
for (movement in names(NOTE_VALUE_PIECES)) {
  onsets <- notes_raw %>%
    filter(
      organ %in% c("E", "Q"),
      take == "take1",
      piece == NOTE_VALUE_PIECES[[movement]]
    ) %>%
    collapse_highest_pitch()
  all_ok <- list()
  for (i in seq_len(nrow(NOTE_VALUES))) {
    target <- NOTE_VALUES$duration_beat[[i]]
    val <- NOTE_VALUES$note_value[[i]]
    ok <- line_iois_for_duration(onsets, target)$ok
    all_ok[[val]] <- ok
    in_runs <- ok %>%
      group_by(performance, run_id) %>%
      filter(n() >= 2L) %>%
      ungroup()
    note_cv_rows[[paste(movement, val)]] <- summarise_note_cv(in_runs, movement, val)
  }
  note_cv_rows[[paste(movement, "all_values")]] <- summarise_note_cv(
    bind_rows(all_ok), movement, "all_values"
  )
}
note_cv_long <- bind_rows(note_cv_rows) %>%
  filter(is.finite(cv_pct))

# Checks: within a written value, the notes are note nPVI's notes, and the
# normalised CV equals the raw CV.
note_cv_check <- note_cv_long %>%
  filter(note_value != "all_values") %>%
  inner_join(
    nv_long %>% select(performance, movement, note_value, n_notes_entering),
    by = c("performance", "movement", "note_value")
  )
stopifnot(nrow(note_cv_check) > 0)
stopifnot(all(note_cv_check$n_ioi == note_cv_check$n_notes_entering))
stopifnot(isTRUE(all.equal(note_cv_check$cv_pct, note_cv_check$cv_norm_pct)))

note_cv_long <- note_cv_long %>%
  mutate(cv_norm_pct = if_else(note_value == "all_values", cv_norm_pct, NA_real_))

write_piece_csv(
  note_cv_long %>%
    select(
      performance, performer, organ, movement, note_value, n_ioi,
      mean_ioi_ms, sd_ioi_ms, cv_pct, cv_norm_pct, ms_per_crotchet
    ) %>%
    arrange(movement, note_value, performer, organ),
  output_path("speech_music", "summaries", "note_ioi_cv_by_performance.csv")
)

note_cv_averaged <- note_cv_long %>%
  group_by(performer, movement, note_value) %>%
  summarise(
    n_organs = n(),
    n_ioi = sum(n_ioi),
    across(c(cv_pct, cv_norm_pct, mean_ioi_ms, sd_ioi_ms, ms_per_crotchet), mean),
    .groups = "drop"
  )
write_piece_csv(
  note_cv_averaged %>% arrange(movement, note_value, performer),
  output_path("speech_music", "summaries", "note_ioi_cv_organ_averaged.csv")
)

# Within-performance agreement: does a player's note CV carry across
# movements? Same layout as note_value_movement_correlations.csv.
note_cv_cor_level <- function(df, id_cols, level_name, measure) {
  map_dfr(unique(df$note_value), function(val) {
    d <- df %>% filter(note_value == val, is.finite(.data[[measure]]))
    movements <- intersect(MOVEMENT_LEVELS, unique(d$movement))
    if (length(movements) < 2L) {
      return(tibble())
    }
    wide <- d %>%
      select(all_of(id_cols), movement, value = all_of(measure)) %>%
      pivot_wider(names_from = movement, values_from = value)
    map_dfr(combn(movements, 2, simplify = FALSE), function(pair) {
      cor_pair(wide[[pair[[1]]]], wide[[pair[[2]]]]) %>%
        mutate(
          level = level_name,
          measure = measure,
          note_value = val,
          movement_a = pair[[1]],
          movement_b = pair[[2]],
          .before = 1
        )
    })
  })
}
note_cv_cor <- bind_rows(
  note_cv_cor_level(note_cv_long, c("performer", "organ"), "organ_slices", "cv_pct"),
  note_cv_cor_level(note_cv_averaged, "performer", "organ_averaged", "cv_pct"),
  note_cv_cor_level(
    note_cv_long %>% filter(note_value == "all_values"),
    c("performer", "organ"), "organ_slices", "cv_norm_pct"
  ),
  note_cv_cor_level(
    note_cv_averaged %>% filter(note_value == "all_values"),
    "performer", "organ_averaged", "cv_norm_pct"
  )
) %>%
  filter(n >= 3L)
write_piece_csv(
  note_cv_cor,
  output_path("speech_music", "summaries", "note_ioi_cv_movement_correlations.csv")
)

# Tempo dependence and overlap, across players within each movement x value
# (organ-averaged). r_*_vs_tempo uses ms per crotchet, so a negative r means
# faster players have the larger value.
safe_cor <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3L) NA_real_ else stats::cor(x[ok], y[ok])
}
note_cv_overlap <- note_cv_averaged %>%
  left_join(
    perf_averaged %>% select(performer, movement, cv_ibi_pct),
    by = c("performer", "movement")
  ) %>%
  left_join(
    nv_averaged %>% select(performer, movement, note_value, note_nPVI = nPVI),
    by = c("performer", "movement", "note_value")
  ) %>%
  group_by(movement, note_value) %>%
  summarise(
    n_performers = n(),
    mean_ioi_ms = mean(mean_ioi_ms),
    mean_sd_ioi_ms = mean(sd_ioi_ms),
    mean_cv_pct = mean(cv_pct),
    mean_cv_norm_pct = mean(cv_norm_pct),
    r_cv_vs_tempo = safe_cor(cv_pct, ms_per_crotchet),
    r_sd_ms_vs_tempo = safe_cor(sd_ioi_ms, ms_per_crotchet),
    r_cv_vs_ibi_cv = safe_cor(cv_pct, cv_ibi_pct),
    r_cv_norm_vs_ibi_cv = safe_cor(cv_norm_pct, cv_ibi_pct),
    r_cv_vs_note_nPVI = safe_cor(cv_pct, note_nPVI),
    .groups = "drop"
  ) %>%
  filter(n_performers >= MIN_PERFORMERS_SENSITIVITY) %>%
  arrange(movement, mean_ioi_ms)
write_piece_csv(
  note_cv_overlap,
  output_path("speech_music", "summaries", "note_ioi_cv_scale_overlap.csv")
)

# Targets for the speech correlations. Movement level: every movement x
# value. Groups: all_values over the timing groups (all four, Mendelssohn,
# Fugue + MIV, Bach), since a CV can be averaged across movements; single
# written values over the note-nPVI groups (note_group_specs).
note_cv_targets <- function(df, group_cols = character()) {
  df <- df %>%
    group_by(across(all_of(c(group_cols, "movement", "note_value")))) %>%
    mutate(tempo_z = (ms_per_crotchet - mean(ms_per_crotchet)) / stats::sd(ms_per_crotchet)) %>%
    ungroup() %>%
    pivot_longer(c(cv_pct, cv_norm_pct), names_to = "performance_measure", values_to = "performance_value") %>%
    filter(is.finite(performance_value)) %>%
    mutate(performance_measure = recode(
      performance_measure,
      cv_pct = "note_ioi_cv_pct",
      cv_norm_pct = "note_ioi_cv_norm_pct"
    ))
  by_movement <- df %>%
    transmute(
      performer,
      across(all_of(group_cols)),
      target_type = "movement",
      movement_group = movement,
      note_value,
      performance_measure,
      performance_value,
      tempo_z
    )
  group_rows <- function(d, specs) {
    v <- average_group_targets(d, specs, "performance_value", group_cols)
    z <- average_group_targets(d, specs, "tempo_z", group_cols) %>% rename(tempo_z = value)
    inner_join(v, z, by = c("performer", group_cols, "movement_group")) %>%
      rename(performance_value = value)
  }
  all_value_groups <- map_dfr(c("note_ioi_cv_pct", "note_ioi_cv_norm_pct"), function(m) {
    group_rows(
      df %>% filter(note_value == "all_values", performance_measure == m),
      timing_group_specs
    ) %>%
      mutate(note_value = "all_values", performance_measure = m)
  })
  value_groups <- pmap_dfr(note_group_specs, function(movement_group, note_value, movements) {
    movements <- unlist(movements, use.names = FALSE)
    group_rows(
      df %>% filter(note_value == .env$note_value, performance_measure == "note_ioi_cv_pct"),
      set_names(list(movements), movement_group)
    ) %>%
      mutate(note_value = .env$note_value, performance_measure = "note_ioi_cv_pct")
  })
  bind_rows(
    by_movement,
    bind_rows(all_value_groups, value_groups) %>% mutate(target_type = "movement_group")
  )
}

loo_range <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  if (length(x) < 4L) {
    return(tibble(leave_one_out_min_r = NA_real_, leave_one_out_max_r = NA_real_))
  }
  rs <- vapply(seq_along(x), function(i) stats::cor(x[-i], y[-i]), numeric(1))
  tibble(leave_one_out_min_r = min(rs), leave_one_out_max_r = max(rs))
}

note_cv_speech <- speech_perf_speech %>%
  filter(speech_measure == "cv_syllable_duration_pct") %>%
  filter(sample != "L1" | native_language_group != "English")

set.seed(20261026)
speech_note_cv <- note_cv_speech %>%
  inner_join(
    note_cv_targets(note_cv_averaged),
    by = "performer",
    relationship = "many-to-many"
  ) %>%
  group_by(sample, speech_measure, target_type, movement_group, note_value, performance_measure) %>%
  summarise(
    cor_pair(speech_value, performance_value),
    boot_r_ci(speech_value, performance_value),
    loo_range(speech_value, performance_value),
    partial_cor_pair(speech_value, performance_value, tempo_z),
    r_note_cv_vs_tempo = safe_cor(performance_value, tempo_z),
    n_native = sum(native_language_group == "English"),
    r_native = safe_cor(
      speech_value[native_language_group == "English"],
      performance_value[native_language_group == "English"]
    ),
    n_non_native = sum(native_language_group != "English"),
    r_non_native = safe_cor(
      speech_value[native_language_group != "English"],
      performance_value[native_language_group != "English"]
    ),
    .groups = "drop"
  ) %>%
  mutate(change_pearson = r_partial_pearson - r_pearson) %>%
  filter(n >= MIN_PERFORMERS_SENSITIVITY) %>%
  arrange(sample, performance_measure, target_type, movement_group, note_value)
write_piece_csv(
  speech_note_cv,
  output_path("speech_music", "summaries", "speech_note_ioi_cv_correlations.csv")
)

speech_note_cv_organ <- note_cv_speech %>%
  inner_join(
    note_cv_targets(
      note_cv_long %>% select(performer, organ, movement, note_value, cv_pct, cv_norm_pct, ms_per_crotchet),
      "organ"
    ),
    by = "performer",
    relationship = "many-to-many"
  ) %>%
  group_by(sample, speech_measure, organ, target_type, movement_group, note_value, performance_measure) %>%
  summarise(cor_pair(speech_value, performance_value), .groups = "drop") %>%
  select(-rho_spearman) %>%
  pivot_wider(names_from = organ, values_from = c(n, r_pearson), names_sep = "_") %>%
  mutate(same_pearson_sign = sign(r_pearson_E) == sign(r_pearson_Q)) %>%
  arrange(sample, performance_measure, target_type, movement_group, note_value)
write_piece_csv(
  speech_note_cv_organ,
  output_path("speech_music", "summaries", "speech_note_ioi_cv_organ.csv")
)

# CV vs nPVI overlap check (Section 3.2), added 2026-10-26. Syllable-duration
# CV and syllable nPVI overlap, as do IBI CV and beat nPVI, so the
# CV-IBI CV link might be the nPVI link counted twice. Each row is a Pearson
# r (all four movements, organ-averaged) with the named measures held
# constant (partial r), a bootstrap 95% interval, and the leave-one-out
# range. Two rows hold speed constant instead (relative tempo; speaking rate
# and relative tempo). The reverse rows ask whether syllable nPVI's link with IBI CV
# survives once syllable CV is held constant.
# Output: speech_cv_npvi_overlap_check.csv

partial_r <- function(x, y, ctrl) {
  if (is.null(ctrl) || ncol(ctrl) == 0L) {
    return(stats::cor(x, y))
  }
  stats::cor(stats::residuals(stats::lm(x ~ ctrl)), stats::residuals(stats::lm(y ~ ctrl)))
}

cv_npvi_wide <- speech_perf_speech %>%
  filter(
    sample %in% c("Prose", "Poetry"),
    speech_measure %in% c("cv_syllable_duration_pct", "speech_nPVI", "speaking_rate")
  ) %>%
  select(performer, sample, speech_measure, speech_value) %>%
  pivot_wider(names_from = speech_measure, values_from = speech_value) %>%
  inner_join(
    speech_perf_targets %>%
      filter(
        target_type == "movement_group",
        movement_group == "all4",
        performance_measure %in% c("cv_ibi_pct", "ibi_nPVI", "mean_tempo_z")
      ) %>%
      select(performer, performance_measure, performance_value) %>%
      pivot_wider(names_from = performance_measure, values_from = performance_value),
    by = "performer"
  )

cv_npvi_specs <- list(
  list(check = "Syllable CV vs IBI CV", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = character()),
  list(check = "Syllable CV vs IBI CV, holding syllable nPVI", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = "speech_nPVI"),
  list(check = "Syllable CV vs IBI CV, holding beat nPVI", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = "ibi_nPVI"),
  list(check = "Syllable CV vs IBI CV, holding both nPVIs", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = c("speech_nPVI", "ibi_nPVI")),
  list(check = "Syllable CV vs IBI CV, holding relative tempo", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = "mean_tempo_z"),
  list(check = "Syllable CV vs IBI CV, holding speaking rate and relative tempo", x = "cv_syllable_duration_pct", y = "cv_ibi_pct", held = c("speaking_rate", "mean_tempo_z")),
  list(check = "Syllable nPVI vs IBI CV", x = "speech_nPVI", y = "cv_ibi_pct", held = character()),
  list(check = "Syllable nPVI vs IBI CV, holding syllable CV", x = "speech_nPVI", y = "cv_ibi_pct", held = "cv_syllable_duration_pct")
)

set.seed(20261026)
cv_npvi_overlap <- map_dfr(c("Prose", "Poetry"), function(smp) {
  map_dfr(cv_npvi_specs, function(spec) {
    d <- cv_npvi_wide %>%
      filter(sample == smp) %>%
      select(all_of(unique(c(spec$x, spec$y, spec$held)))) %>%
      filter(if_all(everything(), is.finite))
    x <- d[[spec$x]]
    y <- d[[spec$y]]
    ctrl <- if (length(spec$held)) as.matrix(d[spec$held]) else NULL
    pick_ctrl <- function(i) if (is.null(ctrl)) NULL else ctrl[i, , drop = FALSE]
    n <- length(x)
    boots <- replicate(2000L, {
      i <- sample.int(n, n, replace = TRUE)
      suppressWarnings(partial_r(x[i], y[i], pick_ctrl(i)))
    })
    loo <- vapply(seq_len(n), function(i) partial_r(x[-i], y[-i], pick_ctrl(-i)), numeric(1))
    tibble(
      sample = smp,
      check = spec$check,
      held_constant = if (length(spec$held)) paste(spec$held, collapse = " + ") else "none",
      n = n,
      r_pearson = partial_r(x, y, ctrl),
      boot_ci_low = stats::quantile(boots, 0.025, na.rm = TRUE, names = FALSE),
      boot_ci_high = stats::quantile(boots, 0.975, na.rm = TRUE, names = FALSE),
      leave_one_out_min_r = min(loo),
      leave_one_out_max_r = max(loo)
    )
  })
})
write_piece_csv(
  cv_npvi_overlap,
  output_path("speech_music", "summaries", "speech_cv_npvi_overlap_check.csv")
)

# Within-domain CV vs nPVI (added 2026-10-27). How far do overall
# variability (CV) and local contrast (nPVI) overlap across players within
# each domain? Patel, Iversen & Rosenberg (2006, JASA 119, 3034-3047) report
# the same check (regressions of nPVI on CV within speech and within music).
# One row per correlation across players:
#   speech: syllable-duration CV vs syllable nPVI, per reading (Prose and
#           Poetry: all readers; L1: other-L1 readers only, since the
#           English-L1 group's L1 reading is the prose);
#   beat:   IBI CV vs beat nPVI, per movement (organ-averaged, plus each
#           organ as a check) and averaged over all four movements;
#   note:   note-IOI CV vs note nPVI within one written value, per movement
#           (organ-averaged; same IOIs for both measures).
# Pearson r, Spearman rho, bootstrap 95% interval for r. Descriptive only:
# it says how much the two measures overlap, not which is "right".
# Output: within_domain_cv_npvi_correlations.csv

within_cv_npvi_row <- function(domain, level, organ, x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]
  tibble(
    domain = domain,
    level = level,
    organ = organ,
    n = length(x),
    r_pearson = if (length(x) >= 3L) stats::cor(x, y) else NA_real_,
    rho_spearman = if (length(x) >= 3L) stats::cor(x, y, method = "spearman") else NA_real_
  ) %>%
    bind_cols(boot_r_ci(x, y))
}

set.seed(20261027)
within_speech <- speech_perf_speech %>%
  filter(
    sample %in% c("Prose", "Poetry", "L1"),
    !(sample == "L1" & l1_is_english_prose),
    speech_measure %in% c("cv_syllable_duration_pct", "speech_nPVI")
  ) %>%
  select(performer, sample, speech_measure, speech_value) %>%
  pivot_wider(names_from = speech_measure, values_from = speech_value)
within_speech_rows <- map_dfr(c("Prose", "Poetry", "L1"), function(smp) {
  d <- within_speech %>% filter(sample == smp)
  within_cv_npvi_row("speech", smp, "averaged", d$cv_syllable_duration_pct, d$speech_nPVI)
})

within_beat_rows <- bind_rows(
  map_dfr(sort(unique(perf_averaged$movement)), function(mv) {
    d <- perf_averaged %>% filter(movement == mv)
    within_cv_npvi_row("beat", as.character(mv), "averaged", d$cv_ibi_pct, d$ibi_nPVI)
  }),
  map_dfr(split(perf, list(perf$movement, perf$organ), drop = TRUE), function(d) {
    within_cv_npvi_row("beat", as.character(d$movement[[1]]), as.character(d$organ[[1]]), d$cv_ibi_pct, d$ibi_nPVI)
  }),
  {
    d <- speech_perf_targets %>%
      filter(
        target_type == "movement_group",
        movement_group == "all4",
        performance_measure %in% c("cv_ibi_pct", "ibi_nPVI")
      ) %>%
      select(performer, performance_measure, performance_value) %>%
      distinct() %>%
      pivot_wider(names_from = performance_measure, values_from = performance_value)
    within_cv_npvi_row("beat", "All four movements", "averaged", d$cv_ibi_pct, d$ibi_nPVI)
  }
)

within_note <- note_cv_averaged %>%
  filter(note_value != "all_values") %>%
  inner_join(
    nv_averaged %>% select(performer, movement, note_value, note_nPVI = nPVI),
    by = c("performer", "movement", "note_value")
  )
within_note_rows <- map_dfr(
  split(within_note, list(within_note$movement, within_note$note_value), drop = TRUE),
  function(d) {
    within_cv_npvi_row(
      "note",
      paste(d$movement[[1]], d$note_value[[1]]),
      "averaged",
      d$cv_pct,
      d$note_nPVI
    )
  }
) %>%
  filter(n >= MIN_PERFORMERS_SENSITIVITY)

within_domain_cv_npvi <- bind_rows(within_speech_rows, within_beat_rows, within_note_rows)
write_piece_csv(
  within_domain_cv_npvi,
  output_path("speech_music", "summaries", "within_domain_cv_npvi_correlations.csv")
)
