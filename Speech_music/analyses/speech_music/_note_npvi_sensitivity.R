# Note-nPVI sensitivity checks (appendix). Sourced by
# analyses/speech_music/speech_performance_reliability.R after the speech–performance tables.
#
# nPVI is relative: a difference of fixed size in ms weighs more on a short
# note than on a long one. These tables show
#   (1) how large the raw differences between neighbouring IOIs are, by
#       movement and written value (rPVI_ms = mean |IOI_k - IOI_k+1| in ms,
#       Grabe & Low's raw PVI, on the same pairs as note nPVI);
#   (2) whether Emmanuel adds to them, for players recorded on both organs;
#   (3) whether each speech–note-nPVI correlation survives once the player's
#       tempo for those notes (mean IOI in ms) is held constant (partial r).
# Runs are exactly those of note nPVI: line_iois_for_duration() in
# analyses/npvi/_note_value_npvi.R. Organs are averaged within performer, as
# for the other measures.
# Needs from the calling script: notes_raw, nv_long, speech_perf_speech,
# speech_perf_targets, note_group_specs, average_group_targets(), cor_pair(),
# write_piece_csv().

MIN_PERFORMERS_SENSITIVITY <- 10L

note_run_scale <- function(onsets, target, note_value, movement) {
  line <- line_iois_for_duration(onsets, target)
  line$ok %>%
    group_by(performance, performer, organ, run_id) %>%
    summarise(
      n_ioi = n(),
      sum_ioi = sum(ioi_sec),
      sum_abs_diff = if (n() >= 2L) sum(abs(diff(ioi_sec))) else 0,
      .groups = "drop"
    ) %>%
    filter(n_ioi >= 2L) %>%
    group_by(performance, performer, organ) %>%
    summarise(
      n_pairs = sum(n_ioi - 1L),
      rPVI_ms = 1000 * sum(sum_abs_diff) / sum(n_ioi - 1L),
      mean_ioi_ms = 1000 * sum(sum_ioi) / sum(n_ioi),
      .groups = "drop"
    ) %>%
    mutate(movement = movement, note_value = note_value)
}

partial_cor_pair <- function(x, y, z) {
  ok <- is.finite(x) & is.finite(y) & is.finite(z)
  n_ok <- sum(ok)
  if (n_ok < 5L) {
    return(tibble(n_partial = n_ok, r_partial_pearson = NA_real_, rho_partial_spearman = NA_real_))
  }
  x <- x[ok]
  y <- y[ok]
  z <- z[ok]
  resid_on <- function(a, b) stats::residuals(stats::lm(a ~ b))
  tibble(
    n_partial = n_ok,
    r_partial_pearson = stats::cor(resid_on(x, z), resid_on(y, z)),
    rho_partial_spearman = stats::cor(resid_on(rank(x), rank(z)), resid_on(rank(y), rank(z)))
  )
}

message("Note-nPVI sensitivity tables…")
scale_rows <- list()
for (movement in names(NOTE_VALUE_PIECES)) {
  onsets <- notes_raw %>%
    filter(
      organ %in% c("E", "Q"),
      take == "take1",
      piece == NOTE_VALUE_PIECES[[movement]]
    ) %>%
    collapse_highest_pitch()
  for (i in seq_len(nrow(NOTE_VALUES))) {
    scale_rows[[paste(movement, NOTE_VALUES$note_value[[i]])]] <- note_run_scale(
      onsets, NOTE_VALUES$duration_beat[[i]], NOTE_VALUES$note_value[[i]], movement
    )
  }
}
nv_scale_long <- bind_rows(scale_rows) %>%
  inner_join(
    nv_long %>% select(performance, movement, note_value, nPVI),
    by = c("performance", "movement", "note_value")
  )

nv_scale_performer <- nv_scale_long %>%
  group_by(performer, movement, note_value) %>%
  summarise(
    nPVI = mean(nPVI),
    rPVI_ms = mean(rPVI_ms),
    mean_ioi_ms = mean(mean_ioi_ms),
    .groups = "drop"
  )

# (1) Raw differences by written value, shortest notes first. The two r
# columns are across performers within the cell: does a faster player get a
# higher nPVI (negative r with IOI) for the same written notes?
nv_scale_by_value <- nv_scale_performer %>%
  group_by(movement, note_value) %>%
  summarise(
    n_performers = n(),
    r_nPVI_vs_ioi = if (n() >= 3L) stats::cor(nPVI, mean_ioi_ms) else NA_real_,
    r_rPVI_vs_ioi = if (n() >= 3L) stats::cor(rPVI_ms, mean_ioi_ms) else NA_real_,
    mean_ioi_ms = mean(mean_ioi_ms),
    nPVI = mean(nPVI),
    rPVI_ms = mean(rPVI_ms),
    .groups = "drop"
  ) %>%
  filter(n_performers >= MIN_PERFORMERS_SENSITIVITY) %>%
  arrange(mean_ioi_ms)
write_piece_csv(
  nv_scale_by_value,
  output_path("speech_music", "summaries", "note_npvi_raw_difference_by_value.csv")
)

# (2) Same players on both organs.
nv_organ_paired <- nv_scale_long %>%
  select(performer, movement, note_value, organ, nPVI, rPVI_ms, mean_ioi_ms) %>%
  pivot_wider(names_from = organ, values_from = c(nPVI, rPVI_ms, mean_ioi_ms)) %>%
  filter(if_all(c(nPVI_E, nPVI_Q, rPVI_ms_E, rPVI_ms_Q), is.finite)) %>%
  group_by(movement, note_value) %>%
  summarise(
    n_performers = n(),
    n_E_higher_nPVI = sum(nPVI_E > nPVI_Q),
    n_E_higher_rPVI = sum(rPVI_ms_E > rPVI_ms_Q),
    mean_ioi_ms_E = mean(mean_ioi_ms_E),
    mean_ioi_ms_Q = mean(mean_ioi_ms_Q),
    nPVI_E = mean(nPVI_E),
    nPVI_Q = mean(nPVI_Q),
    rPVI_ms_E = mean(rPVI_ms_E),
    rPVI_ms_Q = mean(rPVI_ms_Q),
    .groups = "drop"
  ) %>%
  mutate(
    diff_nPVI_E_minus_Q = nPVI_E - nPVI_Q,
    diff_rPVI_ms_E_minus_Q = rPVI_ms_E - rPVI_ms_Q
  ) %>%
  filter(n_performers >= MIN_PERFORMERS_SENSITIVITY) %>%
  arrange(mean_ioi_ms_Q)
write_piece_csv(
  nv_organ_paired,
  output_path("speech_music", "summaries", "note_npvi_organ_paired.csv")
)

# (3) Speech nPVI vs note nPVI, holding the player's tempo for those notes
# constant. Group cells average mean IOI over the same movements as nPVI.
note_ioi <- bind_rows(
  nv_scale_performer %>%
    transmute(performer, movement_group = movement, note_value, ioi_ms = mean_ioi_ms),
  pmap_dfr(note_group_specs, function(movement_group, note_value, movements) {
    movements <- unlist(movements, use.names = FALSE)
    average_group_targets(
      nv_scale_performer %>% filter(note_value == .env$note_value),
      set_names(list(movements), movement_group),
      "mean_ioi_ms"
    ) %>%
      transmute(performer, movement_group, note_value = note_value, ioi_ms = value)
  })
)

speech_note_tempo_controlled <- speech_perf_speech %>%
  filter(speech_measure == "speech_nPVI") %>%
  filter(sample != "L1" | native_language_group != "English") %>%
  inner_join(
    speech_perf_targets %>% filter(performance_measure == "note_nPVI"),
    by = "performer",
    relationship = "many-to-many"
  ) %>%
  inner_join(note_ioi, by = c("performer", "movement_group", "note_value")) %>%
  group_by(sample, speech_measure, target_type, movement_group, note_value, performance_measure) %>%
  summarise(
    cor_pair(speech_value, performance_value),
    partial_cor_pair(speech_value, performance_value, ioi_ms),
    r_note_nPVI_vs_ioi = stats::cor(performance_value, ioi_ms, use = "complete.obs"),
    .groups = "drop"
  ) %>%
  mutate(change_pearson = r_partial_pearson - r_pearson) %>%
  arrange(sample, target_type, movement_group, note_value)
write_piece_csv(
  speech_note_tempo_controlled,
  output_path("speech_music", "summaries", "speech_note_npvi_tempo_controlled.csv")
)
