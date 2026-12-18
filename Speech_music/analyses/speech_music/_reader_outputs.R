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
# Reader-facing tables and figures for speech / performance reliability (Sections 3.1–3.4).
# Sourced from analyses/speech_music/speech_performance_reliability.R after all summaries exist.

suppressPackageStartupMessages({
  if (requireNamespace("patchwork", quietly = TRUE)) {
    library(patchwork)
  }
})

source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
TIMES_FAMILY <- "Times New Roman"

speech_sample_means <- read_csv(
  output_path("speech_music", "summaries", "speech_sample_means.csv"),
  show_col_types = FALSE
)

movement_pair_levels <- piece_display_label(c(
  "542a–542b", "542a–MI", "542a–MIV", "542b–MI", "542b–MIV", "MI–MIV"
))

measure_labels <- c(
  mean_tempo = "Beat mean tempo",
  sd_tempo_bpm = "Beat tempo SD",
  cv_ibi_pct = "IBI CV (%)",
  ibi_nPVI = "Beat IBI nPVI"
)

reader_dir_tables <- output_path("speech_music", "summaries", "reader_tables")
reader_dir_figs <- output_path("speech_music", "figures", "reader")
dir.create(reader_dir_tables, recursive = TRUE, showWarnings = FALSE)
dir.create(reader_dir_figs, recursive = TRUE, showWarnings = FALSE)

# Table 1 — speech means
reader_table1 <- bind_rows(
  speech_sample_means %>%
    filter(speaker_set == "prose_poetry") %>%
    transmute(measure, column = sample, n, mean = mean_value, sd = sd_value),
  speech_sample_means %>%
    filter(speaker_set == "prose_poetry_l1_non_english") %>%
    transmute(
      measure,
      column = if_else(sample == "L1", "Non-English reading (other-L1, n=15)", paste0(sample, " (other-L1, n=15)")),
      n,
      mean = mean_value,
      sd = sd_value
    )
) %>%
  arrange(measure, column)

write_csv(
  reader_table1,
  file.path(reader_dir_tables, "table01_speech_means.csv")
)

# Table 2 — speech correlations (+ 30 footnote for L1 rate SD and duration CV)
cor_30 <- function(sample_a, sample_b, measure) {
  d <- speech_samples %>%
    filter(native_language_group != "English", as.character(sample) %in% c(sample_a, sample_b)) %>%
    select(performer, sample, value = all_of(measure)) %>%
    pivot_wider(names_from = sample, values_from = value)
  list(
    with_30 = cor_pair(d[[sample_a]], d[[sample_b]]),
    without_30 = {
      d2 <- d %>% filter(performer != "30")
      cor_pair(d2[[sample_a]], d2[[sample_b]])
    }
  )
}
l1_prose_sd <- cor_30("L1", "Prose", "sd_instantaneous_rate_per_min")
l1_poetry_sd <- cor_30("L1", "Poetry", "sd_instantaneous_rate_per_min")
l1_prose_cv <- cor_30("L1", "Prose", "cv_syllable_duration_pct")
l1_poetry_cv <- cor_30("L1", "Poetry", "cv_syllable_duration_pct")

reader_table2 <- speech_cor %>%
  mutate(
    measure_label = unname(SPEECH_MEASURE_LABELS[measure])
  ) %>%
  select(measure_label, sample_a, sample_b, speaker_set, n, r_pearson, rho_spearman)

reader_table2_footnotes <- tribble(
  ~pair, ~with_30_r_pearson, ~with_30_rho, ~without_30_r_pearson, ~without_30_rho, ~note,
  "L1 vs Prose (rate SD)", l1_prose_sd$with_30$r_pearson, l1_prose_sd$with_30$rho_spearman,
  l1_prose_sd$without_30$r_pearson, l1_prose_sd$without_30$rho_spearman,
  "30's German 'te' was 22 ms until the 2026-10-25 boundary edit lengthened it to 67 ms. Table 2 main cells use all 15 non-English speakers.",
  "L1 vs Poetry (rate SD)", l1_poetry_sd$with_30$r_pearson, l1_poetry_sd$with_30$rho_spearman,
  l1_poetry_sd$without_30$r_pearson, l1_poetry_sd$without_30$rho_spearman,
  "Same 30 footnote.",
  "L1 vs Prose (duration CV)", l1_prose_cv$with_30$r_pearson, l1_prose_cv$with_30$rho_spearman,
  l1_prose_cv$without_30$r_pearson, l1_prose_cv$without_30$rho_spearman,
  "Duration CV is 100 * SD / mean of pronounced syllable durations.",
  "L1 vs Poetry (duration CV)", l1_poetry_cv$with_30$r_pearson, l1_poetry_cv$with_30$rho_spearman,
  l1_poetry_cv$without_30$r_pearson, l1_poetry_cv$without_30$rho_spearman,
  "Same check for syllable-duration CV, the main measure. The old 22 ms syllable no longer drives it."
)

write_csv(reader_table2, file.path(reader_dir_tables, "table02_speech_correlations.csv"))
write_csv(
  reader_table2_footnotes,
  file.path(reader_dir_tables, "table02_speech_correlations_30_rate_sd.csv")
)

# Appendix — within-speech scatter grid (main Figure 1 is in analyses/speech_music/_story_figures.R).
save_figure(
  file.path(reader_dir_figs, "appendix_speech_within_sample_scatters.png"),
  speech_plot,
  width = 11,
  height = 10.5,
  dpi = 150,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# Table 3 — playing movement-pair correlations (organ-averaged, all four movements)
reader_table3 <- perf_cor %>%
  filter(level == "organ_averaged", subset == "all") %>%
  mutate(
    pair = paste(piece_display_label(movement_a), piece_display_label(movement_b), sep = "–"),
    measure_label = factor(
      unname(measure_labels[measure]),
      levels = unname(measure_labels)
    )
  ) %>%
  filter(pair %in% movement_pair_levels) %>%
  select(measure_label, pair, n, r_pearson, rho_spearman) %>%
  arrange(measure_label, pair)

write_csv(reader_table3, file.path(reader_dir_tables, "table03_playing_movement_pair_correlations.csv"))

# Figure 2 — heatmaps of table 3
heatmap_df <- reader_table3 %>%
  mutate(pair = factor(pair, levels = movement_pair_levels))

fig2 <- ggplot(heatmap_df, aes(pair, measure_label, fill = r_pearson)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.3f", r_pearson)), size = 3 + 1 / ggplot2::.pt, family = TIMES_FAMILY) +
  scale_y_discrete(limits = rev(unname(measure_labels))) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, limits = c(-1, 1)) +
  labs(
    title = "Movement-pair correlations (organ-averaged)",
    subtitle = "Pearson r. Six pairs among Fantasia, Fugue, MI, and MIV.",
    x = NULL,
    y = NULL,
    fill = "Pearson r"
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    axis.text = element_text(size = 9),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    legend.text = element_text(size = 9),
    plot.title = element_text(size = 13),
    plot.subtitle = element_text(size = 11),
    panel.grid = element_blank()
  )

save_figure(
  file.path(reader_dir_figs, "appendix_playing_movement_pair_heatmaps.png"),
  fig2,
  width = 9,
  height = 5.4,
  dpi = 150,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# Table 4 — mean performed-note nPVI by movement × written length (no dotted values)
reader_table4 <- nv_averaged %>%
  filter(!str_detect(note_value, "dotted")) %>%
  group_by(movement, note_value) %>%
  summarise(
    n_performers = n(),
    mean_nPVI = mean(nPVI),
    sd_nPVI = stats::sd(nPVI),
    .groups = "drop"
  ) %>%
  arrange(movement, note_value) %>%
  mutate(movement = piece_display_label(movement))

write_csv(reader_table4, file.path(reader_dir_tables, "table04_note_value_mean_npvi.csv"))

# Mean note nPVI for written lengths with at least 10 performers.
# Semibreve is included when it meets that count (MIV). A length left off
# this list is plotted as NA.
note_value_levels <- c(
  "semibreve", "minim", "crotchet", "quaver", "semiquaver",
  "demisemiquaver", "hemidemisemiquaver"
)
note_means <- reader_table4 %>%
  filter(n_performers >= 10) %>%
  mutate(
    se = sd_nPVI / sqrt(n_performers),
    note_value = factor(note_value, levels = note_value_levels),
    movement = factor(movement, levels = c("Fantasia", "Fugue", "MI", "MIV"))
  )
fig_note_means <- ggplot(
  note_means,
  aes(note_value, mean_nPVI, colour = movement, group = movement)
) +
  geom_line(linewidth = 0.7) +
  geom_errorbar(
    aes(ymin = mean_nPVI - se, ymax = mean_nPVI + se),
    width = 0.12,
    linewidth = 0.45
  ) +
  geom_point(size = 2.6) +
  scale_colour_manual(values = c(
    Fantasia = "#0072B2",
    Fugue = "#D55E00",
    MI = "#009E73",
    MIV = "#CC79A7"
  )) +
  labs(
    x = NULL,
    y = "Mean note nPVI",
    colour = NULL,
    caption = "Point: mean. Whiskers: \u00b11 SE. Written length runs from long to short. Lengths with fewer than 10 performers are omitted."
  ) +
  theme_bw(base_size = 12, base_family = TIMES_FAMILY) +
  theme(
    axis.text = element_text(size = 9.8),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 9.8),
    legend.text = element_text(size = 9.8),
    strip.text = element_text(size = 9.8),
    plot.title = element_text(size = 14.2),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0, size = 10),
    plot.margin = margin(8, 12, 8, 8)
  )
save_figure(
  file.path(reader_dir_figs, "figure_note_value_mean_npvi.png"),
  fig_note_means,
  width = 8.2,
  height = 4.6,
  dpi = 200,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# Sounding length (onset to offset). Not the IOI figure above.
sounding_means <- sounding_length_by_performance(notes_raw) %>%
  filter(is.finite(nPVI), n_pairs > 0, !str_detect(note_value, "dotted")) %>%
  group_by(performer, movement, note_value) %>%
  summarise(nPVI = mean(nPVI), .groups = "drop") %>%
  group_by(movement, note_value) %>%
  summarise(
    n_performers = n(),
    mean_nPVI = mean(nPVI),
    sd_nPVI = stats::sd(nPVI),
    .groups = "drop"
  ) %>%
  arrange(movement, note_value) %>%
  mutate(movement = piece_display_label(movement))
write_csv(
  sounding_means,
  output_path(
    "speech_music", "sounding_length", "note_value_mean_npvi.csv"
  )
)
sounding_plot <- sounding_means %>%
  filter(n_performers >= 10) %>%
  mutate(
    se = sd_nPVI / sqrt(n_performers),
    note_value = factor(note_value, levels = note_value_levels),
    movement = factor(movement, levels = c("Fantasia", "Fugue", "MI", "MIV"))
  )
fig_sounding <- ggplot(
  sounding_plot,
  aes(note_value, mean_nPVI, colour = movement, group = movement)
) +
  geom_line(linewidth = 0.7) +
  geom_errorbar(
    aes(ymin = mean_nPVI - se, ymax = mean_nPVI + se),
    width = 0.12,
    linewidth = 0.45
  ) +
  geom_point(size = 2.6) +
  scale_colour_manual(values = c(
    Fantasia = "#0072B2",
    Fugue = "#D55E00",
    MI = "#009E73",
    MIV = "#CC79A7"
  )) +
  labs(
    x = NULL,
    y = "Mean sounding-length nPVI",
    colour = NULL,
    caption = "Onset to offset. Point: mean. Whiskers: \u00b11 SE. Written length runs from long to short. Lengths with fewer than 10 performers are omitted."
  ) +
  theme_bw(base_size = 12, base_family = TIMES_FAMILY) +
  theme(
    axis.text = element_text(size = 9.8),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 9.8),
    legend.text = element_text(size = 9.8),
    plot.title = element_text(size = 14.2),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0, size = 10),
    plot.margin = margin(8, 12, 8, 8)
  )
save_figure(
  output_path(
    "speech_music",
    "sounding_length",
    "figure_note_value_mean_npvi.png"
  ),
  fig_sounding,
  width = 8.2,
  height = 4.6,
  dpi = 200,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# Table 5 — note nPVI correlations used in text (same length across movements; selected cross-length)
same_length_keys <- tribble(
  ~note_value, ~movement_a, ~movement_b,
  "quaver", "MI", "MIV",
  "quaver", "542b", "MIV",
  "semiquaver", "542a", "542b",
  "semiquaver", "542a", "MIV",
  "crotchet", "MI", "MIV",
  "demisemiquaver", "542a", "542b"
)

reader_table5_same <- nv_cor %>%
  filter(level == "organ_averaged") %>%
  inner_join(same_length_keys, by = c("note_value", "movement_a", "movement_b")) %>%
  transmute(
    link_type = "same_written_length",
    note_value,
    movement_a = piece_display_label(movement_a),
    movement_b = piece_display_label(movement_b),
    n,
    r_pearson,
    rho_spearman
  )

cross_length_keys <- tribble(
  ~movement_a, ~note_value_a, ~movement_b, ~note_value_b,
  "542a", "demisemiquaver", "542b", "quaver",
  "542a", "semiquaver", "542b", "quaver",
  "MI", "quaver", "MIV", "crotchet",
  "MIV", "semiquaver", "MIV", "quaver",
  "MIV", "semiquaver", "MIV", "crotchet"
)

reader_table5_cross <- pmap_dfr(cross_length_keys, function(movement_a, note_value_a, movement_b, note_value_b) {
  wide_a <- nv_averaged %>%
    filter(movement == movement_a, note_value == note_value_a) %>%
    select(performer, x = nPVI)
  wide_b <- nv_averaged %>%
    filter(movement == movement_b, note_value == note_value_b) %>%
    select(performer, y = nPVI)
  d <- inner_join(wide_a, wide_b, by = "performer")
  cor_pair(d$x, d$y) %>%
    mutate(
      link_type = "cross_length_or_movement",
      movement_a = piece_display_label(movement_a),
      note_value_a = note_value_a,
      movement_b = piece_display_label(movement_b),
      note_value_b = note_value_b,
      .before = 1
    )
})

reader_table5 <- bind_rows(reader_table5_same, reader_table5_cross)
write_csv(reader_table5, file.path(reader_dir_tables, "table05_note_npvi_correlations.csv"))

# Figure 3 — two illustrative note-nPVI scatters (organ-averaged)
npvi_scatter <- function(ma, va, mb, vb, title) {
  xa <- paste(ma, va, sep = "_")
  xb <- paste(mb, vb, sep = "_")
  d <- nv_averaged %>%
    filter(
      (movement == ma & note_value == va) | (movement == mb & note_value == vb)
    ) %>%
    select(performer, movement, note_value, nPVI) %>%
    pivot_wider(names_from = c(movement, note_value), values_from = nPVI, names_sep = "_") %>%
    filter(if_all(all_of(c(xa, xb)), is.finite))
  cor_lab <- cor_pair(d[[xa]], d[[xb]])
  ggplot(d, aes(.data[[xa]], .data[[xb]])) +
    geom_point(size = 2) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.4, colour = "grey35") +
    labs(
      title = title,
      subtitle = sprintf("Organ-averaged. n = %d, r = %.3f", cor_lab$n, cor_lab$r_pearson),
      x = paste(piece_display_label(ma), va, "note nPVI"),
      y = paste(piece_display_label(mb), vb, "note nPVI")
    ) +
    theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
    theme(
      axis.text = element_text(size = 9),
      plot.title = element_text(size = 13),
      plot.subtitle = element_text(size = 11)
    )
}

fig3a <- npvi_scatter(
  "542a", "demisemiquaver", "542b", "quaver",
  "Fantasia demisemiquaver vs Fugue quaver note nPVI"
)
fig3b <- npvi_scatter(
  "MI", "quaver", "MIV", "quaver",
  "Mendelssohn I vs IV quaver note nPVI"
)
if ("patchwork" %in% loadedNamespaces()) {
  save_figure(
    file.path(reader_dir_figs, "appendix_note_npvi_scatter_panels.png"),
    fig3a + fig3b + plot_layout(ncol = 2),
    width = 10,
    height = 4.5,
    dpi = 150,
    bg = "white",
    stamp_family = TIMES_FAMILY, stamp_size = 9
  )
} else {
  save_figure(file.path(reader_dir_figs, "appendix_note_npvi_scatter_a.png"), fig3a, width = 5, height = 4.5, dpi = 150, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
  save_figure(file.path(reader_dir_figs, "appendix_note_npvi_scatter_b.png"), fig3b, width = 5, height = 4.5, dpi = 150, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
}

# The full conservative grid is reported as a table (appendix A3), not a figure.

# Figure 5 — three headline Section 3 scatters (raw scales, organ-averaged)
speech_perf_scatter <- function(
  sample_lab,
  speech_meas,
  perf_meas,
  tgt_type,
  mov_group,
  nv,
  title
) {
  sx <- speech_perf_speech %>%
    filter(sample == sample_lab, speech_measure == speech_meas) %>%
    select(performer, speech_value)
  py <- speech_perf_targets %>%
    filter(
      performance_measure == perf_meas,
      target_type == tgt_type,
      movement_group == mov_group
    )
  if (is.na(nv)) {
    py <- py %>% filter(is.na(note_value))
  } else {
    py <- py %>% filter(note_value == nv)
  }
  py <- py %>% select(performer, performance_value)
  d <- inner_join(sx, py, by = "performer") %>% filter(is.finite(speech_value), is.finite(performance_value))
  cc <- cor_pair(d$speech_value, d$performance_value)
  ggplot(d, aes(speech_value, performance_value)) +
    geom_point(size = 2) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.4, colour = "grey35") +
    labs(
      title = title,
      subtitle = sprintf("n = %d, r = %.3f", cc$n, cc$r_pearson),
      x = speech_meas,
      y = perf_meas
    ) +
    theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
    theme(
      axis.text = element_text(size = 9),
      plot.title = element_text(size = 13),
      plot.subtitle = element_text(size = 11)
    )
}

# Old Figure 5 (three case-study scatters) removed; see analyses/speech_music/_story_figures.R.

# Figure 4 — main speech-performance pairings: Pearson r (point), bootstrap
# 95% interval (thin line), leave-one-out range (thick line), and for note
# nPVI the tempo-controlled partial r (hollow point).
fig4_main_labels <- c(
  rate_tempo_z = "Speaking rate \u2013 relative tempo",
  rate_tempo_z_english = "Speaking rate \u2013 relative tempo (native English, n = 15)",
  cv_cv = "Syllable-duration CV \u2013 IBI CV",
  npvi_note_bach_semiquaver = "Note nPVI: Bach semiquavers",
  npvi_note_fugue_miv_quaver = "Note nPVI: Fugue & MIV quavers",
  npvi_note_mendelssohn_quaver = "Note nPVI: Mendelssohn quavers",
  npvi_note_mendelssohn_crotchet = "Note nPVI: Mendelssohn crotchets",
  npvi_beat = "Beat nPVI"
)
fig4_main_family <- c(
  rate_tempo_z = "Speed",
  rate_tempo_z_english = "Speed",
  cv_cv = "Overall\nvariability",
  npvi_note_bach_semiquaver = "Local contrast\n(syllable nPVI)",
  npvi_note_fugue_miv_quaver = "Local contrast\n(syllable nPVI)",
  npvi_note_mendelssohn_quaver = "Local contrast\n(syllable nPVI)",
  npvi_note_mendelssohn_crotchet = "Local contrast\n(syllable nPVI)",
  npvi_beat = "Time-scale\ncheck"
)
fig4_partial <- speech_note_tempo_controlled %>%
  filter(target_type == "movement_group", sample %in% c("Prose", "Poetry")) %>%
  transmute(
    pair_id = paste0("npvi_note_", movement_group, "_", note_value),
    sample,
    r_partial = r_partial_pearson
  )
# Native English speakers only: same statistics as main_summary, computed on
# the rate-tempo points of the 15 native English speakers.
set.seed(20261025)
fig4_english <- main_points %>%
  filter(pair_id == "rate_tempo_z", native_language_group == "English") %>%
  group_by(sample) %>%
  group_modify(~ {
    loo <- map_dbl(unique(.x$performer), function(drop_one) {
      d <- .x %>% filter(performer != drop_one)
      suppressWarnings(stats::cor(d$speech_value, d$performance_value))
    })
    bind_cols(
      cor_pair(.x$speech_value, .x$performance_value),
      boot_r_ci(.x$speech_value, .x$performance_value),
      tibble(leave_one_out_min_r = min(loo), leave_one_out_max_r = max(loo))
    )
  }) %>%
  ungroup() %>%
  mutate(pair_id = "rate_tempo_z_english")
write_csv(
  fig4_english,
  file.path(reader_dir_tables, "table04_rate_tempo_native_english_ci.csv")
)
fig4_main_df <- bind_rows(main_summary, fig4_english) %>%
  left_join(fig4_partial, by = c("pair_id", "sample")) %>%
  mutate(
    label = factor(fig4_main_labels[pair_id], levels = rev(unname(fig4_main_labels))),
    family = factor(fig4_main_family[pair_id], levels = unique(unname(fig4_main_family))),
    sample = factor(sample, levels = c("Prose", "Poetry"))
  )
stopifnot(!any(is.na(fig4_main_df$label)), !any(is.na(fig4_main_df$family)))
fig4_dodge <- position_dodge(width = 0.55)
fig4_main <- ggplot(fig4_main_df, aes(r_pearson, label, colour = sample)) +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_linerange(aes(xmin = boot_ci_low, xmax = boot_ci_high), position = fig4_dodge, linewidth = 0.4) +
  geom_linerange(aes(xmin = leave_one_out_min_r, xmax = leave_one_out_max_r), position = fig4_dodge, linewidth = 1.6, alpha = 0.6) +
  # Partial r: open diamond drawn larger than the r marker, so both stay
  # visible when the two values coincide.
  geom_point(aes(x = r_partial), position = fig4_dodge, shape = 5, size = 3.8, stroke = 0.9, na.rm = TRUE, show.legend = FALSE) +
  geom_point(aes(shape = sample), position = fig4_dodge, size = 2.2) +
  scale_colour_manual(values = c(Prose = "#1b6ca8", Poetry = "#c4572a")) +
  scale_shape_manual(values = c(Prose = 16, Poetry = 17)) +
  scale_x_continuous(limits = c(-0.4, 1), breaks = seq(-0.25, 1, 0.25)) +
  facet_grid(rows = vars(family), scales = "free_y", space = "free_y") +
  labs(
    x = "Pearson r with speech measure (n = 29\u201330 unless stated)",
    y = NULL,
    colour = "Speech sample",
    shape = "Speech sample",
    caption = paste(
      "Marker: r. Thin line: bootstrap 95% interval. Thick line: range when any one performer is left out.",
      "Open diamond: partial r holding the mean IOI of those notes constant.",
      sep = "\n"
    )
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9),
    strip.text = element_text(size = 9),
    strip.text.y = element_text(angle = 0, hjust = 0, size = 9),
    plot.title = element_text(size = 13),
    strip.background = element_rect(fill = "grey95"),
    legend.position = "top",
    plot.caption = element_text(hjust = 0, size = 9)
  )
save_figure(
  file.path(reader_dir_figs, "appendix_previous_figure04_main_pairings_summary.png"),
  fig4_main,
  width = 9.5,
  height = 6.2,
  dpi = 200,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# Section 3.3 — each organist's values for the main pairings.
save_figure(
  file.path(reader_dir_figs, "appendix_main_pairings_by_organist.png"),
  main_plot,
  width = 12,
  height = 22,
  dpi = 150,
  bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

write_csv(
  main_summary,
  file.path(reader_dir_tables, "table33_main_pairings_summary.csv")
)
write_csv(
  native_english_rate,
  file.path(reader_dir_tables, "table33_rate_tempo_native_english.csv")
)

reader_manifest <- tribble(
  ~item, ~path, ~notes,
  "Table 1", "summaries/reader_tables/table01_speech_means.csv", "Speech means",
  "Figure 3", "figures/reader/figure03_speaking_rate_between_readings.png", "Speaking rate between readings",
  "Figure 4", "figures/reader/figure04_speaking_rate_proficiency.png", "(a) mean rate by reading, English-L1 and other-L1 groups; (b) other-L1 readers, non-English reading to English prose, by proficiency",
  "Figure 5", "figures/reader/figure05_mean_tempo_across_movements.png", "Mean tempo across movements, organ-averaged and per organ",
  "Figure 6", "figures/reader/figure06_speaking_rate_relative_tempo.png", "Speaking rate and relative tempo, by speaker group, with the non-English reading for other-L1 readers",
  "Figure 7", "figures/reader/figure07_prose_rate_relative_tempo_by_organist.png", "Prose speaking rate and relative tempo, one point per organist",
  "Figure 8", "figures/reader/figure08_syllable_cv_between_readings.png", "Syllable-duration CV between readings",
  "Figure 9", "figures/reader/figure09_ibi_cv_across_movements.png", "IBI CV across movements, organ-averaged and per organ",
  "Figure 10", "figures/reader/figure10_syllable_cv_ibi_cv.png", "Syllable-duration CV with IBI CV and note-IOI CV",
  "Figure 11", "figures/reader/figure11_syllable_npvi_between_readings.png", "Syllable nPVI between readings",
  "Figure 12", "figures/reader/figure12_note_beat_npvi_across_movements.png", "Note nPVI and beat nPVI across movements",
  "Figure 13", "figures/reader/figure13_syllable_npvi_note_npvi.png", "Syllable nPVI with note nPVI and beat nPVI",
  "Figure 14", "figures/reader/figure14_poetry_npvi_mi_crotchets.png", "Poetry syllable nPVI and MI crotchet note nPVI, one point per organist, coloured by language group",
  "Table 2", "summaries/reader_tables/table02_speech_correlations.csv", "Plus 30_rate_sd footnote CSV",
  "Table 3", "summaries/reader_tables/table03_playing_movement_pair_correlations.csv", "Organ-averaged, six pairs",
  "Table 4", "summaries/reader_tables/table04_note_value_mean_npvi.csv", "No dotted values; semibreves included",
  "Note nPVI means", "figures/reader/figure_note_value_mean_npvi.png", "Common written lengths, mean \u00b11 SE",
  "Table 5", "summaries/reader_tables/table05_note_npvi_correlations.csv", "Same-length + selected cross-length",
  "Appendix by organist", "figures/reader/appendix_main_pairings_by_organist.png", "All main pairings, each organist labelled",
  "Table 3.3 main pairings", "summaries/reader_tables/table33_main_pairings_summary.csv", "r, rho, n following, leave-one-out range",
  "Table 3.3 native English", "summaries/reader_tables/table33_rate_tempo_native_english.csv", "Rate vs tempo, native English speakers only",
  "Appendix note nPVI all pairs", "summaries/note_value_movement_correlations.csv", "Full same-length movement pairs; cross-length exploratory CSV optional",
  "Appendix organ sensitivity", "summaries/speech_performance_organ_sensitivity.csv", "E vs Q Section 3"
)

write_csv(
  reader_manifest,
  output_path("speech_music", "summaries", "reader_manifest.csv")
)

# Appendix — full tables and supporting figures (not in main-text Tables 1–5 / Figs 1–5)
appendix_note_cross <- {
  cells <- nv_averaged %>%
    select(performer, movement, note_value, nPVI) %>%
    pivot_wider(names_from = c(movement, note_value), values_from = nPVI, names_sep = "|")
  cols <- setdiff(names(cells), "performer")
  out <- list()
  for (i in seq_along(cols)) {
    for (j in seq_along(cols)) {
      if (j <= i) next
      ca <- cols[[i]]
      cb <- cols[[j]]
      d <- cells %>%
        transmute(x = .data[[ca]], y = .data[[cb]]) %>%
        filter(is.finite(x), is.finite(y))
      if (nrow(d) < 10L) next
      cc <- cor_pair(d$x, d$y)
      parts_a <- strsplit(ca, "|", fixed = TRUE)[[1]]
      parts_b <- strsplit(cb, "|", fixed = TRUE)[[1]]
      out[[length(out) + 1L]] <- tibble(
        movement_a = piece_display_label(parts_a[[1]]),
        note_value_a = parts_a[[2]],
        movement_b = piece_display_label(parts_b[[1]]),
        note_value_b = parts_b[[2]],
        same_duration = parts_a[[2]] == parts_b[[2]],
        n = cc$n,
        r_pearson = cc$r_pearson,
        rho_spearman = cc$rho_spearman
      )
    }
  }
  bind_rows(out)
}
write_csv(
  appendix_note_cross,
  file.path(reader_dir_tables, "appendix_note_value_cross_correlations.csv")
)

appendix_manifest <- tribble(
  ~appendix_id, ~type, ~path, ~purpose,
  "A1", "table", "summaries/reader_tables/appendix_note_value_cross_correlations.csv",
  "All organ-averaged performed-note nPVI pairs (movement × written length); includes cross-length pairs. Methods: within-duration nPVI only; each cell is one score, correlation across performers.",
  "A2", "table", "summaries/note_value_movement_correlations.csv",
  "Same written length only: every movement pair per note value (organ-averaged and organ-slice levels).",
  "A3", "table", "summaries/speech_performance_conservative_correlations.csv",
  "Full Section 3 conservative speech–playing grid (prose, poetry, L1 exploratory): rate→tempo, rate SD→tempo SD, duration CV→IBI CV, speech nPVI→beat IBI and note nPVI.",
  "A4", "table", "summaries/speech_performance_organ_sensitivity.csv",
  "Emmanuel vs Queens' Pearson r for each conservative Section 3 test (organ slices).",
  "A5", "table", "summaries/speech_performance_main_leave_one_out.csv",
  "Leave-one-out influence on each main speech-performance correlation.",
  "A6", "table", "summaries/speech_performance_main_points.csv",
  "Per-performer values, z-scores, and follow/depart flags for each main pairing.",
  "A7", "table", "summaries/speech_rate_tempo_native_english.csv",
  "Speaking rate vs mean tempo for the 15 native English speakers only (per movement and z-scored all-four).",
  "A8", "table", "summaries/performance_movement_correlations.csv",
  "All movement-pair correlations for mean tempo, tempo SD, IBI CV, and beat IBI nPVI (all subsets, organ-averaged and organ-slice).",
  "A9", "table", "summaries/speech_reliability_summary.csv",
  "Within-speech variance-share summaries (prose–poetry; optional L1 non-English three-sample row).",
  "A10", "table", "summaries/performance_reliability_summary.csv",
  "Within-performance variance-share summaries by movement subset.",
  "A11", "table", "summaries/performance_ibi_npvi_counts.csv",
  "Beat-span counts and tempo-map cap removals (methods: state caps and beats dropped per movement).",
  "A12", "table", "summaries/speech_npvi_pair_counts.csv",
  "Speech nPVI pair counts, dash breaks, sub-ms text syllables (methods filters).",
  "A13", "table", "summaries/reader_tables/table04_note_value_mean_npvi.csv",
  "Supplement: dotted and rare note values can be added from summaries/note_value_npvi_by_performance.csv in npvi output if needed.",
  "A14", "figure", "figures/correlations/performance_subset_pearson.png",
  "Movement-pair r across all movement subsets (not only the six-pair main-text heatmap).",
  "A15", "figure", "figures/profiles/performance_movement_profiles.png",
  "Per-performer organ-averaged profiles for mean tempo, tempo SD, IBI CV, and beat IBI nPVI.",
  "A16", "figure", "figures/reader/appendix_speech_within_sample_scatters.png",
  "Within-speech scatter grid (free scales per panel); also appendix_playing_movement_pair_heatmaps.png and appendix_note_npvi_scatter_panels.png.",
  "A17", "table", "summaries/performance_movement_measure_table.csv",
  "Per-performer per-movement raw performance measures (organ slices) for audit.",
  "A18", "table", "summaries/speech_sample_measure_table.csv",
  "Per-performer speech measures (prose, poetry, L1) for audit.",
  "A19", "figure", "sounding_length/figure_note_value_mean_npvi.png",
  "Sounding-length nPVI (onset to offset) by written value. Not the performed-note IOI measure in Figure note-nPVI means. Table: sounding_length/note_value_mean_npvi.csv."
)

write_csv(
  appendix_manifest,
  output_path("speech_music", "summaries", "appendix_manifest.csv")
)
