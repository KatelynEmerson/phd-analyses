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
# Main-text figures for the speech chapter, in the order the discussion cites
# them. Figures 1-2 are in the Methods. Figure 4 keeps its two panels. The
# other results figures are one panel each:
#   3  speaking rate between readings
#   4  speaking rate by reading and proficiency
#   5  mean tempo across movements
#   6  speaking rate and relative tempo
#   7  prose rate and relative tempo by organist
#   8  syllable-duration CV between readings
#   9  IBI CV across movements
#  10  syllable-duration CV and IBI CV
#  11  syllable nPVI between readings
#  12  note nPVI and beat nPVI across movements
#  13  syllable nPVI with note nPVI and beat nPVI
#  14  poetry nPVI and MI crotchets by organist (Results Figure 5)
# The earlier domain-based figures are still drawn, as appendix_previous_*.png,
# for comparison.
# Sourced at the end of analyses/speech_music/speech_performance_reliability.R, so every
# object used here (speech_samples, speech_wide, perf_cor, nv_cor, main_points,
# cor_pair, boot_r_ci, reader_dir_figs, reader_dir_tables) already exists.
# Each figure also writes the numbers it plots, so the plotted values can be
# checked against the summary tables.

group_cols <- c("English-L1" = "#1b6ca8", "Other-L1" = "#c4572a")
lang_group <- function(g) {
  if_else(!is.na(g) & g == "English", "English-L1", "Other-L1")
}
has_ggrepel <- requireNamespace("ggrepel", quietly = TRUE)
# Display names for labels (performer IDs are plain ASCII).
TIMES_FAMILY <- "Times New Roman"
display_name <- function(x) x
label_layer <- function(size = 2.6 + 1 / ggplot2::.pt, family = TIMES_FAMILY) {
  if (has_ggrepel) {
    ggrepel::geom_text_repel(
      aes(label = performer),
      size = size, family = family, max.overlaps = Inf, min.segment.length = 0.2,
      seed = 1, show.legend = FALSE
    )
  } else {
    geom_text(aes(label = performer), size = size, family = family, vjust = -0.7,
              check_overlap = TRUE, show.legend = FALSE)
  }
}

# ---------------------------------------------------------------------------
# Figure 1: within-speech consistency (r with bootstrap 95% intervals).
# Same correlations as speech_within_sample_correlations.csv, plus the
# Prose-Poetry split by native language, without the syllable-rate SD.
# ---------------------------------------------------------------------------
set.seed(20261026)
fig1_measures <- c(
  speaking_rate = "Speaking rate",
  cv_syllable_duration_pct = "Syllable-duration CV",
  nPVI = "Syllable nPVI"
)
fig1_pairs <- tribble(
  ~a,       ~b,        ~speaker_set,
  "Prose",  "Poetry",  "All speakers",
  "Prose",  "Poetry",  "English-L1",
  "Prose",  "Poetry",  "Other-L1",
  "L1",     "Prose",   "Other-L1",
  "L1",     "Poetry",  "Other-L1"
)
fig1_df <- map_dfr(names(fig1_measures), function(measure) {
  wide <- speech_wide(measure) %>% mutate(group = lang_group(native_language_group))
  pmap_dfr(fig1_pairs, function(a, b, speaker_set) {
    d <- if (speaker_set == "All speakers") wide else wide %>% filter(group == speaker_set)
    x <- d[[a]]
    y <- d[[b]]
    bind_cols(cor_pair(x, y), boot_r_ci(x, y)) %>%
      mutate(
        measure = fig1_measures[[measure]],
        sample_a = a,
        sample_b = b,
        speaker_set = speaker_set,
        comparison = paste0(
          if_else(a == "L1", "Non-English reading", a), " \u2013 ", b,
          " (", speaker_set, ")"
        ),
        .before = 1
      )
  })
}) %>%
  mutate(
    measure = factor(measure, levels = unname(fig1_measures)),
    comparison = factor(comparison, levels = rev(unique(comparison))),
    speaker_set = factor(speaker_set, levels = c("All speakers", "English-L1", "Other-L1"))
  )

# Check: the all-speaker and non-English rows must equal the script's own
# within-speech correlations.
fig1_check <- fig1_df %>%
  filter(speaker_set == "All speakers" | sample_a == "L1") %>%
  inner_join(
    speech_cor %>%
      filter(measure %in% names(fig1_measures)) %>%
      mutate(measure = unname(fig1_measures[measure])) %>%
      select(measure, sample_a, sample_b, r_check = r_pearson),
    by = c("measure", "sample_a", "sample_b")
  )
stopifnot(nrow(fig1_check) == 9L, isTRUE(all.equal(fig1_check$r_pearson, fig1_check$r_check)))

write_csv(fig1_df, file.path(reader_dir_tables, "figure01_within_speech_consistency_values.csv"))

fig1 <- ggplot(fig1_df, aes(r_pearson, comparison, colour = speaker_set)) +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_linerange(aes(xmin = boot_ci_low, xmax = boot_ci_high), linewidth = 0.5) +
  geom_point(size = 2.4) +
  facet_wrap(vars(measure), nrow = 1) +
  scale_colour_manual(values = c("All speakers" = "grey25", group_cols)) +
  scale_x_continuous(limits = c(-0.6, 1), breaks = c(-0.5, 0, 0.5, 1)) +
  labs(
    x = "Pearson r between the two readings",
    y = NULL,
    colour = NULL,
    caption = "Point: r. Line: bootstrap 95% interval. n = 30 (all), 15 (each language group)."
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    legend.position = "top",
    strip.background = element_rect(fill = "grey95"),
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9),
    strip.text = element_text(size = 9),
    plot.caption = element_text(hjust = 0, size = 9)
  )
save_figure(
  file.path(reader_dir_figs, "appendix_previous_figure01_within_speech_consistency.png"),
  fig1, width = 10, height = 3.8, dpi = 200, bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# ---------------------------------------------------------------------------
# Figure 2: speaking rate by reading and language background.
# (a) Mean rate (+/-1 SE) per reading for English-L1 and non-English-L1 readers.
# (b) Each non-native reader: native-language rate to English prose rate,
#     ordered by self-rated English proficiency.
# ---------------------------------------------------------------------------
prof_codes <- c(EP = 1L, LP = 2L, PP = 3L, FP = 4L, NP = 5L)
english_prof <- load_performer_demographics() %>%
  mutate(across(starts_with("L2_"), as.character)) %>%
  select(performer, starts_with("L2_")) %>%
  pivot_longer(starts_with("L2_"), values_to = "l2") %>%
  mutate(english_level = str_match(l2, "^\\s*English\\s*\\(([A-Z]+)\\)")[, 2]) %>%
  filter(!is.na(english_level)) %>%
  group_by(performer) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    performer,
    english_level,
    english_code = unname(prof_codes[english_level])
  )

prof_df <- speech_samples %>%
  filter(!is.na(native_language_group), native_language_group != "English") %>%
  transmute(performer, sample = as.character(sample), speaking_rate) %>%
  pivot_wider(names_from = sample, values_from = speaking_rate) %>%
  left_join(english_prof, by = "performer") %>%
  mutate(
    prose_vs_l1_ratio = Prose / L1,
    poetry_vs_l1_ratio = Poetry / L1
  ) %>%
  arrange(english_code, Prose)

prof_cor <- map_dfr(
  c("L1", "Prose", "Poetry", "prose_vs_l1_ratio", "poetry_vs_l1_ratio"),
  function(col) {
    d <- prof_df %>% filter(is.finite(english_code), is.finite(.data[[col]]))
    tibble(
      rate_measure = col,
      n = nrow(d),
      rho_spearman = suppressWarnings(
        stats::cor(d$english_code, d[[col]], method = "spearman")
      )
    )
  }
)
write_piece_csv(
  prof_df,
  output_path("speech_music", "summaries", "speech_english_proficiency_rate.csv")
)
write_piece_csv(
  prof_cor,
  output_path("speech_music", "summaries", "speech_english_proficiency_rate_correlations.csv")
)

fig2a_df <- speech_samples %>%
  mutate(group = lang_group(native_language_group), sample = as.character(sample)) %>%
  filter(!(group == "English-L1" & sample == "L1")) %>%
  group_by(group, sample) %>%
  summarise(
    n = n(),
    mean_rate = mean(speaking_rate),
    se = stats::sd(speaking_rate) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(sample = factor(
    if_else(sample == "L1", "Non-English reading", paste("English", tolower(sample))),
    levels = c("Non-English reading", "English prose", "English poetry")
  ))
write_csv(fig2a_df, file.path(reader_dir_tables, "figure02a_speaking_rate_means.csv"))

fig2a <- ggplot(fig2a_df, aes(sample, mean_rate, colour = group, group = group)) +
  geom_line(linewidth = 0.7) +
  geom_errorbar(aes(ymin = mean_rate - se, ymax = mean_rate + se), width = 0.12) +
  geom_point(size = 2.6) +
  scale_colour_manual(values = group_cols) +
  labs(
    title = "(a) Mean speaking rate",
    x = NULL,
    y = "Speaking rate (syllables per minute)",
    colour = NULL
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9)
  )

fig2b_df <- prof_df %>%
  mutate(
    reader = paste0(display_name(performer), " (", coalesce(english_level, "n/a"), ")"),
    reader = factor(reader, levels = rev(unique(reader)))
  )
fig2b_rho <- prof_cor %>% filter(rate_measure == "Prose")
fig2b <- ggplot(fig2b_df, aes(y = reader)) +
  geom_segment(aes(x = L1, xend = Prose, yend = reader), colour = "grey55",
               arrow = grid::arrow(length = grid::unit(0.12, "cm"))) +
  geom_point(aes(x = L1, shape = "Non-English reading"), size = 2.4, colour = "grey25") +
  geom_point(aes(x = Prose, shape = "English prose"), size = 2.4, colour = group_cols[["Other-L1"]]) +
  scale_shape_manual(
    values = c("Non-English reading" = 1, "English prose" = 16),
    breaks = c("Non-English reading", "English prose"),
    name = NULL
  ) +
  labs(
    title = "(b) Other-L1 readers: non-English reading to English prose",
    subtitle = sprintf(
      "Ordered by self-rated English proficiency (EP lowest to NP highest).\nSpearman rho with prose rate = %.3f (n = %d)",
      fig2b_rho$rho_spearman, fig2b_rho$n
    ),
    x = "Speaking rate (syllables per minute)",
    y = NULL
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.subtitle = element_text(size = 9)
  )

if (requireNamespace("patchwork", quietly = TRUE)) {
  save_figure(
    file.path(reader_dir_figs, "appendix_previous_figure02_speaking_rate_language.png"),
    patchwork::wrap_plots(fig2a, fig2b, widths = c(1, 1.5)),
    width = 11, height = 5, dpi = 200, bg = "white",
    stamp_family = TIMES_FAMILY, stamp_size = 9
  )
} else {
  save_figure(file.path(reader_dir_figs, "appendix_previous_figure02a_speaking_rate_means.png"), fig2a, width = 5, height = 5, dpi = 200, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
  save_figure(file.path(reader_dir_figs, "appendix_previous_figure02b_speaking_rate_proficiency.png"), fig2b, width = 6.5, height = 5, dpi = 200, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
}

# ---------------------------------------------------------------------------
# Figure 3: consistency of each timing measure across movements.
# Rows: mean tempo, IBI CV, beat nPVI (all six movement pairs) and note nPVI
# for the written values used in the main pairings (same value only).
# ---------------------------------------------------------------------------
fig3_timing_labels <- c(mean_tempo = "Mean tempo", cv_ibi_pct = "IBI CV", ibi_nPVI = "Beat nPVI")
fig3_df <- bind_rows(
  perf_cor %>%
    filter(level == "organ_averaged", subset == "all", measure %in% names(fig3_timing_labels)) %>%
    transmute(row = unname(fig3_timing_labels[measure]), movement_a, movement_b, n, r_pearson),
  nv_cor %>%
    filter(level == "organ_averaged", note_value %in% c("crotchet", "quaver", "semiquaver")) %>%
    transmute(row = paste0("Note nPVI: ", note_value, "s"), movement_a, movement_b, n, r_pearson)
) %>%
  filter(n >= 20, is.finite(r_pearson)) %>%
  mutate(
    ia = match(movement_a, MOVEMENT_LEVELS),
    ib = match(movement_b, MOVEMENT_LEVELS),
    first = if_else(ia < ib, movement_a, movement_b),
    second = if_else(ia < ib, movement_b, movement_a),
    pair = paste(piece_display_label(first), piece_display_label(second), sep = "\u2013")
  )
pair_levels <- map_chr(combn(MOVEMENT_LEVELS, 2, simplify = FALSE), ~ paste(piece_display_label(.x), collapse = "\u2013"))
row_levels <- c(unname(fig3_timing_labels), "Note nPVI: crotchets", "Note nPVI: quavers", "Note nPVI: semiquavers")
fig3_df <- fig3_df %>%
  mutate(
    pair = factor(pair, levels = pair_levels),
    row = factor(row, levels = rev(row_levels))
  )
stopifnot(!any(is.na(fig3_df$pair)), !any(is.na(fig3_df$row)))
write_csv(fig3_df %>% select(row, pair, n, r_pearson), file.path(reader_dir_tables, "figure03_movement_consistency_values.csv"))

fig3 <- ggplot(fig3_df, aes(pair, row, fill = r_pearson)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.3f", r_pearson)), size = 3.2 + 1 / ggplot2::.pt, family = TIMES_FAMILY) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, limits = c(-1, 1)) +
  scale_y_discrete(drop = FALSE) +
  # Line between the beat-level rows and the note nPVI rows (three note rows).
  geom_hline(yintercept = 3.5, colour = "grey40") +
  labs(
    x = NULL,
    y = NULL,
    fill = "Pearson r",
    caption = "Organ-averaged values. Note nPVI is compared only within one written value. Blank cells: MI has no semiquavers."
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    axis.text = element_text(size = 9),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 9),
    legend.text = element_text(size = 9),
    panel.grid = element_blank(),
    plot.caption = element_text(hjust = 0, size = 9)
  )
save_figure(
  file.path(reader_dir_figs, "appendix_previous_figure03_movement_consistency.png"),
  fig3, width = 8.5, height = 4.4, dpi = 200, bg = "white",
  stamp_family = TIMES_FAMILY, stamp_size = 9
)

# ---------------------------------------------------------------------------
# Figure 5: two pairings by organist.
# (a) Prose speaking rate vs relative tempo, separate fits by native language.
# (b) Poetry syllable nPVI vs Mendelssohn crotchet note nPVI.
# Values are the main_points rows (same numbers as Figure 4).
# ---------------------------------------------------------------------------
fig5a_df <- main_points %>%
  filter(pair_id == "rate_tempo_z", sample == "Prose") %>%
  mutate(group = lang_group(native_language_group))
fig5b_df <- main_points %>%
  filter(pair_id == "npvi_note_mendelssohn_crotchet", sample == "Poetry") %>%
  mutate(group = lang_group(native_language_group))
stopifnot(nrow(fig5a_df) >= 25, nrow(fig5b_df) >= 25)

r_by_group <- function(d) {
  overall <- cor_pair(d$speech_value, d$performance_value)
  eng <- d %>% filter(group == "English-L1")
  non <- d %>% filter(group == "Other-L1")
  sprintf(
    "All: r = %.3f (n = %d). English-L1: r = %.3f (n = %d). Other-L1: r = %.3f (n = %d)",
    overall$r_pearson, overall$n,
    cor_pair(eng$speech_value, eng$performance_value)$r_pearson, nrow(eng),
    cor_pair(non$speech_value, non$performance_value)$r_pearson, nrow(non)
  )
}

# Non-English points: pale orange (EP) to the group orange (NP).
# The line stays one fit for all non-English speakers.
prof_oranges <- setNames(
  grDevices::colorRampPalette(c("#f3c4b0", unname(group_cols["Other-L1"])))(5),
  c("EP", "LP", "PP", "FP", "NP")
)
fig5a_shades <- c(group_cols["English-L1"], prof_oranges)
fig5a_plot_df <- fig5a_df %>%
  left_join(english_prof, by = "performer") %>%
  mutate(
    shade = if_else(group == "English-L1", "English-L1", english_level),
    shade = factor(shade, levels = names(fig5a_shades)),
    performer = display_name(performer)
  )
stopifnot(!anyNA(fig5a_plot_df$shade))
fig5b_plot_df <- fig5b_df %>% mutate(performer = display_name(performer))

fig5a <- ggplot(fig5a_plot_df, aes(speech_value, performance_value)) +
  geom_smooth(
    data = function(d) dplyr::filter(d, group == "English-L1"),
    method = "lm", se = FALSE, linewidth = 0.5, formula = y ~ x,
    colour = unname(group_cols["English-L1"]), show.legend = FALSE
  ) +
  geom_smooth(
    data = function(d) dplyr::filter(d, group == "Other-L1"),
    method = "lm", se = FALSE, linewidth = 0.5, formula = y ~ x,
    colour = unname(group_cols["Other-L1"]), show.legend = FALSE
  ) +
  geom_point(aes(colour = shade), size = 2) +
  label_layer() +
  scale_colour_manual(values = fig5a_shades, drop = FALSE) +
  labs(
    title = "(a) Prose speaking rate and relative tempo",
    subtitle = r_by_group(fig5a_df),
    x = "Prose speaking rate (syllables per minute)",
    y = "Relative tempo (mean z across movements)",
    colour = NULL,
    caption = "Non-English shade: self-rated English proficiency, EP (pale) to NP. One line for all non-English speakers."
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.title = element_text(size = 13),
    plot.subtitle = element_text(size = 9),
    plot.caption = element_text(hjust = 0, size = 9)
  ) +
  guides(colour = guide_legend(nrow = 1))

fig5b_r <- cor_pair(fig5b_df$speech_value, fig5b_df$performance_value)
fig5b <- ggplot(fig5b_plot_df, aes(speech_value, performance_value)) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.5, colour = "grey35", formula = y ~ x) +
  geom_point(aes(colour = group), size = 2) +
  label_layer() +
  scale_colour_manual(values = group_cols) +
  labs(
    title = "(b) Poetry syllable nPVI and Mendelssohn crotchet note nPVI",
    subtitle = sprintf("r = %.3f (n = %d)", fig5b_r$r_pearson, fig5b_r$n),
    x = "Poetry syllable nPVI",
    y = "Note nPVI, Mendelssohn crotchets (MI and MIV mean)",
    colour = NULL
  ) +
  theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
  theme(
    legend.position = "bottom",
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 9),
    plot.title = element_text(size = 13),
    plot.subtitle = element_text(size = 9)
  )

write_csv(
  bind_rows(
    fig5a_df %>%
      left_join(english_prof %>% select(performer, english_level), by = "performer") %>%
      mutate(panel = "a"),
    fig5b_df %>% mutate(panel = "b", english_level = NA_character_)
  ) %>%
    select(panel, pair_id, sample, performer, group, english_level, speech_value, performance_value),
  file.path(reader_dir_tables, "figure05_by_organist_values.csv")
)

if (requireNamespace("patchwork", quietly = TRUE)) {
  save_figure(
    file.path(reader_dir_figs, "appendix_previous_figure05_by_organist.png"),
    patchwork::wrap_plots(fig5a, fig5b, ncol = 2),
    width = 12, height = 5.6, dpi = 200, bg = "white",
    stamp_family = TIMES_FAMILY, stamp_size = 9
  )
} else {
  save_figure(file.path(reader_dir_figs, "appendix_previous_figure05a_rate_tempo_by_organist.png"), fig5a, width = 6, height = 5.6, dpi = 200, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
  save_figure(file.path(reader_dir_figs, "appendix_previous_figure05b_npvi_by_organist.png"), fig5b, width = 6, height = 5.6, dpi = 200, bg = "white", stamp_family = TIMES_FAMILY, stamp_size = 9)
}

# ===========================================================================
# Results figures 3 and 5-14, one claim each, numbered by first mention in the
# discussion. Figure 4 is saved above and keeps panels (a) and (b). Correlation
# figures share an x axis. Values plotted are written to reader_tables.
# ===========================================================================

aspect_r_limits <- c(-0.7, 1)
aspect_r_breaks <- c(-0.5, 0, 0.5, 1)
aspect_x_scale <- function(lab) {
  scale_x_continuous(
    limits = aspect_r_limits, breaks = aspect_r_breaks,
    oob = scales::squish, name = lab
  )
}
aspect_theme <- function() {
  theme_bw(base_size = 10.5, base_family = TIMES_FAMILY) +
    theme(
      legend.position = "bottom",
      strip.background = element_rect(fill = "grey95"),
      axis.text = element_text(size = 8.6),
      legend.text = element_text(size = 8.6),
      strip.text = element_text(size = 8.6),
      strip.text.y = element_text(angle = 0, hjust = 0),
      plot.title = element_text(size = 11, face = "bold"),
      plot.caption = element_text(hjust = 0, size = 8.5)
    )
}
sample_cols <- c(Prose = "#1b6ca8", Poetry = "#c4572a", "Non-English reading" = "#4d8b31")
level_shapes <- c("Organ-averaged" = 16, "Per organ" = 1)
move_cols <- c("Fantasia pair" = "#c4572a", "Other pairs" = "grey25")

# Within speech: rows of fig1_df for one measure.
speech_panel <- function(measure_label, title) {
  d <- fig1_df %>% filter(measure == measure_label) %>% droplevels()
  ggplot(d, aes(r_pearson, comparison, colour = speaker_set)) +
    geom_vline(xintercept = 0, colour = "grey70") +
    geom_linerange(aes(xmin = boot_ci_low, xmax = boot_ci_high), linewidth = 0.5) +
    geom_point(size = 2.2) +
    scale_colour_manual(values = c("All speakers" = "grey25", group_cols), name = NULL) +
    aspect_x_scale("Pearson r between readings") +
    labs(title = title, y = NULL) +
    aspect_theme()
}

# Within performance: movement pairs, averaged and per organ.
pair_label_df <- function(df) {
  df %>%
    mutate(
      ia = match(movement_a, MOVEMENT_LEVELS),
      ib = match(movement_b, MOVEMENT_LEVELS),
      first = if_else(ia < ib, movement_a, movement_b),
      second = if_else(ia < ib, movement_b, movement_a),
      pair = paste(piece_display_label(first), piece_display_label(second), sep = "–"),
      pair = factor(pair, levels = rev(pair_levels)),
      fantasia = if_else(first == "542a" | second == "542a", "Fantasia pair", "Other pairs"),
      level = recode(level, organ_averaged = "Organ-averaged", organ_slices = "Per organ")
    )
}
perf_rows <- function(measures) {
  perf_cor %>%
    filter(subset == "all", measure %in% names(measures)) %>%
    transmute(level, row = unname(measures[measure]), movement_a, movement_b, n, r_pearson) %>%
    pair_label_df()
}
perf_panel <- function(d, title, caption = NULL) {
  stopifnot(!anyNA(d$pair), !anyNA(d$row))
  # Averaged and per-organ markers sit just above and below each pair's line
  # (manual offset, so it does not depend on the ggplot2 dodge orientation).
  # Offset reduced from 0.15 to 0.07 (2026-10-29) so each pair's two markers
  # read as one row; a faint guide line marks each pair's row.
  d <- d %>% mutate(y = as.numeric(pair) + if_else(level == "Organ-averaged", 0.07, -0.07))
  ggplot(d, aes(r_pearson, y, colour = fantasia, shape = level)) +
    geom_hline(yintercept = seq_along(levels(d$pair)), colour = "grey92", linewidth = 0.3) +
    geom_vline(xintercept = 0, colour = "grey70") +
    geom_point(size = 2.1, stroke = 0.8) +
    scale_y_continuous(breaks = seq_along(levels(d$pair)), labels = levels(d$pair),
                       expand = expansion(add = 0.5)) +
    facet_grid(rows = vars(row)) +
    scale_colour_manual(values = move_cols, name = NULL) +
    scale_shape_manual(values = level_shapes, name = NULL) +
    aspect_x_scale("Pearson r between movements") +
    labs(title = title, y = NULL, caption = caption) +
    aspect_theme()
}

# Speech and performance. d needs: label, sample, r_pearson, boot_ci_low,
# boot_ci_high; optional leave_one_out_min_r / _max_r and r_partial; row = facet.
link_panel <- function(d, title, caption) {
  dodge <- position_dodge(width = 0.55)
  p <- ggplot(d, aes(r_pearson, label, colour = sample)) +
    geom_vline(xintercept = 0, colour = "grey70") +
    geom_linerange(aes(xmin = boot_ci_low, xmax = boot_ci_high), position = dodge, linewidth = 0.4)
  if ("leave_one_out_min_r" %in% names(d)) {
    p <- p + geom_linerange(
      aes(xmin = leave_one_out_min_r, xmax = leave_one_out_max_r),
      position = dodge, linewidth = 1.6, alpha = 0.6, na.rm = TRUE
    )
  }
  if ("r_partial" %in% names(d)) {
    p <- p + geom_point(aes(x = r_partial), position = dodge, shape = 5, size = 3.6,
                        stroke = 0.8, na.rm = TRUE, show.legend = FALSE)
  }
  if ("row" %in% names(d)) {
    p <- p + facet_grid(rows = vars(row), scales = "free_y", space = "free_y")
  }
  p +
    geom_point(aes(shape = sample), position = dodge, size = 2.2) +
    scale_colour_manual(values = sample_cols, name = "Speech sample") +
    scale_shape_manual(values = c(Prose = 16, Poetry = 17, "Non-English reading" = 15), name = "Speech sample") +
    aspect_x_scale("Pearson r, speech with performance measure") +
    labs(title = title, y = NULL, caption = caption) +
    aspect_theme()
}
link_caption <- paste(
  "Marker: r. Thin line: bootstrap 95% interval. Thick line: range when any one organist is left out.",
  "n = 29\u201330 unless stated.",
  sep = "\n"
)

# Times New Roman, one point larger than the previous sans themes.
# Figures 7, 11, 12, and the composite poetry figure were set first.
# aspect_theme() now uses the same sizes, so the other panels match.
# aspect panels start at base 9.5 (title 10, caption 7.5). Organist
# scatters start at base 10 (subtitle and caption 8). Point labels are
# ggplot sizes in millimetres, so one point is 1 / .pt.
TIMES_FAMILY <- "Times New Roman"
# Absolute sizes are the previous theme plus one point. A larger base_size
# alone leaves the relative sizes (axis text, legend, title) short of that.
times_aspect <- function() {
  theme_bw(base_size = 10.5, base_family = TIMES_FAMILY) +
    theme(
      legend.position = "bottom",
      strip.background = element_rect(fill = "grey95"),
      axis.text = element_text(size = 8.6),
      legend.text = element_text(size = 8.6),
      strip.text = element_text(size = 8.6),
      strip.text.y = element_text(angle = 0, hjust = 0),
      plot.title = element_text(size = 11, face = "bold"),
      plot.caption = element_text(hjust = 0, size = 8.5)
    )
}
times_scatter <- function(caption = FALSE) {
  th <- theme_bw(base_size = 11, base_family = TIMES_FAMILY) +
    theme(
      legend.position = "bottom",
      axis.text = element_text(size = 9),
      legend.text = element_text(size = 9),
      strip.text = element_text(size = 9),
      plot.title = element_text(size = 13),
      plot.subtitle = element_text(size = 9)
    )
  if (caption) {
    th <- th + theme(plot.caption = element_text(hjust = 0, size = 9))
  }
  th
}
enlarge_text_layers <- function(plot) {
  plot$layers <- lapply(plot$layers, function(layer) {
    if (!any(grepl("Text|Repel|Label", class(layer$geom)))) {
      return(layer)
    }
    cloned <- ggplot2::ggproto(NULL, layer)
    params <- layer$aes_params
    sz <- params$size
    if (is.null(sz)) sz <- 11 / ggplot2::.pt
    params$size <- sz + 1 / ggplot2::.pt
    params$family <- TIMES_FAMILY
    cloned$aes_params <- params
    cloned
  })
  plot
}
save_times_figure <- function(filename, plot, ...) {
  save_figure(
    filename, plot, ...,
    stamp_family = TIMES_FAMILY, stamp_size = 9
  )
}
# Names that sit between neighbouring points are placed by hand.
# nudge_* is the offset of the label centre from its point, in data units.
# force and force_pull stay at 0 so ggrepel keeps that place and still draws
# the segment, stopping short of the text and the point.
drop_text_layers <- function(plot) {
  plot$layers <- Filter(
    function(layer) !any(grepl("Text|Repel|Label", class(layer$geom))),
    plot$layers
  )
  plot
}
organist_name_layers <- function(manual) {
  label_size <- 2.6 + 1 / ggplot2::.pt
  list(
    ggrepel::geom_text_repel(
      data = function(d) {
        d %>%
          semi_join(manual, by = "performer") %>%
          arrange(match(performer, manual$performer))
      },
      aes(label = performer),
      size = label_size, family = TIMES_FAMILY,
      nudge_x = manual$nudge_x, nudge_y = manual$nudge_y,
      min.segment.length = 0, max.overlaps = Inf,
      box.padding = 0.12, point.padding = 0.3,
      force = 0, force_pull = 0, max.iter = 1,
      segment.colour = "grey40", segment.size = 0.3,
      seed = 1, show.legend = FALSE
    ),
    ggrepel::geom_text_repel(
      data = function(d) dplyr::filter(d, !performer %in% manual$performer),
      aes(label = performer),
      size = label_size, family = TIMES_FAMILY,
      min.segment.length = 0.25, max.overlaps = Inf,
      box.padding = 0.35, point.padding = 0.25,
      segment.colour = "grey40", segment.size = 0.25,
      seed = 1, show.legend = FALSE
    )
  )
}

# Speaker-group splits from main_points, with bootstrap intervals.
set.seed(20261027)
group_split <- function(ids) {
  main_points %>%
    filter(pair_id %in% ids) %>%
    mutate(group = lang_group(native_language_group)) %>%
    group_by(pair_id, sample, group) %>%
    group_modify(~ bind_cols(
      cor_pair(.x$speech_value, .x$performance_value),
      boot_r_ci(.x$speech_value, .x$performance_value)
    )) %>%
    ungroup()
}

if (requireNamespace("patchwork", quietly = TRUE)) {
  library(patchwork)
  perf_caption <- "Filled: organ-averaged (n = 29–30). Open: per organ (n = 57–59; not independent)."

  # Figure 3. Speaking rate between readings.
  fig03 <- speech_panel("Speaking rate", "Speaking rate between readings")
  save_times_figure(
    file.path(reader_dir_figs, "figure03_speaking_rate_between_readings.png"),
    fig03, width = 8, height = 4.4, dpi = 200, bg = "white"
  )
  write_csv(
    fig1_df %>%
      filter(measure == "Speaking rate") %>%
      transmute(label = as.character(comparison), r_pearson, boot_ci_low, boot_ci_high),
    file.path(reader_dir_tables, "figure03_speaking_rate_between_readings.csv")
  )

  # Figure 4. Speaking rate by reading and proficiency. Panels stay together.
  save_times_figure(
    file.path(reader_dir_figs, "figure04_speaking_rate_proficiency.png"),
    patchwork::wrap_plots(fig2a, fig2b, widths = c(1, 1.5)),
    width = 11, height = 5, dpi = 200, bg = "white"
  )

  # Figure 5. Mean tempo across movements.
  fig05_df <- perf_rows(c(mean_tempo = "Mean tempo"))
  fig05 <- perf_panel(fig05_df, "Mean tempo across movements", perf_caption)
  save_times_figure(
    file.path(reader_dir_figs, "figure05_mean_tempo_across_movements.png"),
    fig05, width = 7.5, height = 4.8, dpi = 200, bg = "white"
  )
  write_csv(
    fig05_df %>% transmute(label = paste(level, pair), r_pearson),
    file.path(reader_dir_tables, "figure05_mean_tempo_across_movements.csv")
  )

  # Figure 6. Speaking rate and relative tempo.
  f3c_split <- group_split("rate_tempo_z")
  # Non-English reading (other-L1 readers only): speaking rate against the
  # same four-movement relative tempo as the English rows.
  f3c_tempo_all4 <- main_points %>%
    filter(pair_id == "rate_tempo_z") %>%
    distinct(performer, performance_value)
  stopifnot(!anyDuplicated(f3c_tempo_all4$performer))
  f3c_ne_points <- speech_samples %>%
    filter(as.character(sample) == "L1", native_language_group != "English") %>%
    transmute(performer, speech_value = speaking_rate) %>%
    inner_join(f3c_tempo_all4, by = "performer") %>%
    filter(is.finite(speech_value), is.finite(performance_value))
  set.seed(20261028)
  f3c_ne <- bind_cols(
    cor_pair(f3c_ne_points$speech_value, f3c_ne_points$performance_value),
    boot_r_ci(f3c_ne_points$speech_value, f3c_ne_points$performance_value),
    loo_range(f3c_ne_points$speech_value, f3c_ne_points$performance_value)
  ) %>%
    mutate(sample = "Non-English reading", group = "Other-L1, non-English reading")
  # Check: same r and n as the Table C10 row (section3 correlations).
  chk_ne <- section3_correlations %>%
    filter(
      sample == "L1", speech_measure == "speaking_rate", level == "organ_averaged",
      movement_group == "all4", performance_measure == "mean_tempo_z"
    )
  stopifnot(nrow(chk_ne) == 1L, chk_ne$n == f3c_ne$n,
            isTRUE(all.equal(chk_ne$r_pearson, f3c_ne$r_pearson)))
  f3c_df <- bind_rows(
    main_summary %>% filter(pair_id == "rate_tempo_z") %>% mutate(group = "All organists"),
    f3c_split %>% mutate(leave_one_out_min_r = NA_real_, leave_one_out_max_r = NA_real_),
    f3c_ne
  ) %>%
    left_join(fig4_english %>% select(sample, eng_lo = leave_one_out_min_r, eng_hi = leave_one_out_max_r,
                                      eng_ci_lo = boot_ci_low, eng_ci_hi = boot_ci_high) %>%
                mutate(group = "English-L1"), by = c("sample", "group")) %>%
    mutate(
      leave_one_out_min_r = coalesce(leave_one_out_min_r, eng_lo),
      leave_one_out_max_r = coalesce(leave_one_out_max_r, eng_hi),
      # Native-English interval from the same table as the text (§5.3.2.2),
      # not a second bootstrap with a different seed.
      boot_ci_low = if_else(group == "English-L1", eng_ci_lo, boot_ci_low),
      boot_ci_high = if_else(group == "English-L1", eng_ci_hi, boot_ci_high),
      label = factor(
        recode(group,
          "All organists" = "All organists (n = 29)",
          "English-L1" = "English-L1 (n = 15)",
          "Other-L1" = "Other-L1 (n = 14)",
          "Other-L1, non-English reading" = "Other-L1, non-English reading (n = 14)"
        ),
        # Bottom row: the non-English reading, below the English readings.
        levels = rev(c(
          "All organists (n = 29)", "English-L1 (n = 15)", "Other-L1 (n = 14)",
          "Other-L1, non-English reading (n = 14)"
        ))
      ),
      sample = factor(sample, levels = c("Prose", "Poetry", "Non-English reading"))
    )
  # Checks: all-organist and native-English rows match the summary tables.
  chk_all <- f3c_df %>% filter(group == "All organists") %>% arrange(sample)
  stopifnot(isTRUE(all.equal(
    chk_all$r_pearson,
    main_summary %>% filter(pair_id == "rate_tempo_z") %>% arrange(factor(sample, levels = c("Prose", "Poetry"))) %>% pull(r_pearson)
  )))
  chk_eng <- f3c_df %>% filter(group == "English-L1") %>% arrange(sample)
  stopifnot(isTRUE(all.equal(
    chk_eng$r_pearson,
    fig4_english %>% arrange(factor(sample, levels = c("Prose", "Poetry"))) %>% pull(r_pearson)
  )))
  fig06 <- link_panel(
    f3c_df,
    "Speaking rate and relative tempo",
    paste(
      link_caption, "Speaking rate against relative tempo (mean z across movements).",
      "Bottom row: other-L1 readers' non-English reading; English-L1 readers have no non-English reading.",
      sep = "\n"
    )
  )
  save_times_figure(
    file.path(reader_dir_figs, "figure06_speaking_rate_relative_tempo.png"),
    fig06, width = 8, height = 5, dpi = 200, bg = "white"
  )
  write_csv(
    f3c_df %>% transmute(label = paste(sample, label), r_pearson, boot_ci_low, boot_ci_high, leave_one_out_min_r, leave_one_out_max_r),
    file.path(reader_dir_tables, "figure06_speaking_rate_relative_tempo.csv")
  )

  # Figure 7. Prose rate and relative tempo, one organist per point.
  # 22 and 27 fall on nearly the same point; 26 and 14
  # sit just beside them. Those four names are offset so each has its own line.
  fig07_name_nudge <- tribble(
    ~performer, ~nudge_x, ~nudge_y,
    "22",    -20,  -0.06,
    "27",   14,  -0.40,
    "26",  -16,   0.02,
    "14",   14,  -0.06
  )
  fig07 <- drop_text_layers(fig5a) +
    organist_name_layers(fig07_name_nudge) +
    labs(title = "Prose speaking rate and relative tempo") +
    times_scatter(caption = TRUE) +
    guides(colour = guide_legend(nrow = 1))
  save_times_figure(
    file.path(reader_dir_figs, "figure07_prose_rate_relative_tempo_by_organist.png"),
    fig07, width = 7.2, height = 5.8, dpi = 200, bg = "white"
  )

  # Figure 8. Syllable-duration CV between readings.
  fig08 <- speech_panel("Syllable-duration CV", "Syllable-duration CV between readings")
  save_times_figure(
    file.path(reader_dir_figs, "figure08_syllable_cv_between_readings.png"),
    fig08, width = 8, height = 4.4, dpi = 200, bg = "white"
  )
  write_csv(
    fig1_df %>%
      filter(measure == "Syllable-duration CV") %>%
      transmute(label = as.character(comparison), r_pearson, boot_ci_low, boot_ci_high),
    file.path(reader_dir_tables, "figure08_syllable_cv_between_readings.csv")
  )

  # Figure 9. IBI CV across movements.
  fig09_df <- perf_rows(c(cv_ibi_pct = "IBI CV"))
  fig09 <- perf_panel(fig09_df, "IBI CV across movements", perf_caption)
  save_times_figure(
    file.path(reader_dir_figs, "figure09_ibi_cv_across_movements.png"),
    fig09, width = 7.5, height = 4.8, dpi = 200, bg = "white"
  )
  write_csv(
    fig09_df %>% transmute(label = paste(level, pair), r_pearson),
    file.path(reader_dir_tables, "figure09_ibi_cv_across_movements.csv")
  )

  # Figure 10. Syllable-duration CV with IBI CV (beat level) and note-IOI CV
  # (note level, the like-for-like check; analyses/speech_music/_note_ioi_cv.R).
  # The nPVI-adjusted check is cross-aspect, so it is reported in the General
  # Discussion (speech_cv_npvi_overlap_check.csv), not in this figure.
  fig10_beat <- main_summary %>%
    filter(pair_id == "cv_cv") %>%
    transmute(
      sample, label = "IBI CV (all four)", r_pearson, boot_ci_low, boot_ci_high,
      leave_one_out_min_r, leave_one_out_max_r
    ) %>%
    mutate(row = "Beat level", r_partial = NA_real_)
  # The overlap check's unadjusted r must match the main summary.
  stopifnot(isTRUE(all.equal(
    cv_npvi_overlap %>% filter(check == "Syllable CV vs IBI CV") %>% arrange(sample) %>% pull(r_pearson),
    main_summary %>% filter(pair_id == "cv_cv") %>% arrange(sample) %>% pull(r_pearson)
  )))
  fig10_note_labels <- tribble(
    ~performance_measure, ~movement_group, ~note_value, ~label,
    "note_ioi_cv_pct", "all4", "all_values", "All written values (all four)",
    "note_ioi_cv_norm_pct", "all4", "all_values", "All values, per crotchet (all four)",
    "note_ioi_cv_pct", "bach", "semiquaver", "Bach semiquavers",
    "note_ioi_cv_pct", "mendelssohn", "quaver", "Mendelssohn quavers",
    "note_ioi_cv_pct", "mendelssohn", "crotchet", "Mendelssohn crotchets",
    "note_ioi_cv_pct", "fugue_miv", "quaver", "Fugue & MIV quavers"
  )
  fig10_note <- speech_note_cv %>%
    filter(sample %in% c("Prose", "Poetry"), target_type == "movement_group") %>%
    inner_join(fig10_note_labels, by = c("performance_measure", "movement_group", "note_value")) %>%
    transmute(
      sample, label, row = "Note level", r_pearson, boot_ci_low, boot_ci_high,
      leave_one_out_min_r, leave_one_out_max_r, r_partial = r_partial_pearson
    )
  fig10_levels <- c("IBI CV (all four)", fig10_note_labels$label)
  fig10_df <- bind_rows(fig10_beat, fig10_note) %>%
    mutate(
      label = factor(label, levels = rev(fig10_levels)),
      row = factor(row, levels = c("Beat level", "Note level")),
      sample = factor(sample, levels = c("Prose", "Poetry"))
    )
  stopifnot(nrow(fig10_df) == 14L, !anyNA(fig10_df$label))
  fig10 <- link_panel(
    fig10_df,
    "Syllable-duration CV with IBI CV and note-IOI CV",
    paste(
      link_caption,
      "Note level: CV of note IOIs. Open diamond: partial r holding the player's tempo over those notes constant.",
      "Per crotchet: each IOI divided by its written value before the CV is taken.",
      sep = "\n"
    )
  )
  save_times_figure(
    file.path(reader_dir_figs, "figure10_syllable_cv_ibi_cv.png"),
    fig10, width = 8, height = 6, dpi = 200, bg = "white"
  )
  write_csv(
    fig10_df %>% transmute(label = paste(sample, row, label), r_pearson, boot_ci_low, boot_ci_high, leave_one_out_min_r, leave_one_out_max_r, r_partial),
    file.path(reader_dir_tables, "figure10_syllable_cv_ibi_cv.csv")
  )

  # Figure 11. Syllable nPVI between readings.
  fig11 <- speech_panel("Syllable nPVI", "Syllable nPVI between readings") + times_aspect()
  save_times_figure(
    file.path(reader_dir_figs, "figure11_syllable_npvi_between_readings.png"),
    fig11, width = 8, height = 4.4, dpi = 200, bg = "white"
  )
  write_csv(
    fig1_df %>%
      filter(measure == "Syllable nPVI") %>%
      transmute(label = as.character(comparison), r_pearson, boot_ci_low, boot_ci_high),
    file.path(reader_dir_tables, "figure11_syllable_npvi_between_readings.csv")
  )

  # Figure 12. Note nPVI and beat nPVI across movements.
  fig12_df <- bind_rows(
    perf_rows(c(ibi_nPVI = "Beat nPVI")),
    nv_cor %>%
      filter(note_value %in% c("crotchet", "quaver", "semiquaver")) %>%
      transmute(level, row = paste0("Note nPVI:\n", note_value, "s"), movement_a, movement_b, n, r_pearson) %>%
      pair_label_df()
  ) %>%
    filter(is.finite(r_pearson)) %>%
    mutate(row = factor(row, levels = c("Note nPVI:\ncrotchets", "Note nPVI:\nquavers", "Note nPVI:\nsemiquavers", "Beat nPVI")))
  fig12 <- perf_panel(
    fig12_df,
    "Note nPVI and beat nPVI across movements",
    "Note nPVI compared within one written value; MI has no semiquavers. Filled: organ-averaged. Open: per organ (not independent)."
  ) + times_aspect()
  save_times_figure(
    file.path(reader_dir_figs, "figure12_note_beat_npvi_across_movements.png"),
    fig12, width = 8, height = 8.5, dpi = 200, bg = "white"
  )
  write_csv(
    fig12_df %>% transmute(label = paste(level, row, pair), r_pearson),
    file.path(reader_dir_tables, "figure12_note_beat_npvi_across_movements.csv")
  )

  # Figure 13. Syllable nPVI with note nPVI and beat nPVI.
  fig13_labels <- c(
    npvi_note_mendelssohn_crotchet = "Mendelssohn crotchets",
    npvi_note_fugue_miv_quaver = "Fugue & MIV quavers",
    npvi_note_mendelssohn_quaver = "Mendelssohn quavers",
    npvi_note_bach_semiquaver = "Bach semiquavers",
    npvi_beat = "Beat nPVI (all four)"
  )
  fig13_df <- main_summary %>%
    filter(pair_id %in% names(fig13_labels)) %>%
    left_join(fig4_partial, by = c("pair_id", "sample")) %>%
    mutate(
      label = factor(unname(fig13_labels[pair_id]), levels = rev(unname(fig13_labels))),
      row = if_else(pair_id == "npvi_beat", "Time-scale\ncheck", "Note nPVI"),
      row = factor(row, levels = c("Note nPVI", "Time-scale\ncheck")),
      sample = factor(sample, levels = c("Prose", "Poetry"))
    )
  stopifnot(nrow(fig13_df) == 10L, !anyNA(fig13_df$label))
  fig13 <- link_panel(
    fig13_df,
    "Syllable nPVI with note nPVI and beat nPVI",
    paste(link_caption, "Open diamond: partial r holding the mean IOI of those notes constant.", sep = "\n")
  )
  save_times_figure(
    file.path(reader_dir_figs, "figure13_syllable_npvi_note_npvi.png"),
    fig13, width = 8, height = 5.8, dpi = 200, bg = "white"
  )
  write_csv(
    fig13_df %>% transmute(label = paste(sample, label), r_pearson, boot_ci_low, boot_ci_high, leave_one_out_min_r, leave_one_out_max_r, r_partial),
    file.path(reader_dir_tables, "figure13_syllable_npvi_note_npvi.csv")
  )

  # Former Figure 14, kept for comparison: Mendelssohn crotchets (MI and MIV
  # mean), as drawn before 2026-10-30.
  fig14_former <- fig5b + labs(title = "Poetry syllable nPVI and Mendelssohn crotchet note nPVI")
  save_times_figure(
    file.path(reader_dir_figs, "figure14_poetry_npvi_mendelssohn_crotchets.png"),
    fig14_former, width = 7.2, height = 5.8, dpi = 200, bg = "white"
  )

  # Figure 14 (Results Figure 5). Poetry nPVI and MI crotchet note nPVI, one
  # organist per point. Uses MI alone (organ-averaged), matching the
  # single-movement Table 3, rather than the old MI and MIV mean.
  # Points coloured by language group, as in the other by-organist figures.
  mi_crotchet <- read_csv(
    output_path("npvi", "summaries", "note_value_npvi_by_performance.csv"),
    show_col_types = FALSE
  ) %>%
    filter(movement == "MI", note_value == "crotchet", is.finite(nPVI), n_pairs > 0) %>%
    group_by(performer) %>%
    summarise(performance_value = mean(nPVI), .groups = "drop")
  fig14_df <- fig5b_df %>%
    distinct(performer, group, speech_value) %>%
    inner_join(mi_crotchet, by = "performer")
  stopifnot(nrow(fig14_df) == 29)
  fig14_r <- cor_pair(fig14_df$speech_value, fig14_df$performance_value)
  fig14 <- ggplot(
    fig14_df %>% mutate(performer = display_name(performer)),
    aes(speech_value, performance_value)
  ) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5, colour = "grey35", formula = y ~ x) +
    geom_point(aes(colour = group), size = 2) +
    label_layer() +
    scale_colour_manual(values = group_cols) +
    labs(
      title = "Poetry syllable nPVI and MI crotchet note nPVI",
      subtitle = sprintf("r = %.3f (n = %d)", fig14_r$r_pearson, fig14_r$n),
      x = "Poetry syllable nPVI",
      y = "Note nPVI, MI crotchets",
      colour = NULL
    ) +
    times_scatter()
  save_times_figure(
    file.path(reader_dir_figs, "figure14_poetry_npvi_mi_crotchets.png"),
    fig14, width = 7.2, height = 5.8, dpi = 200, bg = "white"
  )
  write_csv(
    fig14_df %>% select(performer, group, poetry_npvi = speech_value, mi_crotchet_npvi = performance_value),
    file.path(reader_dir_tables, "figure14_poetry_npvi_mi_crotchets_values.csv")
  )

  # Figure 14, composite version: poetry nPVI against each player's average
  # standing in note nPVI across every movement x composed-duration
  # combination meeting the 12-pair rule (median >= 12 note pairs per
  # performance; the 12 combinations of Table 3). Each combination is
  # z-scored across players (organ-averaged first), because nPVI levels are
  # not comparable across composed durations; the z-scores are then averaged.
  # No combination is left out, including MIV semiquavers.
  nv_perf <- read_csv(
    output_path("npvi", "summaries", "note_value_npvi_by_performance.csv"),
    show_col_types = FALSE
  ) %>%
    filter(is.finite(nPVI), n_pairs > 0)
  composite_cells <- nv_perf %>%
    group_by(movement, note_value) %>%
    summarise(median_pairs = median(n_pairs), .groups = "drop") %>%
    filter(median_pairs >= 12)
  stopifnot(nrow(composite_cells) == 12)
  note_composite <- nv_perf %>%
    semi_join(composite_cells, by = c("movement", "note_value")) %>%
    group_by(performer, movement, note_value) %>%
    summarise(nPVI = mean(nPVI), .groups = "drop") %>%
    group_by(movement, note_value) %>%
    mutate(z = (nPVI - mean(nPVI)) / sd(nPVI)) %>%
    ungroup() %>%
    group_by(performer) %>%
    summarise(n_cells = n(), performance_value = mean(z), .groups = "drop") %>%
    filter(n_cells == 12)
  fig14c_df <- fig5b_df %>%
    distinct(performer, group, speech_value) %>%
    inner_join(note_composite, by = "performer")
  stopifnot(nrow(fig14c_df) == 29)
  fig14c_r <- cor_pair(fig14c_df$speech_value, fig14c_df$performance_value)
  fig14c <- ggplot(
    fig14c_df %>% mutate(performer = display_name(performer)),
    aes(speech_value, performance_value)
  ) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.5, colour = "grey35", formula = y ~ x) +
    geom_point(aes(colour = group), size = 2) +
    organist_name_layers(tribble(
      ~performer, ~nudge_x, ~nudge_y,
      "30",   -3.2,  0.32,
      "16",       -3.4, -0.22,
      "04",      0.6,  0.36,
      "18",      2.2, -0.30,
      "14",  -2.4, -0.20,
      "20",       2.2,  0.40,
      "11",      3.2,  0.18,
      "27",   0.4, -0.32,
      "03",      -3.0, -0.06,
      "09",    2.0, -0.48,
      "12",      -3.0,  0.20,
      "07",      3.0,  0.12,
      "24", -3.2,  0.08,
      "10",   -2.4,  0.24,
      "01",     -2.8,  0.20,
      "21",    0.2, -0.28,
      "23",       4.0, -0.12,
      "26",   1.8, -0.24,
      "28", 0.6,  0.36,
      "05",     3.2, -0.06
    )) +
    scale_colour_manual(values = group_cols) +
    labs(
      title = "Poetry syllable nPVI and note nPVI across all 12 combinations",
      subtitle = sprintf("r = %.3f (n = %d)", fig14c_r$r_pearson, fig14c_r$n),
      x = "Poetry syllable nPVI",
      y = "Relative note nPVI (mean z-score)",
      colour = NULL
    ) +
    times_scatter()
  save_times_figure(
    file.path(reader_dir_figs, "figure14_poetry_npvi_note_composite.png"),
    fig14c, width = 8.4, height = 6.4, dpi = 200, bg = "white"
  )
  write_csv(
    fig14c_df %>% select(performer, group, poetry_npvi = speech_value, note_npvi_mean_z = performance_value),
    file.path(reader_dir_tables, "figure14_poetry_npvi_note_composite_values.csv")
  )
} else {
  warning("patchwork not installed: results figures 3-14 not drawn.")
}
