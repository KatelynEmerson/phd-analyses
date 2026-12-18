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
# Through-piece pacing: fugue-style beat-level IBI maps from notes.csv,
# plus articulation and asynchrony from the parquet, OLS residuals,
# coupling, and IBI curve PCA.
#
# Tempo maps read notes.csv from organ_score_expression (not copied).
# Run from the repo root:
#   Rscript analyses/performer_pacing.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("tools/playing_technique_colours.R")
source("tools/performer_demographics.R")
source("analyses/_performer_ols.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/_pacing.R")
source("analyses/_beat_articulation.R")

assert_pins()

pieces <- PIECES
demo_lang <- load_performer_demographics() %>%
  distinct(performer, native_language_group)

message("Reading notes.csv for IBI maps…")
notes_raw <- read_csv(
  notes_csv_path(),
  col_select = c(
    "performance", "performer", "organ", "piece", "take",
    "onset_beat", "onset_sec", "duration_beat", "duration_sec"
  ),
  show_col_types = FALSE
)
beat_tempo <- beat_tempo_from_notes(notes_raw)
ibi_all <- ibi_from_beat_tempo(beat_tempo)
n_high <- ibi_all %>%
  left_join(
    tibble(
      movement = names(TEMPO_MAP_SPECS),
      y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
    ),
    by = "movement"
  ) %>%
  mutate(
    above_ceiling = y > y_max,
    under_floor = duration_seconds < MIN_RETAINED_IBI_SEC
  ) %>%
  filter(
    is_one_beat_span(duration_beats),
    is.finite(y), y > 0,
    above_ceiling | under_floor
  )
write_csv(n_high, output_path("performer_pacing", "summaries", "performer_pacing_ibi_clipped_high_bpm.csv"))
message("Clipped ", nrow(n_high), " IBI points above the y-limit or shorter than ", MIN_RETAINED_IBI_SEC, " s.")

ibi <- ibi_for_summaries(ibi_all)
max_beats <- ibi_all %>%
  group_by(movement) %>%
  summarise(max_beat = max(event_beat, na.rm = TRUE), .groups = "drop")
ibi <- add_piece_progress(ibi, max_beats)
elig_ibi <- eligible_ibi_slices(ibi)
write_csv(elig_ibi, output_path("performer_pacing", "summaries", "performer_pacing_ibi_eligibility.csv"))
ibi <- ibi %>%
  semi_join(
    elig_ibi %>% filter(eligible) %>% select(performance),
    by = "performance"
  )

message("Writing beat-level tempo maps (one organ per figure)…")
ibi_plot <- ibi_all %>%
  filter(is_one_beat_span(duration_beats)) %>%
  left_join(demo_lang, by = "performer")
for (piece in pieces) {
  spec <- TEMPO_MAP_SPECS[[piece]]
  for (org in c("E", "Q")) {
    d <- ibi_plot %>% filter(movement == piece, organ == org)
    if (nrow(d) == 0) {
      next
    }
    p <- plot_notes_ibi_map(d, piece, org, spec$y_max, spec$x_max)
    save_figure(
      output_path(
        "performer_pacing",
        "figures",
        "tempo_maps",
        paste0("performer_pacing_", piece, "_ibi_", org, "_take1.png")
      ),
      p,
      width = 30,
      height = 20,
      dpi = 120,
      bg = "white"
    )
  }
}

message("Writing dotted piece-mean IBI overlay (all pieces)…")
ibi_y_max <- tibble(
  movement = names(TEMPO_MAP_SPECS),
  y_max = vapply(TEMPO_MAP_SPECS, `[[`, numeric(1), "y_max")
)
ibi_piece_mean <- ibi_for_summaries(ibi_all) %>%
  left_join(ibi_y_max, by = "movement") %>%
  group_by(movement, organ, bar_position) %>%
  summarise(y = mean(y), .groups = "drop") %>%
  mutate(
    organ = factor(organ, levels = c("E", "Q"), labels = c("Emmanuel", "Queens'"))
  )
piece_mean_plot <- ggplot(
  ibi_piece_mean,
  aes(bar_position, y, colour = movement)
) +
  geom_line(linetype = "dotted", linewidth = 0.7) +
  scale_colour_manual(values = piece_id_colours) +
  facet_wrap(~organ, ncol = 1) +
  labs(
    title = "Beat-level IBI means by piece (take 1)",
    subtitle = "Dotted: unweighted mean of players within piece × organ. notes.csv whole-beat construction.",
    x = "Bar position",
    y = "Tempo (BPM)",
    colour = "Piece"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
save_figure(
  output_path("performer_pacing", "figures", "tempo_maps", "performer_pacing_ibi_piece_means.png"),
  piece_mean_plot,
  width = 11,
  height = 8,
  dpi = 150,
  bg = "white"
)

message("Beat-join articulation maps…")
beat_art <- beat_join_articulation_from_notes(notes_raw)
write_csv(
  beat_art %>% count(movement, organ, performer, performance, name = "n"),
  output_path("performer_pacing", "summaries", "performer_pacing_beat_articulation_n.csv")
)
for (piece in pieces) {
  spec <- TEMPO_MAP_SPECS[[piece]]
  for (org in c("E", "Q")) {
    d <- beat_art %>% filter(movement == piece, organ == org)
    if (nrow(d) == 0) {
      next
    }
    n_perf <- n_distinct(d$performer)
    p <- plot_before_beat_articulation_map(d, piece, org, spec$x_max)
    save_figure(
      output_path(
        "performer_pacing",
        "figures",
        "articulation_maps",
        paste0("performer_pacing_", piece, "_articulation_before_beat_", org, "_take1.png")
      ),
      p,
      width = 20,
      height = max(8, 1.1 * n_perf),
      dpi = 120,
      bg = "white"
    )
  }
}

message("Writing dotted piece-mean articulation overlay (all pieces)…")
art_piece_mean <- beat_art %>%
  filter(is.finite(y)) %>%
  group_by(movement, organ, bar_position) %>%
  summarise(y = mean(y), .groups = "drop") %>%
  mutate(
    organ = factor(organ, levels = c("E", "Q"), labels = c("Emmanuel", "Queens'"))
  )
art_mean_plot <- ggplot(
  art_piece_mean,
  aes(bar_position, y, colour = movement)
) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.4) +
  geom_line(linetype = "dotted", linewidth = 0.7) +
  scale_colour_manual(values = piece_id_colours) +
  facet_wrap(~organ, ncol = 1) +
  labs(
    title = "Beat-join articulation means by piece (take 1)",
    subtitle = "Dotted: unweighted mean of players within piece × organ. notes.csv beat-join construction.",
    x = "Bar position",
    y = "Gap / overlap at end of beat (% of labelled IBI)",
    colour = "Piece"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")
save_figure(
  output_path(
    "performer_pacing", "figures", "articulation_maps",
    "performer_pacing_articulation_piece_means.png"
  ),
  art_mean_plot,
  width = 11,
  height = 8,
  dpi = 150,
  bg = "white"
)

message("Reading parquet for asynchrony and OLS residuals…")
raw_all <- read_score_note_table(pacing_read_columns()) %>%
  filter(movement %in% pieces)
art <- add_piece_progress(beat_art, max_beats)
off <- add_piece_progress(offset_pacing_rows(raw_all), max_beats)
ons <- add_piece_progress(onset_pacing_rows(raw_all), max_beats)
series <- bind_rows(ibi, art, off, ons)
write_csv(
  series %>% count(family, movement, performer, organ, performance, name = "n"),
  output_path("performer_pacing", "summaries", "performer_pacing_series_n.csv")
)

message("Curve summaries…")
curves <- pacing_curve_summaries(series)
write_csv(curves, output_path("performer_pacing", "summaries", "performer_pacing_curve_summaries.csv"))

map_families <- c("offset_asynchrony", "onset_asynchrony")
for (piece in pieces) {
  for (fam in map_families) {
    d <- series %>% filter(movement == piece, family == fam)
    if (nrow(d) == 0) {
      next
    }
    if (!identical(fam, "ibi")) {
      d <- progress_bin_means(d)
    }
    m <- piece_mean_curve(d)
    n_perf <- n_distinct(d$performer)
    p <- plot_pacing_map(d, m, fam, piece)
    save_figure(
      output_path(
        "performer_pacing", "figures", "asynchrony_maps",
        paste0("performer_pacing_", piece, "_", fam, "_map.png")
      ),
      p,
      width = 14,
      height = max(8, 2.1 * ceiling(n_perf / 5)),
      dpi = 120,
      bg = "white"
    )
  }
}

end_df <- curves %>%
  filter(family == "ibi", is.finite(end_minus_start)) %>%
  mutate(
    performer = fct_reorder(performer, end_minus_start, .fun = median)
  )
end_plot <- ggplot(end_df, aes(end_minus_start, performer, colour = organ, shape = organ)) +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_point(alpha = 0.9, size = 2) +
  scale_colour_organ() +
  scale_shape_organ() +
  facet_wrap(~movement, nrow = 1) +
  labs(
    title = "IBI end minus start (last 10% − first 10% of score time)",
    subtitle = "Negative: slower at the close. Beat-level IBI from notes.csv, y-clipped to the map range.",
    x = "Δ BPM",
    y = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom")
save_figure(
  output_path("performer_pacing", "figures", "tempo_maps", "performer_pacing_ibi_end_minus_start.png"),
  end_plot,
  width = 11,
  height = 7.5,
  dpi = 150,
  bg = "white"
)

message("Coupling (piece-level z)…")
binned <- progress_bin_means(series)
write_csv(binned, output_path("performer_pacing", "summaries", "performer_pacing_bin_means.csv"))
binned_z <- progress_bin_means(piece_z(series) %>% mutate(y = y_z))

couple_fams <- c("ibi", "articulation", "offset_asynchrony")
couple <- binned_z %>%
  filter(family %in% couple_fams) %>%
  mutate(
    family_lab = factor(
      pacing_family_lab(family),
      levels = c("Tempo (IBI)", "Articulation", "Offset asynchrony")
    )
  )
couple_cols <- c(
  "Tempo (IBI)" = unname(playing_technique_colours[["IBI"]]),
  "Articulation" = unname(playing_technique_colours[["Articulation"]]),
  "Offset asynchrony" = unname(playing_technique_colours[["Offset asynchrony"]])
)
for (piece in pieces) {
  d <- couple %>% filter(movement == piece)
  if (nrow(d) == 0) {
    next
  }
  n_perf <- n_distinct(d$performer)
  p <- ggplot(d, aes(bin_mid, y, colour = family_lab, group = interaction(performance, family))) +
    geom_hline(yintercept = 0, colour = "grey80") +
    geom_line(linewidth = 0.45, alpha = 0.9) +
    scale_colour_manual(values = couple_cols) +
    facet_wrap(~performer, ncol = 5) +
    labs(
      title = paste(piece, "pacing coupling (piece z)"),
      subtitle = paste(
        "Window means, z-scored once per piece (not within player).",
        "IBI BPM, articulation % IOI, offset spread % crotchet."
      ),
      x = "Score progress",
      y = "Piece z",
      colour = NULL
    ) +
    theme_bw(base_size = 10) +
    theme(
      strip.background = element_rect(fill = "grey95"),
      legend.position = "bottom",
      axis.text = element_text(size = 7)
    )
  save_figure(
    output_path("performer_pacing", "figures", "coupling", paste0("performer_pacing_", piece, "_coupling.png")),
    p,
    width = 14,
    height = max(8, 2.1 * ceiling(n_perf / 5)),
    dpi = 120,
    bg = "white"
  )
}

couple_cor <- couple %>%
  select(movement, performer, organ, performance, family, bin, y) %>%
  pivot_wider(names_from = family, values_from = y) %>%
  group_by(movement, performer, organ, performance) %>%
  summarise(
    n_bins = sum(
      is.finite(ibi) & is.finite(articulation) & is.finite(offset_asynchrony)
    ),
    r_ibi_articulation = stats::cor(
      ibi, articulation, use = "pairwise.complete.obs"
    ),
    r_ibi_offset = stats::cor(
      ibi, offset_asynchrony, use = "pairwise.complete.obs"
    ),
    r_articulation_offset = stats::cor(
      articulation, offset_asynchrony, use = "pairwise.complete.obs"
    ),
    .groups = "drop"
  ) %>%
  mutate(
    r_ibi_articulation = if_else(n_bins < 5L, NA_real_, r_ibi_articulation),
    r_ibi_offset = if_else(n_bins < 5L, NA_real_, r_ibi_offset),
    r_articulation_offset = if_else(n_bins < 5L, NA_real_, r_articulation_offset)
  )
write_csv(couple_cor, output_path("performer_pacing", "summaries", "performer_pacing_coupling_cor.csv"))

message("IBI curve PCA…")
pca_scores <- list()
pca_loadings <- list()
pca_var <- list()
for (piece in pieces) {
  part <- ibi_shape_pca(ibi %>% filter(movement == piece))
  if (is.null(part) || is.null(part$scores)) {
    next
  }
  pca_scores[[piece]] <- part$scores
  pca_loadings[[piece]] <- part$loadings
  pca_var[[piece]] <- part$variance
}
pca_scores_df <- if (length(pca_scores)) bind_rows(pca_scores) else tibble()
pca_loadings_df <- if (length(pca_loadings)) bind_rows(pca_loadings) else tibble()
pca_var_df <- if (length(pca_var)) bind_rows(pca_var) else tibble()
if (nrow(pca_scores_df) > 0) {
  write_csv(pca_scores_df, output_path("performer_pacing", "summaries", "performer_pacing_ibi_pca_scores.csv"))
}
if (nrow(pca_loadings_df) > 0) {
  write_csv(pca_loadings_df, output_path("performer_pacing", "summaries", "performer_pacing_ibi_pca_loadings.csv"))
}
if (nrow(pca_var_df) > 0) {
  write_csv(pca_var_df, output_path("performer_pacing", "summaries", "performer_pacing_ibi_pca_variance.csv"))
}

if (nrow(pca_loadings_df) > 0) {
  load_long <- pca_loadings_df %>%
    pivot_longer(starts_with("PC"), names_to = "PC", values_to = "loading") %>%
    left_join(pca_var_df, by = c("movement", "PC"))
  load_plot <- ggplot(load_long, aes(bar_position, loading, colour = PC)) +
    geom_hline(yintercept = 0, colour = "grey80") +
    geom_line(linewidth = 0.6) +
    facet_wrap(~movement, scales = "free_x") +
    labs(
      title = "IBI shape PCA loadings",
      subtitle = "Each curve mean-centred before PCA. PC1–3; x is bar position.",
      x = "Bar position",
      y = "Loading"
    ) +
    theme_bw(base_size = 10) +
    theme(legend.position = "bottom")
  save_figure(
    output_path("performer_pacing", "figures", "pca", "performer_pacing_ibi_pca_loadings.png"),
    load_plot,
    width = 10,
    height = 6.5,
    dpi = 150,
    bg = "white"
  )
}
if (nrow(pca_scores_df) > 0 && all(c("PC1", "PC2") %in% names(pca_scores_df))) {
  score_plot <- ggplot(pca_scores_df, aes(PC1, PC2, colour = organ, shape = organ, label = performer)) +
    geom_hline(yintercept = 0, colour = "grey85") +
    geom_vline(xintercept = 0, colour = "grey85") +
    geom_text(size = 2.4, alpha = 0.9, show.legend = FALSE) +
    scale_colour_organ() +
    scale_shape_organ() +
    facet_wrap(~movement) +
    labs(
      title = "IBI shape PCA scores",
      subtitle = "Mean-centred beat-span BPM curves. Labels: performer.",
      x = "PC1",
      y = "PC2"
    ) +
    theme_bw(base_size = 10) +
    theme(legend.position = "bottom")
  save_figure(
    output_path("performer_pacing", "figures", "pca", "performer_pacing_ibi_pca_scores.png"),
    score_plot,
    width = 10,
    height = 8,
    dpi = 150,
    bg = "white"
  )
}

message("OLS residuals vs score time…")
residual_families <- c("ioi", "articulation", "offset_asynchrony")
resid_rows <- bind_rows(lapply(pieces, function(piece) {
  piece_raw <- raw_all %>% filter(movement == piece)
  bind_rows(lapply(residual_families, function(fam) {
    message(piece, " ", fam, " residuals…")
    ols_residual_rows(piece_raw, piece, fam)
  }))
}))
resid_rows <- add_piece_progress(resid_rows, max_beats)
resid_sum <- pacing_curve_summaries(resid_rows)
write_csv(resid_sum, output_path("performer_pacing", "summaries", "performer_pacing_ols_residual_summaries.csv"))

for (piece in pieces) {
  for (fam in residual_families) {
    d <- resid_rows %>% filter(movement == piece, family == fam)
    if (nrow(d) == 0) {
      next
    }
    n_perf <- n_distinct(d$performer)
    p <- ggplot(
      progress_bin_means(d),
      aes(bar_position, y, group = performance, colour = organ)
    ) +
      geom_hline(yintercept = 0, colour = "grey80") +
      geom_line(linewidth = 0.45, alpha = 0.9) +
      scale_colour_organ() +
      facet_wrap(~performer, ncol = 5) +
      labs(
        title = paste(piece, pacing_family_lab(fam), "after v1 OLS"),
        subtitle = "Player-model residuals, 20 score-progress bins. Flat: local score features already captured the pace.",
        x = "Bar position",
        y = "Residual"
      ) +
      theme_bw(base_size = 10) +
      theme(
        strip.background = element_rect(fill = "grey95"),
        legend.position = "bottom",
        axis.text = element_text(size = 7)
      )
    save_figure(
      output_path(
        "performer_pacing", "figures", "residuals",
        paste0("performer_pacing_", piece, "_", fam, "_ols_residual.png")
      ),
      p,
      width = 14,
      height = max(8, 2.1 * ceiling(n_perf / 5)),
      dpi = 120,
      bg = "white"
    )
  }
}

message(
  "IBI slices: ", nrow(elig_ibi),
  "; curve rows: ", nrow(curves),
  "; residual rows: ", nrow(resid_rows)
)
message("Done.")
