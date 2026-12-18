# Pedal vs manuals (and vs soprano) signed onset/offset lag.
# Companion to v1 chord-spread asynchrony: does not change that DV or formula.
# Pedal is already a member of *_asynchrony_spread_sec whenever it shares the
# score onset or offset; v1 forests still collapse to the highest pitch, so
# Pedal never becomes the modelled row. This script keeps the pairwise lag.
# Sign: positive = pedal later than the reference (behind); ms and % of the
# performance-median crotchet. Shared score beat only (same grain as chords).
# Do not put this lag on the v1 spread models: the pedal time is already in
# that min–max. Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance",
  "onset_beat", "offset_beat", "onset_sec", "offset_sec", "release_observed",
  "pitch_score", "is_pedal", "score_voice",
  "onset_asynchrony_spread_sec", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat"
)

# Exclusive Pedal labels. Semicolon shares (Pedal;Bass) stay out of both sides.
is_pedal_stream <- function(voice, organ, is_pedal) {
  v <- as.character(voice)
  labelled <- !is.na(v) & v == "Pedal"
  q_track <- !is.na(organ) & organ == "Q" & is_pedal %in% TRUE &
    (is.na(v) | !grepl(";", v, fixed = TRUE))
  labelled | q_track
}

event_mean <- function(df, beat_col, time_col, time_out) {
  df %>%
    filter(is.finite(.data[[time_col]])) %>%
    group_by(performance, .data[[beat_col]]) %>%
    summarise(
      !!time_out := mean(.data[[time_col]]),
      n_pitches = n_distinct(pitch_score),
      .groups = "drop"
    )
}

pair_lags <- function(pedal, manuals, soprano, beat_col, pedal_t, man_t, sop_t) {
  pedal %>%
    inner_join(manuals, by = c("performance", beat_col), suffix = c("_pedal", "_man")) %>%
    left_join(soprano, by = c("performance", beat_col)) %>%
    transmute(
      performance,
      event_beat = .data[[beat_col]],
      lag_vs_manuals_sec = .data[[pedal_t]] - .data[[man_t]],
      lag_vs_soprano_sec = .data[[pedal_t]] - .data[[sop_t]],
      n_pedal_pitches = n_pitches_pedal,
      n_manual_pitches = n_pitches_man
    )
}

lag_summary <- function(d, lag_col, reference) {
  x <- d[[lag_col]]
  ok <- is.finite(x)
  x <- x[ok]
  tibble(
    reference = reference,
    n = length(x),
    median_ms = 1000 * median(x),
    mean_ms = 1000 * mean(x),
    p10_ms = 1000 * unname(quantile(x, 0.10)),
    p90_ms = 1000 * unname(quantile(x, 0.90)),
    pct_pedal_earlier_5ms = 100 * mean(x < -0.005),
    pct_near_5ms = 100 * mean(abs(x) <= 0.005),
    pct_pedal_later_5ms = 100 * mean(x > 0.005)
  )
}

message("Reading interpretation note features (pedal–manual asynchrony)…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES) %>%
  mutate(
    # Release not observed (2026-11-16): no offset for these notes.
    offset_sec = if_else(release_observed %in% TRUE, offset_sec, NA_real_),
    pedal_row = is_pedal_stream(score_voice, organ, is_pedal),
    sop_row = as.character(score_voice) == "Soprano"
  )

perf_meta <- raw %>%
  distinct(performance, performer, movement, organ, performance_sec_per_beat)

pedal <- raw %>% filter(pedal_row)
manuals <- raw %>% filter(!pedal_row)
soprano <- raw %>% filter(sop_row)

coverage <- pedal %>%
  group_by(movement, organ) %>%
  summarise(
    n_pedal_notes = n(),
    pct_in_onset_chord = 100 * mean(is.finite(onset_asynchrony_spread_sec)),
    pct_in_offset_chord = 100 * mean(is.finite(offset_asynchrony_spread_sec)),
    .groups = "drop"
  )
write_csv(
  coverage,
  output_summary("analyses", "pedal_manual_asynchrony_chord_membership.csv")
)

onset_pairs <- pair_lags(
  event_mean(pedal, "onset_beat", "onset_sec", "pedal_t"),
  event_mean(manuals, "onset_beat", "onset_sec", "man_t"),
  event_mean(soprano, "onset_beat", "onset_sec", "sop_t"),
  "onset_beat", "pedal_t", "man_t", "sop_t"
) %>%
  mutate(family = "onset") %>%
  left_join(perf_meta, by = "performance")

offset_pairs <- pair_lags(
  event_mean(pedal, "offset_beat", "offset_sec", "pedal_t"),
  event_mean(manuals, "offset_beat", "offset_sec", "man_t"),
  event_mean(soprano, "offset_beat", "offset_sec", "sop_t"),
  "offset_beat", "pedal_t", "man_t", "sop_t"
) %>%
  mutate(family = "offset") %>%
  left_join(perf_meta, by = "performance")

pairs <- bind_rows(onset_pairs, offset_pairs) %>%
  mutate(
    family = factor(family, levels = c("onset", "offset")),
    lag_vs_manuals_ms = 1000 * lag_vs_manuals_sec,
    lag_vs_soprano_ms = 1000 * lag_vs_soprano_sec,
    lag_vs_manuals_pct = 100 * lag_vs_manuals_sec / performance_sec_per_beat,
    lag_vs_soprano_pct = 100 * lag_vs_soprano_sec / performance_sec_per_beat
  )

by_piece <- bind_rows(
  pairs %>%
    group_by(family, movement) %>%
    group_modify(~ lag_summary(.x, "lag_vs_manuals_sec", "manuals")),
  pairs %>%
    filter(is.finite(lag_vs_soprano_sec)) %>%
    group_by(family, movement) %>%
    group_modify(~ lag_summary(.x, "lag_vs_soprano_sec", "soprano"))
) %>%
  ungroup()
write_csv(
  by_piece,
  output_summary("analyses", "pedal_manual_asynchrony_lags_by_piece.csv")
)

pooled <- bind_rows(
  pairs %>%
    group_by(family) %>%
    group_modify(~ lag_summary(.x, "lag_vs_manuals_sec", "manuals")),
  pairs %>%
    filter(is.finite(lag_vs_soprano_sec)) %>%
    group_by(family) %>%
    group_modify(~ lag_summary(.x, "lag_vs_soprano_sec", "soprano"))
) %>%
  ungroup()
write_csv(
  pooled,
  output_summary("analyses", "pedal_manual_asynchrony_lags_pooled.csv")
)

pal <- piece_id_colours
long <- bind_rows(
  pairs %>%
    transmute(family, movement, reference = "manuals", lag_ms = lag_vs_manuals_ms),
  pairs %>%
    filter(is.finite(lag_vs_soprano_ms)) %>%
    transmute(family, movement, reference = "soprano", lag_ms = lag_vs_soprano_ms)
) %>%
  mutate(
    family = recode(family, onset = "Onset", offset = "Offset"),
    reference = recode(
      reference,
      manuals = "Pedal vs manuals",
      soprano = "Pedal vs soprano"
    )
  )

q_box <- long %>%
  group_by(family, movement, reference) %>%
  summarise(
    p10 = unname(quantile(lag_ms, 0.10, na.rm = TRUE)),
    p25 = unname(quantile(lag_ms, 0.25, na.rm = TRUE)),
    median = median(lag_ms, na.rm = TRUE),
    p75 = unname(quantile(lag_ms, 0.75, na.rm = TRUE)),
    p90 = unname(quantile(lag_ms, 0.90, na.rm = TRUE)),
    .groups = "drop"
  )

p <- ggplot(q_box, aes(x = movement, fill = movement)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_boxplot(
    aes(ymin = p10, lower = p25, middle = median, upper = p75, ymax = p90),
    stat = "identity",
    width = 0.55,
    colour = "grey20",
    linewidth = 0.35,
    outlier.shape = NA
  ) +
  scale_fill_manual(values = pal, guide = "none") +
  facet_grid(family ~ reference) +
  labs(
    title = "Pedal vs manuals signed asynchrony",
    subtitle = "Shared score onset or offset. Positive = pedal later. Box 25th–75th; whiskers 10th and 90th.",
    x = NULL,
    y = "Pedal − reference (ms)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 9),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.ticks.x = element_blank()
  )

fig_path <- output_fig("analyses", "pedal_manual_asynchrony_lags_by_piece.png")
ggsave_fig(fig_path, p, width = 8.2, height = 6.2, dpi = 150)
message(fig_path)
print(by_piece)
