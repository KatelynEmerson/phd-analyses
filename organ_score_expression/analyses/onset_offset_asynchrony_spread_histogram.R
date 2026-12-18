# Supplementary boxplots: onset vs offset spread as % of the performance-median
# crotchet. Same v1 chord-event sample as the asynchrony regressions (no outlier
# cut). Box = 25th–75th; whiskers = 10th and 90th (full sample, not truncated).
# Axis stops at 60% of a crotchet (offset 90th is 42.5%). No outlier dots.
# Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat",
  "pitch_score", "duration_beat", "score_gap_beat",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

v1_chord_spread <- function(
  recoded,
  spread_sec_col,
  n_pitches_col,
  beat_col,
  beat_on_col,
  beat_f_col
) {
  members <- recoded %>%
    filter(is.finite(.data[[spread_sec_col]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_pitches_col]]),
      spread_pct_crotchet = 100 * .data[[spread_sec_col]] / performance_sec_per_beat
    )
  recoded_beat <- recode_v1_predictors(members, beat_on_col, beat_f_col)
  recoded_beat$n_pitches <- members$n_pitches
  recoded_beat$spread_pct_crotchet <- members$spread_pct_crotchet
  highest_pitch_per_event(recoded_beat, beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role() %>%
    transmute(spread_pct_crotchet)
}

message("Reading interpretation note features (asynchrony spread boxplots)…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)
recoded <- recode_v1_predictors(raw)

onset <- v1_chord_spread(
  recoded,
  "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
  "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
) %>%
  mutate(technique = "Onset asynchrony")
offset <- v1_chord_spread(
  recoded,
  "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
  "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
) %>%
  mutate(technique = "Offset asynchrony")

td <- bind_rows(onset, offset) %>%
  mutate(
    technique = factor(
      technique,
      levels = c("Onset asynchrony", "Offset asynchrony")
    )
  )

summarise_family <- function(d, lab) {
  x <- d$spread_pct_crotchet
  tibble(
    technique = lab,
    n = length(x),
    p10_pct = unname(quantile(x, 0.10)),
    p25_pct = unname(quantile(x, 0.25)),
    median_pct = median(x),
    p75_pct = unname(quantile(x, 0.75)),
    p90_pct = unname(quantile(x, 0.90)),
    p95_pct = unname(quantile(x, 0.95)),
    p99_pct = unname(quantile(x, 0.99)),
    pct_gt_20 = 100 * mean(x > 20),
    n_gt_100 = sum(x > 100),
    pct_gt_100 = 100 * mean(x > 100)
  )
}

summ <- bind_rows(
  summarise_family(onset, "Onset asynchrony"),
  summarise_family(offset, "Offset asynchrony")
)
write_csv(
  summ,
  output_summary("analyses", "onset_offset_asynchrony_spread_pct_quantiles.csv")
)

subtitle <- "Box 25th to 75th; whiskers 10th and 90th."

pal <- playing_technique_colours[c("Onset asynchrony", "Offset asynchrony")]
boxes <- summ %>%
  mutate(
    technique = factor(
      technique,
      levels = c("Onset asynchrony", "Offset asynchrony")
    )
  )

p <- ggplot(boxes, aes(x = technique)) +
  geom_boxplot(
    aes(
      ymin = p10_pct,
      lower = p25_pct,
      middle = median_pct,
      upper = p75_pct,
      ymax = p90_pct,
      fill = technique
    ),
    stat = "identity",
    width = 0.55,
    colour = "grey20",
    linewidth = 0.4,
    outlier.shape = NA
  ) +
  scale_fill_manual(values = pal, guide = "none") +
  scale_y_continuous(
    limits = c(0, 60),
    breaks = seq(0, 60, 10),
    expand = c(0, 0)
  ) +
  labs(
    title = "Onset and offset asynchrony spread",
    subtitle = subtitle,
    x = NULL,
    y = "Spread (% of performance-median crotchet)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.ticks.x = element_blank()
  )

fig_path <- output_fig("analyses", "onset_offset_asynchrony_spread_pct_boxplot.png")
ggsave_fig(fig_path, p, width = 5.6, height = 4.8, dpi = 150)
message(fig_path)
message(output_summary("analyses", "onset_offset_asynchrony_spread_pct_quantiles.csv"))
print(summ)
