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
# Step 1 (Chapter 6 outline v3, section 6): mean tempo, Emmanuel (E) vs Queens' (Q).
#
# Written 13 Nov 2026 for Chapter 6 ("one player, two organs"). Run from the
# mixed_methods_analyses project root:
#
#   Rscript analyses/organ_comparison/step1_mean_tempo_by_organ.R
#
# What it does
#   1. Reads notes.csv from organ_score_expression (ORGAN_SCORE_EXPRESSION_ROOT,
#      default ../organ_score_expression). notes.csv is not copied.
#   2. Builds the beat-level tempo grid with the repo's own functions
#      (analyses/_pacing.R: beat_tempo_from_notes(), beat_tempo_summary()),
#      the same code that writes the speech-chapter measure table:
#        - take 1 only, E and Q;
#        - simultaneous notes at a score onset averaged to one performed onset;
#        - whole-beat (crotchet) onsets only; the Fugue (542b) shifted 1.5 beats;
#        - one-beat spans only (a missing beat drops the span, never halves it);
#        - spans above the tempo-map ceiling (542a 95, 542b 160, MI 250,
#          MIV 700 BPM) or shorter than 100 ms dropped.
#      Mean tempo = 60 / mean retained IBI (s).
#   3. Pairs each player's E and Q performance of the same movement and takes
#      Q minus E, in BPM and as a percentage of E (positive = faster at Q).
#   4. Counts players faster at each organ, and by more than DIFF_THRESHOLD_PCT
#      (2%: tempo-change discrimination for regular sequences is about 1.5-3%,
#      Drake & Botte, 1993; see claude/ch4b_departure_threshold_review_2026-11-12.md).
#   5. Checks every value against two independent sources, and says so:
#        - output/organ_comparison/summaries/mean_tempo_by_organ_long.csv
#          (miv_tempo_by_organ.py, a Python rebuild of the grid, 12 Nov);
#        - output/speech_music/summaries/performance_movement_measure_table.csv
#          (the speech chapter's table, 27 Oct filters).
#
# Outputs (output/organ_comparison/)
#   summaries/step1_mean_tempo_long.csv         one row per performance
#   summaries/step1_mean_tempo_paired.csv       one row per player x movement
#   summaries/step1_mean_tempo_by_movement.csv  counts and spread per movement
#   summaries/step1_mean_tempo_checks.csv       agreement with the two sources
#   figures/organ_differences/step1_mean_tempo_q_minus_e.png (and .pdf)
#
# What it does not do (see the README section "Step 1")
#   - It says nothing about why tempo differs: organ, room and session order
#     (24 of 30 played E first) are confounded. Order is step 4.
#   - It is one number per performance; where in the piece the difference
#     lies is steps 5-6.
#   - No inferential test (descriptive counts and spread only).

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("tools/performer_demographics.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")

DIFF_THRESHOLD_PCT <- 2
MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")
CHECK_TOL_BPM <- 1e-6

# 1-2. Beat grid and mean tempo per performance ---------------------------
message("Reading notes.csv from organ_score_expression...")
notes_raw <- read_csv(
  notes_csv_path(),
  col_select = c(
    "performance", "performer", "organ", "piece", "take",
    "onset_beat", "onset_sec", "duration_beat", "duration_sec"
  ),
  show_col_types = FALSE
)

beat_tempo <- beat_tempo_from_notes(notes_raw)

first_organ <- load_performer_demographics() %>%
  distinct(performer, first_organ)

tempo_long <- beat_tempo_summary(beat_tempo) %>%
  left_join(first_organ, by = "performer") %>%
  transmute(
    performer,
    movement = factor(movement, levels = MOVEMENT_LEVELS),
    organ,
    first_organ,
    performance,
    n_retained_ibi = n_tempo_map_points,
    n_above_map_limit,
    mean_tempo,
    mean_tempo_beatwise,
    mean_ibi_ms
  ) %>%
  arrange(movement, performer, organ)

# 3. Pair E and Q ----------------------------------------------------------
tempo_paired <- tempo_long %>%
  select(performer, movement, first_organ, organ, mean_tempo) %>%
  pivot_wider(names_from = organ, values_from = mean_tempo, names_prefix = "tempo_") %>%
  filter(!is.na(tempo_E), !is.na(tempo_Q)) %>%
  mutate(
    diff_bpm = tempo_Q - tempo_E,
    diff_pct = 100 * diff_bpm / tempo_E,
    faster_at = case_when(diff_bpm > 0 ~ "Q", diff_bpm < 0 ~ "E", TRUE ~ "same"),
    beyond_threshold = abs(diff_pct) > DIFF_THRESHOLD_PCT
  ) %>%
  arrange(movement, desc(diff_pct))

unpaired <- tempo_long %>%
  count(performer, movement) %>%
  filter(n < 2)
if (nrow(unpaired) > 0) {
  message(
    "Performances without a pair (left out of the comparison): ",
    paste0(unpaired$performer, " ", unpaired$movement, collapse = "; ")
  )
}

# 4. Counts per movement ---------------------------------------------------
tempo_by_movement <- tempo_paired %>%
  group_by(movement) %>%
  summarise(
    n_players = n(),
    n_faster_at_Q = sum(faster_at == "Q"),
    n_faster_at_E = sum(faster_at == "E"),
    n_faster_at_Q_beyond_threshold = sum(faster_at == "Q" & beyond_threshold),
    n_faster_at_E_beyond_threshold = sum(faster_at == "E" & beyond_threshold),
    threshold_pct = DIFF_THRESHOLD_PCT,
    median_diff_pct = median(diff_pct),
    q1_diff_pct = unname(quantile(diff_pct, 0.25)),
    q3_diff_pct = unname(quantile(diff_pct, 0.75)),
    min_diff_pct = min(diff_pct),
    max_diff_pct = max(diff_pct),
    median_diff_bpm = median(diff_bpm),
    median_tempo_E = median(tempo_E),
    median_tempo_Q = median(tempo_Q),
    .groups = "drop"
  )

# 5. Checks against the two earlier sources ---------------------------------
check_one <- function(path, value_col, source_name) {
  if (!file.exists(path)) {
    message("Check skipped (file not found): ", path)
    return(tibble(source = source_name, n_compared = NA_integer_, n_missing = NA_integer_,
                  max_abs_diff_bpm = NA_real_, agrees = NA))
  }
  raw <- read_csv(path, show_col_types = FALSE)
  # Join on the performance id where the source has one (so other takes can't
  # match); otherwise on performer x organ x movement.
  keys <- if ("performance" %in% names(raw)) "performance" else c("performer", "organ", "movement")
  other <- raw %>%
    mutate(movement = recode(movement, Fantasia = "542a", Fugue = "542b")) %>%
    mutate(other = .data[[value_col]]) %>%
    select(all_of(keys), other)
  joined <- tempo_long %>%
    mutate(movement = as.character(movement)) %>%
    select(performer, organ, movement, performance, mean_tempo) %>%
    left_join(other, by = keys)
  d <- abs(joined$mean_tempo - joined$other)
  tibble(
    source = source_name,
    n_compared = sum(!is.na(d)),
    n_missing = sum(is.na(d)),
    max_abs_diff_bpm = if (all(is.na(d))) NA_real_ else max(d, na.rm = TRUE),
    agrees = sum(is.na(d)) == 0 && max(d, na.rm = TRUE) < CHECK_TOL_BPM
  )
}

checks <- bind_rows(
  check_one(output_path("organ_comparison", "summaries", "mean_tempo_by_organ_long.csv"),
            "mean_tempo", "miv_tempo_by_organ.py (Python rebuild, 12 Nov)"),
  check_one(output_path("speech_music", "summaries", "performance_movement_measure_table.csv"),
            "mean_tempo", "performance_movement_measure_table.csv (27 Oct)")
)
print(checks)
if (any(checks$agrees %in% FALSE)) {
  warning("Mean tempo does not match an earlier source: see step1_mean_tempo_checks.csv")
}

# Write tables ----------------------------------------------------------------
write_piece_csv(tempo_long, output_path("organ_comparison", "summaries", "step1_mean_tempo_long.csv"))
write_piece_csv(tempo_paired, output_path("organ_comparison", "summaries", "step1_mean_tempo_paired.csv"))
write_piece_csv(tempo_by_movement, output_path("organ_comparison", "summaries", "step1_mean_tempo_by_movement.csv"))
readr::write_csv(checks, output_path("organ_comparison", "summaries", "step1_mean_tempo_checks.csv"))

# Figure: Q minus E, % of E, one point per player ---------------------------
plot_df <- tempo_paired %>%
  mutate(
    movement_lab = factor(piece_display_label(movement),
                          levels = piece_display_label(MOVEMENT_LEVELS)),
    piece_key = as.character(movement),
    order_lab = if_else(first_organ == "Q", "Queens' first", "Emmanuel first",
                        missing = "Emmanuel first")
  )

count_labels <- tempo_by_movement %>%
  mutate(
    movement_lab = factor(piece_display_label(movement),
                          levels = piece_display_label(MOVEMENT_LEVELS)),
    label = sprintf("faster at Q: %d of %d\n(beyond %g%%: %d)",
                    n_faster_at_Q, n_players, DIFF_THRESHOLD_PCT, n_faster_at_Q_beyond_threshold)
  )

y_top <- max(plot_df$diff_pct) + 2.5

p <- ggplot(plot_df, aes(x = movement_lab, y = diff_pct)) +
  annotate("rect", xmin = -Inf, xmax = Inf,
           ymin = -DIFF_THRESHOLD_PCT, ymax = DIFF_THRESHOLD_PCT,
           fill = "grey92") +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.4, linetype = "dashed") +
  geom_point(aes(colour = piece_key, shape = order_lab),
             position = position_jitter(width = 0.18, height = 0, seed = 20261113),
             size = 2.4, stroke = 0.8, alpha = 0.9) +
  stat_summary(fun = median, fun.min = median, fun.max = median,
               geom = "crossbar", width = 0.5,
               linewidth = 0.4, colour = "grey15") +
  geom_text(data = count_labels, aes(x = movement_lab, y = y_top, label = label),
            size = 3, colour = "grey25", lineheight = 0.95, vjust = 1) +
  scale_colour_manual(values = piece_id_colours, guide = "none") +
  scale_shape_manual(values = c("Emmanuel first" = 16, "Queens' first" = 2),
                     name = "Session order") +
  labs(
    title = "Mean tempo, Queens' minus Emmanuel",
    subtitle = sprintf(
      "One point per player (take 1). Positive = faster at Queens'.\nGrey band: within ±%g%%. Bar: median.",
      DIFF_THRESHOLD_PCT
    ),
    x = NULL,
    y = "Difference (% of Emmanuel tempo)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    plot.title.position = "plot"
  )

fig_png <- output_path("organ_comparison", "figures", "organ_differences",
                       "step1_mean_tempo_q_minus_e.png")
save_figure(fig_png, p, width = 7, height = 5.2, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", fig_png), p, width = 7, height = 5.2)

# Figure 2 (main): paired lines, one line per player, E to Q --------------
paired_long <- tempo_paired %>%
  mutate(
    direction = if_else(diff_bpm > 0, "Faster at Queens'", "Slower at Queens'"),
    strip = sprintf("%s: faster at Queens' %d of %d",
                    piece_display_label(as.character(movement)),
                    ave(diff_bpm > 0, movement, FUN = sum), ave(diff_bpm, movement, FUN = length))
  ) %>%
  mutate(strip = factor(strip, levels = unique(strip[order(movement)]))) %>%
  pivot_longer(c(tempo_E, tempo_Q), names_to = "organ", values_to = "tempo") %>%
  mutate(organ = factor(recode(organ, tempo_E = "Emmanuel", tempo_Q = "Queens'"),
                        levels = c("Emmanuel", "Queens'")),
         direction = factor(direction, levels = c("Slower at Queens'", "Faster at Queens'")))

p2 <- ggplot(paired_long, aes(x = organ, y = tempo, group = performer, colour = direction)) +
  geom_line(linewidth = 0.6, alpha = 0.85) +
  geom_point(size = 1.8) +
  facet_wrap(~ strip, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = c("Slower at Queens'" = "grey65", "Faster at Queens'" = "#1E5AA8"),
                      name = NULL) +
  labs(
    title = "Mean tempo at each organ, per player",
    subtitle = "One line per player (take 1), joining their Emmanuel and Queens' performances. Blue = faster at Queens'.",
    x = NULL, y = "Mean tempo (BPM)"
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "bottom", plot.title.position = "plot",
        strip.text = element_text(size = 9))

fig2 <- output_path("organ_comparison", "figures", "organ_differences",
                    "step1_mean_tempo_paired_lines.png")
save_figure(fig2, p2, width = 11, height = 4.8, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", fig2), p2, width = 11, height = 4.8)

message("Step 1 done. Tables in output/organ_comparison/summaries/, figure in ",
        dirname(fig_png))
print(tempo_by_movement %>% select(movement, n_players, n_faster_at_Q,
                                   n_faster_at_Q_beyond_threshold, median_diff_pct))
