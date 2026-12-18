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
# Step 2 (Chapter 6 outline v3, section 6): tempo variability (IBI CV), Emmanuel (E) vs Queens' (Q).
#
# Written 14 Nov 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step2_ibi_cv_by_organ.R
#
# Measure: IBI CV = 100 x SD / mean of the retained inter-beat intervals of a
# performance (the repo's main tempo-variability measure, cv_ibi_pct; same
# retained IBIs as mean tempo in step 1: take 1, whole-beat grid, one-beat
# spans, map ceilings, 100 ms floor). It is scale-free, so a faster or slower
# performance doesn't by itself change it.
#
# Difference: Q minus E in percentage points (e.g. 12% at E and 15% at Q = +3).
# Positive = more tempo variation at Queens'.
#
# Versions, labelled in every file and figure:
#   MAIN:  whole movement.
#   CHECK: without the last FINAL_BARS bars of each movement, so a big closing
#          ritardando can't drive the difference on its own.
#
# Check: the MAIN values are compared with the speech chapter's measure table
# (cv_ibi_pct) and must match.
#
# Outputs (output/organ_comparison/):
#   summaries/step2_ibi_cv_per_performance.csv
#   summaries/step2_ibi_cv_paired.csv
#   summaries/step2_ibi_cv_by_movement.csv
#   summaries/step2_ibi_cv_checks.csv
#   figures/organ_differences/step2_ibi_cv_MAIN_whole_movement.png (.pdf)
#   figures/organ_differences/step2_ibi_cv_CHECK_without_final_bars.png (.pdf)

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")

MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")
FINAL_BARS <- 2

notes_raw <- read_csv(
  notes_csv_path(),
  col_select = c("performance", "performer", "organ", "piece", "take",
                 "onset_beat", "onset_sec", "duration_beat", "duration_sec"),
  show_col_types = FALSE
)
beat_tempo <- beat_tempo_from_notes(notes_raw)
ibi <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo)) %>%
  mutate(bar = floor(bar_position + 1e-9))

last_bar <- ibi %>% group_by(movement) %>% summarise(last_bar = max(bar), .groups = "drop")

cv_of <- function(x) 100 * sd(x) / mean(x)

per_perf <- bind_rows(
  ibi %>% mutate(version = "MAIN: whole movement"),
  ibi %>% left_join(last_bar, by = "movement") %>%
    filter(bar <= last_bar - FINAL_BARS) %>% select(-last_bar) %>%
    mutate(version = sprintf("CHECK: without final %d bars", FINAL_BARS))
) %>%
  group_by(version, movement, performer, organ, performance) %>%
  summarise(n_ibi = n(), cv_ibi_pct = cv_of(duration_seconds), .groups = "drop") %>%
  left_join(load_performer_demographics() %>% distinct(performer, first_organ), by = "performer") %>%
  mutate(movement = factor(movement, levels = MOVEMENT_LEVELS))

# Check MAIN against the measure table
mt_path <- output_path("speech_music", "summaries", "performance_movement_measure_table.csv")
checks <- if (file.exists(mt_path)) {
  mt <- read_csv(mt_path, show_col_types = FALSE) %>% select(performance, cv_mt = cv_ibi_pct)
  j <- per_perf %>% filter(startsWith(version, "MAIN")) %>% left_join(mt, by = "performance")
  dd <- abs(j$cv_ibi_pct - j$cv_mt)
  tibble(source = "performance_movement_measure_table.csv", n_compared = sum(!is.na(dd)),
         n_missing = sum(is.na(dd)), max_abs_diff = max(dd, na.rm = TRUE),
         agrees = sum(is.na(dd)) == 0 && max(dd, na.rm = TRUE) < 1e-9)
} else tibble(source = "measure table not found", agrees = NA)
print(checks)
if (any(checks$agrees %in% FALSE)) warning("IBI CV does not match the measure table")

paired <- per_perf %>%
  select(version, movement, performer, first_organ, organ, cv_ibi_pct) %>%
  pivot_wider(names_from = organ, values_from = cv_ibi_pct, names_prefix = "cv_") %>%
  filter(!is.na(cv_E), !is.na(cv_Q)) %>%
  mutate(diff_points = cv_Q - cv_E,
         direction = if_else(diff_points > 0, "More variable at Queens'", "Less variable at Queens'"))

by_movement <- paired %>%
  group_by(version, movement) %>%
  summarise(players = n(),
            more_variable_at_Q = sum(diff_points > 0),
            less_variable_at_Q = sum(diff_points < 0),
            median_cv_E = median(cv_E), median_cv_Q = median(cv_Q),
            median_diff_points = median(diff_points),
            q1_diff = unname(quantile(diff_points, .25)),
            q3_diff = unname(quantile(diff_points, .75)),
            .groups = "drop")

write_piece_csv(per_perf, output_path("organ_comparison", "summaries", "step2_ibi_cv_per_performance.csv"))
write_piece_csv(paired, output_path("organ_comparison", "summaries", "step2_ibi_cv_paired.csv"))
write_piece_csv(by_movement, output_path("organ_comparison", "summaries", "step2_ibi_cv_by_movement.csv"))
readr::write_csv(checks, output_path("organ_comparison", "summaries", "step2_ibi_cv_checks.csv"))

plot_version <- function(v, stub) {
  pl <- paired %>% filter(version == v) %>%
    group_by(movement) %>%
    mutate(strip = sprintf("%s\nmore variable at Queens': %d of %d",
                           piece_display_label(as.character(movement)), sum(diff_points > 0), n())) %>%
    ungroup() %>%
    mutate(strip = factor(strip, levels = unique(strip[order(movement)]))) %>%
    pivot_longer(c(cv_E, cv_Q), names_to = "organ", values_to = "cv") %>%
    mutate(organ = factor(recode(organ, cv_E = "Emmanuel", cv_Q = "Queens'"), levels = c("Emmanuel", "Queens'")),
           direction = factor(direction, levels = c("Less variable at Queens'", "More variable at Queens'")))
  p <- ggplot(pl, aes(organ, cv, group = performer, colour = direction)) +
    geom_line(linewidth = 0.6, alpha = 0.85) +
    geom_point(size = 1.8) +
    facet_wrap(~ strip, scales = "free_y", nrow = 1) +
    scale_colour_manual(values = c("Less variable at Queens'" = "grey65",
                                   "More variable at Queens'" = "#1E5AA8"), name = NULL) +
    labs(title = sprintf("Tempo variability at each organ, per player (%s)", v),
         subtitle = "IBI CV: how much the beat lengths vary around the player's own average (take 1). Blue = more variable at Queens'.",
         x = NULL, y = "IBI CV (%)") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          legend.position = "bottom", plot.title.position = "plot", strip.text = element_text(size = 9))
  f <- output_path("organ_comparison", "figures", "organ_differences", paste0(stub, ".png"))
  save_figure(f, p, width = 11, height = 4.8, dpi = 300, bg = "white")
  save_figure(sub("\\.png$", ".pdf", f), p, width = 11, height = 4.8)
}
plot_version("MAIN: whole movement", "step2_ibi_cv_MAIN_whole_movement")
plot_version(sprintf("CHECK: without final %d bars", FINAL_BARS), "step2_ibi_cv_CHECK_without_final_bars")

print(by_movement, width = Inf)
