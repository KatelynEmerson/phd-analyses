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
# Step 1b (Chapter 6): basic pace (median tempo) beside mean tempo, E vs Q.
#
# Written 15 Nov 2026 (KE). Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step1b_median_tempo_by_organ.R
#
# WHY. Mean tempo (step 1) = 60 / mean beat length. A few very long beats
# (pauses, fermatas, ritardandos) lower it, so "slower at Queens'" can mean two
# different things: a slower basic pace throughout, or more time taken at
# particular places. Median tempo = 60 / median beat length is hardly moved by a
# few long beats, so it stands for the basic pace.
#
# WHAT. Same beat grid, take and filters as step 1 (analyses/_pacing.R). Per
# performance: mean tempo, median tempo. Per player and movement, Q minus E in %
# for each, and the gap between the two:
#   extra_time_pct = mean-tempo change minus median-tempo change.
#   Negative = more of the slowing at Queens' came from time taken at particular
#   places than from the basic pace.
#
# Outputs (output/organ_comparison/)
#   summaries/step1b_median_tempo_paired.csv
#   summaries/step1b_median_tempo_by_movement.csv
#   figures/organ_differences/step1b_mean_vs_median_tempo_change.png (.pdf)

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_figure_file.R"); source("analyses/_piece_labels.R")
source("tools/pins.R"); source("tools/output_paths.R")
source("tools/playing_technique_colours.R"); source("tools/performer_demographics.R")
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
THRESHOLD <- 2
MOVS <- c("542a", "542b", "MI", "MIV")

notes_raw <- read_csv(notes_csv_path(),
  col_select = c("performance", "performer", "organ", "piece", "take", "onset_beat", "onset_sec", "duration_beat", "duration_sec"),
  show_col_types = FALSE)
ibi <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo_from_notes(notes_raw)))
per <- ibi %>% group_by(performance, performer, organ, movement) %>%
  summarise(n_ibi = n(), mean_tempo = 60 / mean(duration_seconds), median_tempo = 60 / median(duration_seconds), .groups = "drop")
# Check against step 1's saved values.
s1 <- read_csv(file.path("output", "organ_comparison", "summaries", "step1_mean_tempo_long.csv"), show_col_types = FALSE)
chk <- per %>% inner_join(s1 %>% select(performance, s1_mean = mean_tempo), by = "performance")
message(sprintf("Mean tempo agrees with step 1 for %d of %d performances.", sum(abs(chk$mean_tempo - chk$s1_mean) < 1e-6), nrow(chk)))

paired <- per %>% select(performer, movement, organ, mean_tempo, median_tempo) %>%
  pivot_wider(names_from = organ, values_from = c(mean_tempo, median_tempo)) %>%
  filter(!is.na(mean_tempo_E), !is.na(mean_tempo_Q)) %>%
  mutate(mean_change_pct = 100 * (mean_tempo_Q / mean_tempo_E - 1),
         median_change_pct = 100 * (median_tempo_Q / median_tempo_E - 1),
         extra_time_pct = mean_change_pct - median_change_pct,
         movement = factor(movement, levels = MOVS)) %>% arrange(movement, performer)
bym <- paired %>% group_by(movement) %>%
  summarise(players = n(),
            mean_tempo_slower_at_Q = sum(mean_change_pct < 0), median_tempo_slower_at_Q = sum(median_change_pct < 0),
            median_tempo_slower_at_Q_beyond_2pct = sum(median_change_pct < -THRESHOLD),
            median_tempo_faster_at_Q_beyond_2pct = sum(median_change_pct > THRESHOLD),
            median_of_mean_change_pct = median(mean_change_pct), median_of_median_change_pct = median(median_change_pct),
            median_extra_time_pct = median(extra_time_pct), n_extra_time_negative = sum(extra_time_pct < 0),
            r_mean_vs_median_change = cor(mean_change_pct, median_change_pct), .groups = "drop")
write_piece_csv(paired, output_path("organ_comparison", "summaries", "step1b_median_tempo_paired.csv"))
write_piece_csv(bym, output_path("organ_comparison", "summaries", "step1b_median_tempo_by_movement.csv"))

pl <- paired %>% group_by(movement) %>%
  mutate(strip = sprintf("%s\nbasic pace slower at Queens': %d of %d", piece_display_label(as.character(movement)), sum(median_change_pct < 0), n())) %>% ungroup() %>%
  mutate(strip = factor(strip, levels = unique(strip[order(movement)])))
p <- ggplot(pl, aes(median_change_pct, mean_change_pct)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey50") +
  geom_hline(yintercept = 0, colour = "grey75") + geom_vline(xintercept = 0, colour = "grey75") +
  geom_point(aes(colour = movement), size = 1.9, alpha = 0.85) +
  facet_wrap(~ strip, nrow = 1) + coord_equal() +
  scale_colour_manual(values = c("542a" = "#FF3A2F", "542b" = "#C65314", "MI" = "#C13AFF", "MIV" = "#5F56D6"), guide = "none") +
  labs(title = "Slower basic pace, or more time at particular places?",
       subtitle = "One point per player; Queens' minus Emmanuel. On the dashed line = the whole change is in the basic pace.\nBelow the line = extra slowing from time taken at particular places (long beats) at Queens'.",
       x = "Change in median tempo (basic pace), %", y = "Change in mean tempo, %") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), plot.title.position = "plot", strip.text = element_text(size = 9))
f <- output_path("organ_comparison", "figures", "organ_differences", "step1b_mean_vs_median_tempo_change.png")
save_figure(f, p, width = 12, height = 4.6, dpi = 300, bg = "white"); save_figure(sub("\\.png$", ".pdf", f), p, width = 12, height = 4.6)
options(width = 220); print(bym %>% mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf)
print(paired %>% filter(movement == "542a") %>% arrange(extra_time_pct) %>% select(performer, mean_change_pct, median_change_pct, extra_time_pct) %>% mutate(across(where(is.numeric), ~ round(.x, 1))), n = 8)
