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
# Step 4 (Chapter 6 outline v4, section 6): order check, and the repeat-take benchmark.
#
# Written 14 Nov 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step4_order_check.R
#
# Why: organ and session order are confounded. 24 of 30 players played
# Emmanuel (E) first and 6 played Queens' (Q) first (order set by chapel
# availability). Every Q - E difference from steps 1-3 is therefore also a
# second-session minus first-session difference for most players.
#
# What it does:
#   A. For each measure from steps 1-3 (mean tempo %, IBI CV points, median
#      articulation points), compares the Q - E difference for E-first players
#      with Q-first players, per movement. If Q-first players show the same
#      direction, the organ (or room) is the likelier explanation; if their
#      differences reverse, session order is. Descriptive only (5-6 Q-first
#      players per movement); no test.
#   B. Repeat takes: players who recorded a movement twice on the same organ
#      in the same session. take2 - take1 on the same organ shows how much a
#      performance varies with no change of instrument (a rough benchmark for
#      the size of Q - E differences, and itself a within-session order effect).
#
# Inputs: step 1-3 paired summaries (run those first), notes.csv (for the repeat
# takes' tempo grid) and the score-feature parquet (repeat takes' articulation).
# Outputs (output/organ_comparison/):
#   summaries/step4_order_by_movement.csv
#   summaries/step4_order_players.csv
#   summaries/step4_repeat_takes.csv
#   figures/organ_differences/step4_order_check.png (.pdf)

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")

MOV <- c("Fantasia", "Fugue", "MI", "MIV")
sum_path <- function(f) output_path("organ_comparison", "summaries", f)
first_organ <- load_performer_demographics() %>% distinct(performer, first_organ)

# A. Order --------------------------------------------------------------------
tempo <- read_csv(sum_path("step1_mean_tempo_paired.csv"), show_col_types = FALSE) %>%
  transmute(performer, movement, measure = "Mean tempo (% of E)", diff = diff_pct)
cv <- read_csv(sum_path("step2_ibi_cv_paired.csv"), show_col_types = FALSE) %>%
  filter(startsWith(version, "MAIN")) %>%
  transmute(performer, movement, measure = "IBI CV (points)", diff = diff_points)
art <- read_csv(sum_path("step3_articulation_paired.csv"), show_col_types = FALSE) %>%
  filter(startsWith(version, "MAIN")) %>%
  transmute(performer, movement, measure = "Articulation, median (points of IOI)", diff = diff_median)

players <- bind_rows(tempo, cv, art) %>%
  left_join(first_organ, by = "performer") %>%
  mutate(order = if_else(first_organ == "Q", "Queens' first", "Emmanuel first", missing = "Emmanuel first"),
         movement = factor(movement, levels = MOV),
         measure = factor(measure, levels = c("Mean tempo (% of E)", "IBI CV (points)",
                                              "Articulation, median (points of IOI)")))

by_mov <- players %>%
  group_by(measure, movement, order) %>%
  summarise(n = n(), median_diff = median(diff), n_positive = sum(diff > 0),
            n_negative = sum(diff < 0), .groups = "drop") %>%
  pivot_wider(names_from = order, values_from = c(n, median_diff, n_positive, n_negative)) %>%
  mutate(same_direction = sign(`median_diff_Emmanuel first`) == sign(`median_diff_Queens' first`))

write_csv(players, sum_path("step4_order_players.csv"))
write_csv(by_mov, sum_path("step4_order_by_movement.csv"))

p <- ggplot(players, aes(movement, diff, colour = order, shape = order)) +
  geom_hline(yintercept = 0, colour = "grey45", linetype = "dashed", linewidth = 0.4) +
  geom_point(position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.6, seed = 20261114),
             size = 1.9, alpha = 0.85) +
  stat_summary(aes(group = order), fun = median, fun.min = median, fun.max = median,
               geom = "crossbar", width = 0.28, linewidth = 0.4,
               position = position_dodge(width = 0.6), show.legend = FALSE) +
  facet_wrap(~ measure, scales = "free_y", ncol = 3) +
  scale_colour_manual(values = c("Emmanuel first" = "grey45", "Queens' first" = "#1E5AA8"), name = NULL) +
  scale_shape_manual(values = c("Emmanuel first" = 16, "Queens' first" = 17), name = NULL) +
  labs(title = "Order check: Queens' minus Emmanuel, by which organ was played first",
       subtitle = "One point per player (take 1); bars = medians. If the Queens'-first players (6 Bach, 5 Mendelssohn) move the same way, order alone can't explain the difference.",
       x = NULL, y = "Queens' minus Emmanuel") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
        legend.position = "bottom", plot.title.position = "plot")
f <- output_path("organ_comparison", "figures", "organ_differences", "step4_order_check.png")
save_figure(f, p, width = 12, height = 4.8, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", f), p, width = 12, height = 4.8)

# B. Repeat takes ---------------------------------------------------------------
notes_raw <- read_csv(notes_csv_path(),
  col_select = c("performance", "performer", "organ", "piece", "take",
                 "onset_beat", "onset_sec", "duration_beat", "duration_sec"),
  show_col_types = FALSE)
retake_keys <- notes_raw %>% distinct(performer, organ, piece, take) %>%
  filter(take != "take1") %>% distinct(performer, organ, piece)
nr <- notes_raw %>% semi_join(retake_keys, by = c("performer", "organ", "piece")) %>%
  filter(take %in% c("take1", "take2"))
bt <- nr %>% group_split(take) %>% map_dfr(function(df) {
  df2 <- df %>% mutate(take_keep = take, take = "take1")
  out <- beat_tempo_summary(beat_tempo_from_notes(df2))
  out %>% mutate(take = unique(df$take))
})
tempo_rt <- bt %>% select(performer, organ, movement, take, mean_tempo, cv_ibi_pct) %>%
  pivot_wider(names_from = take, values_from = c(mean_tempo, cv_ibi_pct)) %>%
  filter(!is.na(mean_tempo_take1), !is.na(mean_tempo_take2)) %>%
  transmute(performer, organ, movement,
            tempo_take2_minus_take1_pct = 100 * (mean_tempo_take2 - mean_tempo_take1) / mean_tempo_take1,
            cv_take2_minus_take1_points = cv_ibi_pct_take2 - cv_ibi_pct_take1)

# Articulation for repeat takes: the score-feature parquet holds take 1 only, so
# repeat-take articulation is not available without rebuilding the Chapter 4
# measure from notes.csv. Left out here (tempo and IBI CV only).
art_rt <- tibble(performer = character(), organ = character(), movement = character(),
                 articulation_take2_minus_take1_points = numeric())

retakes <- tempo_rt %>%
  mutate(movement = recode(movement, `542a` = "Fantasia", `542b` = "Fugue")) %>%
  left_join(art_rt, by = c("performer", "organ", "movement")) %>% arrange(movement, performer)

# Player 23's Queens' Fugue take 2 duplicates take 1 (444 of 454 beats within 1 ms)
retakes <- retakes %>%
  filter(!(performer == "23" & organ == "Q" & movement == "Fugue"))
stopifnot(nrow(retakes) == 16, n_distinct(retakes$performer) == 11)

write_csv(retakes, sum_path("step4_repeat_takes.csv"))

options(width = 200)
print(by_mov %>% mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf)
print(retakes %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = 40)
cat("\nMedian absolute take-to-take difference: tempo", round(median(abs(retakes$tempo_take2_minus_take1_pct)), 2), "%;",
    "IBI CV", round(median(abs(retakes$cv_take2_minus_take1_points)), 2), "points (articulation: parquet holds take 1 only)\n")
