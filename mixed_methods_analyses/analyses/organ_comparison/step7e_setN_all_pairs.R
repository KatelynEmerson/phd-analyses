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
# Step 7e: all ten of the Fantasia's delayed cadences (Point of inquiry 1),
# for every player at both organs, so that bar 44 can be read against the
# other nine (section 6.3.2).
#
# Written 22 Dec 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step7e_setN_all_pairs.R
#
# Bars (KE, 22 Dec 2026): 9, 14, 15, 16, 20, 24, 25, 31, 44, 45, each with the
# dissonance at x/1 and the resolution at x/1&. step7e_setN.R measures seven of
# them for the statement tests and is unchanged; this adds 20, 31, and 45, with
# the same functions from step7e_helpers.R:
#   lift_into_resolution_sec    gap (positive) or overlap (negative) between the
#                               note(s) whose written end is the resolution's
#                               onset and the resolution (lift_before_7e)
#   silence_beyond_written_sec  silence after the resolution, less any written
#                               rest at the local beat
#                               (silence_after_beyond_written_7e)
# A value is missing where the notes on either side were not captured.
#
# Outputs (output/organ_comparison/summaries/):
#   step7e_setN_all_pairs.csv             each player, organ, and bar
#   step7e_setN_all_pairs_44_vs_rest.csv  bar 44 beside the median of the other nine
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")

ALL_PAIR_BARS <- c(9, 14, 15, 16, 20, 24, 25, 31, 44, 45)

notes <- load_notes_7e() %>% filter(movement == "542a")
score_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_raw_542a <- read_csv(
  file.path(score_root, "input", "notes.csv"),
  col_select = c("performance", "performer", "organ", "piece", "take",
                 "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE
) %>%
  filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
beat_lens_542a <- beat_lengths_7e(beat_grid_7e(notes))

measure_pair <- function(p, o, bar) {
  n_po <- notes %>% filter(performer == p, organ == o)
  raw_po <- notes_raw_542a %>% filter(performer == p, organ == o)
  local_beat <- local_beat_detail_7e(beat_lens_542a, p, o, bar_beat_to_onset_beat("542a", bar, 1.5))$local_beat_sec
  tibble(performer = p, organ = o, bar = bar,
         lift_into_resolution_sec = lift_before_7e(n_po, raw_po, p, o, "542a", bar, 1.5),
         silence_beyond_written_sec = silence_after_beyond_written_7e(n_po, raw_po, p, o, "542a", bar, 1.5, local_beat))
}

grid <- expand_grid(notes %>% distinct(performer, organ), bar = ALL_PAIR_BARS)
pairs <- pmap_dfr(list(grid$performer, grid$organ, grid$bar), measure_pair) %>%
  arrange(performer, organ, bar)

bar44 <- pairs %>% filter(bar == 44) %>%
  select(performer, organ, lift_44_sec = lift_into_resolution_sec, silence_44_sec = silence_beyond_written_sec)
rest <- pairs %>% filter(bar != 44) %>%
  group_by(performer, organ) %>%
  summarise(lift_other_nine_median_sec = median(lift_into_resolution_sec, na.rm = TRUE),
            n_lift_other = sum(!is.na(lift_into_resolution_sec)),
            silence_other_nine_median_sec = median(silence_beyond_written_sec, na.rm = TRUE),
            n_silence_other = sum(!is.na(silence_beyond_written_sec)),
            .groups = "drop")
bar44_vs_rest <- left_join(bar44, rest, by = c("performer", "organ"))

write_csv(pairs, output_path("organ_comparison", "summaries", "step7e_setN_all_pairs.csv"))
write_csv(bar44_vs_rest, output_path("organ_comparison", "summaries", "step7e_setN_all_pairs_44_vs_rest.csv"))
cat("\nBar 44 against the other nine delayed cadences, medians across players (s):\n")
print(bar44_vs_rest %>% group_by(organ) %>%
        summarise(players = n(), across(c(lift_44_sec, lift_other_nine_median_sec, silence_44_sec, silence_other_nine_median_sec),
                                        ~ median(.x, na.rm = TRUE)), .groups = "drop"))
