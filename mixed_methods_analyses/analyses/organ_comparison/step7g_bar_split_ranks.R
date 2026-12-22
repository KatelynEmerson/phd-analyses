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
# Step 7g, bar-split ranks (Chapter 6, section 6.3.1): where each player's
# change in bar-to-bar tempo variation falls in the group.
#
# Written 22 Dec 2026. Run from the mixed_methods_analyses project root, after
# step7g_retests.R:
#   Rscript analyses/organ_comparison/step7g_bar_split_ranks.R
#
# Reads step7g_bar_split_paired.csv (bar-to-bar CV: the CV of each bar's mean
# beat length; within-bar CV: beats against their own bar's mean). Ranks each
# player's Q - E difference within each movement, from the largest rise at
# Queens' and from the largest rise at Emmanuel (rank 1 = largest).
#
# Output (output/organ_comparison/summaries/):
#   step7g_bar_split_ranks.csv

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_piece_labels.R")
source("tools/output_paths.R")

ranks <- read_csv(output_path("organ_comparison", "summaries", "step7g_bar_split_paired.csv"),
                  show_col_types = FALSE) %>%
  select(movement, performer, within_cv_pct_E, within_cv_pct_Q, between_cv_pct_E,
         between_cv_pct_Q, d_within, d_between) %>%
  group_by(movement) %>%
  mutate(players = n(),
         rank_rise_at_Q = min_rank(desc(d_between)),
         rank_rise_at_E = min_rank(d_between)) %>%
  ungroup() %>%
  arrange(movement, rank_rise_at_Q)

write_piece_csv(ranks, output_path("organ_comparison", "summaries", "step7g_bar_split_ranks.csv"))
print(ranks %>% group_by(movement) %>% summarise(players = first(players), median_d_between = median(d_between), .groups = "drop"))
