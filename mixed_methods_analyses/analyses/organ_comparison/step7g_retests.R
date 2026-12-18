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
# Step 7g retests (Chapter 6), 20 Nov 2026: readings revised after results (KE). Definitions fixed beforehand in
# Interviews/probe_inventory_scripts/postplay_pointlist_2026-11-20.py (ADDENDUM).
#   1. Bar split of beat timing for every player: within-bar and between-bar variation (the repo's
#      within/between-window decomposition with bars as the window), from the same retained IBIs as step 2.
#   2. Upper against lower manual voices: articulation contrast per performance (MI, MIV), for every player.
# Run from the mixed_methods_analyses root:
#   TZ=UTC ORGAN_SCORE_EXPRESSION_ROOT=../organ_score_expression Rscript analyses/organ_comparison/step7g_retests.R
suppressPackageStartupMessages({ library(tidyverse); library(arrow) })
source("tools/pins.R"); source("tools/output_paths.R")
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")

# ---- 1. bar split ----
notes_raw <- read_csv(notes_csv_path(),
  col_select = c("performance", "performer", "organ", "piece", "take", "onset_beat", "onset_sec", "duration_beat", "duration_sec"),
  show_col_types = FALSE)
ibi <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo_from_notes(notes_raw))) %>% mutate(bar = floor(bar_position + 1e-9))
split_one <- function(d, w) {
  gm <- mean(d); wm <- tapply(d, w, mean); k <- length(wm)
  within_sd <- sqrt(sum((d - wm[as.character(w)])^2) / (length(d) - k)); between_sd <- sd(as.numeric(wm))
  tibble(n_ibi = length(d), n_bars = k, cv_ibi_pct = 100 * sd(d) / gm, within_cv_pct = 100 * within_sd / gm,
         between_cv_pct = 100 * between_sd / gm, between_share_pct = 100 * between_sd^2 / (within_sd^2 + between_sd^2))
}
bs <- ibi %>% group_by(movement, performer, organ) %>%
  group_modify(~ split_one(.x$duration_seconds, .x$bar)) %>% ungroup()
write_csv(bs, output_path("organ_comparison", "summaries", "step7g_bar_split_per_performance.csv"))
bsp <- bs %>% select(movement, performer, organ, within_cv_pct, between_cv_pct, between_share_pct) %>%
  pivot_wider(names_from = organ, values_from = c(within_cv_pct, between_cv_pct, between_share_pct)) %>%
  mutate(d_within = within_cv_pct_Q - within_cv_pct_E, d_between = between_cv_pct_Q - between_cv_pct_E,
         d_share = between_share_pct_Q - between_share_pct_E) %>% filter(!is.na(d_within))
write_csv(bsp, output_path("organ_comparison", "summaries", "step7g_bar_split_paired.csv"))

# ---- 2. upper against lower manual voices ----
pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
d <- open_dataset(pq) %>%
  select(performer, movement, organ, take_number, onset_beat, pitch_score, is_matched, score_gap_beat, gap_pct_of_ioi, score_voice) %>%
  filter(take_number == 1, organ %in% c("E", "Q"), movement %in% c("MI", "MIV")) %>% collect() %>%
  filter(coalesce(is_matched, FALSE), abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi), abs(gap_pct_of_ioi) <= 80)
k <- c("performer", "movement", "onset_beat", "pitch_score")
both <- d %>% distinct(across(all_of(k)), organ) %>% count(across(all_of(k))) %>% filter(n == 2) %>% select(-n)
d <- semi_join(d, both, by = k) %>%
  mutate(part = case_when(
    movement == "MI" & score_voice %in% c("Soprano", "Alto") ~ "upper",
    movement == "MI" & score_voice %in% c("Tenor", "Bass") ~ "lower",
    movement == "MIV" & score_voice == "Soprano" ~ "upper",
    movement == "MIV" & is.na(score_voice) ~ "lower",
    TRUE ~ NA_character_)) %>% filter(!is.na(part))
hv <- d %>% group_by(movement, performer, organ, part) %>% summarise(n = n(), med = median(gap_pct_of_ioi), .groups = "drop") %>%
  pivot_wider(names_from = part, values_from = c(n, med)) %>% mutate(contrast = abs(med_upper - med_lower))
write_csv(hv, output_path("organ_comparison", "summaries", "step7g_upper_lower_voices_per_performance.csv"))
cat("bar split rows", nrow(bs), "; voice rows", nrow(hv), "\n")
