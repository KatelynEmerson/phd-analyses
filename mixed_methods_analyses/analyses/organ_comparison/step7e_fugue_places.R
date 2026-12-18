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
# Step 7e: Fugue joins per voice (whole Fugue) for every player at both organs,
# with each join classed by interval, for the Fugue 39-42 claims (Point 6) and
# the 'usual' baselines. Fugue grid offset 1.5 beats (bar_offset_7e).
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e(); features <- load_features_7e()
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_all <- read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542b")
vmap <- voice_map_7e(features, "542b")
players <- notes %>% filter(movement == "542b") %>% distinct(performer, organ)
joins <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, vmap, p, o, "542b", -10, 1e6) %>% mutate(performer = p, organ = o)) %>%
  mutate(bar = onset_beat_to_bar_beat("542b", onset_beat)$bar, beat_in_bar = onset_beat_to_bar_beat("542b", onset_beat)$beat_in_bar,
         to_beat_in_bar = onset_beat_to_bar_beat("542b", next_onset_beat)$beat_in_bar,
         upper = score_voice %in% c("Soprano", "Alto"),
         join_class = case_when(upper & interval == 1 ~ "chromatic rise", upper & interval == 0 ~ "repeated note",
                                upper & abs(interval) == 5 ~ "fourth", upper ~ "other upper",
                                score_voice == "Tenor" ~ "tenor", score_voice == "Pedal" ~ "pedal", TRUE ~ "other"),
         in_39_42 = onset_beat >= bar_beat_to_onset_beat("542b", 39, 3) - 1e-6 & next_onset_beat <= bar_beat_to_onset_beat("542b", 43, 1) + 1e-6)
write_csv(joins, output_path("organ_comparison", "summaries", "step7e_fugue_joins_by_voice.csv"))
hvmap <- hands_vmap_7e(vmap)
hands <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, hvmap, p, o, "542b", -10, 1e6) %>% mutate(performer = p, organ = o))
write_csv(hands, output_path("organ_comparison", "summaries", "step7e_fugue_joins_hands.csv"))
cat("39-42 joins per class (median artic %, + = overlap), by organ:\n")
print(joins %>% filter(in_39_42) %>% group_by(organ, join_class) %>% summarise(n = n(), players = n_distinct(performer), med = median(artic_pct), .groups = "drop") %>% arrange(join_class, organ), n = 30)
