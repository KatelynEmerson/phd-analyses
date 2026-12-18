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
# Step 7e, Set M read against each player's own playing (KE, 16 Nov:
# "in comparison to his own performance, not the group").
# Per player x organ, in MI:
#   hold_121_beats  = hold of the 121 chord / mean beat 117-119 ("in time" = 2 beats, the written minim)
#   rank_121_hold   = rank of the 121 chord among the player's own chord holds (onsets with 3+ pitches)
#   own bar-line silences: silence before every MI bar line (beyond written rest), excluding 121-123
#   chorale gap (Queens' only) against those: ratio to the median, and percentile
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e() %>% filter(movement == "MI")
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
na <- read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "MendelssohnI")
M <- read_csv(output_path("organ_comparison", "summaries", "step7e_setM_120_122.csv"), show_col_types = FALSE)
CH <- read_csv(output_path("organ_comparison", "summaries", "step7e_MI_chord_holds.csv"), show_col_types = FALSE)
# Bar-line silences use the local beat (valid spans, window 8 widened to 16).
# The 121 hold and the chorale gap are copied from step7e_setM_120_122.csv and are not read from here.
BL <- read_csv(output_path("organ_comparison", "summaries", "step7e_MI_beats.csv"), show_col_types = FALSE) %>%
  mutate(movement = "MI")
pl <- notes %>% distinct(performer, organ)
bars <- setdiff(2:129, 121:123)
sil <- map2_dfr(pl$performer, pl$organ, function(p, o) {
  n1 <- notes %>% filter(performer == p, organ == o); a1 <- na %>% filter(performer == p, organ == o)
  tibble(bar = bars) %>% mutate(
    det = map(bar, ~ local_beat_detail_7e(BL, p, o, bar_beat_to_onset_beat("MI", .x, 1))),
    local_beat_sec = map_dbl(det, "local_beat_sec"),
    local_beat_n_spans = map_int(det, "local_beat_n_spans"),
    local_beat_window = map_int(det, "local_beat_window"),
    silence = map2_dbl(bar, local_beat_sec, ~ silence_before_beyond_written_7e(n1, a1, p, o, "MI", .x, 1, .y)),
    performer = p, organ = o) %>% select(-det)
})
write_csv(sil, output_path("organ_comparison", "summaries", "step7e_MI_barline_silences.csv"))
ob121 <- bar_beat_to_onset_beat("MI", 121, 1)
own <- M %>% select(performer, organ, hold_121_sec, mean_beat_117_119, chorale_gap_sec, chorale_gap_status) %>%
  mutate(hold_121_beats = hold_121_sec / mean_beat_117_119) %>%
  left_join(CH %>% group_by(performer, organ) %>% arrange(desc(hold_sec), .by_group = TRUE) %>%
              summarise(rank_121_hold = { w <- which(abs(onset_beat - ob121) < 1e-6); if (length(w)) w[1] else NA_integer_ }, n_chords = n(), .groups = "drop"),
            by = c("performer", "organ")) %>%
  left_join(sil %>% group_by(performer, organ) %>% summarise(n_barlines = sum(!is.na(silence)), own_median_silence = median(silence, na.rm = TRUE),
              own_p90_silence = quantile(silence, .9, na.rm = TRUE), own_max_silence = max(silence, na.rm = TRUE), .groups = "drop"), by = c("performer", "organ")) %>%
  rowwise() %>% mutate(gap_pctile_own = if (is.na(chorale_gap_sec)) NA_real_ else
    mean(sil$silence[sil$performer == performer & sil$organ == organ] < chorale_gap_sec, na.rm = TRUE)) %>% ungroup()
write_csv(own, output_path("organ_comparison", "summaries", "step7e_setM_own_baselines.csv"))
cat("Holds in beats (written = 2):\n"); print(summary(own$hold_121_beats))
cat("\nRank of the 121 chord among own chord holds:\n"); print(table(cut(own$rank_121_hold, c(0, 1, 3, 10, 50, 1000))))
cat("\nQueens' chorale gap against own bar-line silences:\n")
print(own %>% filter(organ == "Q", !is.na(chorale_gap_sec)) %>% transmute(performer, gap = round(chorale_gap_sec, 2), own_median = round(own_median_silence, 2), own_max = round(own_max_silence, 2), pctile = round(gap_pctile_own, 2)) %>% arrange(pctile), n = 30)
