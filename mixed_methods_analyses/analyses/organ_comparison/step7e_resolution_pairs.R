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
# Step 7e (17 Nov, KE): every dissonance-resolution quaver pair on beats 1 and 1& in the Fantasia, for
# 26-01 ('they very rarely stop'). Places from the score: a chord sounding on beat 1 resolving to a quaver
# chord on 1& with no new note before beat 2 (9, 15, 16, 20, 24, 25, 37, 38, 43, 44, 45), plus 14 (in set N,
# kept for comparison). Silence after the resolution = from the release of the 1& chord to the next written
# onset, beyond the written rest (converted at the local beat), as in set N. All players, for context.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e() %>% filter(movement == "542a")
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
na <- read_csv(file.path(root, "input", "notes.csv"), col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
bl <- beat_lengths_7e(beat_grid_7e(notes))
bars <- c(9, 14, 15, 16, 20, 24, 25, 37, 38, 43, 44, 45)
pl <- notes %>% distinct(performer, organ)
out <- map2_dfr(pl$performer, pl$organ, function(p, o) {
  n1 <- notes %>% filter(performer == p, organ == o); a1 <- na %>% filter(performer == p, organ == o)
  tibble(performer = p, organ = o, bar = bars) %>% mutate(
    det = map(bar, ~ local_beat_detail_7e(bl, p, o, bar_beat_to_onset_beat("542a", .x, 1.5))),
    local_beat_sec = map_dbl(det, "local_beat_sec"),
    local_beat_n_spans = map_int(det, "local_beat_n_spans"),
    local_beat_window = map_int(det, "local_beat_window"),
    silence_after_sec = map2_dbl(bar, local_beat_sec, ~ silence_after_beyond_written_7e(n1, a1, p, o, "542a", .x, 1.5, .y))) %>%
    select(-det)
})
write_csv(out, output_path("organ_comparison", "summaries", "step7e_fantasia_resolution_pairs.csv"))
print(out %>% filter(performer == "26") %>% select(organ, bar, silence_after_sec, local_beat_sec) %>% pivot_wider(names_from = organ, values_from = c(silence_after_sec, local_beat_sec)), n = 20)
