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
# Step 7e (17 Nov, KE): silences at the Fantasia's phrase transitions, for 26-01 S4 ('they very rarely
# stop', read against her own phrase transitions). Phrase spans are Chapter 4's
# (organ_score_expression/grouping_accents/542a/phrases/_542a_phrase_spans.R; read only, values copied here).
# Silence = from the release of the notes ending at the next phrase's first onset to that onset, beyond the
# written rest (rest converted at the local beat), as in the other 7e silence measures. All players, for context.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e() %>% filter(movement == "542a")
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
na <- read_csv(file.path(root, "input", "notes.csv"), col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
bl <- beat_lengths_7e(beat_grid_7e(notes))
# next-phrase starts (Chapter 4), with the phrase end before each; resolution = KE's resolution bars
tr <- tribble(~end_label, ~start_bar, ~start_beat, ~resolution,
  "9/1&",  9, 2,     TRUE,
  "13/1&", 14, 2.625, FALSE,
  "15/1&", 15, 2.125, TRUE,
  "20/1&", 20, 2.25,  FALSE,
  "24/1&", 24, 2.25,  TRUE,
  "25/1&", 25, 2,     TRUE,
  "31/1&", 31, 2,     FALSE,
  "35/1",  35, 2.5,   FALSE,
  "44/1&", 44, 2.125, TRUE)
pl <- notes %>% distinct(performer, organ)
out <- map2_dfr(pl$performer, pl$organ, function(p, o) {
  n1 <- notes %>% filter(performer == p, organ == o); a1 <- na %>% filter(performer == p, organ == o)
  tr %>% mutate(performer = p, organ = o,
    det = map2(start_bar, start_beat, ~ local_beat_detail_7e(bl, p, o, bar_beat_to_onset_beat("542a", .x, .y))),
    local_beat_sec = map_dbl(det, "local_beat_sec"),
    local_beat_n_spans = map_int(det, "local_beat_n_spans"),
    local_beat_window = map_int(det, "local_beat_window"),
    silence_sec = pmap_dbl(list(start_bar, start_beat, local_beat_sec), function(br, bt, lb)
      silence_before_beyond_written_7e(n1, a1, p, o, "542a", br, bt, lb))) %>%
    select(-det)
})
write_csv(out, output_path("organ_comparison", "summaries", "step7e_fantasia_phrase_transitions.csv"))
print(out %>% filter(performer == "26") %>% select(organ, end_label, resolution, silence_sec), n = 30)
