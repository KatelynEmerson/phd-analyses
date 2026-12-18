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
# Step 6 add-on (Chapter 6 outline v5), 20 Nov 2026: which beat(s), not just which bar, to listen
# to. KE: a bar is "closed" to listen to as a whole; she needs the beat inside it that actually
# carries the difference. For each bar already in step6_listening_bars.csv, this finds the single
# beat (of the bar's captured beats) whose own IBI differs most between organs, the same way the
# bar was picked (relative to that performance's own median IBI), and gives that beat's own MIDI
# time at each organ (not the bar's first beat).
# Run from the mixed_methods_analyses root:
#   TZ=UTC ORGAN_SCORE_EXPRESSION_ROOT=../organ_score_expression Rscript analyses/organ_comparison/step6_listening_beats.R
suppressPackageStartupMessages({ library(tidyverse); library(arrow) })
source("tools/pins.R"); source("tools/output_paths.R"); source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
MV <- c("Fantasia" = "542a", "Fugue" = "542b", "MI" = "MI", "MIV" = "MIV")  # back to internal codes

top <- read_csv(output_path("organ_comparison", "summaries", "step6_listening_bars.csv"), show_col_types = FALSE) %>%
  mutate(movement = MV[movement])

n <- read_csv(notes_csv_path(), col_select = c("performance", "performer", "organ", "piece", "take", "onset_beat", "onset_sec"), show_col_types = FALSE)
ibi <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo_from_notes(n))) %>%
  mutate(bar = floor(bar_position + 1e-9), beat_in_bar = round((bar_position - bar) * 4) + 1)
ibi <- ibi %>% group_by(performer, movement, organ) %>% mutate(med = median(duration_seconds)) %>% ungroup() %>%
  mutate(rel = log(duration_seconds / med))

# this beat's own first captured onset time in each take's MIDI (same rule as step6_listening_bars.R)
starts_beat <- n %>% filter(take == "take1") %>%
  mutate(movement = recode(piece, MendelssohnI = "MI", MendelssohnIV = "MIV"),
         bar_position = pacing_bar_position(onset_beat, movement),
         bar = floor(bar_position + 1e-9), beat_in_bar = round((bar_position - bar) * 4) + 1) %>%
  filter(is.finite(onset_sec)) %>%
  group_by(performer, movement, organ, bar, beat_in_bar) %>% summarise(t = min(onset_sec), .groups = "drop")

w <- ibi %>% select(performer, movement, organ, bar, beat_in_bar, rel) %>%
  pivot_wider(names_from = organ, values_from = rel) %>% filter(!is.na(E), !is.na(Q)) %>%
  mutate(d = Q - E) %>%
  left_join(starts_beat %>% filter(organ == "E") %>% transmute(performer, movement, bar, beat_in_bar, t_E = t), by = c("performer", "movement", "bar", "beat_in_bar")) %>%
  left_join(starts_beat %>% filter(organ == "Q") %>% transmute(performer, movement, bar, beat_in_bar, t_Q = t), by = c("performer", "movement", "bar", "beat_in_bar"))

# for each listed bar, the beat(s) that carry the bar's difference: the top beat by |d|, plus any
# other beat within 15% (relative) of the top one's |d|, so a genuine tie is not hidden
pick <- top %>% transmute(performer, movement, bar) %>%
  left_join(w, by = c("performer", "movement", "bar")) %>%
  group_by(performer, movement, bar) %>%
  filter(is.finite(d)) %>%
  mutate(top_abs = max(abs(d))) %>%
  filter(abs(d) >= 0.85 * top_abs) %>%
  arrange(desc(abs(d)), .by_group = TRUE) %>%
  summarise(
    beats = paste(sort(beat_in_bar), collapse = ", "),
    n_beats_flagged = n(),
    beat_times = paste(sprintf("beat %d: E %.1fs / Q %.1fs", beat_in_bar, t_E, t_Q), collapse = "  |  "),
    .groups = "drop"
  )

out <- top %>% left_join(pick, by = c("performer", "movement", "bar"))
write_csv(out, output_path("organ_comparison", "summaries", "step6_listening_beats.csv"))
cat("rows:", nrow(out), "missing a beat pick:", sum(is.na(out$beats)), "\n")
