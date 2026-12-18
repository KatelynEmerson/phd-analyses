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
# Step 7e: Set N (Fantasia resolutions standard set, Point 1) for every
# player at both organs. Bar/beat positions from the Points sheet of
# Interviews/Analysis/3_Statement_tests/standard_notes_2026-11-12.xlsx (P01): dissonance at x/1,
# resolution at x/1&, next onset at x/2, for x in {9, 15, 16, 44} (core,
# every player) plus 14 and 24-25 (only where a claim names them).
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")

notes <- load_notes_7e()
features <- load_features_7e()
players <- notes %>% filter(movement == "542a") %>% distinct(performer, organ)

score_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_raw_542a <- read_csv(
  file.path(score_root, "input", "notes.csv"),
  col_select = c("performance", "performer", "organ", "piece", "take",
                 "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE
) %>%
  filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")

CORE_BARS <- c(9, 15, 16, 44)
EXTRA_BARS <- c(14, 24, 25)
ALL_BARS <- c(CORE_BARS, EXTRA_BARS)

compute_bar <- function(p, o, bar) {
  ioi_dissonance <- note_ioi_7e(notes, p, o, "542a", bar_beat_to_onset_beat("542a", bar, 1), notes_all = notes_raw_542a)
  ioi_resolution <- note_ioi_7e(notes, p, o, "542a", bar_beat_to_onset_beat("542a", bar, 1.5), notes_all = notes_raw_542a)
  ratio <- if (is.finite(ioi_dissonance) && is.finite(ioi_resolution) && ioi_dissonance > 0 && ioi_resolution > 0) ioi_dissonance / ioi_resolution else NA_real_
  # dissonance = the note(s) whose written end is the resolution onset x/1&
  # (usually a suspension tied from the bar before); median if several.
  lift_into_resolution <- lift_before_7e(notes, notes_raw_542a, p, o, "542a", bar, 1.5)
  # How long the resolution SOUNDS (release minus onset), against the
  # dissonance quaver (x/1 onset to resolution onset). < 1 = resolution
  # shorter than the dissonance (strong-weak). Used for the verdicts instead
  # of the IOI ratio, whose resolution IOI includes any stop after it.
  res_hold <- hold_of_7e_checked(notes, p, o, "542a", bar, 1.5, min_pitches = 1)$hold_sec
  res_to_diss <- if (is.finite(res_hold) && is.finite(ioi_dissonance) && ioi_dissonance > 0) res_hold / ioi_dissonance else NA_real_
  res_release_pct <- if (is.finite(res_hold) && is.finite(ioi_resolution) && ioi_resolution > 0) 100 * res_hold / ioi_resolution else NA_real_
  artic_resolution <- articulation_at_7e(features, p, o, "542a", bar, 1.5)
  artic_resolution <- if (length(artic_resolution) > 0) median(artic_resolution) else NA_real_
  silence_after <- silence_after_7e(notes, p, o, "542a", bar, 1.5, notes_all = notes_raw_542a)
  tibble(performer = p, organ = o, bar = bar,
         ioi_dissonance_sec = ioi_dissonance, ioi_resolution_sec = ioi_resolution,
         dissonance_resolution_ratio = ratio,
         lift_into_resolution_sec = lift_into_resolution,
         resolution_hold_sec = res_hold,
         resolution_to_dissonance = res_to_diss,
         resolution_release_pct_of_ioi = res_release_pct,
         artic_resolution_into_next = artic_resolution,
         silence_after_resolution_sec = silence_after)
}

grid <- expand_grid(players, bar = ALL_BARS)
setN <- pmap_dfr(list(grid$performer, grid$organ, grid$bar), compute_bar)

# Silence beyond the WRITTEN rest. The score has different rests after the
# resolutions (bar 14: 0.625 beats; 24: 0.25; 15 and 44: 0.125; 9 and 25:
# none; 16: a note sounds across), so raw silence is not comparable between
# bars. Written rest = next written onset - latest written end of the
# resolution (score side, same for every player); converted at the local
# beat (one-beat spans only, window 8 widened to 16). If that beat is not
# measurable the silence is not computed. Used for every cross-bar silence
# comparison in the claim tests.
score_side <- notes_raw_542a %>% distinct(onset_beat, duration_beat, pitch_score)
written_rest <- tibble(bar = ALL_BARS) %>% mutate(written_rest_beats = map_dbl(bar, function(b) {
  t <- bar_beat_to_onset_beat("542a", b, 1.5)
  res_end <- max((score_side %>% filter(abs(onset_beat - t) < 1e-6) %>% mutate(e = onset_beat + duration_beat))$e)
  nxt <- min(score_side$onset_beat[score_side$onset_beat > t + 1e-6])
  max(0, nxt - res_end)
}))
beat_lens_542a <- beat_lengths_7e(beat_grid_7e(notes %>% filter(movement == "542a")))
local_beats <- pmap_dfr(list(setN$performer, setN$organ, setN$bar), function(p, o, br)
  as_tibble(local_beat_detail_7e(beat_lens_542a, p, o, bar_beat_to_onset_beat("542a", br, 1.5))))
setN <- setN %>% left_join(written_rest, by = "bar") %>% bind_cols(local_beats) %>%
  mutate(silence_beyond_written_sec = silence_after_resolution_sec - written_rest_beats * local_beat_sec)
write_csv(setN, output_path("organ_comparison", "summaries", "step7e_setN_resolutions.csv"))
cat("Rows:", nrow(setN), "\n")

cat("\nSpot check (bar 9, a few players):\n")
print(setN %>% filter(bar == 9, performer %in% c("01","02","17")) %>%
        select(performer, organ, dissonance_resolution_ratio, artic_resolution_into_next, silence_after_resolution_sec))

cat("\nGroup summary of dissonance/resolution ratio by bar and organ (median):\n")
print(setN %>% group_by(bar, organ) %>% summarise(n=sum(!is.na(dissonance_resolution_ratio)), median_ratio = median(dissonance_resolution_ratio, na.rm=TRUE), .groups="drop") %>% arrange(bar, organ))

cat("\nNA counts by bar/organ (coverage check):\n")
print(setN %>% group_by(bar, organ) %>% summarise(n_total=n(), n_ratio_na = sum(is.na(dissonance_resolution_ratio)), .groups="drop") %>% arrange(bar, organ))
