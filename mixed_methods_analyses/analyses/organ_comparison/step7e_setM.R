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
# Step 7e: Set M (MI 120-122 standard set, Point 9) for every player at both organs.
#
# Chorale-gap caution (KE, 16 Nov 2026): Emmanuel's MIDI captured only one
# manual, so the quiet chorale re-entry (often on a different manual) is
# frequently missing timing data there for several bars after the climax
# chord. "Silence before the chorale" is therefore only accepted when the
# WRITTEN note immediately following the chord (by score position, not
# whichever note eventually got captured) itself has a captured onset --
# i.e. we have both the before (chord release) and the after (chorale's own
# first note) notes. Where that immediate next written note has no timing,
# the value is NA with reason "not captured at Emmanuel (single-manual gap)",
# not a guess from a later, unrelated captured note. Queens' is the primary
# source for this sub-measure throughout; Emmanuel is reported only where it
# passes this check.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")

notes <- load_notes_7e()
grid <- beat_grid_7e(notes %>% filter(movement == "MI"))
beat_lens <- beat_lengths_7e(grid)
players <- notes %>% filter(movement == "MI") %>% distinct(performer, organ)

# Full written score (every note the score has, whether or not it was
# captured), scoped to MI, so we can find "the very next written note" even
# when it has no timing.
score_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_raw_all <- read_csv(
  file.path(score_root, "input", "notes.csv"),
  col_select = c("performance", "performer", "organ", "piece", "take",
                 "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE
) %>%
  filter(take == "take1", organ %in% c("E", "Q"), piece == "MendelssohnI")

compute_one <- function(p, o) {
  # The 121 hold is divided by the mean of one-beat spans in 117-119. A two-beat
  # span (117/1, where the next captured beat is 117/3) is not one of those beats.
  # The slowing ratio keeps the unfiltered means: it is not the hold.
  w119 <- beat_lens %>% filter(performer == p, organ == o, bar >= 117, bar <= 119)
  mean_117_119 <- mean(one_beat_spans_7e(w119)$beat_length_sec, na.rm = TRUE)
  mean_117_119_all <- mean(w119$beat_length_sec, na.rm = TRUE)
  mean_120 <- mean((beat_lens %>% filter(performer == p, organ == o, bar == 120))$beat_length_sec, na.rm = TRUE)
  hold_check <- hold_of_7e_checked(notes, p, o, "MI", 121, 1)
  hold_121 <- hold_check$hold_sec
  hold_status <- hold_check$status

  d_captured <- notes %>% filter(performer == p, organ == o, movement == "MI")
  d_all <- notes_raw_all %>% filter(performer == p, organ == o)
  ob121 <- bar_beat_to_onset_beat("MI", 121, 1)

  chord_notes <- d_captured %>% filter(near(onset_beat, ob121, tol = 0.05))
  chord_release <- if (nrow(chord_notes) > 0) release_of_7e(chord_notes$offset_sec) else NA_real_

  # The very next WRITTEN onset after the chord (score position), whether or
  # not it was captured.
  next_written <- d_all %>% filter(onset_beat > ob121 + 0.05) %>% distinct(onset_beat) %>% arrange(onset_beat)
  chorale_gap <- NA_real_
  chorale_gap_status <- "no written note after chord"
  if (nrow(next_written) > 0 && is.finite(chord_release)) {
    next_beat <- next_written$onset_beat[[1]]
    next_rows <- d_all %>% filter(near(onset_beat, next_beat, tol = 1e-6))
    if (any(is.finite(next_rows$onset_sec))) {
      next_onset_sec <- min(next_rows$onset_sec, na.rm = TRUE)
      chord_onset <- min(chord_notes$onset_sec, na.rm = TRUE)
      if (next_onset_sec <= chord_onset + 0.05) {
        # the chorale's first note is matched at the chord's own onset: a common
        # tone held over or an alignment match (22, Queens'), not an entry
        chorale_gap_status <- "chorale start matched at the chord's onset (common tone)"
      } else {
        chorale_gap <- next_onset_sec - chord_release
        chorale_gap_status <- "ok"
      }
    } else {
      chorale_gap_status <- "not captured (chorale on an uncaptured manual)"
    }
  }

  tibble(
    performer = p, organ = o,
    mean_beat_117_119 = mean_117_119,
    mean_beat_120 = mean_120,
    slowing_ratio_120 = mean_120 / mean_117_119_all,
    hold_121_sec = hold_121,
    hold_121_status = hold_status,
    chorale_gap_sec = chorale_gap,
    chorale_gap_status = chorale_gap_status
  )
}

setM <- map2_dfr(players$performer, players$organ, compute_one)
write_csv(setM, output_path("organ_comparison", "summaries", "step7e_setM_120_122.csv"))

cat("Status counts, by organ:\n")
print(setM %>% count(organ, chorale_gap_status))

cat("\nGroup summary, chorale_gap_sec by organ (status == ok only):\n")
print(setM %>% filter(chorale_gap_status == "ok") %>% group_by(organ) %>%
        summarise(n=n(), median=median(chorale_gap_sec), q1=quantile(chorale_gap_sec,.25), q3=quantile(chorale_gap_sec,.75)))

paired <- setM %>%
  select(performer, organ, slowing_ratio_120, hold_121_sec, chorale_gap_sec, chorale_gap_status) %>%
  pivot_wider(names_from = organ, values_from = c(slowing_ratio_120, hold_121_sec, chorale_gap_sec, chorale_gap_status))
write_csv(paired, output_path("organ_comparison", "summaries", "step7e_setM_120_122_paired.csv"))

n_q_gt_e <- sum(paired$chorale_gap_sec_Q > paired$chorale_gap_sec_E, na.rm = TRUE)
n_total <- sum(paired$chorale_gap_status_E == "ok" & paired$chorale_gap_status_Q == "ok")
cat("\nWait after fermata longer at Queens' than Emmanuel (both sides measurable):", n_q_gt_e, "of", n_total, "players\n")

cat("\nGroup summary, hold_121_sec by organ:\n")
print(setM %>% group_by(organ) %>% summarise(n=n(), median=median(hold_121_sec, na.rm=TRUE)))
cat("\nGroup summary, slowing_ratio_120 by organ:\n")
print(setM %>% group_by(organ) %>% summarise(n=n(), median=median(slowing_ratio_120, na.rm=TRUE)))
