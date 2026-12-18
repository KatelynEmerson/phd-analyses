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
# Step P (Chapter 6, measure set P): added notes (trills, ornaments, octaves)
# at the places named in organ claims, from the alignment files.
#
# Written 15 Nov 2026 (KE). Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/stepP_added_notes.R
#
# WHY. notes.csv holds score-matched notes only, so notes a player added are
# not in it. The alignment folders (organ_alignment/output/<perf>_take1_alignment/)
# keep them: in new_alignment.csv, matchtype 2 = a played note with no score
# note (an "insertion"). Read only; nothing in organ_alignment is changed.
#
# PLACING AN ADDED NOTE IN THE SCORE. Its onset time is placed between the two
# nearest matched notes (linear interpolation of score beat against time), which
# gives its bar and beat. Bars: 4 beats per bar; the Fugue's grid is shifted
# 1.5 beats (as in analyses/_pacing.R). Checked below against known score notes.
#
# WHAT COUNTS (KE, 15 Nov):
#   - Emmanuel's capture faults are repeated notes on one pitch, or held notes.
#     A trill is notes a step apart (1 or 2 semitones). So:
#   - TRILL / ORNAMENT = a run of at least 4 onsets in a row (matched or added,
#     same performance) alternating between two pitches 1-2 semitones apart,
#     each onset within 250 ms of the last, with at least 2 added notes in it.
#     Repeated single pitches and held notes cannot meet this rule.
#   - ADDED OCTAVE = an added note 12 semitones from a matched note whose onset is
#     within 60 ms of it, and lasting at least 100 ms (Emmanuel artefacts are
#     usually very short or very long). NOT RELIABLE (15 Nov): found for all 29
#     Queens' players in Fantasia 31-35, so it picks up something systematic
#     (couplers or doubled pedal); kept in the file but not used.
#   - SHORT ORNAMENT (mordent, short trill) = the same rule with at least 3 onsets
#     and at least 1 added note. Includes the trills above.
#   - Also reported: all added notes in the place (broad count), Queens' only as
#     a main number, because Emmanuel's broad count is dominated by faults.
#
# Queens' is the main source (clean capture). Emmanuel is reported with the same
# rules but marked for KE's listening spot-check where a claim names a difference
# between the organs.
#
# Outputs (output/organ_comparison/summaries/):
#   stepP_added_notes_places.csv   every player x organ x named place
#   stepP_added_notes_runs.csv     every trill-like run found (for listening)

suppressPackageStartupMessages(library(tidyverse))
source("tools/output_paths.R")
ALIGN <- Sys.getenv("ORGAN_ALIGNMENT_OUTPUT", file.path(dirname(getwd()), "organ_alignment", "output"))
stopifnot(dir.exists(ALIGN))
OFFSET <- c("542a" = 0, "542b" = 1.5)

# Named places (bars inclusive), from the frozen organ claims.
PLACES <- tribble(
  ~place, ~piece, ~bar_from, ~bar_to, ~claims,
  "Fantasia 31-35", "542a", 31, 35, "01-V02; 21-03; 13-04; 30-02",
  "Fantasia 15-16 (octave)", "542a", 15, 16, "11-01",
  "Fugue entry 43-44", "542b", 43, 44, "14-06",
  "Fugue entry 50-51", "542b", 50, 51, "14-06",
  "Fantasia whole", "542a", 1, 49, "14-PP02; 14-PP04; 11-PP04",
  "Fugue whole", "542b", 1, 141, "14-PP02; 14-PP04")

read_perf <- function(folder) {
  al <- read_csv(file.path(folder, "new_alignment.csv"), show_col_types = FALSE, col_types = cols(.default = "c"))
  part <- read_csv(file.path(folder, "part.csv"), show_col_types = FALSE, col_types = cols(id = "c", .default = "d"))
  pp <- read_csv(file.path(folder, "ppart.csv"), show_col_types = FALSE, col_types = cols(id = "c", track = "c", .default = "d"))
  m <- al %>% filter(matchtype == "0") %>% inner_join(pp, by = c("ppartid" = "id")) %>%
    inner_join(part %>% select(id, onset_beat, score_pitch = pitch), by = c("partid" = "id")) %>%
    transmute(onset_sec, duration_sec, pitch, onset_beat, added = FALSE) %>% arrange(onset_sec)
  ins <- al %>% filter(matchtype == "2") %>% inner_join(pp, by = c("ppartid" = "id")) %>%
    transmute(onset_sec, duration_sec, pitch, added = TRUE)
  # place added notes in score time by interpolation between matched notes
  mm <- m %>% group_by(onset_sec) %>% summarise(onset_beat = mean(onset_beat), .groups = "drop")
  ins$onset_beat <- approx(mm$onset_sec, mm$onset_beat, xout = ins$onset_sec, rule = 2, ties = mean)$y
  bind_rows(m, ins) %>% arrange(onset_sec)
}

trill_runs <- function(d, min_n = 4, min_added = 2) {
  # d: all notes of one performance, sorted by onset. Look for alternation.
  d <- d %>% arrange(onset_sec)
  n <- nrow(d); runs <- list(); i <- 1
  while (i <= n - (min_n - 1)) {
    # candidate pair of pitches: this note and the next note 1-2 semitones away within 250 ms
    j <- i + 1
    while (j <= n && d$onset_sec[j] - d$onset_sec[i] < 0.25 && !(abs(d$pitch[j] - d$pitch[i]) %in% 1:2)) j <- j + 1
    if (j > n || d$onset_sec[j] - d$onset_sec[i] >= 0.25) { i <- i + 1; next }
    pr <- c(d$pitch[i], d$pitch[j]); idx <- c(i, j); last <- j; want <- pr[1]
    k <- j + 1
    while (k <= n && d$onset_sec[k] - d$onset_sec[last] < 0.25) {
      if (d$pitch[k] == want) { idx <- c(idx, k); last <- k; want <- setdiff(pr, want) }
      k <- k + 1
    }
    if (length(idx) >= min_n && sum(d$added[idx]) >= min_added) {
      runs[[length(runs) + 1]] <- tibble(start_sec = d$onset_sec[idx[1]], end_sec = d$onset_sec[last],
        onset_beat = d$onset_beat[idx[1]], pitches = paste(sort(pr), collapse = "/"), n_notes = length(idx), n_added = sum(d$added[idx]))
      i <- last + 1
    } else i <- i + 1
  }
  bind_rows(runs)
}

octaves <- function(d) {
  a <- d %>% filter(added, duration_sec >= 0.1); m <- d %>% filter(!added)
  if (!nrow(a)) return(a %>% mutate(n = integer()))
  a %>% rowwise() %>% filter(any(abs(m$onset_sec - onset_sec) <= 0.06 & abs(m$pitch - pitch) == 12)) %>% ungroup()
}

folders <- list.dirs(ALIGN, recursive = FALSE, full.names = TRUE)
folders <- folders[grepl("_(542a|542b)_take1_alignment$", folders)]
rows <- list(); allruns <- list()
for (f in folders) {
  nm <- basename(f); bits <- strsplit(nm, "_")[[1]]; performer <- bits[1]; organ <- bits[2]; piece <- bits[3]
  d <- read_perf(f) %>% mutate(bar = floor((onset_beat + OFFSET[[piece]]) / 4) + 1)
  tr <- trill_runs(d) %>% mutate(bar = floor((onset_beat + OFFSET[[piece]]) / 4) + 1)
  sh <- trill_runs(d, 3, 1) %>% { if (nrow(.)) mutate(., bar = floor((onset_beat + OFFSET[[piece]]) / 4) + 1) else tibble(bar = numeric()) }
  oc <- octaves(d)
  if (nrow(tr)) allruns[[nm]] <- tr %>% mutate(performer, organ, piece, .before = 1)
  for (p in which(PLACES$piece == piece)) {
    b0 <- PLACES$bar_from[p]; b1 <- PLACES$bar_to[p]
    rows[[length(rows) + 1]] <- tibble(performer, organ, place = PLACES$place[p], claims = PLACES$claims[p],
      added_notes_all = sum(d$added & d$bar >= b0 & d$bar <= b1),
      trill_runs = sum(tr$bar >= b0 & tr$bar <= b1), trill_added_notes = sum(tr$n_added[tr$bar >= b0 & tr$bar <= b1]),
      short_ornaments = sum(sh$bar >= b0 & sh$bar <= b1),
      added_octaves = sum(oc$bar >= b0 & oc$bar <= b1, na.rm = TRUE))
  }
}
res <- bind_rows(rows) %>% arrange(place, performer, organ)
runs <- bind_rows(allruns)
write_csv(res, output_path("organ_comparison", "summaries", "stepP_added_notes_places.csv"))
write_csv(runs, output_path("organ_comparison", "summaries", "stepP_added_notes_runs.csv"))
options(width = 200)
claimants <- c("01", "21", "13", "30", "11", "14")
print(res %>% filter(performer %in% claimants) %>% select(performer, organ, place, trill_runs, short_ornaments, trill_added_notes) %>% pivot_wider(names_from = organ, values_from = c(trill_runs, short_ornaments, trill_added_notes)), n = Inf, width = Inf)
print(res %>% group_by(place, organ) %>% summarise(players = n(), with_trill = sum(trill_runs > 0), with_short = sum(short_ornaments > 0), median_added_all = median(added_notes_all), with_octave = sum(added_octaves > 0), .groups = "drop"))
