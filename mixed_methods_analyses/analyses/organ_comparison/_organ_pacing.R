# Chapter 6 (organ comparison) beat grid: analyses/_pacing.R plus two rules (KE, 20 Nov 2026).
# Every organ_comparison script sources this file instead of analyses/_pacing.R. Other chapters are unchanged.
#  1. Same beats at both organs. A written beat's onset is kept only if that beat was captured at both organs
#     for that player and movement; spans are then timed between the kept onsets (so a hole at one organ is a
#     hole at both, and steps 1-2's one-beat spans are the same beats at both organs). Before this, Queens' movements included 6-18% extra beats
#     from passages Emmanuel did not record (other manuals, uncoupled pedal: e.g. Fantasia 9, 14, 23, 25;
#     MI 46-61), which were slower than the rest, so whole-movement tempo and CV compared different music.
#  2. Stray notes. At one organ, a beat with fewer than half its written notes captured, next to two written
#     beats with nothing captured (the edge of an uncaptured-manual passage), is treated as uncaptured: its
#     onset is a lone key (KE's 01 MI bar 46 example), not the beat.
# Earlier results: output/organ_comparison/before_same_beats_2026-11-20/.
source("analyses/_pacing.R")
.ch5_side <- function(b, nv, nc, dir) { o <- order(b); bb <- b[o]; v <- nv[o]; cc0 <- nc[o]; cv <- c(0, cumsum(v)); cc <- c(0, cumsum(cc0))
  if (dir > 0) { lo <- findInterval(bb + 1e-9, bb) + 1; hi <- findInterval(bb + 2 + 1e-9, bb) } else { lo <- findInterval(bb - 2 - 1e-9, bb) + 1; hi <- findInterval(bb - 1e-9, bb) }
  tot <- cv[hi + 1] - cv[lo]; capd <- cc[hi + 1] - cc[lo]; r <- ifelse(tot > 0, capd / tot, NA_real_); out <- r; out[o] <- r; out }
.ch5_islands_na <- function(notes) {
  isl <- notes %>% filter(take == "take1") %>% group_by(performer, organ, piece, onset_beat) %>%
    summarise(nv = n(), nc = sum(is.finite(onset_sec)), .groups = "drop") %>% group_by(performer, organ, piece) %>%
    mutate(after = .ch5_side(onset_beat, nv, nc, 1), before = .ch5_side(onset_beat, nv, nc, -1)) %>% ungroup() %>%
    filter(nc > 0, nc / nv < 0.5, coalesce(after, 1) == 0 | coalesce(before, 1) == 0) %>%
    transmute(performer, organ, piece, onset_beat, take = "take1", .island = TRUE)
  notes %>% left_join(isl, by = c("performer", "organ", "piece", "onset_beat", "take")) %>%
    mutate(onset_sec = if_else(coalesce(.island, FALSE), NA_real_, onset_sec)) %>% select(-.island)
}
.beat_tempo_from_notes_orig <- beat_tempo_from_notes
beat_tempo_from_notes <- function(notes) {
  notes <- .ch5_islands_na(notes)
  cap <- notes %>% filter(take == "take1", organ %in% c("E", "Q")) %>% group_by(performer, piece, onset_beat, organ) %>%
    summarise(.c = any(is.finite(onset_sec)), .groups = "drop") %>% group_by(performer, piece) %>% mutate(.norg = n_distinct(organ)) %>%
    group_by(performer, piece, onset_beat) %>% summarise(.keep = first(.norg) < 2 | (n_distinct(organ[.c]) == 2), .groups = "drop")
  notes <- notes %>% left_join(cap, by = c("performer", "piece", "onset_beat")) %>%
    mutate(onset_sec = if_else(take == "take1" & !coalesce(.keep, TRUE), NA_real_, onset_sec)) %>% select(-.keep)
  .beat_tempo_from_notes_orig(notes)
}
