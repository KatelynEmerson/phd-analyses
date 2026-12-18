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
# Step 7e: named places in the Fantasia outside sets N and O, for every
# player at both organs (so each claimant can be read against their own
# playing and, beside it, the group). Spans are timed between onsets that
# exist in the score (the beat grid has holes at 20/1, 20/2, 24/2) and
# scaled to the player's basic pace (median Fantasia beat at that organ).
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
notes <- load_notes_7e(); features <- load_features_7e()
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_all <- read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
vmap <- voice_map_7e(features, "542a")
players <- notes %>% filter(movement == "542a") %>% distinct(performer, organ)
beats <- beat_lengths_7e(beat_grid_7e(notes %>% filter(movement == "542a")))
pstats <- beats %>% group_by(performer, organ) %>% summarise(median_beat_sec = median(beat_length_sec), .groups = "drop")
b <- function(bar, beat) bar_beat_to_onset_beat("542a", bar, beat)

# Span anchors (bar, beat): consecutive pairs give the spans.
anchors <- list(
  p20_25 = c("20/2.25","20/3","20/4","21/1","21/2","21/3","21/4","22/1","22/2","22/3","22/4","23/1","23/2","23/3","23/4","24/1","24/3","24/4","25/1"),
  half_21_23 = c("21/2","21/2.5","21/3","21/3.5","21/4","21/4.5","22/1","22/1.5","22/2","22/2.5","22/3","22/3.5","22/4","22/4.5","23/1","23/1.5","23/2","23/2.5","23/3","23/3.5","23/4","23/4.5","24/1"),
  p34_37 = c("34/4","35/1","35/2.5","35/3","35/4","36/1","36/2","36/3","36/4","37/1"),
  p42_45 = c("42/4","43/1","43/2","43/3","43/4","44/1","44/1.5","44/2","44/3","44/4","45/1"),
  p14_17 = c("14/4","15/1","15/1.5","15/2","15/3","15/4","16/1","16/1.5","16/2","16/3","16/4","17/1"),
  p8_9 = c("8/4","8/4.625","9/1"),
  p37_40 = c("37/1","37/2","37/3","37/4","38/1","38/2","38/3","38/4","39/1","39/2","39/3","39/4","40/1","40/2","40/3","40/4","41/1")
)
parse_bb <- function(x) { s <- strsplit(x, "/")[[1]]; b(as.numeric(s[1]), as.numeric(s[2])) }

spans <- map2_dfr(players$performer, players$organ, function(p, o) {
  mb <- pstats$median_beat_sec[pstats$performer == p & pstats$organ == o]
  imap_dfr(anchors, function(a, grp) {
    pos <- vapply(a, parse_bb, numeric(1))
    tibble(group = grp, from = a[-length(a)], to = a[-1], from_beat = pos[-length(pos)], to_beat = pos[-1]) %>%
      mutate(ratio = map2_dbl(from_beat, to_beat, ~ span_ratio_7e(notes, p, o, "542a", .x, .y, mb)))
  }) %>% mutate(performer = p, organ = o, median_beat_sec = mb)
})

sil_points <- c("21/1","22/1","23/1","24/1","25/1","35/1","36/1","37/1","39/1","38/1","40/1")
silences <- map2_dfr(players$performer, players$organ, function(p, o) {
  tibble(point = sil_points) %>% mutate(
    det = map(point, function(pt) { s <- strsplit(pt, "/")[[1]]; local_beat_detail_7e(beats, p, o, b(as.numeric(s[1]), as.numeric(s[2]))) }),
    local_beat_sec = map_dbl(det, "local_beat_sec"),
    local_beat_n_spans = map_int(det, "local_beat_n_spans"),
    local_beat_window = map_int(det, "local_beat_window"),
    silence_before = map2_dbl(point, local_beat_sec, function(pt, lb) { s <- strsplit(pt, "/")[[1]]
      silence_before_beyond_written_7e(notes, notes_all, p, o, "542a", as.numeric(s[1]), as.numeric(s[2]), lb) }),
    performer = p, organ = o) %>% select(-det)
})

joins <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, vmap, p, o, "542a", 0, 1e6) %>% mutate(performer = p, organ = o))
hvmap <- hands_vmap_7e(vmap)
hands <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, hvmap, p, o, "542a", 0, 1e6) %>% mutate(performer = p, organ = o))
write_csv(hands, output_path("organ_comparison", "summaries", "step7e_fantasia_joins_hands.csv"))

leads <- map2_dfr(players$performer, players$organ, function(p, o)
  pedal_lead_7e(notes, vmap, p, o, "542a", 0, 1e6) %>% mutate(performer = p, organ = o))

# 23: first demisemiquaver of 21 against its place at the local tempo
late32 <- map2_dfr(players$performer, players$organ, function(p, o) {
  t0 <- onset_at_7e(notes, p, o, "542a", b(21, 1)); t1 <- onset_at_7e(notes, p, o, "542a", b(21, 1.25))
  t2 <- onset_at_7e(notes, p, o, "542a", b(21, 3)); t3 <- onset_at_7e(notes, p, o, "542a", b(21, 4))
  tibble(performer = p, organ = o, delay_ratio_21_32nd = if (any(is.na(c(t0, t1, t2, t3)))) NA_real_ else (t1 - t0) / (0.25 * (t3 - t2)))
})

async_points <- c("15/1.5","44/1","44/1.5","35/1","21/1","36/1")
fe <- features %>% filter(movement == "542a")
asyn <- map2_dfr(players$performer, players$organ, function(p, o) {
  d <- fe %>% filter(performer == p, organ == o)
  per_onset <- d %>% group_by(onset_beat) %>% summarise(on = first(onset_asynchrony_spread_sec), off = first(offset_asynchrony_spread_sec), .groups = "drop")
  tibble(point = async_points) %>% mutate(
    pos = map_dbl(point, parse_bb),
    onset_spread_sec = map_dbl(pos, ~ { v <- per_onset$on[abs(per_onset$onset_beat - .x) < 1e-6]; if (length(v) == 0) NA_real_ else v[[1]] }),
    offset_spread_sec = map_dbl(pos, ~ { v <- per_onset$off[abs(per_onset$onset_beat - .x) < 1e-6]; if (length(v) == 0) NA_real_ else v[[1]] }),
    usual_onset_spread_sec = median(per_onset$on, na.rm = TRUE), usual_offset_spread_sec = median(per_onset$off, na.rm = TRUE),
    performer = p, organ = o)
})
write_csv(asyn, output_path("organ_comparison", "summaries", "step7e_fantasia_asynchrony.csv"))
cat("\nAsynchrony at named points (ms), group medians:\n")
print(asyn %>% group_by(point, organ) %>% summarise(n_on = sum(!is.na(onset_spread_sec)), on = 1000*median(onset_spread_sec, na.rm=TRUE), n_off = sum(!is.na(offset_spread_sec)), off = 1000*median(offset_spread_sec, na.rm=TRUE), usual_on = 1000*median(usual_onset_spread_sec), usual_off = 1000*median(usual_offset_spread_sec), .groups = "drop"))

write_csv(spans, output_path("organ_comparison", "summaries", "step7e_fantasia_spans.csv"))
write_csv(silences, output_path("organ_comparison", "summaries", "step7e_fantasia_silences.csv"))
write_csv(joins, output_path("organ_comparison", "summaries", "step7e_fantasia_joins_by_voice.csv"))
write_csv(leads, output_path("organ_comparison", "summaries", "step7e_fantasia_pedal_leads.csv"))
write_csv(late32, output_path("organ_comparison", "summaries", "step7e_fantasia_21_late_32nd.csv"))

cat("Coverage (non-NA spans) by group and organ:\n")
print(spans %>% group_by(group, organ) %>% summarise(n = sum(!is.na(ratio)), of = n(), med = median(ratio, na.rm = TRUE), .groups = "drop"))
cat("\nGroup medians, a few spans (ratio to basic pace):\n")
print(spans %>% filter(paste(from, to) %in% c("20/4 21/1", "21/4 22/1", "22/1 22/2", "23/4 24/1", "35/4 36/1", "43/2 43/3")) %>%
  group_by(from, to, organ) %>% summarise(n = sum(!is.na(ratio)), med = median(ratio, na.rm = TRUE), .groups = "drop"))
cat("\nSilences (beyond written), group medians:\n")
print(silences %>% group_by(point, organ) %>% summarise(n = sum(!is.na(silence_before)), med = median(silence_before, na.rm = TRUE), .groups = "drop") %>% pivot_wider(names_from = organ, values_from = c(n, med)))
cat("\nLate 32nd ratio (1 = on time), group:\n"); print(late32 %>% group_by(organ) %>% summarise(n = sum(!is.na(delay_ratio_21_32nd)), med = median(delay_ratio_21_32nd, na.rm = TRUE)))
