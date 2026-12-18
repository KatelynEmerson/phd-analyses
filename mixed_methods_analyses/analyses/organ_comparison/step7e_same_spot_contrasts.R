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
# Step 7e: SAME SPOT, DIFFERENT MEANS (KE, 18 Nov). Places where several players described the same spot, and
# chose different means (time before or after, a gap or a slur, steadiness or acceleration). Two outputs:
#  1. a small-multiples figure: one panel per spot, every player at Queens' (grey) with the claimants labelled;
#  2. a quick dispersion check: at each beat of a movement, how much players differ from one another
#     (timing: spread of log beat length / own basic beat; articulation: spread of the hands' lift into the beat),
#     and where the named spots sit in that distribution (percentile among all beats). A beat-level proxy for the
#     Chapter 4 point that shared models leave individual style unexplained, not Chapter 4's note-level models.
# Spread = interquartile range across players (at least 15 players at the beat). Timing is per written beat, so a span
# covering two beats (no onset on the second) is comparable with one-beat spans.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
MIN_S <- MIN_SEC_7E; MIN_T <- TIME_RATIO_HI_7E   # 20 ms (STEP7E_NO_MIN) and 1.02 (STEP7E_NO_TIME_MIN)
allnotes <- load_notes_7e()
na_all <- read_csv(file.path(root, "input", "notes.csv"), col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q")) %>%
  mutate(movement = recode(piece, "MendelssohnI" = "MI", "MendelssohnIV" = "MIV"))
fe <- load_features_7e() %>% filter(movement %in% c("542a", "MI")) %>% group_by(performer, organ, movement, onset_beat) %>%
  summarise(on = first(onset_asynchrony_spread_sec), off = first(offset_asynchrony_spread_sec), .groups = "drop")
BL <- list(); for (mv in c("542a", "MI")) BL[[mv]] <- beat_lengths_7e(beat_grid_7e(allnotes %>% filter(movement == mv)))
JV <- list(`542a` = rd("step7e_fantasia_joins_by_voice.csv"), MI = rd("step7e_MI_joins_by_voice.csv"))
HH <- list(`542a` = rd("step7e_fantasia_joins_hands.csv") %>% filter(score_voice == "Hands"), MI = rd("step7e_MI_joins_hands.csv") %>% filter(score_voice == "Hands"))
N <- rd("step7e_setN_resolutions.csv"); SO <- rd("step7e_setO_summary.csv"); M <- rd("step7e_setM_120_122.csv")
L32 <- rd("step7e_fantasia_21_late_32nd.csv"); MIC <- rd("step7e_MI_chord_holds.csv")

ob <- function(mv, x) { s <- as.numeric(strsplit(x, "/")[[1]]); bar_beat_to_onset_beat(mv, s[1], s[2]) }
nn <- function(...) { x <- c(...); if (length(x) == 0 || any(is.na(x))) NA else TRUE }
f2 <- function(x, k = 2) ifelse(is.na(x) | !is.finite(x), "NA", formatC(x, format = "f", digits = k))
ms <- function(x) ifelse(is.na(x) | !is.finite(x), "NA", paste0(round(1000 * x), " ms"))
MB <- function(p, o, mv) median(BL[[mv]]$beat_length_sec[BL[[mv]]$performer == p & BL[[mv]]$organ == o])
SPAN <- function(p, o, mv, a, b) span_ratio_7e(allnotes, p, o, mv, ob(mv, a), ob(mv, b), MB(p, o, mv))
GAP <- function(p, o, mv, x) { s <- as.numeric(strsplit(x, "/")[[1]]); t <- ob(mv, x)
  d <- local_beat_detail_7e(BL[[mv]], p, o, t)
  lb_log_add_7e(p, o, x, d$local_beat_n_spans, d$local_beat_window)
  silence_before_beyond_written_7e(allnotes %>% filter(performer == p, organ == o, movement == mv), na_all %>% filter(performer == p, organ == o, movement == mv),
    p, o, mv, s[1], s[2], d$local_beat_sec) }
SPR <- function(p, o, mv, x, w = "on") { v <- fe[[w]][fe$performer == p & fe$organ == o & fe$movement == mv & abs(fe$onset_beat - ob(mv, x)) < 1e-6]; if (length(v)) v[1] else NA_real_ }
USPR <- function(p, o, mv, w = "on") median(fe[[w]][fe$performer == p & fe$organ == o & fe$movement == mv], na.rm = TRUE)
UH <- function(p, o, mv) median(HH[[mv]]$lift_sec[HH[[mv]]$performer == p & HH[[mv]]$organ == o])
UV <- function(p, o, mv, v) { x <- JV[[mv]]$lift_sec[JV[[mv]]$performer == p & JV[[mv]]$organ == o & JV[[mv]]$score_voice == v]; if (length(x) < 5) NA_real_ else median(x) }
LIFTS <- function(p, o, mv, voices, from, to, by = "next") { d <- JV[[mv]] %>% filter(performer == p, organ == o, score_voice %in% voices)
  k <- if (by == "next") d$next_onset_beat else d$onset_beat; d$lift_sec[k >= ob(mv, from) - 1e-6 & k <= ob(mv, to) + 1e-6] }
HL <- function(p, o, mv, from, to) { d <- HH[[mv]] %>% filter(performer == p, organ == o); d$lift_sec[d$next_onset_beat >= ob(mv, from) - 1e-6 & d$next_onset_beat <= ob(mv, to) + 1e-6] }
gN <- function(p, o, bar, col) {
  idx <- which(N$performer == p & N$organ == o & N$bar == bar)
  v <- if (length(idx)) N[[col]][idx[1]] else NA_real_
  if (col %in% c("local_beat_sec", "silence_beyond_written_sec") && length(idx) && "local_beat_n_spans" %in% names(N))
    lb_log_add_7e(p, o, sprintf("bar %s", bar), N$local_beat_n_spans[idx[1]], N$local_beat_window[idx[1]])
  if (col %in% c("silence_beyond_written_sec", "lift_into_resolution_sec", "silence_after_resolution_sec") && !is.na(v) && (v < -MAX_PLAUSIBLE_OVERLAP_SEC || v > MAX_PLAUSIBLE_SILENCE_SEC)) NA_real_ else v }
gS <- function(p, o, col) { v <- SO[[col]][SO$performer == p & SO$organ == o]; if (length(v)) v[1] else NA_real_ }
gM <- function(p, o, col) { v <- M[[col]][M$performer == p & M$organ == o]; if (length(v)) v[1] else NA_real_ }
md <- function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
both <- function(fn) paste(sapply(c("E", "Q"), function(o) paste0(o, ": ", fn(o))), collapse = " | ")

source("analyses/_figure_file.R")
OWN <- rd("step7e_setM_own_baselines.csv"); FJ <- rd("step7e_fugue_joins_by_voice.csv"); FH <- rd("step7e_fugue_joins_hands.csv") %>% filter(score_voice == "Hands")
BL[["542b"]] <- beat_lengths_7e(beat_grid_7e(allnotes %>% filter(movement == "542b")))
HH[["542b"]] <- FH
gO <- function(p, o, col) { v <- OWN[[col]][OWN$performer == p & OWN$organ == o]; if (length(v)) v[1] else NA_real_ }
PLAYERS <- sort(unique(allnotes$performer)); mvF <- "542a"; mvM <- "MI"

## ---------------- 1. small multiples ----------------
spots <- list(
  list(id = "a", title = "Fantasia 44: the chord pair", x = "silence after it (s)", y = "gap into the second chord (ms)",
       fx = function(p, o) gN(p, o, 44, "silence_beyond_written_sec"), fy = function(p, o) 1000 * gN(p, o, 44, "lift_into_resolution_sec"),
       who = c("17", "09", "21", "11", "26")),
  list(id = "b", title = "Fantasia 9: the first arrival", x = "time on the beat before (x basic beat)", y = "silence after 9 (s)",
       fx = function(p, o) SPAN(p, o, mvF, "8/4", "9/1"), fy = function(p, o) gN(p, o, 9, "silence_beyond_written_sec"),
       who = c("25", "02", "21", "26", "11")),
  list(id = "c", title = "Fantasia 31-35: into the diminished chord", x = "beat variation 31-34 (CV %)", y = "break before 35/1 (s)",
       fx = function(p, o) gS(p, o, "cv_31_34"), fy = function(p, o) gS(p, o, "silence_before_35"),
       who = c("27", "19", "30", "25", "15", "13")),
  list(id = "d", title = "Fantasia 20-21: the E flat minor shock", x = "time into 21/1 (x basic beat)", y = "gap before 21/1 (ms)",
       fx = function(p, o) SPAN(p, o, mvF, "20/4", "21/1"), fy = function(p, o) 1000 * GAP(p, o, mvF, "21/1"),
       who = c("23", "19", "08", "09")),
  list(id = "e", title = "MI 120-121: into the fermata", x = "slowing in 120 (x 117-119 beats)", y = "hold of the 121 chord (beats)",
       fx = function(p, o) gM(p, o, "slowing_ratio_120"), fy = function(p, o) gO(p, o, "hold_121_beats"),
       who = c("01", "05", "26", "17", "06")),
  list(id = "f", title = "Fugue 39-42: chromatic line against repeated notes", x = "lift in the chromatic rise (ms)", y = "lift at the repeated notes (ms)",
       fx = function(p, o) { d <- FJ %>% filter(performer == p, organ == o, in_39_42, join_class == "chromatic rise"); if (nrow(d) < 3) NA_real_ else 1000 * median(d$lift_sec) },
       fy = function(p, o) { d <- FJ %>% filter(performer == p, organ == o, in_39_42, join_class == "repeated note"); if (nrow(d) < 2) NA_real_ else 1000 * median(d$lift_sec) },
       who = c("22", "06", "02")))
pts <- map_dfr(spots, function(s) map_dfr(c("E", "Q"), function(o) tibble(spot = s$id, title = s$title, xlab = s$x, ylab = s$y, organ = o, performer = PLAYERS,
  x = map_dbl(PLAYERS, ~ tryCatch(as.numeric(s$fx(.x, o))[1], error = function(e) NA_real_)), y = map_dbl(PLAYERS, ~ tryCatch(as.numeric(s$fy(.x, o))[1], error = function(e) NA_real_)),
  claimant = PLAYERS %in% s$who)))
write_csv(pts, output_path("organ_comparison", "summaries", "step7e_same_spot_points.csv"))
draw <- function(org) {
  d <- pts %>% filter(organ == org, !is.na(x), !is.na(y)) %>% mutate(strip = paste0(title, "\nx: ", xlab, "\ny: ", ylab)) %>% mutate(strip = factor(strip, levels = unique(strip[order(spot)])))
  med <- d %>% group_by(strip) %>% summarise(mx = median(x), my = median(y), .groups = "drop")
  ggplot(d, aes(x, y)) +
    geom_vline(data = med, aes(xintercept = mx), colour = "grey75", linetype = "dashed", linewidth = 0.4) +
    geom_hline(data = med, aes(yintercept = my), colour = "grey75", linetype = "dashed", linewidth = 0.4) +
    geom_point(data = d %>% filter(!claimant), colour = "grey70", size = 1.6) +
    geom_point(data = d %>% filter(claimant), colour = "#2a78d6", size = 2.6) +
    geom_text(data = d %>% filter(claimant), aes(label = performer), colour = "grey15", size = 2.6, vjust = -0.9) +
    facet_wrap(~ strip, scales = "free", ncol = 3) + scale_x_continuous(expand = expansion(mult = 0.14)) + scale_y_continuous(expand = expansion(mult = 0.14)) +
    labs(title = sprintf("Same spot, different means (%s)", if (org == "Q") "Queens'" else "Emmanuel"),
         subtitle = "Every player (grey); the players who described the spot in blue, labelled. Dashed lines: the group median. Axes differ by panel (see each title).",
         x = NULL, y = NULL) +
    theme_minimal(base_size = 9.5) + theme(panel.grid.minor = element_blank(), strip.text = element_text(size = 8, hjust = 0), plot.title.position = "plot")
}
for (org in c("Q", "E")) { f <- output_path("organ_comparison", "figures", "organ_differences", sprintf("step7e_same_spot_contrasts_%s.png", org))
  save_figure(f, draw(org), width = 11, height = 7, dpi = 300, bg = "white"); save_figure(sub("\\.png$", ".pdf", f), draw(org), width = 11, height = 7) }

## ---------------- 2. dispersion at each beat ----------------
iqr <- function(x) { x <- x[is.finite(x)]; if (length(x) < 15) NA_real_ else unname(quantile(x, .75) - quantile(x, .25)) }
disp <- map_dfr(c("542a", "542b", "MI"), function(mv) map_dfr(c("E", "Q"), function(o) {
  b <- BL[[mv]] %>% filter(organ == o) %>% group_by(performer) %>% mutate(pb = beat_length_sec / duration_beats, lr = log(pb / median(pb[duration_beats > 0.99 & duration_beats < 1.01])))   # per written beat, so spans of 2 beats (no onset on the 2nd) compare with 1-beat spans %>% ungroup()
  tdis <- b %>% mutate(ob = round(onset_beat, 3)) %>% group_by(ob) %>% summarise(bar = first(bar), beat = first(beat_in_bar), n_t = sum(is.finite(lr)), timing_iqr = iqr(lr), .groups = "drop")
  h <- HH[[mv]] %>% filter(organ == o) %>% mutate(ob = round(floor(next_onset_beat + 1e-6), 3)) %>% group_by(performer, ob) %>% summarise(l = median(lift_sec), .groups = "drop")
  adis <- h %>% group_by(ob) %>% summarise(n_a = n(), artic_iqr_ms = 1000 * iqr(l), .groups = "drop")
  full_join(tdis, adis, by = "ob") %>% mutate(movement = mv, organ = o) }))
pct_rank <- function(v, x) if (is.na(x)) NA_real_ else round(100 * mean(v[is.finite(v)] < x))
named <- tribble(~movement, ~label, ~pos,
  "542a", "8/4 (into 9)", "8/4", "542a", "9/1", "9/1", "542a", "9/2 (after 9)", "9/2", "542a", "20/4 (into 21)", "20/4", "542a", "21/1", "21/1",
  "542a", "34/4 (into 35)", "34/4", "542a", "35/1", "35/1", "542a", "44/1", "44/1", "542a", "44/2 (after 44)", "44/2",
  "MI", "120/4 (into 121)", "120/4", "MI", "121/1 (the fermata)", "121/1",
  "542b", "39/1", "39/1", "542b", "40/1", "40/1", "542b", "41/1", "41/1", "542b", "42/1", "42/1")
look <- function(mv, org, pos, col) { d <- disp[disp$movement == mv & disp$organ == org, ]; x <- d[[col]][abs(d$ob - round(ob(mv, pos), 3)) < 1e-3]
  x <- if (length(x)) x[1] else NA_real_; c(value = x, pct = pct_rank(d[[col]], x), n = sum(is.finite(d[[col]]))) }
res <- tidyr::crossing(named, organ = c("E", "Q")) %>% mutate(
  t = pmap(list(movement, organ, pos), ~ look(..1, ..2, ..3, "timing_iqr")), a = pmap(list(movement, organ, pos), ~ look(..1, ..2, ..3, "artic_iqr_ms")),
  timing_iqr = map_dbl(t, "value"), timing_pct = map_dbl(t, "pct"), artic_iqr_ms = map_dbl(a, "value"), artic_pct = map_dbl(a, "pct"), beats_in_movement = map_dbl(t, "n")) %>%
  select(-t, -a) %>% arrange(match(movement, c("542a", "MI", "542b")), organ)
write_csv(disp, output_path("organ_comparison", "summaries", "step7e_beat_dispersion.csv"))
write_csv(res, output_path("organ_comparison", "summaries", "step7e_same_spot_dispersion.csv"))
cat("\nHow much players differ at the named spots (percentile among all beats of the movement; 90 = more than at 90% of beats):\n")
print(as.data.frame(res %>% select(movement, label, organ, timing_iqr, timing_pct, artic_iqr_ms, artic_pct) %>% mutate(timing_iqr = round(timing_iqr, 2), artic_iqr_ms = round(artic_iqr_ms))))
cat("\nMovement medians of the spreads:\n"); print(as.data.frame(disp %>% group_by(movement, organ) %>% summarise(timing = round(median(timing_iqr, na.rm = TRUE), 3), artic_ms = round(median(artic_iqr_ms, na.rm = TRUE)), .groups = "drop")))
