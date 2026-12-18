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
# Step 7e: the point lists KE agreed or changed (17 Nov), from the blind-review workbook's
# 'Point lists (no results)' sheet. One row per point, both organs. Minimum differences: 20 ms for joins and
# silences, 2% for time (KE, 17 Nov). Points with no stated direction are descriptive.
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
  # same plausibility rules as the other silence measures (a key held > 3 s, or a capture gap > 8 s, is not articulation)
  if (col %in% c("silence_beyond_written_sec", "lift_into_resolution_sec", "silence_after_resolution_sec") && !is.na(v) && (v < -MAX_PLAUSIBLE_OVERLAP_SEC || v > MAX_PLAUSIBLE_SILENCE_SEC)) NA_real_ else v }
gS <- function(p, o, col) {
  idx <- which(SO$performer == p & SO$organ == o)
  v <- if (length(idx)) SO[[col]][idx[1]] else NA_real_
  if (length(idx) && grepl("^silence_before_[0-9]+$", col)) {
    bar <- sub("silence_before_", "", col)
    nc <- paste0("local_beat_n_spans_", bar); wc <- paste0("local_beat_window_", bar)
    if (nc %in% names(SO)) lb_log_add_7e(p, o, sprintf("bar %s/1", bar), SO[[nc]][idx[1]], SO[[wc]][idx[1]])
  }
  if (length(idx) && col %in% c("silence_after_35_1", "time_35_to_upbeat_ratio", "local_beat_35") && "local_beat_35_n_spans" %in% names(SO))
    lb_log_add_7e(p, o, "35/1", SO$local_beat_35_n_spans[idx[1]], SO$local_beat_35_window[idx[1]])
  v
}
gM <- function(p, o, col) { v <- M[[col]][M$performer == p & M$organ == o]; if (length(v)) v[1] else NA_real_ }
md <- function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
both <- function(fn) paste(sapply(c("E", "Q"), function(o) paste0(o, ": ", fn(o))), collapse = " | ")
rows <- list()
add <- function(id, pt, sub, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e()); force(value); force(result); force(comparison); lb <- lb_log_take_7e(); rows[[length(rows) + 1]] <<- tibble(claim_id = id, point = pt, sub_prediction = sub,
  organ = "both", measure = measure, claimant_value = value, comparison = comparison, result = result, notes = notes,
  local_beat_n_spans = lb$local_beat_n_spans, local_beat_window = lb$local_beat_window) }
desc <- function(x) paste0("descriptive: ", x)

## ---------------- 09 (Fantasia) ----------------
p <- "09"; mv <- "542a"
pl <- list(c("20/4", "21/1"), c("22/1", "22/2"), c("24/1", "24/3"), c("35/1", "36/1"))
v <- sapply(pl, function(x) c(SPAN(p, "E", mv, x[1], x[2]), SPAN(p, "Q", mv, x[1], x[2])))
ok <- v[2, ] > v[1, ] * MIN_T; okm <- ok[!is.na(ok)]
add("09-V02", "F1 (= V1)", "More time at Queens' than at Emmanuel, beyond his overall slowing, at his named places", "H (span / his basic beat at each organ)",
    paste(sapply(seq_along(pl), function(i) sprintf("%s-%s E %s / Q %s", pl[[i]][1], pl[[i]][2], f2(v[1, i]), f2(v[2, i]))), collapse = "; "),
    "Q > E by > 2% at most measurable places", if (length(okm) == 0) "not measurable" else if (mean(okm) > 0.5) "holds" else "does not hold",
    sprintf("Q > E at %d of %d measurable places. Read against each organ's basic beat, so beyond his overall tempo.", sum(okm), length(okm)))
r <- po(function(o) { on15 <- SPAN(p, o, mv, "15/1", "15/1.5"); on16 <- SPAN(p, o, mv, "16/1", "16/1.5"); b15 <- SPAN(p, o, mv, "14/4", "15/1"); b16 <- SPAN(p, o, mv, "15/4", "16/1")
  g15 <- GAP(p, o, mv, "15/1"); g16 <- GAP(p, o, mv, "16/1"); s15 <- gN(p, o, 15, "silence_beyond_written_sec"); s16 <- gN(p, o, 16, "silence_beyond_written_sec")
  t <- c(on15 > on16 * MIN_T, b15 > b16 * MIN_T, g15 > g16 + MIN_S, s15 > s16 + MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V02", "F2 (= V2)", "15/1 emphasised more than 16/1: time on it, time or gap before it, or silence after its resolution", "H / I",
    both(function(o) sprintf("on 15/1 %s vs 16/1 %s; before %s vs %s; gap before %s vs %s; silence after %s vs %s", f2(SPAN(p, o, mv, "15/1", "15/1.5")), f2(SPAN(p, o, mv, "16/1", "16/1.5")),
      f2(SPAN(p, o, mv, "14/4", "15/1")), f2(SPAN(p, o, mv, "15/4", "16/1")), ms(GAP(p, o, mv, "15/1")), ms(GAP(p, o, mv, "16/1")), ms(gN(p, o, 15, "silence_beyond_written_sec")), ms(gN(p, o, 16, "silence_beyond_written_sec")))),
    "any of the four larger at 15 (2% / 20 ms)", verdict_7e(r$E, r$Q))
f3 <- function(o) { x <- c(SPAN(p, o, mv, "20/2.25", "20/3"), SPAN(p, o, mv, "20/3", "20/4")); if (any(is.na(x))) NA_real_ else mean(x) }
r <- po(function(o) { x <- f3(o); if (is.na(x)) NA else x < 2 - MIN_T })
add("09-V02", "F3", "Riding up the quarter figures: 20/2.25-20/4 shorter than his basic beat", "H", both(function(o) sprintf("%s (20/2.25-20/3 %s, 20/3-20/4 %s)", f2(f3(o)), f2(SPAN(p, o, mv, "20/2.25", "20/3")), f2(SPAN(p, o, mv, "20/3", "20/4")))), "< 0.98", verdict_7e(r$E, r$Q), "The figure starts at 20/2.25 (no note on 20/2).")
dbs <- c(19, 20, 22, 23, 24)
r <- po(function(o) { g <- GAP(p, o, mv, "21/1"); bf <- SPAN(p, o, mv, "20/4", "21/1"); on <- SPAN(p, o, mv, "21/1", "21/2")
  obf <- md(sapply(dbs, function(b) SPAN(p, o, mv, sprintf("%d/4", b - 1), sprintf("%d/1", b)))); oon <- md(sapply(dbs, function(b) SPAN(p, o, mv, sprintf("%d/1", b), sprintf("%d/2", b))))
  t <- c(g > MIN_S, bf > obf * MIN_T, on > oon * MIN_T); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V02", "F4", "Landing on the E flat at 21/1: a gap before it, or more time before or on it than at his other downbeats in 19-24", "H / I",
    both(function(o) sprintf("gap before 21/1 %s; before %s (others %s); on %s (others %s)", ms(GAP(p, o, mv, "21/1")), f2(SPAN(p, o, mv, "20/4", "21/1")),
      f2(md(sapply(dbs, function(b) SPAN(p, o, mv, sprintf("%d/4", b - 1), sprintf("%d/1", b))))), f2(SPAN(p, o, mv, "21/1", "21/2")), f2(md(sapply(dbs, function(b) SPAN(p, o, mv, sprintf("%d/1", b), sprintf("%d/2", b))))))),
    "gap > 20 ms, or time > 2% above his other downbeats", verdict_7e(r$E, r$Q))
dbrank <- function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, abs(beat_in_bar - 1) < 1e-6) %>% arrange(desc(beat_length_sec)); w <- which(d$bar == 22); if (length(w)) c(w, nrow(d)) else c(NA, nrow(d)) }
r <- po(function(o) { a <- c(SPAN(p, o, mv, "21/4", "22/1"), SPAN(p, o, mv, "22/1", "22/2"), GAP(p, o, mv, "22/1")); b <- c(SPAN(p, o, mv, "20/4", "21/1"), SPAN(p, o, mv, "21/1", "21/2"), GAP(p, o, mv, "21/1"))
  t <- c(a[1] > b[1] * MIN_T, a[2] > b[2] * MIN_T, a[3] > b[3] + MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V02", "F5", "22/1 a bigger moment than 21/1 (time before or on it, or gap before it); and its rank among his Fantasia downbeats", "H / I",
    both(function(o) { k <- dbrank(o); sprintf("22/1 before %s, on %s, gap %s vs 21/1 %s, %s, %s; 22/1 beat ranks %s of %s downbeats by length", f2(SPAN(p, o, mv, "21/4", "22/1")), f2(SPAN(p, o, mv, "22/1", "22/2")), ms(GAP(p, o, mv, "22/1")),
      f2(SPAN(p, o, mv, "20/4", "21/1")), f2(SPAN(p, o, mv, "21/1", "21/2")), ms(GAP(p, o, mv, "21/1")), k[1], k[2]) }),
    "any of the three larger at 22/1 than at 21/1", verdict_7e(r$E, r$Q), "'A far bigger deal' may also be dynamic or registration: not measurable.")
r <- po(function(o) { a <- md(c(SPAN(p, o, mv, "23/4", "24/1"), SPAN(p, o, mv, "24/1", "24/2"))); b <- md(c(SPAN(p, o, mv, "21/4", "22/1"), SPAN(p, o, mv, "22/1", "22/2")))
  sa <- GAP(p, o, mv, "24/1"); sb <- GAP(p, o, mv, "22/1"); t <- c(a < b / MIN_T, if (is.na(sa) || is.na(sb)) NA else sa <= sb + MIN_S); if (all(is.na(t))) NA else all(t, na.rm = TRUE) })
add("09-V02", "F6", "24 less than 22: less time around 24/1 and no more silence before it; the joins into 24/1 reported (legato or gapped)", "H / I / K",
    both(function(o) sprintf("time around 24/1 %s vs 22/1 %s; gap before 24/1 %s vs 22/1 %s; hands' lift into 24/1 %s (his usual %s)", f2(md(c(SPAN(p, o, mv, "23/4", "24/1"), SPAN(p, o, mv, "24/1", "24/2")))),
      f2(md(c(SPAN(p, o, mv, "21/4", "22/1"), SPAN(p, o, mv, "22/1", "22/2")))), ms(GAP(p, o, mv, "24/1")), ms(GAP(p, o, mv, "22/1")), ms(md(HL(p, o, mv, "24/1", "24/1"))), ms(UH(p, o, mv)))),
    "less time (2%) and no more silence (20 ms) at 24", verdict_7e(r$E, r$Q), "KE: a decrescendo by touch might be legato or more gapped, so the join is reported, not tested.")
c35 <- function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o); a <- mean(d$beat_length_sec[d$bar == 35]); core <- d %>% filter(bar >= 31, bar <= 34, !(bar == 31 & abs(beat_in_bar - 1) < 1e-6), !(bar == 34 & abs(beat_in_bar - 4) < 1e-6)); a / mean(core$beat_length_sec) }
stop35 <- function(o) { v <- sapply(paste0("silence_before_", 32:35), function(cn) gS(p, o, cn)); rt <- gS(p, o, "time_35_to_upbeat_ratio")
  t <- c(if (is.na(v[4]) || all(is.na(v[1:3]))) NA else v[4] > max(v[1:3], na.rm = TRUE) + MIN_S, rt > MIN_T); if (all(is.na(t))) NA else any(t, na.rm = TRUE) }
r <- po(function(o) { a <- stop35(o); b <- c35(o); if (is.na(a) || is.na(b)) NA else a && b > MIN_T })
add("09-V02", "F7", "A stop at 35 (KE's definition) and more time in bar 35 than in 31-34", "I / L",
    both(function(o) sprintf("stop at 35: %s (silence before 32/1-35/1 %s; 35/1 to the upbeat %s x steady); bar 35 beats %s x 31/2-34/3", ifelse(isTRUE(stop35(o)), "yes", ifelse(is.na(stop35(o)), "NA", "no")),
      paste(sapply(paste0("silence_before_", 32:35), function(cn) f2(gS(p, o, cn))), collapse = "/"), f2(gS(p, o, "time_35_to_upbeat_ratio")), f2(c35(o)))),
    "stop and > 1.02", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- SPAN(p, o, mv, "43/2", "43/3"); b <- SPAN(p, o, mv, "43/1", "43/2"); if (is.na(nn(a, b))) NA else a > MIN_T && a > b * MIN_T })
add("09-V01", "V3", "Breaking down into quavers on 43/2: beat 2 of 43 longer than his basic beat and than 43/1; the lift between the two quavers reported", "H / K",
    both(function(o) sprintf("43/2-43/3 %s vs 43/1-43/2 %s; lift 43/2 to 43/2.5 in the hands %s (usual %s)", f2(SPAN(p, o, mv, "43/2", "43/3")), f2(SPAN(p, o, mv, "43/1", "43/2")), ms(md(HL(p, o, mv, "43/2.5", "43/2.5"))), ms(UH(p, o, mv)))),
    "> 1.02 and > 43/1 by 2%", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- SPAN(p, o, mv, "43/2", "43/3"); b <- c(SPAN(p, o, mv, "43/1", "43/2"), SPAN(p, o, mv, "43/3", "43/4")); g <- GAP(p, o, mv, "43/3")
  t <- c(if (any(is.na(c(a, b)))) NA else a > max(b) * MIN_T, g > MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V01", "V4", "Arriving at the 6/4 on 43/3: more time into it than the beats either side, or a gap before it; 43/2 articulation and onset spread at 43/3 reported", "H / I / K / Q",
    both(function(o) sprintf("into 43/3 %s vs 43/1 %s, 43/3 %s; gap %s; lifts in 43/2 %s (usual %s); onset spread at 43/3 %s (usual %s)", f2(SPAN(p, o, mv, "43/2", "43/3")), f2(SPAN(p, o, mv, "43/1", "43/2")), f2(SPAN(p, o, mv, "43/3", "43/4")),
      ms(GAP(p, o, mv, "43/3")), ms(md(HL(p, o, mv, "43/2.5", "43/3"))), ms(UH(p, o, mv)), ms(SPR(p, o, mv, "43/3")), ms(USPR(p, o, mv)))),
    "time > 2% above both neighbours, or gap > 20 ms", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- gN(p, o, 44, "resolution_to_dissonance"); b <- md(sapply(c(9, 15, 16, 24, 25), function(x) gN(p, o, x, "resolution_to_dissonance"))); l <- gN(p, o, 44, "lift_into_resolution_sec")
  t <- c(if (is.na(nn(a, b))) NA else a > b * MIN_T, l > UH(p, o, mv) + MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V01", "V5", "The second quaver of 44 accented: longer in proportion than his other resolutions, or detached into it", "J / K",
    both(function(o) sprintf("44 resolution / dissonance %s vs his other resolutions %s; lift into it %s (usual %s)", f2(gN(p, o, 44, "resolution_to_dissonance")), f2(md(sapply(c(9, 15, 16, 24, 25), function(x) gN(p, o, x, "resolution_to_dissonance")))),
      ms(gN(p, o, 44, "lift_into_resolution_sec")), ms(UH(p, o, mv)))),
    "ratio > 2% above, or lift > usual + 20 ms", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar == 44, beat_in_bar >= 2 - 1e-6, beat_length_sec <= 2.5 * MB(p, o, mv)); x <- d$beat_length_sec / MB(p, o, mv); l <- md(HL(p, o, mv, "44/2", "45/1"))
  if (length(x) < 2 || is.na(l)) NA else all(abs(x - 1) <= 0.1) && abs(l - UH(p, o, mv)) <= MIN_S })
add("09-V01", "V6", "The rest of 44 (after 44/1) even and unremarkable in timing and articulation", "L / K",
    both(function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar == 44, beat_in_bar >= 2 - 1e-6, beat_length_sec <= 2.5 * MB(p, o, mv)); sprintf("beats 44/2-44/4 %s x basic; hands' lifts 44/2-45/1 %s (usual %s)", paste(f2(d$beat_length_sec / MB(p, o, mv)), collapse = "/"), ms(md(HL(p, o, mv, "44/2", "45/1"))), ms(UH(p, o, mv))) }),
    "beats within 10% of basic and lifts within 20 ms of usual", verdict_7e(r$E, r$Q), "Beats longer than 2.5 x basic dropped as grid gaps (a missing onset).")
land <- function(o, x, prev) { a <- SPAN(p, o, mv, prev, x); g <- GAP(p, o, mv, x); nb <- md(sapply(c("47/1", "47/2", "47/3"), function(y) SPAN(p, o, mv, y, sprintf("47/%s", as.numeric(strsplit(y, "/")[[1]][2]) + 1))))
  t <- c(if (is.na(nn(a, nb))) NA else a > nb * MIN_T, g > MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) }
r <- po(function(o) { t <- c(land(o, "47/4.5", "47/4"), land(o, "48/1", "47/4.5")); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-V01", "V7", "Landing on the diminished chord (47/4.5 or 48/1): more time into it than the beats of 47, or a gap; then beats near his basic pace", "H / I / L",
    both(function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar == 48); sprintf("47/4-47/4.5 %s, gap before 47/4.5 %s; 47/4.5-48/1 %s, gap before 48/1 %s; 47 beats %s; beats of 48 %s x basic", f2(SPAN(p, o, mv, "47/4", "47/4.5")), ms(GAP(p, o, mv, "47/4.5")),
      f2(SPAN(p, o, mv, "47/4.5", "48/1")), ms(GAP(p, o, mv, "48/1")), f2(md(sapply(c("47/1", "47/2", "47/3"), function(y) SPAN(p, o, mv, y, sprintf("47/%s", as.numeric(strsplit(y, "/")[[1]][2]) + 1))))), paste(f2(d$beat_length_sec / MB(p, o, mv)), collapse = "/")) }),
    "time > 2% above, or gap > 20 ms, at either", verdict_7e(r$E, r$Q), "KE unsure whether 47/4.5 or 48/1, so either counts. The 'let it unroll' part is reported.")

## ---------------- 17 (Fantasia) ----------------
p <- "17"
for (b in c(9, 24)) { r <- po(function(o) { x <- gN(p, o, b, "lift_into_resolution_sec"); u <- UH(p, o, mv); if (is.na(nn(x, u))) NA else x < u - MIN_S })
  add("17-M01", "L1", sprintf("Bar %d: resolution joined, more than his usual join by at least 20 ms", b), "K", both(function(o) sprintf("%s (usual %s)", ms(gN(p, o, b, "lift_into_resolution_sec")), ms(UH(p, o, mv)))),
      "lift < usual - 20 ms", verdict_7e(r$E, r$Q), if (b == 9) "" else "") }
for (b in c(9, 15, 24, 25)) { r <- po(function(o) { x <- gN(p, o, b, "resolution_to_dissonance"); if (is.na(x)) NA else x < 1 })
  add("17-M01", "L2", sprintf("Bar %d: resolution shorter than the dissonance", b), "J", both(function(o) f2(gN(p, o, b, "resolution_to_dissonance"))), "< 1", verdict_7e(r$E, r$Q)) }
r <- po(function(o) { a <- c(SPR(p, o, mv, "15/1.5"), SPR(p, o, mv, "25/1.5")); b <- c(SPR(p, o, mv, "9/1.5"), SPR(p, o, mv, "24/1.5")); if (all(is.na(a)) || all(is.na(b))) NA else md(a) < md(b) })
add("17-M01", "L3", "15 and 25 'sharp': joined like 9 and 24, with a tighter onset at the resolution; timing reported", "K / Q / H",
    both(function(o) sprintf("onset spread at the resolution 15 %s, 25 %s vs 9 %s, 24 %s; lift into it 15 %s, 25 %s vs 9 %s, 24 %s; resolution/dissonance 15 %s, 25 %s vs 9 %s, 24 %s",
      ms(SPR(p, o, mv, "15/1.5")), ms(SPR(p, o, mv, "25/1.5")), ms(SPR(p, o, mv, "9/1.5")), ms(SPR(p, o, mv, "24/1.5")),
      ms(gN(p, o, 15, "lift_into_resolution_sec")), ms(gN(p, o, 25, "lift_into_resolution_sec")), ms(gN(p, o, 9, "lift_into_resolution_sec")), ms(gN(p, o, 24, "lift_into_resolution_sec")),
      f2(gN(p, o, 15, "resolution_to_dissonance")), f2(gN(p, o, 25, "resolution_to_dissonance")), f2(gN(p, o, 9, "resolution_to_dissonance")), f2(gN(p, o, 24, "resolution_to_dissonance")))),
    "onset spread at 15/25 < at 9/24", verdict_7e(r$E, r$Q), "KE: also open to timing adjustment or variability (reported).")
add("17-M01", "L4", "15 and 25 compared between the organs (asynchrony, timing, articulation): no direction set", "Q / H / K",
    sprintf("onset spread 15/25: E %s/%s, Q %s/%s; lift into the resolution E %s/%s, Q %s/%s; resolution/dissonance E %s/%s, Q %s/%s",
      ms(SPR(p, "E", mv, "15/1.5")), ms(SPR(p, "E", mv, "25/1.5")), ms(SPR(p, "Q", mv, "15/1.5")), ms(SPR(p, "Q", mv, "25/1.5")),
      ms(gN(p, "E", 15, "lift_into_resolution_sec")), ms(gN(p, "E", 25, "lift_into_resolution_sec")), ms(gN(p, "Q", 15, "lift_into_resolution_sec")), ms(gN(p, "Q", 25, "lift_into_resolution_sec")),
      f2(gN(p, "E", 15, "resolution_to_dissonance")), f2(gN(p, "E", 25, "resolution_to_dissonance")), f2(gN(p, "Q", 15, "resolution_to_dissonance")), f2(gN(p, "Q", 25, "resolution_to_dissonance"))),
    "-", desc("compare E and Q"), "KE: no direction hypothesised (perhaps more synchronous at Emmanuel).")
r <- po(function(o) { x <- gN(p, o, 44, "lift_into_resolution_sec"); if (is.na(x)) NA else x > MIN_S })
add("17-M01", "L5", "44: the two chords detached", "K", both(function(o) ms(gN(p, o, 44, "lift_into_resolution_sec"))), "lift > 20 ms", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- gN(p, o, 44, "resolution_to_dissonance"); b <- sapply(c(9, 15, 24, 25), function(x) gN(p, o, x, "resolution_to_dissonance")); if (is.na(a) || all(is.na(b))) NA else abs(a - 1) < md(abs(b - 1)) })
add("17-M01", "L6", "44: the two chords closer to equal than the dissonance-resolution pairs", "J", both(function(o) sprintf("44 %s vs 9/15/24/25 %s", f2(gN(p, o, 44, "resolution_to_dissonance")), paste(sapply(c(9, 15, 24, 25), function(x) f2(gN(p, o, x, "resolution_to_dissonance"))), collapse = "/"))),
    "|r44 - 1| < median |r - 1|", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c(SPR(p, o, mv, "44/1"), SPR(p, o, mv, "44/1.5")); b <- c(SPR(p, o, mv, "44/1", "off"), SPR(p, o, mv, "44/1.5", "off"))
  if (any(is.na(c(a, b)))) NA else max(a) < USPR(p, o, mv) && max(b) < USPR(p, o, mv, "off") })
add("17-M01", "L7", "44 'hard', together: onset and offset spread of both chords smaller than his usual", "Q",
    both(function(o) sprintf("onset %s/%s (usual %s); offset %s/%s (usual %s)", ms(SPR(p, o, mv, "44/1")), ms(SPR(p, o, mv, "44/1.5")), ms(USPR(p, o, mv)), ms(SPR(p, o, mv, "44/1", "off")), ms(SPR(p, o, mv, "44/1.5", "off")), ms(USPR(p, o, mv, "off")))),
    "both spreads below usual at both chords", verdict_7e(r$E, r$Q))
for (b in c(9, 15, 24, 25)) local({
  bar <- b
  ratio <- function(o) gN(p, o, bar, "resolution_hold_sec") / (0.5 * gN(p, o, bar, "local_beat_sec"))
  r <- po(function(o) { x <- ratio(o); if (is.na(nn(x))) NA else x <= 1.25 })
  add("17-M01", "L8", sprintf("Bar %d: not resting on the resolution: no more than a little longer than its written quaver", bar), "J",
      both(function(o) f2(ratio(o))), "<= 1.25 x the written quaver at the local beat", verdict_7e(r$E, r$Q))
})
uq <- function(o) { d <- HH[[mv]] %>% filter(performer == p, organ == o, abs((next_onset_beat - onset_beat) - 0.5) < 1e-6); if (nrow(d) < 10) NA_real_ else median(d$lift_sec) }
for (b in c(9, 15, 24, 25)) local({
  bar <- b
  r <- po(function(o) { x <- gN(p, o, bar, "silence_beyond_written_sec"); if (is.na(nn(x, uq(o)))) NA else x > uq(o) + MIN_S })
  add("17-M01", "L9", sprintf("Bar %d: a cut-off and a breath after the resolution: more silence than his usual between quavers", bar), "I",
      both(function(o) sprintf("%s (usual %s)", ms(gN(p, o, bar, "silence_beyond_written_sec")), ms(uq(o)))), "> usual + 20 ms", verdict_7e(r$E, r$Q))
})
add("17-M01", "L10", "After the breath: the next beat against his basic beat (rushing on or not)", "L",
    both(function(o) paste(sapply(c(9, 15, 24, 25), function(b) sprintf("%d: %s", b, f2(SPAN(p, o, mv, sprintf("%d/2", b), sprintf("%d/3", b))))), collapse = ", ")), "-", desc("beat 2 after each resolution, x his basic beat"))

## ---------------- 26 (Fantasia) ----------------
p <- "26"; rb <- c(9, 15, 16, 24, 25, 44)
grp_hold <- function(o, b) { x <- N$resolution_hold_sec[N$organ == o & N$bar == b] / (0.5 * N$local_beat_sec[N$organ == o & N$bar == b]); md(x) }
hs <- function(o, b) gN(p, o, b, "resolution_hold_sec") / (0.5 * gN(p, o, b, "local_beat_sec"))
r <- po(function(o) { t <- sapply(rb, function(b) { h <- hs(o, b); if (is.na(h)) NA else h >= 2 - MIN_T || h > grp_hold(o, b) }); t <- t[!is.na(t)]; if (!length(t)) NA else mean(t) > 0.5 })
add("26-01", "S1", "Resolutions held: at least their written length, or longer than other players hold them", "J",
    both(function(o) paste(sapply(rb, function(b) sprintf("%d: %s (group %s)", b, f2(hs(o, b)), f2(grp_hold(o, b)))), collapse = "; ")), "most bars >= 0.98 x written or above the group median", verdict_7e(r$E, r$Q),
    "Hold = the resolution's sounding length / its written quaver at the local beat.")
add("26-01", "S2", "Resolution lengths compared between the organs (Queens' the larger acoustic)", "J",
    sprintf("median hold, x written: E %s, Q %s", f2(md(sapply(rb, function(b) hs("E", b)))), f2(md(sapply(rb, function(b) hs("Q", b))))), "-", desc("E vs Q"))
r <- po(function(o) { l <- sapply(rb, function(b) gN(p, o, b, "lift_into_resolution_sec")); rr <- sapply(rb, function(b) gN(p, o, b, "resolution_to_dissonance")); u <- UH(p, o, mv)
  a <- l[!is.na(l)]; c <- rr[!is.na(rr)]; if (!length(a) || !length(c)) NA else mean(a < u - MIN_S) > 0.5 && mean(c < 1) > 0.5 })
add("26-01", "S3", "Strong-weak, slurred: more joined into the resolution than her usual (KE's legato rule), and the resolution shorter than the dissonance", "K / J",
    both(function(o) sprintf("lift into the resolution %s (usual %s); resolution/dissonance %s", paste(sapply(rb, function(b) ms(gN(p, o, b, "lift_into_resolution_sec"))), collapse = "/"), ms(UH(p, o, mv)),
      paste(sapply(rb, function(b) f2(gN(p, o, b, "resolution_to_dissonance"))), collapse = "/"))), "most bars joined (< usual - 20 ms) and < 1", verdict_7e(r$E, r$Q), "Bars 9/15/16/24/25/44.")
r <- po(function(o) { s <- gN(p, o, 9, "silence_beyond_written_sec"); lb <- gN(p, o, 9, "local_beat_sec"); nb <- SPAN(p, o, mv, "9/2", "9/3"); if (is.na(nn(s, lb, nb))) NA else s < 0.25 * lb && nb <= MIN_T })
add("26-01", "S5", "At 9 she goes straight on: no stop after the resolution and no held-back next beat", "I / L",
    both(function(o) sprintf("silence after 9 %s (a quarter of the local beat %s); beat 9/2 %s x basic", ms(gN(p, o, 9, "silence_beyond_written_sec")), ms(0.25 * gN(p, o, 9, "local_beat_sec")), f2(SPAN(p, o, mv, "9/2", "9/3")))),
    "silence < a quarter beat and beat <= 1.02", verdict_7e(r$E, r$Q))
r <- po(function(o) { t25 <- gN(p, o, 25, "ioi_dissonance_sec") / gN(p, o, 25, "local_beat_sec"); to <- md(sapply(c(9, 15, 16, 24), function(b) gN(p, o, b, "ioi_dissonance_sec") / gN(p, o, b, "local_beat_sec")))
  s <- gN(p, o, 25, "silence_beyond_written_sec"); lb <- gN(p, o, 25, "local_beat_sec"); a <- if (is.na(nn(t25, to))) NA else t25 > to * MIN_T; c <- if (is.na(nn(s, lb))) NA else s < 0.25 * lb
  if (is.na(a) && is.na(c)) NA else isTRUE(a) && !isFALSE(c) })
add("26-01", "S6", "25 'expands out' but continues: more time on the 25 dissonance than at 9/15/16/24, and no stop after it", "H / I",
    both(function(o) sprintf("time on the dissonance / local beat 25 %s vs others %s; silence after 25 %s (a quarter beat %s)", f2(gN(p, o, 25, "ioi_dissonance_sec") / gN(p, o, 25, "local_beat_sec")),
      f2(md(sapply(c(9, 15, 16, 24), function(b) gN(p, o, b, "ioi_dissonance_sec") / gN(p, o, b, "local_beat_sec")))), ms(gN(p, o, 25, "silence_beyond_written_sec")), ms(0.25 * gN(p, o, 25, "local_beat_sec")))),
    "more time (2%) and no stop", verdict_7e(r$E, r$Q))

## ---------------- 15 (Fantasia) ----------------
p <- "15"
r <- po(function(o) { a <- c(SPAN(p, o, mv, "21/3", "21/4"), SPAN(p, o, mv, "21/4", "22/1")); b <- c(SPAN(p, o, mv, "21/1", "21/2"), SPAN(p, o, mv, "21/2", "21/3")); if (any(is.na(c(a, b)))) NA else mean(a) < mean(b) / MIN_T })
add("15-01", "La1", "Moving towards the B flat: the beats into 22/1 shorter than the beats before", "L",
    both(function(o) paste(sapply(list(c("21/1", "21/2"), c("21/2", "21/3"), c("21/3", "21/4"), c("21/4", "22/1")), function(x) f2(SPAN(p, o, mv, x[1], x[2]))), collapse = "/")), "mean of the last two < first two by 2%", verdict_7e(r$E, r$Q))
fig <- function(o) LIFTS(p, o, mv, "Tenor", "22/2.5", "22/3")
r <- po(function(o) { a <- fig(o); u <- UV(p, o, mv, "Tenor"); if (!length(a) || is.na(u)) NA else median(a) > u + MIN_S })
add("15-01", "La2", "The figura corta (tenor 22/2.5-22/3) highlighted: more detached than his usual tenor join; its timing reported", "K / H",
    both(function(o) sprintf("lifts into 22/2.75, 22/2.875, 22/3 %s (usual tenor %s, hands %s); 22/2.5-22/3 %s x basic", paste(ms(fig(o)), collapse = "/"), ms(UV(p, o, mv, "Tenor")), ms(UH(p, o, mv)), f2(SPAN(p, o, mv, "22/2.5", "22/3")))),
    "median lift > usual + 20 ms", verdict_7e(r$E, r$Q), "KE: stay open to his doing something else (timing reported).")
r <- po(function(o) { a <- LIFTS(p, o, mv, "Pedal", "22/1", "23/1"); u <- UV(p, o, mv, "Pedal"); if (length(a) < 2 || is.na(u)) NA else median(a) > u + MIN_S })
add("15-01", "La3", "Pedal more detached in 22 than his usual pedal", "K", both(function(o) sprintf("%s (n %d; usual %s)", ms(md(LIFTS(p, o, mv, "Pedal", "22/1", "23/1"))), length(LIFTS(p, o, mv, "Pedal", "22/1", "23/1")), ms(UV(p, o, mv, "Pedal")))),
    "> usual + 20 ms", verdict_7e(r$E, r$Q), "Emmanuel pedal only through the coupler.")
r <- po(function(o) { a <- LIFTS(p, o, mv, "Tenor", "17/4.5", "18/1"); u <- UV(p, o, mv, "Tenor"); if (!length(a) || is.na(u)) NA else median(a) > u + MIN_S })
add("15-01", "La4", "The tenor figure in the second half of 17/4 highlighted: more detached than his usual tenor", "K", both(function(o) sprintf("%s (usual %s)", paste(ms(LIFTS(p, o, mv, "Tenor", "17/4.5", "18/1")), collapse = "/"), ms(UV(p, o, mv, "Tenor")))),
    "median lift > usual + 20 ms", verdict_7e(r$E, r$Q))
r <- po(function(o) { g <- c(GAP(p, o, mv, "35/1"), GAP(p, o, mv, "36/1"), GAP(p, o, mv, "37/1")); s <- c(SPAN(p, o, mv, "34/4", "35/1"), SPAN(p, o, mv, "35/4", "36/1"), SPAN(p, o, mv, "36/4", "37/1"))
  t <- c(if (any(is.na(g))) NA else g[2] > max(g[-2]) + MIN_S, if (any(is.na(s))) NA else s[2] > max(s[-2]) * MIN_T); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("15-01", "La6", "A marked arrival at the 6/4 on 36/1: a gap or more time than at 35/1 and 37/1", "H / I",
    both(function(o) sprintf("gap before 35/1, 36/1, 37/1 %s/%s/%s; beat into them %s/%s/%s", ms(GAP(p, o, mv, "35/1")), ms(GAP(p, o, mv, "36/1")), ms(GAP(p, o, mv, "37/1")), f2(SPAN(p, o, mv, "34/4", "35/1")), f2(SPAN(p, o, mv, "35/4", "36/1")), f2(SPAN(p, o, mv, "36/4", "37/1")))),
    "gap > 20 ms or time > 2% above both", verdict_7e(r$E, r$Q))

## ---------------- 23 (Fantasia) ----------------
p <- "23"
add("23-02", "R1", "Between 20 and 21: a change at the bar line, or a progressive one", "I / H / L",
    both(function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar == 20); sprintf("gap before 21/1 %s; beats of 20 %s x basic; 20/4-21/1 %s; hands' lifts in 20 %s (usual %s)", ms(GAP(p, o, mv, "21/1")), paste(f2(d$beat_length_sec / MB(p, o, mv)), collapse = "/"), f2(SPAN(p, o, mv, "20/4", "21/1")), ms(md(HL(p, o, mv, "20/1", "21/1"))), ms(UH(p, o, mv))) }),
    "-", desc("which kind of change"))
r <- po(function(o) { v <- L32$delay_ratio_21_32nd[L32$performer == p & L32$organ == o]; if (!length(v) || is.na(v)) NA else v > MIN_T })
add("23-02", "R2", "The E flat4 at the second semiquaver position of 21/1 late", "H (late-32nd ratio)", both(function(o) f2(L32$delay_ratio_21_32nd[L32$performer == p & L32$organ == o])), "> 1.02", verdict_7e(r$E, r$Q))
dev <- function(o, pr) { x <- sapply(pr, function(z) SPAN(p, o, mv, z[1], z[2])); md(abs(log(x))) }
st <- list(c("21/3", "21/4"), c("21/4", "22/1")); un <- list(c("20/3", "20/4"), c("20/4", "21/1"), c("21/1", "21/2"), c("21/2", "21/3"))
r <- po(function(o) { a <- dev(o, st); b <- dev(o, un); if (is.na(nn(a, b))) NA else a < b })
add("23-02", "R3", "21/3-22/1 steadier than 20/3-21/3", "L (median |log span ratio|)", both(function(o) sprintf("%s vs %s", f2(dev(o, st)), f2(dev(o, un)))), "smaller", verdict_7e(r$E, r$Q))
add("23-02", "R4", "Around the top B flat (22/1): placement, timing or articulation before or on it", "H / I / K / Q",
    both(function(o) sprintf("gap before 22/1 %s; into it %s, on it %s x basic; onset spread %s (usual %s); hands' lift into it %s (usual %s)", ms(GAP(p, o, mv, "22/1")), f2(SPAN(p, o, mv, "21/4", "22/1")), f2(SPAN(p, o, mv, "22/1", "22/2")),
      ms(SPR(p, o, mv, "22/1")), ms(USPR(p, o, mv)), ms(md(HL(p, o, mv, "22/1", "22/1"))), ms(UH(p, o, mv)))), "-", desc("what she does at 22/1"))
r <- po(function(o) { a <- LIFTS(p, o, mv, "Pedal", "21/1", "24/1"); u <- UV(p, o, mv, "Pedal"); d <- BL[[mv]] %>% filter(performer == p, organ == o, bar >= 21, bar <= 23)
  t <- c(if (length(a) < 2 || is.na(u)) NA else median(a) < u - MIN_S, if (nrow(d) < 4) NA else mean(d$beat_length_sec) / MB(p, o, mv) > MIN_T); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("23-02", "R5", "'Bass is heavy': the pedal in 21-23 more joined than her usual pedal (20 ms), or slower", "K / L",
    both(function(o) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar >= 21, bar <= 23); sprintf("pedal lift %s (n %d; usual %s); beats in 21-23 %s x basic", ms(md(LIFTS(p, o, mv, "Pedal", "21/1", "24/1"))), length(LIFTS(p, o, mv, "Pedal", "21/1", "24/1")), ms(UV(p, o, mv, "Pedal")), f2(mean(d$beat_length_sec) / MB(p, o, mv))) }),
    "more joined by 20 ms, or > 1.02", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c(SPAN(p, o, mv, "23/4", "24/1"), SPAN(p, o, mv, "24/1", "24/2")); b <- md(sapply(c("22/1", "22/2", "22/3", "22/4", "23/1", "23/2", "23/3"), function(z) { s <- as.numeric(strsplit(z, "/")[[1]]); e <- if (s[2] == 4) sprintf("%d/1", s[1] + 1) else sprintf("%d/%d", s[1], s[2] + 1); SPAN(p, o, mv, z, e) }))
  s24 <- gN(p, o, 24, "silence_beyond_written_sec"); t <- c(if (any(is.na(c(a, b)))) NA else max(a) > b * MIN_T, s24 > 0.25 * gN(p, o, 24, "local_beat_sec")); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("23-02", "R6", "'24 it's really releasing': more time around 24/1 than the beats of 22-23, or a release (stop) after the 24 resolution", "H / I",
    both(function(o) sprintf("into 24/1 %s, on 24/1 %s vs 22-23 beats %s; silence after the 24 resolution %s", f2(SPAN(p, o, mv, "23/4", "24/1")), f2(SPAN(p, o, mv, "24/1", "24/2")),
      f2(md(sapply(c("22/1", "22/2", "22/3", "22/4", "23/1", "23/2", "23/3"), function(z) { s <- as.numeric(strsplit(z, "/")[[1]]); e <- if (s[2] == 4) sprintf("%d/1", s[1] + 1) else sprintf("%d/%d", s[1], s[2] + 1); SPAN(p, o, mv, z, e) }))), ms(gN(p, o, 24, "silence_beyond_written_sec")))),
    "time > 2% above, or a stop of a quarter beat", verdict_7e(r$E, r$Q), "KE: stay open to another option (values reported).")

## ---------------- 09-M04 (MI 71-75) ----------------
p <- "09"; mv <- "MI"
r <- po(function(o) { h <- md(HL(p, o, mv, "71/1", "72/1")); pd <- md(LIFTS(p, o, mv, "Pedal", "71/1", "72/1")); if (is.na(nn(h, pd))) NA else h > pd + MIN_S })
add("09-M04", "M1", "Light hands at the start of 71: hands more detached than the pedal", "K", both(function(o) sprintf("hands %s, pedal %s", ms(md(HL(p, o, mv, "71/1", "72/1"))), ms(md(LIFTS(p, o, mv, "Pedal", "71/1", "72/1"))))), "hands > pedal + 20 ms", verdict_7e(r$E, r$Q))
hb <- function(o, b) md(HL(p, o, mv, sprintf("%d/1", b), sprintf("%d/4.99", b)))
rho <- function(o) { d <- HH[[mv]] %>% filter(performer == p, organ == o, next_onset_beat >= ob(mv, "71/1"), next_onset_beat < ob(mv, "75/1")); if (nrow(d) < 6) NA_real_ else suppressWarnings(cor(d$next_onset_beat, d$artic_pct, method = "spearman")) }
r <- po(function(o) { a <- hb(o, 71); b <- hb(o, 74); x <- rho(o); if (is.na(nn(a, b, x))) NA else x > 0 && b < a - MIN_S })
add("09-M04", "M2", "Increasing legato in the hands across 71-74", "K (trend)", both(function(o) sprintf("hands' lift by bar 71-74 %s; trend rho %s", paste(sapply(71:74, function(b) ms(hb(o, b))), collapse = "/"), f2(rho(o)))), "rho > 0 and 74 more joined than 71 by 20 ms", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c(SPAN(p, o, mv, "73/4", "74/1"), SPAN(p, o, mv, "74/1", "74/2")); b <- c(SPAN(p, o, mv, "72/4", "73/1"), SPAN(p, o, mv, "73/1", "73/2")); g <- c(GAP(p, o, mv, "74/1"), GAP(p, o, mv, "73/1"))
  t <- c(if (any(is.na(c(a, b)))) NA else mean(a) > mean(b) * MIN_T, if (any(is.na(g))) NA else g[1] > g[2] + MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-M04", "M3", "Aiming for the dissonance in 74: more time into or on 74/1 than 73/1, or a gap before it; onset spread reported", "H / I / Q",
    both(function(o) sprintf("into/on 74/1 %s/%s vs 73/1 %s/%s; gap before 74/1 %s vs 73/1 %s; onset spread 74/1 %s vs 73/1 %s", f2(SPAN(p, o, mv, "73/4", "74/1")), f2(SPAN(p, o, mv, "74/1", "74/2")), f2(SPAN(p, o, mv, "72/4", "73/1")), f2(SPAN(p, o, mv, "73/1", "73/2")),
      ms(GAP(p, o, mv, "74/1")), ms(GAP(p, o, mv, "73/1")), ms(SPR(p, o, mv, "74/1")), ms(SPR(p, o, mv, "73/1")))), "time > 2% or gap > 20 ms", verdict_7e(r$E, r$Q), "The dissonance read as the downbeat of 74: KE to confirm.")
r <- po(function(o) { a <- hb(o, 75); b <- hb(o, 74); s <- c(SPAN(p, o, mv, "75/1", "76/1"), SPAN(p, o, mv, "74/1", "75/1")); t <- c(if (is.na(nn(a, b))) NA else abs(a - b) > MIN_S, if (any(is.na(s))) NA else abs(s[1] / s[2] - 1) > MIN_TIME_RATIO_7E); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-M04", "M4", "Reset at 75: hands' articulation or timing contrasting with 74; hands aligned (onset spread) reported", "K / L / Q",
    both(function(o) sprintf("hands' lift 75 %s vs 74 %s; bar 75 %s vs bar 74 %s x basic; onset spread at 75/1 %s (usual %s)", ms(hb(o, 75)), ms(hb(o, 74)), f2(SPAN(p, o, mv, "75/1", "76/1")), f2(SPAN(p, o, mv, "74/1", "75/1")), ms(SPR(p, o, mv, "75/1")), ms(USPR(p, o, mv)))),
    "a change > 20 ms or > 2%", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- SPAN(p, o, mv, "70/4", "71/1"); b <- md(sapply(1:3, function(k) SPAN(p, o, mv, sprintf("70/%d", k), sprintf("70/%d", k + 1)))); g <- GAP(p, o, mv, "71/1"); og <- c(GAP(p, o, mv, "70/1"), GAP(p, o, mv, "72/1"))
  t <- c(if (is.na(nn(a, b))) NA else a > b * MIN_T, if (is.na(g) || all(is.na(og))) NA else g > MIN_S && g > max(og, na.rm = TRUE) + MIN_S); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("09-M04", "M5", "A marked landing on V at 71/1: more time into it than the beats of 70, or a gap larger than at 70/1 and 72/1", "H / I",
    both(function(o) sprintf("70/4-71/1 %s vs 70 beats %s; gap before 71/1 %s (70/1 %s, 72/1 %s)", f2(SPAN(p, o, mv, "70/4", "71/1")), f2(md(sapply(1:3, function(k) SPAN(p, o, mv, sprintf("70/%d", k), sprintf("70/%d", k + 1))))), ms(GAP(p, o, mv, "71/1")), ms(GAP(p, o, mv, "70/1")), ms(GAP(p, o, mv, "72/1")))),
    "time > 2% or gap > 20 ms above", verdict_7e(r$E, r$Q), "71/1 is KE's best guess for 'landing on V'.")
d <- if (is.na(nn(rho("E"), rho("Q")))) NA else rho("Q") > rho("E")
add("09-M04", "M6", "The growth in legato clearer at Queens'", "K (trend)", sprintf("rho E %s, Q %s", f2(rho("E")), f2(rho("Q"))), "Q > E", verdict_7e(d, d, TRUE))

## ---------------- 07-06 (MI 117-121) ----------------
p <- "07"
bm <- function(p, o, b1, b2) { d <- BL[[mv]] %>% filter(performer == p, organ == o, bar >= b1, bar <= b2); if (nrow(d) < 4) NA_real_ else mean(d$beat_length_sec) }
r <- po(function(o) { a <- bm(p, o, 117, 119); b <- bm(p, o, 114, 116); m <- MB(p, o, mv); if (is.na(nn(a, b))) NA else a < b / MIN_T && a < m / MIN_T })
add("07-06", "E1", "Pushing 117-119: beats shorter than 114-116 and than his basic beat", "L", both(function(o) sprintf("117-119 %s s vs 114-116 %s s, basic %s s", f2(bm(p, o, 117, 119), 3), f2(bm(p, o, 114, 116), 3), f2(MB(p, o, mv), 3))), "shorter by 2% than both", verdict_7e(r$E, r$Q))
r <- po(function(o) { x <- gM(p, o, "slowing_ratio_120"); g <- md(M$slowing_ratio_120[M$organ == o]); if (is.na(nn(x, g))) NA else x > g })
add("07-06", "E2", "A large rallentando in 120: more slowing than the group median", "M", both(function(o) sprintf("%s (group median %s; rank %d of %d)", f2(gM(p, o, "slowing_ratio_120")), f2(md(M$slowing_ratio_120[M$organ == o])),
    sum(M$slowing_ratio_120[M$organ == o] > gM(p, o, "slowing_ratio_120"), na.rm = TRUE) + 1, sum(!is.na(M$slowing_ratio_120[M$organ == o])))), "> group median", verdict_7e(r$E, r$Q))
sop <- function(o) { d <- allnotes %>% filter(performer == p, organ == o, movement == mv, abs(onset_beat - ob(mv, "121/1")) < 1e-6); if (nrow(d) < 2) NA_real_ else { top <- d$onset_sec[which.max(d$pitch_score)]; top - min(d$onset_sec[-which.max(d$pitch_score)]) } }
r <- po(function(o) { x <- sop(o); if (is.na(x)) NA else x > MIN_S })
add("07-06", "E3", "An agogic accent in the right hand: the soprano placed after the other voices at 121/1", "Q", both(function(o) sprintf("soprano minus earliest other %s; onset spread %s", ms(sop(o)), ms(SPR(p, o, mv, "121/1")))), "> 20 ms", verdict_7e(r$E, r$Q), "KE: stay sensitive to other things (spread reported).")
r <- po(function(o) { t <- md(LIFTS(p, o, mv, "Tenor", "120/1", "121/1")); x <- md(LIFTS(p, o, mv, c("Soprano", "Alto", "Pedal"), "120/1", "121/1")); if (is.na(nn(t, x))) NA else abs(t - x) > MIN_S })
add("07-06", "E4", "The tenor brought out in 120: its joins different from the other voices", "K", both(function(o) sprintf("tenor %s vs others %s", ms(md(LIFTS(p, o, mv, "Tenor", "120/1", "121/1"))), ms(md(LIFTS(p, o, mv, c("Soprano", "Alto", "Pedal"), "120/1", "121/1"))))), "difference > 20 ms", verdict_7e(r$E, r$Q))
hbt <- function(o) { h <- gM(p, o, "hold_121_sec"); b <- gM(p, o, "mean_beat_117_119"); if (is.na(nn(h, b))) NA_real_ else h / b }
d <- if (is.na(nn(hbt("E"), hbt("Q")))) NA else hbt("E") > hbt("Q") * MIN_T
add("07-06", "E5", "Longer fermata at Emmanuel (less acoustic) than at Queens'", "J", sprintf("hold of 121: E %s beats, Q %s beats", f2(hbt("E")), f2(hbt("Q"))), "E > Q by 2%", verdict_7e(d, d, TRUE), "The gap side cannot be compared: Emmanuel's chorale was not captured.")
r <- po(function(o) { if (o == "E") return(NA); g <- gM(p, o, "chorale_gap_sec"); if (is.na(g)) NA else g > 0.5 && g < 2.0 })
add("07-06", "E6", "At Queens', the room mostly but not fully clear: a clear gap, shorter than the reverberation time (about 2-2.3 s)", "M", sprintf("Q gap %s s", f2(gM(p, "Q", "chorale_gap_sec"))), "0.5 s < gap < 2.0 s", verdict_7e(r$E, r$Q))

## ---------------- 10-05 (MI 120-122) ----------------
p <- "10"
hr <- function(o) { d <- MIC %>% filter(performer == p, organ == o) %>% arrange(desc(hold_sec)); w <- which(abs(d$onset_beat - ob(mv, "121/1")) < 1e-6); if (length(w)) sprintf("%d of %d", w[1], nrow(d)) else "NA" }
r <- po(function(o) { x <- hbt(o); if (is.na(x)) NA else x >= 2 - MIN_T + 1 - 1 })
p <- "10"; r <- po(function(o) { h <- gM(p, o, "hold_121_sec"); b <- gM(p, o, "mean_beat_117_119"); if (is.na(nn(h, b))) NA else h / b >= 2 * TIME_RATIO_LO_7E })
add("10-05", "G1", "The chord held its full value; against his own other chord holds", "J", both(function(o) sprintf("%s beats; rank %s of his MI chord holds", f2(gM(p, o, "hold_121_sec") / gM(p, o, "mean_beat_117_119")), hr(o))), ">= 2 beats", verdict_7e(r$E, r$Q))
ch <- function(o) BL[[mv]] %>% filter(performer == p, organ == o, bar >= 122, bar <= 125)
add("10-05", "G2 / G3", "The chorale as a 'memory', strict and even: its beats against his basic MI beat, its evenness against his MI overall", "L",
    both(function(o) { d <- ch(o); a <- BL[[mv]] %>% filter(performer == p, organ == o); if (nrow(d) < 4) "chorale not captured" else sprintf("chorale beats %s x basic; CV %s%% vs his MI %s%%; hands' lift %s (usual %s)",
      f2(mean(d$beat_length_sec) / MB(p, o, mv)), f2(100 * sd(d$beat_length_sec) / mean(d$beat_length_sec), 1), f2(100 * sd(a$beat_length_sec) / mean(a$beat_length_sec), 1), ms(md(HL(p, o, mv, "122/1", "125/4"))), ms(UH(p, o, mv))) }),
    "-", desc("interpretive"))
add("10-05", "G4", "120-122 compared between the organs ('this morning's organ... easier'; possible fluidity change)", "M / J / K / L",
    sprintf("slowing in 120 E %s, Q %s; hold E %s, Q %s beats; hands' lift 119-120 E %s, Q %s (usual E %s, Q %s); beat CV 117-120 E %s%%, Q %s%%", f2(gM(p, "E", "slowing_ratio_120")), f2(gM(p, "Q", "slowing_ratio_120")), f2(hbt("E")), f2(hbt("Q")),
      ms(md(HL(p, "E", mv, "119/1", "121/1"))), ms(md(HL(p, "Q", mv, "119/1", "121/1"))), ms(UH(p, "E", mv)), ms(UH(p, "Q", mv)),
      f2({ d <- BL[[mv]] %>% filter(performer == p, organ == "E", bar >= 117, bar <= 120); 100 * sd(d$beat_length_sec) / mean(d$beat_length_sec) }, 1), f2({ d <- BL[[mv]] %>% filter(performer == p, organ == "Q", bar >= 117, bar <= 120); 100 * sd(d$beat_length_sec) / mean(d$beat_length_sec) }, 1)),
    "-", desc("E vs Q"))

res <- bind_rows(rows)
write_csv(res, output_path("organ_comparison", "summaries", "step7e_point_list_results.csv"))
for (i in seq_len(nrow(res))) cat(sprintf("%-12s %-9s %s\n   -> %s\n   %s\n", res$claim_id[i], res$point[i], substr(res$sub_prediction[i], 1, 80), res$result[i], substr(res$claimant_value[i], 1, 330)))
