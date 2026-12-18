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
# Step 7e: Set M claims (MI 117-125), read against each player's OWN playing
# (KE, 16 Nov), the group given only as context. Rewritten 16 Nov; the earlier
# group-baseline version is kept as step7e_setM_claims_INACTIVE_group_baselines.R.
#   'In time'  : hold of the 121 chord / mean beat 117-119; the written minim = 2 beats.
#   Own holds  : rank of the 121 chord among the player's own chord holds in MI.
#   'Waited'   : Queens' chorale gap against the player's own silences before
#                every other MI bar line (beyond written rest); holds if longer
#                than 90% of them. Emmanuel: chorale on an uncaptured manual.
# Points handled in step7e_mi_claims.R are not repeated here (06's and
# 29's 'before 121', 10's full value, 11's longest holds, 21's
# minim and 120/2, 14's 118-119 and 125, 20's semibreve and 114-119,
# 07's 117-119 and right-hand accent, 12's 120 and 125).
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
M <- rd("step7e_setM_120_122.csv"); OWN <- rd("step7e_setM_own_baselines.csv"); SIL <- rd("step7e_MI_barline_silences.csv")
BL <- one_beat_spans_7e(rd("step7e_MI_beats.csv")); J <- rd("step7e_MI_joins_hands.csv") %>% filter(score_voice == "Hands"); S <- rd("step7e_MI_silences.csv")
fe <- load_features_7e() %>% filter(movement == "MI") %>% group_by(performer, organ, onset_beat) %>%
  summarise(on = first(onset_asynchrony_spread_sec), off = first(offset_asynchrony_spread_sec), .groups = "drop")
ob121 <- bar_beat_to_onset_beat("MI", 121, 1)
v <- function(p, o, col, d = OWN) { x <- d[[col]][d$performer == p & d$organ == o]; if (length(x)) x[1] else NA }
f2 <- function(x, k = 2) ifelse(is.na(x) | !is.finite(x), "NA", formatC(x, format = "f", digits = k)); ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
po <- function(fn) list(E = fn("E"), Q = fn("Q")); both <- function(fn) paste(sapply(c("E", "Q"), function(o) paste(o, fn(o))), collapse = "; ")
rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  force(value); force(result); force(comparison)
  lb <- lb_log_take_7e()
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
    claimant_value=value, comparison=comparison, result=result, notes=notes,
    local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window) }
n_wait <- sum(OWN$organ == "Q" & !is.na(OWN$chorale_gap_sec)); n_long <- sum(OWN$organ == "Q" & OWN$gap_pctile_own >= 0.999, na.rm = TRUE)
wait_note <- sprintf("Context: at Queens' this is the longest bar-line silence in the movement for %d of the %d players measurable there, so a wait here does not single the player out.", n_long, n_wait)
gap_txt <- function(p) { st <- v(p,"Q","chorale_gap_status"); if (is.na(st) || st != "ok") paste0("Q: ", st) else
  sprintf("Q gap %s s; his other bar-line silences median %s s, longest %s s (gap longer than %s%% of them)", f2(v(p,"Q","chorale_gap_sec")), f2(v(p,"Q","own_median_silence")), f2(v(p,"Q","own_max_silence")), round(100 * v(p,"Q","gap_pctile_own"))) }
wait_q <- function(id, p, sub = "At Queens', a wait before the chorale: longer than his own silences before the other bar lines of the movement") {
  ok <- if (is.na(v(p,"Q","chorale_gap_status")) || v(p,"Q","chorale_gap_status") != "ok") NA else v(p,"Q","gap_pctile_own") >= 0.9
  add(id, p, sub, "M (chorale gap) against own bar-line silences", gap_txt(p), "longer than 90% of his own", one(ok, "Queens'"), wait_note) }
organ_cmp <- function(id, p, sub = "The wait after the fermata longer at Queens' than at Emmanuel (acoustic)") {
  add(id, p, sub, "M (chorale gap)", sprintf("E: chorale not captured; %s", gap_txt(p)), "Q > E", "not measurable at Emmanuel",
      "Emmanuel captured the Great only; the chorale is played on another manual by every player. The Queens' side is read against the player's own playing in the row above or below.") }
slow120 <- function(id, p, sub) { r <- po(function(o) { x <- v(p,o,"slowing_ratio_120",M); if (is.na(x)) NA else x > TIME_RATIO_HI_7E })
  add(id, p, sub, "M (mean beat 120 / mean beat 117-119)", both(function(o) f2(v(p,o,"slowing_ratio_120",M))), "> 1 (more than 2%)", verdict_7e(r$E, r$Q)) }
hb <- function(p, o) v(p,o,"hold_121_beats")
hold_txt <- function(p) both(function(o) sprintf("%s beats (written 2); rank %s of his %s chord holds", f2(hb(p,o)), v(p,o,"rank_121_hold"), v(p,o,"n_chords")))
in_time <- function(id, p, sub) { r <- po(function(o) { x <- hb(p,o); if (is.na(x)) NA else x > 2 * TIME_RATIO_HI_7E })
  add(id, p, sub, "J (hold of the 121 chord at the 117-119 tempo)", hold_txt(p), "more than 'in time' (2 beats)", verdict_7e(r$E, r$Q),
      sprintf("The chord carries a fermata: every player holds it beyond 2 beats (range %s-%s), so this confirms the description without singling the player out; the rank shows where it sits among his own holds.", f2(min(OWN$hold_121_beats, na.rm=TRUE),1), f2(max(OWN$hold_121_beats, na.rm=TRUE),1))) }
bm <- function(p, o, b0, b1) mean(BL$beat_length_sec[BL$performer == p & BL$organ == o & BL$bar >= b0 & BL$bar <= b1], na.rm = TRUE)
cvb <- function(p, o, b0 = 1, b1 = 200) { x <- BL$beat_length_sec[BL$performer == p & BL$organ == o & BL$bar >= b0 & BL$bar <= b1]; if (length(x) < 4) NA_real_ else 100 * sd(x) / mean(x) }
trend <- function(p, o, b0, b1) { d <- BL %>% filter(performer == p, organ == o, bar >= b0, bar <= b1) %>% arrange(onset_beat); if (nrow(d) < 4) NA_real_ else suppressWarnings(cor(seq_len(nrow(d)), d$beat_length_sec, method = "spearman")) }
trace <- function(r) paste(sapply(names(r), function(o) if (is.na(r[[o]])) paste(o, "NA") else paste(o, if (abs(r[[o]]) >= 0.5) (if (r[[o]] > 0) "slowing" else "quickening") else "no clear trend")), collapse = "; ")

## 01-08
organ_cmp("01-08", "01", "A wait set by the acoustic: longer at Queens' if anything"); wait_q("01-08", "01")
## 06-08
p <- "06"
r <- po(function(o) { a <- fe$on[fe$performer == p & fe$organ == o & abs(fe$onset_beat - ob121) < 1e-6]; u <- median(fe$on[fe$performer == p & fe$organ == o], na.rm = TRUE); if (!length(a) || is.na(a[1])) NA else gt_s(a[1], u) })
add("06-08", p, "Soft touch on the 121 chord: a spread chord (onset spread larger than his usual)", "Q (onset spread)", both(function(o) sprintf("%s vs usual %s", ms(fe$on[fe$performer == p & fe$organ == o & abs(fe$onset_beat - ob121) < 1e-6][1]), ms(median(fe$on[fe$performer == p & fe$organ == o], na.rm = TRUE)))),
    "> usual", verdict_7e(r$E, r$Q), "A possible trace (no key velocity). At Emmanuel his 121 chord was captured as a single pitch.")
r <- po(function(o) { a <- fe$off[fe$performer == p & fe$organ == o & abs(fe$onset_beat - ob121) < 1e-6]; u <- median(fe$off[fe$performer == p & fe$organ == o], na.rm = TRUE); if (!length(a) || is.na(a[1])) NA else gt_s(a[1], u) })
add("06-08", p, "Soft release: a staggered release of the 121 chord (offset spread larger than his usual)", "Q (offset spread)", both(function(o) sprintf("%s vs usual %s", ms(fe$off[fe$performer == p & fe$organ == o & abs(fe$onset_beat - ob121) < 1e-6][1]), ms(median(fe$off[fe$performer == p & fe$organ == o], na.rm = TRUE)))),
    "> usual", verdict_7e(r$E, r$Q), "A possible trace.")
wait_q("06-08", p, "Then a wait: at Queens', the gap before the chorale longer than his own other bar-line silences"); organ_cmp("06-08", p)
## 07-06 (organ difference)
p <- "07"
slow120("07-06", p, "A big rallentando in 120 at both organs")
d <- if (is.na(hb(p,"E")) || is.na(hb(p,"Q"))) NA else hb(p,"E") > hb(p,"Q")
add("07-06", p, "Emmanuel: a longer fermata than at Queens' (he says he should have held it longer there)", "J (hold in beats)", hold_txt(p), "E > Q", verdict_7e(d, d, TRUE))
wait_q("07-06", p, "Queens': a long gap, the room nearly clear (longer than his own other bar-line silences)")
add("07-06", p, "Emmanuel: a shorter gap than at Queens'", "M", "E: chorale not captured", "E < Q", "not measurable at Emmanuel")
## 11-07 (Emmanuel described)
p <- "11"
d <- { a <- v(p,"E","slowing_ratio_120",M); b <- v(p,"Q","slowing_ratio_120",M); if (is.na(a) || is.na(b)) NA else a > TIME_RATIO_HI_7E && a >= b }
add("11-07", p, "A slight pull-back in 120 at Emmanuel, perhaps less at Queens'", "M (slowing ratio)", both(function(o) f2(v(p,o,"slowing_ratio_120",M))), "E > 1 and E >= Q", verdict_7e(d, d, TRUE), "He 'can't remember exactly'.")
r <- po(function(o) { a <- cvb(p,o,115,119); b <- cvb(p,o); if (is.na(a) || is.na(b)) NA else a < b })
add("11-07", p, "115-119 steady at both ('without too much agogic')", "L (beat CV 115-119 vs his whole MI)", both(function(o) sprintf("%s%% vs %s%%", f2(cvb(p,o,115,119),1), f2(cvb(p,o),1))), "115-119 < whole", verdict_7e(r$E, r$Q))
organ_cmp("11-07", p); wait_q("11-07", p)
## 16-11
p <- "16"
in_time("16-11", p, "The chord held ('in the air') at both organs: longer than in time")
wait_q("16-11", p, "... or followed by a wait (Queens')"); organ_cmp("16-11", p)
## 17-05
p <- "17"
slow120("17-05", p, "Slowing into 121 (longer beats in 120) at both")
r <- po(function(o) { x <- hb(p,o); g <- median(OWN$hold_121_beats[OWN$organ == o], na.rm = TRUE); if (is.na(x)) NA else x < g })
add("17-05", p, "A short fermata ('not a bus stop')", "J (hold in beats)", hold_txt(p), "below the group median (no own baseline for 'short')", verdict_7e(r$E, r$Q),
    sprintf("Read against the group because 'short' has no own reference; group median %s (E) / %s (Q) beats.", f2(median(OWN$hold_121_beats[OWN$organ == "E"], na.rm=TRUE),1), f2(median(OWN$hold_121_beats[OWN$organ == "Q"], na.rm=TRUE),1)))
gap121 <- function(o) {
  hit <- which(S$performer == p & S$organ == o & S$point == "121/1")
  if (length(hit) && "local_beat_n_spans" %in% names(S)) lb_log_add_7e(p, o, "121/1", S$local_beat_n_spans[hit[1]], S$local_beat_window[hit[1]])
  if (!length(hit)) NA_real_ else S$silence_before[hit[1]]
}
r <- po(function(o) { x <- gap121(o); if (is.na(x)) NA else x <= MIN_SEC_7E })
add("17-05", p, "The ritardando continues through the chord but stays on the beat: no gap before 121/1", "I (silence before 121/1)", both(function(o) paste(f2(gap121(o)), "s")), "<= 20 ms", verdict_7e(r$E, r$Q))
wait_q("17-05", p, "More breath between the chords than the dry room needed: at Queens', a gap longer than his own other bar-line silences"); organ_cmp("17-05", p)
## 18-12
p <- "18"
slow120("18-12", p, "Slowing in 120"); in_time("18-12", p, "The chord held a little longer than written")
wait_q("18-12", p, "Space before the chorale (Queens')"); organ_cmp("18-12", p)
## 21-06 (organ difference: gap Q > E)
organ_cmp("21-06", "21", "The gap after the chord longer at Queens' than at Emmanuel"); wait_q("21-06", "21")
## 23-06
organ_cmp("23-06", "23", "Gap set by the room: longer at Queens' if anything"); wait_q("23-06", "23", "At Queens', she waited until the sound was 'gone enough' (a gap longer than her own other bar-line silences)")
## 26-10
p <- "26"
slow120("26-10", p, "Broadening into the fermata from 120")
r <- po(function(o) { a <- bm(p,o,117,119); b <- bm(p,o,114,116); if (is.na(a) || is.na(b)) NA else a <= TIME_RATIO_HI_7E * b })
add("26-10", p, "... without much slowing earlier: beats in 117-119 not slower than in 114-116", "L", both(function(o) sprintf("%s vs %s s", f2(bm(p,o,117,119),3), f2(bm(p,o,114,116),3))), "<= 1.02x", verdict_7e(r$E, r$Q))
organ_cmp("26-10", p, "Fermata and wait follow the room: longer at Queens' if anything"); wait_q("26-10", p)
## 28-08
p <- "28"
in_time("28-08", p, "Time on the 121 chord: held longer than playing in time would allow")
wait_q("28-08", p, "Time after it, breathing and listening (Queens'): a gap longer than his own other bar-line silences"); organ_cmp("28-08", p)
## 29-06 (organ difference: longer wait at Queens', KE 16 Nov)
p <- "29"
add("29-06", p, "Builds in 119: a progressive timing change through 119", "L (beats 118/3-120/1)", both(function(o) paste(f2(BL$beat_length_sec[BL$performer == p & BL$organ == o & BL$bar == 119], 3), collapse = "/")),
    "possible trace", paste("possible trace:", trace(c(E = trend(p,"E",118,120), Q = trend(p,"Q",118,120)))), "A possible trace, not a test.")
organ_cmp("29-06", p, "The gap before the chorale longer at Queens' than at Emmanuel (KE-corrected direction)")
wait_q("29-06", p, "At Queens' he waited ('more daring'): a gap longer than his own other bar-line silences")
## 12-M02
organ_cmp("12-M02", "12", "More space after the chord in a bigger room (more at Queens' if anything)"); wait_q("12-M02", "12")
## 05-M01
p <- "05"
slow120("05-M01", p, "Ritardando into 121")
add("05-M01", p, "Possibly less gap (more joined) into 121: a crescendo in timing or touch", "K (the hands: lifts 119-120, trend)",
    both(function(o) { d <- J %>% filter(performer == p, organ == o, bar >= 119, next_onset_beat <= ob121 + 1e-6); if (nrow(d) < 5) "NA" else sprintf("rho %s", f2(suppressWarnings(cor(d$onset_beat, d$lift_sec, method = "spearman")))) }),
    "possible trace", "possible trace (descriptive)", "'Weight on each note' not measurable from key timing (X).")
in_time("05-M01", p, "The 121 chord held"); wait_q("05-M01", p, "Then a long break (Queens', the room with more acoustic)"); organ_cmp("05-M01", p, "The break longer with more acoustic (longer at Queens')")
## 22-M04
add("22-M04", "22", "A wish for the chorale to enter with the chord still in the air; in these rooms probably a gap at both", "M", gap_txt("22"), "a wish", "qualitative only (a wish)",
    "At Queens' the only captured note after the chord is the common tone A flat, matched at the chord's own onset (held over, or an alignment match): the gap can't be read. Emmanuel: chorale not captured.")
## 27-M03 (organ difference, direction not stated)
p <- "27"
d <- { a <- v(p,"E","slowing_ratio_120",M); b <- v(p,"Q","slowing_ratio_120",M); if (is.na(a) || is.na(b)) NA else abs(a / b - 1) > MIN_TIME_RATIO_7E }
add("27-M03", p, "Different in 120 at Emmanuel (morning) and Queens' (afternoon): one drives forward, one broadens", "M (slowing ratio)", both(function(o) f2(v(p,o,"slowing_ratio_120",M))), "E and Q differ by more than 2%", verdict_7e(d, d, TRUE),
    "Both organs slow into 121 (ratios above 1); the difference is in how much.")
in_time("27-M03", p, "'Un peu le stop' at the augmented sixth: the chord held longer than in time")
wait_q("27-M03", p, "... or a silence after it (Queens'), longer than his own other bar-line silences")
## 14-M03 (organ difference)
p <- "14"
add("14-M03", p, "A huge dramatic pause after 121, longer at Queens' than at Emmanuel", "M", gap_txt(p), "Q > E", "not measurable at either organ",
    "Her Queens' recordings have no Swell capture (as 12's and 15's), and Emmanuel captured the Great only: the chorale is not captured at either organ.")
add("14-M03", p, "The build-up from 111 (possible progressive timing change, 111-117)", "L (trend)", both(function(o) sprintf("rho %s", f2(trend(p,o,111,117)))), "possible trace",
    paste("possible trace:", trace(c(E = trend(p,"E",111,117), Q = trend(p,"Q",111,117)))), "A possible trace, not a test.")
## 20-09
p <- "20"
r <- po(function(o) { x <- v(p,o,"slowing_ratio_120",M); g <- median(M$slowing_ratio_120[M$organ == o], na.rm = TRUE); if (is.na(x)) NA else x < g })
add("20-09", p, "Only a little slowing in 120 (less than most players, as the prediction states)", "M (slowing ratio)", both(function(o) sprintf("%s (group median %s)", f2(v(p,o,"slowing_ratio_120",M)), f2(median(M$slowing_ratio_120[M$organ == o], na.rm=TRUE)))),
    "< group median", verdict_7e(r$E, r$Q), "The prediction names the group as the comparison.")
wait_q("20-09", p, "Plenty of time to reset before the chorale (Queens'): longer than his own other bar-line silences"); organ_cmp("20-09", p)

res <- bind_rows(rows)
write_csv(res, output_path("organ_comparison", "summaries", "step7e_setM_claim_results.csv"))
cat("Rows:", nrow(res), "\n"); print(count(res, result), n = 30)
