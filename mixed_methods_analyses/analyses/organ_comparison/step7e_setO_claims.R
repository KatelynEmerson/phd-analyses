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
# Step 7e: per-claim results for claims using Set O (Fantasia 31-35).
# One row per point (KE, 16 Nov). Per-organ verdicts (verdict_7e): Queens'
# first; Emmanuel only where the notes either side were captured. Pedal at
# Emmanuel exists only through the coupler: pedal points measurable there
# for 4 of 30 players. Added notes (set P): Queens' from stepP; Emmanuel
# trills settled by KE's listening (capture faults), per the set P notes.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")
S <- read_csv(output_path("organ_comparison", "summaries", "step7e_setO_summary.csv"), show_col_types = FALSE)
B <- one_beat_spans_7e(read_csv(output_path("organ_comparison", "summaries", "step7e_setO_beats.csv"), show_col_types = FALSE))
P <- read_csv(output_path("organ_comparison", "summaries", "stepP_added_notes_places.csv"), show_col_types = FALSE) %>% filter(place == "Fantasia 31-35")
CV <- read_csv(output_path("organ_comparison", "summaries", "step2_ibi_cv_per_performance.csv"), show_col_types = FALSE) %>%
  filter(version == "MAIN: whole movement", movement == "Fantasia") %>% select(performer, organ, cv_fantasia = cv_ibi_pct)
S <- S %>% left_join(CV, by = c("performer", "organ"))

s <- function(p, o, col) {
  idx <- which(S$performer == p & S$organ == o)
  v <- if (length(idx) == 0) NA_real_ else S[[col]][idx[1]]
  if (length(idx) && grepl("^silence_before_[0-9]+$", col)) {
    bar <- sub("silence_before_", "", col)
    nc <- paste0("local_beat_n_spans_", bar); wc <- paste0("local_beat_window_", bar)
    if (nc %in% names(S)) lb_log_add_7e(p, o, sprintf("bar %s/1", bar), S[[nc]][idx[1]], S[[wc]][idx[1]])
  }
  if (length(idx) && col %in% c("silence_after_35_1", "time_35_to_upbeat_ratio", "local_beat_35") && "local_beat_35_n_spans" %in% names(S))
    lb_log_add_7e(p, o, "35/1", S$local_beat_35_n_spans[idx[1]], S$local_beat_35_window[idx[1]])
  v
}
pp <- function(p, o, col) { v <- P[[col]][P$performer == p & P$organ == o]; if (length(v) == 0) NA_real_ else v[[1]] }
f2 <- function(x, k = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = k))
ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))
both <- function(p, col, fmt = f2) sprintf("E %s; Q %s", fmt(s(p, "E", col)), fmt(s(p, "Q", col)))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
grp <- function(o, col, fn = median) fn(S[[col]][S$organ == o], na.rm = TRUE)

rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  force(value); force(result); force(comparison)
  lb <- lb_log_take_7e()
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
                                     claimant_value=value, comparison=comparison, result=result, notes=notes,
                                     local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window)
}
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
sil_cols <- paste0("silence_before_", 32:37)
stop36 <- function(p) po(function(o) { v <- sapply(sil_cols, function(cn) s(p, o, cn)); if (is.na(v[5]) || all(is.na(v[-5]))) NA else gt_s(v[5], max(v[-5], na.rm = TRUE)) })
stop36_val <- function(p) paste0("silence before 32/1..37/1 (s, beyond written rest): E ", paste(sapply(sil_cols, function(cn) f2(s(p,"E",cn))), collapse="/"),
                                 "; Q ", paste(sapply(sil_cols, function(cn) f2(s(p,"Q",cn))), collapse="/"))
leap <- function(p) po(function(o) { a <- s(p,o,"leap_median_lift_sec"); b <- s(p,o,"nonleap_median_lift_sec"); c <- s(p,o,"leap_median_ioi_sec"); d <- s(p,o,"nonleap_median_ioi_sec")
  if (any(is.na(c(a, b, c, d)))) NA else gt_s(a, b) || gt_s(c, d) })
leap_val <- function(p) sprintf("lift at leaps / elsewhere: E %s / %s, Q %s / %s; IOI before leaps / elsewhere: E %s / %s, Q %s / %s",
  ms(s(p,"E","leap_median_lift_sec")), ms(s(p,"E","nonleap_median_lift_sec")), ms(s(p,"Q","leap_median_lift_sec")), ms(s(p,"Q","nonleap_median_lift_sec")),
  ms(s(p,"E","leap_median_ioi_sec")), ms(s(p,"E","nonleap_median_ioi_sec")), ms(s(p,"Q","leap_median_ioi_sec")), ms(s(p,"Q","nonleap_median_ioi_sec")))
leap_note <- sprintf("Group context, Queens': median lift %s at the leaps against %s elsewhere: a break at the leaps is what most players do.",
  ms(grp("Q","leap_median_lift_sec")), ms(grp("Q","nonleap_median_lift_sec")))
trend_val <- function(p) sprintf("slope (beat length / mean, per beat) E %s, Q %s; Spearman rho E %s, Q %s",
  f2(s(p,"E","slope_ratio_per_beat"),3), f2(s(p,"Q","slope_ratio_per_beat"),3), f2(s(p,"E","rho_trend")), f2(s(p,"Q","rho_trend")))
trace_txt <- function(p) { r <- c(E = s(p,"E","rho_trend"), Q = s(p,"Q","rho_trend"))
  paste(sapply(names(r), function(o) if (is.na(r[[o]])) paste(o, "NA") else paste(o, if (abs(r[[o]]) >= 0.5) (if (r[[o]] < 0) "quickening" else "slowing") else "no clear trend")), collapse = "; ") }
no_orn_Q <- function(p) { tq <- pp(p,"Q","trill_runs"); so <- pp(p,"Q","short_ornaments"); if (is.na(tq)) NA else (tq == 0 && so == 0) }
orn_val <- function(p) sprintf("trill runs / short ornaments: Q %s / %s; E %s / %s (E: capture faults, for listening)",
  f2(pp(p,"Q","trill_runs"),0), f2(pp(p,"Q","short_ornaments"),0), f2(pp(p,"E","trill_runs"),0), f2(pp(p,"E","short_ornaments"),0))
alt35 <- function(p) { r <- sapply(c("E","Q"), function(o) { a <- s(p,o,"silence_after_35_1"); v <- sapply(paste0("silence_before_", c(32:35, 37)), function(cn) s(p,o,cn))
  if (is.na(a) || all(is.na(v))) NA else gt_s(a, max(v, na.rm = TRUE)) })
  sprintf("Alternative reading for KE: the stop = the silence AFTER the 35/1 chord (beyond the written rest), E %s, Q %s s, against the bar-line silences 32/1-35/1 and 37/1: %s.",
    f2(s(p,"E","silence_after_35_1")), f2(s(p,"Q","silence_after_35_1")), verdict_7e(r[["E"]], r[["Q"]])) }
# 'An abrupt stop at 35' (KE, 16 Nov): a break BEFORE the 35/1 chord (silence before 35/1 longer than before
# 32/1-34/1), or a release AFTER it bigger than a steady local tempo would give (35/1 to the upbeat at 35/2&
# longer than its written 1.5 beats at the median beat of 33-34, by more than 2%).
stop35 <- function(p) po(function(o) {
  a <- s(p,o,"silence_before_35"); nb <- c(s(p,o,"silence_before_32"), s(p,o,"silence_before_33"), s(p,o,"silence_before_34"))
  before <- if (is.na(a) || all(is.na(nb))) NA else gt_s(a, max(nb, na.rm = TRUE))
  r <- s(p,o,"time_35_to_upbeat_ratio"); after <- if (is.na(r)) NA else r > TIME_RATIO_HI_7E
  if (is.na(before) && is.na(after)) NA else isTRUE(before) || isTRUE(after) })
stop35_val <- function(p) paste(sapply(c("E","Q"), function(o) sprintf("%s: before 35/1 %s s (32/1-34/1: %s); 35/1 to 35/2& %s x the steady time (silence after the chord, beyond the written rest, %s s)",
  o, f2(s(p,o,"silence_before_35")), paste(sapply(32:34, function(b) f2(s(p,o,paste0("silence_before_", b)))), collapse = "/"), f2(s(p,o,"time_35_to_upbeat_ratio")), f2(s(p,o,"silence_after_35_1")))), collapse = " | ")
stop35_where <- function(p) paste(sapply(c("E","Q"), function(o) {
  a <- s(p,o,"silence_before_35"); nb <- max(c(s(p,o,"silence_before_32"), s(p,o,"silence_before_33"), s(p,o,"silence_before_34")), na.rm = TRUE); r <- s(p,o,"time_35_to_upbeat_ratio")
  w <- c(if (isTRUE(gt_s(a, nb))) "a break before the chord", if (isTRUE(r > TIME_RATIO_HI_7E)) "a release after it"); paste0(o, ": ", if (length(w)) paste(w, collapse = " and ") else "neither") }), collapse = "; ")
beats_of <- function(p, o) B %>% filter(performer == p, organ == o)

## 02-03 (one organ described: Queens')
p <- "02"
JFp <- read_csv(output_path("organ_comparison", "summaries", "step7e_fantasia_joins_by_voice.csv"), show_col_types = FALSE) %>% filter(score_voice == "Pedal")
up <- median(JFp$artic_pct[JFp$performer == p & JFp$organ == "Q"])
okQ <- { a <- s(p,"Q","pedal_median_artic_pct"); if (is.na(a) || is.na(up)) NA else a <= up * (if (up < 0) TIME_RATIO_LO_7E else TIME_RATIO_HI_7E) }
add("02-03", p, "Pedal not especially legato at Queens' (he thinks he should have played it more legato there)", "pedal articulation (% of IOI, + = overlap)",
    sprintf("Q 31-35 %s vs his usual pedal in the Fantasia %s (group median in 31-35 %s)", f2(s(p,"Q","pedal_median_artic_pct"),1), f2(up,1), f2(grp("Q","pedal_median_artic_pct"),1)),
    "31-35 no more joined than his usual pedal", one(okQ, "Queens'"), "Read against his own pedal playing (KE, 16 Nov); the group is context.")
ev <- po(function(o) { d <- beats_of(p, o) %>% filter(bar >= 32, bar <= 34); a <- mean(d$ratio_to_mean[abs(d$beat_in_bar-2)<1e-6]); b <- mean(d$ratio_to_mean[d$beat_in_bar > 2.5])
  if (is.na(a) || is.na(b)) NA else a <= b * TIME_RATIO_HI_7E })
add("02-03", p, "No dwelling: beats at the harmonic events (each pedal leap, x/2 in 32-34) no longer than the beats after them",
    "beat length / mean (L)", sprintf("x/2 vs beats 3-4: E %s vs %s; Q %s vs %s",
      f2(mean(beats_of(p,"E") %>% filter(bar>=32,bar<=34,abs(beat_in_bar-2)<1e-6) %>% pull(ratio_to_mean))), f2(mean(beats_of(p,"E") %>% filter(bar>=32,bar<=34,beat_in_bar>2.5) %>% pull(ratio_to_mean))),
      f2(mean(beats_of(p,"Q") %>% filter(bar>=32,bar<=34,abs(beat_in_bar-2)<1e-6) %>% pull(ratio_to_mean))), f2(mean(beats_of(p,"Q") %>% filter(bar>=32,bar<=34,beat_in_bar>2.5) %>% pull(ratio_to_mean)))),
    "x/2 no more than 2% longer than beats 3-4 (step 1 threshold)", verdict_7e(ev$E, ev$Q))
add("02-03", p, "Not ornamented (no added notes in 31-35)", "P (added notes) + KE's listening (Emmanuel), 17 Nov", paste0(orn_val(p), ". Listening at Emmanuel: none"), "none at either", verdict_7e(no_orn_Q(p), TRUE), "Emmanuel settled by KE's listening: no trills or added notes.")
st <- stop36(p); tm <- po(function(o) { d <- beats_of(p, o); t36 <- d$ratio_to_mean[d$bar == 35 & abs(d$beat_in_bar-4)<1e-6]; tn <- d$ratio_to_mean[d$bar %in% 31:34 & abs(d$beat_in_bar-4)<1e-6]
  if (length(t36) == 0 || length(tn) == 0) NA else t36 > max(tn) })
add("02-03", p, "The 36 downbeat lands: a gap or time before 36/1 longer than before the neighbouring bar lines",
    "I (silence) and L (beat 35/4)", stop36_val(p), "silence before 36/1 > 32/1-35/1 and 37/1, or beat 35/4 > beats 31/4-34/4",
    # 30 Nov 2026 (KE): reclassified after the results were seen. His words name no means at 36/1 (only that it is 'the really
    # sort of jarring thing'); the expectation came from Claude's paraphrase ('lands', 4 Nov) and the 15 Nov audit. Was: does not hold at either.
    "descriptive: read with the playing (reclassified 30 Nov; was: does not hold at either)",
    "Read with the playing (step7e_02_03_hold36.R): he holds the 36/1 chord before the tenor E at both organs, 652 ms at Emmanuel (x 1.64 the written semiquaver; others' median x 1.77, 17th of 26) and 771 ms at Queens' (x 1.90; others' median x 1.76, 12th of 29), as nearly all players do.")
add("02-03", p, "'Inexorable drive': possible progressive quickening towards 36", "L (trend)", trend_val(p), "possible trace (|rho| >= 0.5)",
    paste("possible trace:", trace_txt(p)), "A possible trace, not a test (Read me convention).")

## 04-01
p <- "04"; l <- leap(p)
add("04-01", p, "A small break or extra time at each pedal leap (more than at the other pedal notes)", "pedal joins", leap_val(p),
    "lift or IOI at the leaps > elsewhere", verdict_7e(l$E, l$Q), leap_note)
add("04-01", p, "Crescendo in her score (KE): possible progressive timing change through 31-35", "L (trend)", trend_val(p), "possible trace",
    paste("possible trace:", trace_txt(p)), "A possible trace, not a test.")

## 06-03 (an idea at Emmanuel; read descriptively)
p <- "06"
add("06-03", p, "Continuous line: little difference between strong and weak beats (no metric hierarchy)", "beat length / mean, beat 1 vs others, 31-34",
    sprintf("beat 1 / others: E %s / %s; Q %s / %s", f2(s(p,"E","mean_ratio_beat1")), f2(s(p,"E","mean_ratio_other")), f2(s(p,"Q","mean_ratio_beat1")), f2(s(p,"Q","mean_ratio_other"))),
    # 30 Nov 2026 (KE): made testable after the results were seen (was: descriptive only). Rule set before applying it:
    # no metric hierarchy = beat 1 within the 2% timing minimum of the other beats (|ratio - 1| <= 0.02), read at Emmanuel,
    # the organ he described ('when I was playing it today'), by the one-organ rule; Queens' reported.
    "|beat 1 / other beats - 1| <= 0.02 at Emmanuel",
    { r1 <- s(p,"E","mean_ratio_beat1") / s(p,"E","mean_ratio_other"); if (is.na(r1)) "not measurable at Emmanuel" else if (abs(r1 - 1) <= MIN_TIME_RATIO_7E) "holds at Emmanuel" else "does not hold at Emmanuel" },
    sprintf("He is unsure he did it; an idea to try next time (Cautions). Made testable 30 Nov (KE), after the results were seen; was: descriptive only. Ratio E %s; Q %s (Queens' not described).",
      f2(s(p,"E","mean_ratio_beat1") / s(p,"E","mean_ratio_other"), 3), f2(s(p,"Q","mean_ratio_beat1") / s(p,"Q","mean_ratio_other"), 3)))

## 19-03
p <- "19"
hj <- po(function(o) { a <- s(p,o,"manual_median_artic_pct"); b <- s(p,o,"pedal_median_artic_pct"); if (is.na(a) || is.na(b) || s(p,o,"n_pedal_joins") < 10) NA else lt_s(s(p,o,"manual_median_lift_sec"), s(p,o,"pedal_median_lift_sec")) })
add("19-03", p, "Hands more joined than the pedal (binding hands, pedal marking time)", "articulation % of IOI (+ = overlap)",
    sprintf("manual / pedal: E %s / %s; Q %s / %s", f2(s(p,"E","manual_median_artic_pct"),1), f2(s(p,"E","pedal_median_artic_pct"),1), f2(s(p,"Q","manual_median_artic_pct"),1), f2(s(p,"Q","pedal_median_artic_pct"),1)),
    "manual more joined than pedal by at least 20 ms (lifts)", verdict_7e(hj$E, hj$Q), sprintf("Lifts, manual / pedal: E %s / %s; Q %s / %s (the 20 ms minimum is applied to the lifts).", ms(s(p,"E","manual_median_lift_sec")), ms(s(p,"E","pedal_median_lift_sec")), ms(s(p,"Q","manual_median_lift_sec")), ms(s(p,"Q","pedal_median_lift_sec"))))
l <- leap(p)
add("19-03", p, "Weight on each pedal leap: more time or separation at the leaps than at his other pedal notes", "pedal joins", leap_val(p),
    "lift or IOI at the leaps > elsewhere", verdict_7e(l$E, l$Q), leap_note)
add("19-03", p, "A tiny bit of space at the harmonic shocks (e.g. F minor to F major), without losing flow", "I", NA, "-", "deferred (bespoke batch: shock beats to be located in the score)")
st <- stop36(p)
add("19-03", p, "An abrupt stop at 35: a break before the 35/1 chord, or a release after it bigger than a steady tempo would give", "I / H (KE, 16 Nov)", stop35_val(p),
    "before 35/1 > before 32/1-34/1, or 35/1 to 35/2& > 1.02 x steady", verdict_7e(stop35(p)$E, stop35(p)$Q), stop35_where(p))

## 21-03 (organ difference: two ways)
p <- "21"
add("21-03", p, "Emmanuel: four-note chromatic units in the hands with a lift after each", "K", NA, "-", "deferred (bespoke batch: the manual units to be located in the score)")
pb <- { a <- s(p,"E","pedal_median_artic_pct"); b <- s(p,"E","manual_median_artic_pct"); if (is.na(a) || is.na(b) || s(p,"E","n_pedal_joins") < 10) NA else a > b }
add("21-03", p, "Emmanuel: pedal linear and bowed (more joined than the hands)", "articulation % of IOI",
    sprintf("E pedal / manual %s / %s (pedal joins captured at E: %s)", f2(s(p,"E","pedal_median_artic_pct"),1), f2(s(p,"E","manual_median_artic_pct"),1), f2(s(p,"E","n_pedal_joins"),0)),
    "pedal > manual at E", one(pb, "Emmanuel"))
rs <- { d <- beats_of(p, "E") %>% filter(bar >= 32, bar <= 34); a <- mean(d$ratio_to_mean[abs(d$beat_in_bar-2)<1e-6]); b <- mean(d$ratio_to_mean[abs(d$beat_in_bar-2)>1e-6]); if (is.na(a)||is.na(b)) NA else a > b }
add("21-03", p, "Emmanuel: perhaps a little time at each reset (x/2, start of each pedal descent)", "L", sprintf("E x/2 vs other beats in 32-34 (ratio to mean): %s vs %s",
    f2(mean(beats_of(p,"E") %>% filter(bar>=32,bar<=34,abs(beat_in_bar-2)<1e-6) %>% pull(ratio_to_mean))), f2(mean(beats_of(p,"E") %>% filter(bar>=32,bar<=34,abs(beat_in_bar-2)>1e-6) %>% pull(ratio_to_mean)))),
    "x/2 longer", one(rs, "Emmanuel"), "'Perhaps': hedged in the claim.")
hb <- { d <- beats_of(p, "E"); a <- d$ratio_to_mean[d$bar == 34 & abs(d$beat_in_bar-4)<1e-6]; b <- d$ratio_to_mean[d$bar %in% 31:34 & abs(d$beat_in_bar-4)>1e-6]; if (length(a)==0||length(b)==0) NA else a > median(b) }
add("21-03", p, "Emmanuel: perhaps holds back before the final chord (beat 34/4 longer than his other beats in 31-34)", "L",
    sprintf("E beat 34/4 ratio %s", f2((beats_of(p,"E") %>% filter(bar==34, abs(beat_in_bar-4)<1e-6) %>% pull(ratio_to_mean))[1])), "> median of the others", one(hb, "Emmanuel"), "'Perhaps': hedged.")
tq <- pp(p,"Q","trill_runs")
add("21-03", p, "Queens' (decided in the moment): one or two ascents trilled", "P (added notes) + KE's listening (Emmanuel), 17 Nov", paste0(orn_val(p), ". Listening at Emmanuel: none"), "at least one trill run at Q", one(if (is.na(tq)) NA else tq >= 1, "Queens'"), "KE's listening confirms no trills at Emmanuel, so the trills are a Queens' choice, as he says.")

## 30-02
p <- "30"
add("30-02", p, "No added notes in 31-34 (decided not to ornament)", "P + KE's listening (Emmanuel), 17 Nov", paste0(orn_val(p), ". Listening at Emmanuel: none (the blip at 31/1 is a capture fault)"), "none at either", verdict_7e(no_orn_Q(p), TRUE), "Emmanuel settled by KE's listening.")
st <- stop36(p)
add("30-02", p, "An abrupt stop at 35: a break before the 35/1 chord, or a release after it bigger than a steady tempo would give", "I / H (KE, 16 Nov)", stop35_val(p),
    "before 35/1 > before 32/1-34/1, or 35/1 to 35/2& > 1.02 x steady", verdict_7e(stop35(p)$E, stop35(p)$Q), stop35_where(p))
add("30-02", p, "Abrupt stop may show as a more synchronous release of the 35 chord", "Q (asynchrony)", NA, "-", "deferred (bespoke batch)")

## 13-04
p <- "13"; tq <- pp(p,"Q","trill_runs")
add("13-04", p, "Trills added (at both organs)", "P + KE's listening (Emmanuel), 17 Nov", paste0(orn_val(p), ". Listening at Emmanuel: the four trills (31/4, 32/4, 33/4, 34/4) are real"), "at least one trill run at each", verdict_7e(TRUE, if (is.na(tq)) NA else tq >= 1), "Emmanuel settled by KE's listening.")
add("13-04", p, "Possible progressive timing change through the section (tension growing)", "L (trend)", trend_val(p), "possible trace", paste("possible trace:", trace_txt(p)), "A possible trace, not a test.")
add("13-04", p, "Groups follow the harmony and bass (A-Bb-C-E to C; Ab-C-Db-D to Eb): more time or a gap at the start of each group", "H/I", NA, "-", "deferred (bespoke batch: groups to be located in the score)")
ns <- po(function(o) { a <- s(p,o,"mean_ratio_bar34"); b <- s(p,o,"mean_ratio_bar31_33"); if (is.na(a)||is.na(b)) NA else a <= b * TIME_RATIO_HI_7E })
add("13-04", p, "A sudden end at 35: no slowing into 35 (beats in 34 no longer than in 31-33)", "L", sprintf("bar 34 / bars 31-33 (ratio to mean): E %s / %s; Q %s / %s",
    f2(s(p,"E","mean_ratio_bar34")), f2(s(p,"E","mean_ratio_bar31_33")), f2(s(p,"Q","mean_ratio_bar34")), f2(s(p,"Q","mean_ratio_bar31_33"))), "34 no more than 2% slower than 31-33 (step 1 threshold)", verdict_7e(ns$E, ns$Q))

## 22-M01
p <- "22"
ol <- po(function(o) { a <- s(p,o,"manual_median_artic_pct"); b <- s(p,o,"usual_manual_artic_pct"); if (is.na(a)||is.na(b)) NA else a > b })
add("22-M01", p, "Over-legato: more overlap in 31-34 than her usual", "manual articulation % of IOI (+ = overlap)",
    sprintf("31-34 / whole Fantasia: E %s / %s; Q %s / %s", f2(s(p,"E","manual_median_artic_pct"),1), f2(s(p,"E","usual_manual_artic_pct"),1), f2(s(p,"Q","manual_median_artic_pct"),1), f2(s(p,"Q","usual_manual_artic_pct"),1)),
    "31-34 > usual", verdict_7e(ol$E, ol$Q), "She is unsure she achieved it, especially at the second organ (Cautions).")
add("22-M01", p, "Over-legato especially into the dissonances", "K", NA, "-", "deferred (bespoke batch: dissonances to be located)")
add("22-M01", p, "Progressive timing adjustment to 35 (likely slower, could be faster)", "L (trend)", trend_val(p), "possible trace", paste("possible trace:", trace_txt(p)), "A possible trace, not a test.")

## 27-M02 (Queens' described; Emmanuel the comparison)
p <- "27"
ev1 <- { a <- s(p,"Q","cv_31_34"); b <- s(p,"Q","cv_fantasia"); if (is.na(a)||is.na(b)) NA else a < b }
add("27-M02", p, "Very even beats in 31-34 at Queens': variation smaller than his usual", "beat CV % (31-34 vs whole Fantasia, step 2)",
    sprintf("Q %s vs %s", f2(s(p,"Q","cv_31_34"),1), f2(s(p,"Q","cv_fantasia"),1)), "31-34 < whole", one(ev1, "Queens'"),
    sprintf("Context: group at Queens' in 31-34, median %s%%, 10th percentile %s%%. Only 16 of 29 players are steadier here than across their whole Fantasia, so the comparison is informative.",
      f2(grp("Q","cv_31_34"),1), f2(grp("Q","cv_31_34", function(x, na.rm) quantile(x, .1, na.rm = na.rm)),1)))
ev2 <- { a <- s(p,"Q","cv_31_34"); b <- s(p,"E","cv_31_34"); if (is.na(a)||is.na(b)) NA else a < b }
add("27-M02", p, "... and smaller than at Emmanuel", "beat CV % in 31-34", both(p, "cv_31_34"), "Q < E", verdict_7e(ev2, ev2, TRUE))
st <- stop36(p)
add("27-M02", p, "A deliberate stop at 35: a break before the 35/1 chord, or a release after it bigger than a steady tempo would give", "I / H (KE, 16 Nov)", stop35_val(p),
    "before 35/1 > before 32/1-34/1, or 35/1 to 35/2& > 1.02 x steady", verdict_7e(stop35(p)$E, stop35(p)$Q), stop35_where(p))

## 25-M01
p <- "25"
fa <- po(function(o) { x <- s(p,o,"slope_ratio_per_beat"); if (is.na(x)) NA else x < 0 })
add("25-M01", p, "Getting faster towards 35: beat lengths shortening across 31-35", "L (trend)", trend_val(p), "slope < 0", verdict_7e(fa$E, fa$Q))
add("25-M01", p, "Pedal downbeats placed (longer, possibly ahead of the hands)", "H/Q", NA, "-", "not tested (Y part: he says he should have pedalled differently to get it)")
eq <- po(function(o) { a <- s(p,o,"cv_31_32"); b <- s(p,o,"cv_fantasia"); if (is.na(a)||is.na(b)) NA else a < b })
add("25-M01", p, "The beats of the first two bars almost equal", "beat CV % (31-32 vs whole Fantasia)", sprintf("E %s vs %s; Q %s vs %s",
    f2(s(p,"E","cv_31_32"),1), f2(s(p,"E","cv_fantasia"),1), f2(s(p,"Q","cv_31_32"),1), f2(s(p,"Q","cv_fantasia"),1)), "31-32 < whole", verdict_7e(eq$E, eq$Q),
    "Without the 31/1 entry beat (KE, 17 Nov), 31-32 is well below his whole-Fantasia variation at both organs; with it included, it was only just below. Verdict unchanged.")
ra <- po(function(o) { a <- s(p,o,"silence_after_35_1"); v <- sapply(paste0("silence_before_", 32:35), function(cn) s(p,o,cn)); if (is.na(a) || all(is.na(v))) NA else gt_s(a, max(v, na.rm = TRUE)) })
add("25-M01", p, "At 35 a big release then a big upbeat: more silence after 35/1 than before the neighbouring bar lines", "I (silence, beyond written rest)",
    sprintf("after 35/1: E %s, Q %s; %s", f2(s(p,"E","silence_after_35_1")), f2(s(p,"Q","silence_after_35_1")), stop36_val(p)), "after 35/1 > before 32/1-35/1", verdict_7e(ra$E, ra$Q))

## 15-M03 (Queens' described; a break at Emmanuel implied)
p <- "15"
lq <- { a <- s(p,"Q","silence_before_35"); v <- c(s(p,"Q","silence_before_32"), s(p,"Q","silence_before_33"), s(p,"Q","silence_before_34")); if (is.na(a)||all(is.na(v))) NA else lt_s(a, min(v, na.rm = TRUE)) }
add("15-M03", p, "Queens': less silence before 35/1 than before 32/1, 33/1, 34/1 (slurred into 35)", "I (silence)", stop36_val(p), "35/1 < 32-34 at Q", one(lq, "Queens'"))
o34 <- { a <- s(p,"Q","manual_34_median_artic_pct"); u <- s(p,"Q","usual_manual_artic_pct"); if (is.na(a) || is.na(u)) NA else a > u }
add("15-M03", p, "Queens': really legato in 34: more joined than his usual touch in the Fantasia", "K (the hands: bar 34 against his whole Fantasia, % of IOI)",
    sprintf("Q %s vs usual %s (E %s vs %s)", f2(s(p,"Q","manual_34_median_artic_pct"),1), f2(s(p,"Q","usual_manual_artic_pct"),1), f2(s(p,"E","manual_34_median_artic_pct"),1), f2(s(p,"E","usual_manual_artic_pct"),1)),
    "34 > usual at Q", one(o34, "Queens'"), "Legato read against his own touch in this piece (KE, 16 Nov), not as an overlap.")
ce <- { a <- s(p,"Q","silence_before_35"); b <- s(p,"E","silence_before_35"); if (is.na(a)||is.na(b)) NA else lt_s(a, b) }
add("15-M03", p, "Less silence before 35/1 at Queens' than at Emmanuel (a break at Emmanuel implied)", "I (silence)", both(p, "silence_before_35"), "Q < E", verdict_7e(ce, ce, TRUE))

results <- bind_rows(rows)
write_csv(results, output_path("organ_comparison", "summaries", "step7e_setO_claim_results.csv"))
cat("Rows:", nrow(results), "\n"); print(count(results, result), n = 40)
