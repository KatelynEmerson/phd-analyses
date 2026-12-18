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
# Step 7e: claim tests for MI and MIV places, the Set M points deferred
# earlier, and the remaining Fantasia 31-36 points now located in the score.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
J <- rd("step7e_MI_joins_by_voice.csv"); NV <- rd("step7e_MI_notes_by_voice.csv"); BL <- one_beat_spans_7e(rd("step7e_MI_beats.csv"))
SI <- rd("step7e_MI_silences.csv"); CH <- rd("step7e_MI_chord_holds.csv"); LD <- rd("step7e_MI_pedal_leads.csv"); M <- rd("step7e_setM_120_122.csv")
H <- rd("step7e_MI_joins_hands.csv") %>% filter(score_voice == "Hands"); JFH <- rd("step7e_fantasia_joins_hands.csv") %>% filter(score_voice == "Hands")
J4 <- rd("step7e_MIV_joins_by_voice.csv"); NV4 <- rd("step7e_MIV_notes_by_voice.csv")
JF <- rd("step7e_fantasia_joins_by_voice.csv"); SO <- rd("step7e_setO_summary.csv"); MJ <- rd("step7e_setO_manual_joins.csv")
ob <- function(mv, x) { s <- as.numeric(strsplit(x, "/")[[1]]); bar_beat_to_onset_beat(mv, s[1], s[2]) }
f2 <- function(x, k = 2) ifelse(is.na(x) | !is.finite(x), "NA", formatC(x, format = "f", digits = k)); ms <- function(x) ifelse(is.na(x) | !is.finite(x), "NA", paste0(round(1000 * x), " ms"))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
po <- function(fn) list(E = fn("E"), Q = fn("Q")); both_txt <- function(fn) paste(sapply(c("E", "Q"), function(o) paste(o, fn(o))), collapse = "; ")
rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  force(value); force(result); force(comparison)
  lb <- lb_log_take_7e()
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
    claimant_value=value, comparison=comparison, result=result, notes=notes,
    local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window) }
med_ <- function(x, n = 1) if (sum(!is.na(x)) < n) NA_real_ else median(x, na.rm = TRUE)
mb <- function(p, o) { x <- BL$beat_length_sec[BL$performer == p & BL$organ == o]; if (!length(x)) NA_real_ else median(x) }
on_at <- function(p, o, pos) { v <- NV$onset_sec[NV$performer == p & NV$organ == o & abs(NV$onset_beat - pos) < 1e-6]; if (length(v)) min(v) else NA_real_ }
span <- function(p, o, a, b) { x <- on_at(p,o,ob("MI",a)); y <- on_at(p,o,ob("MI",b)); if (is.na(x) || is.na(y)) NA_real_ else (y - x) / ((ob("MI",b) - ob("MI",a)) * mb(p,o)) }
si <- function(p, o, pt) {
  hit <- which(SI$performer == p & SI$organ == o & SI$point == pt)
  if (length(hit) && "local_beat_n_spans" %in% names(SI)) lb_log_add_7e(p, o, pt, SI$local_beat_n_spans[hit[1]], SI$local_beat_window[hit[1]])
  if (length(hit)) SI$silence_before[hit[1]] else NA_real_
}
mm <- function(p, o, col) { v <- M[[col]][M$performer == p & M$organ == o]; if (length(v)) v[1] else NA_real_ }
pd <- function(p, o, from, to) J %>% filter(performer == p, organ == o, score_voice == "Pedal", onset_beat >= ob("MI", from) - 1e-6, next_onset_beat <= ob("MI", to) + 1e-6)

## 12-03 (MI 31-35 pedal motif in fours; said after playing at Queens'; no organ difference)
p <- "12"
r <- po(function(o) { d <- pd(p,o,"31/1","34/1"); bw <- d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6]; wi <- d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]; if (length(bw) < 2 || length(wi) < 3) NA else gt_s(median(bw), median(wi)) })
add("12-03", p, "Lifts between the groups of four in the pedal (groups run from beat 2 to the next downbeat): gaps between groups longer than within", "I/K (pedal lifts 31-34)",
    both_txt(function(o) { d <- pd(p,o,"31/1","34/1"); sprintf("between %s vs within %s", ms(med_(d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6])), ms(med_(d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]))) }),
    "between > within", verdict_7e(r$E, r$Q), "Pedal at Emmanuel only through the coupler.")
r <- po(function(o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Pedal"); a <- d$lift_sec[abs(d$next_onset_beat - ob("MI","31/2")) < 1e-6]; b <- d$lift_sec[abs(d$next_onset_beat - ob("MI","31/1")) < 1e-6]
  if (!length(a) || !length(b)) NA else gt_s(a[1], b[1]) })
add("12-03", p, "The 31 downbeat belongs to the previous phrase: a gap after 31/1, not before it", "I (pedal lifts into 31/1 and 31/2)",
    both_txt(function(o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Pedal"); sprintf("into 31/1 %s, into 31/2 %s", ms(d$lift_sec[abs(d$next_onset_beat - ob("MI","31/1")) < 1e-6][1]), ms(d$lift_sec[abs(d$next_onset_beat - ob("MI","31/2")) < 1e-6][1])) }),
    "after 31/1 > before 31/1", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- H %>% filter(performer == p, organ == o, onset_beat >= ob("MI","31/1") - 1e-6, next_onset_beat <= ob("MI","34/1") + 1e-6)
  a <- d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6]; b <- d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]; if (length(a) < 2 || length(b) < 3) NA else gt_s(median(a), median(b)) })
add("12-03", p, "Perhaps a little of the same grouping in the hands (guessed)", "I/K (the hands: lifts into beat 2 vs others)",
    both_txt(function(o) { d <- H %>% filter(performer == p, organ == o, onset_beat >= ob("MI","31/1") - 1e-6, next_onset_beat <= ob("MI","34/1") + 1e-6)
      sprintf("into beat 2 %s vs others %s", ms(med_(d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6])), ms(med_(d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]))) }), "beat 2 > others", verdict_7e(r$E, r$Q), "'Guesses he did a little': hedged.")

## 09-02 (MI 32-35)
p <- "09"
lh <- function(p, o, b) med_((J %>% filter(performer == p, organ == o, score_voice == "Tenor", bar == b))$artic_pct, 2)
lhl <- function(p, o, b) med_((J %>% filter(performer == p, organ == o, score_voice == "Tenor", bar == b))$lift_sec, 2)
r <- po(function(o) { a <- lhl(p,o,32); b <- lhl(p,o,33); if (is.na(a) || is.na(b)) NA else gt_s(a, b) })   # left hand more detached in 32: lifts, 20 ms minimum
add("09-02", p, "Left hand more detached in 32 than in 33 (lighter first, heavier second)", "K (tenor joins by bar)", both_txt(function(o) sprintf("32 %s vs 33 %s", f2(lh(p,o,32),1), f2(lh(p,o,33),1))), "32 < 33", verdict_7e(r$E, r$Q))
st <- list(c("32/2","32/3","32/4","33/1","33/2"), c("33/2","33/3","33/4","34/1","34/2"), c("34/2","34/3","34/4","35/1","35/2"))
stm <- function(p, o, s) { v <- sapply(seq_len(length(s) - 1), function(i) span(p,o,s[i],s[i+1])); if (any(is.na(v))) NA_real_ else mean(v) }
r <- po(function(o) { a <- stm(p,o,st[[3]]); b <- c(stm(p,o,st[[1]]), stm(p,o,st[[2]])); if (is.na(a) || any(is.na(b))) NA else a > TIME_RATIO_HI_7E * max(b) })
add("09-02", p, "Time added on the third statement: its beats longer than those of the first two", "L (span ratio per statement)",
    both_txt(function(o) sprintf("statements 1/2/3 %s/%s/%s", f2(stm(p,o,st[[1]])), f2(stm(p,o,st[[2]])), f2(stm(p,o,st[[3]])))), "3 > 1 and 2 (by more than 2%)", verdict_7e(r$E, r$Q),
    "He is not sure he achieved the intensification at Emmanuel.")

## 11-04 (MI 32-35 and 111-114)
p <- "11"
st2 <- list(c("111/2","111/3","111/4","112/1","112/2"), c("112/2","112/3","112/4","113/1","113/2"))
prof <- function(p, o, s) sapply(seq_len(length(s) - 1), function(i) span(p,o,s[i],s[i+1]))
dif <- function(a, b) if (any(is.na(c(a, b)))) NA_real_ else mean(abs(log(a / b)))
r <- po(function(o) { a <- dif(prof(p,o,st[[1]]), prof(p,o,st[[2]])); b <- dif(prof(p,o,st2[[1]]), prof(p,o,st2[[2]])); if (is.na(a) || is.na(b)) NA else a <= b * TIME_RATIO_HI_7E })
add("11-04", p, "32 and 33 alike: the two statements differ no more than the repeated pair at 111-112", "L (mean |log ratio| between the two statements' beat spans)",
    both_txt(function(o) sprintf("32 vs 33 %s; 111 vs 112 %s", f2(dif(prof(p,o,st[[1]]), prof(p,o,st[[2]])), 3), f2(dif(prof(p,o,st2[[1]]), prof(p,o,st2[[2]])), 3))), "32/33 <= 111/112", verdict_7e(r$E, r$Q))
sl <- function(p, o, pos) { d <- J %>% filter(performer == p, organ == o, score_voice == "Soprano", abs(next_onset_beat - ob("MI", pos)) < 1e-6); if (nrow(d)) d$lift_sec[1] else NA_real_ }
r <- po(function(o) { a <- sl(p,o,"34/2"); b <- c(sl(p,o,"32/2"), sl(p,o,"33/2")); if (is.na(a) || all(is.na(b))) NA else gt_s(a, max(b, na.rm = TRUE)) })
add("11-04", p, "A little articulation where it drops a third (the third statement, 34/2): a larger gap than at 32-33", "I (soprano lift into each statement)",
    both_txt(function(o) sprintf("into 32/2 %s, 33/2 %s, 34/2 %s", ms(sl(p,o,"32/2")), ms(sl(p,o,"33/2")), ms(sl(p,o,"34/2")))), "34/2 > 32/2, 33/2", verdict_7e(r$E, r$Q), "'Hopefully': hedged.")
cad <- function(p, o, into, before) { a <- mean(sapply(seq_len(length(into) - 1), function(i) span(p,o,into[i],into[i+1]))); b <- mean(sapply(seq_len(length(before) - 1), function(i) span(p,o,before[i],before[i+1]))); a / b }
c35 <- function(p, o) cad(p, o, c("34/2","34/3","34/4","35/1"), c("32/2","32/3","32/4","33/1","33/2","33/3","33/4","34/1","34/2"))
c114 <- function(p, o) cad(p, o, c("113/2","113/3","113/4","114/1"), c("111/2","111/3","111/4","112/1","112/2","112/3","112/4","113/1","113/2"))
r <- po(function(o) { a <- c35(p,o); b <- c114(p,o); if (is.na(a) || is.na(b)) NA else a >= TIME_RATIO_LO_7E && b >= TIME_RATIO_LO_7E })
add("11-04", p, "Moving on into the cadences at 35 and 114 without accelerating", "L (beats into the cadence / beats before)",
    both_txt(function(o) sprintf("into 35 %s, into 114 %s", f2(c35(p,o)), f2(c114(p,o)))), "both >= 0.98 (no accelerando, step 1 threshold)", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c35(p,o); b <- c114(p,o); if (is.na(a) || is.na(b)) NA else b < a })
add("11-04", p, "The moving on clearer at 114 than at 35 ('not as big' at 35)", "L", both_txt(function(o) sprintf("into 35 %s, into 114 %s", f2(c35(p,o)), f2(c114(p,o)))), "114 < 35 (less held back)", verdict_7e(r$E, r$Q),
    "'Moving on' read as less time into the cadence relative to the beats before.")
add("11-04", p, "Any articulation change at the pedal E flats in 32-33?", "K (pedal lifts into 32/2, 33/2)",
    both_txt(function(o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Pedal"); sprintf("into 32/2 %s, 33/2 %s; his other pedal joins 31-34 %s",
      ms(d$lift_sec[abs(d$next_onset_beat - ob("MI","32/2")) < 1e-6][1]), ms(d$lift_sec[abs(d$next_onset_beat - ob("MI","33/2")) < 1e-6][1]),
      ms(med_((pd(p,o,"31/1","34/1") %>% filter(abs(to_beat_in_bar - 2) > 1e-6))$lift_sec))) }), "descriptive (KE's question)", "descriptive only")

## MI 71-75: 17-M03, 28-13, 22-10, 09-M04
p <- "17"
dj <- list(c("Tenor","72/1","72/2"), c("Tenor","73/3","73/4"), c("Alto","74/1","74/2"))
for (x in dj) {
  r <- po(function(o) { d <- J %>% filter(performer == p, organ == o, abs(onset_beat - ob("MI", x[2])) < 1e-6, abs(next_onset_beat - ob("MI", x[3])) < 1e-6)
    a <- d$lift_sec[d$score_voice == x[1]]; b <- d$lift_sec[d$score_voice != x[1]]; if (!length(a) || !length(b)) NA else lt_s(a[1], median(b)) })   # more joined = smaller lift, 20 ms minimum
  add("17-M03", p, sprintf("Dissonant note joined to its resolution: %s %s-%s more joined than the other notes in those chords", x[1], x[2], x[3]), "K (% of IOI)",
      both_txt(function(o) { d <- J %>% filter(performer == p, organ == o, abs(onset_beat - ob("MI", x[2])) < 1e-6, abs(next_onset_beat - ob("MI", x[3])) < 1e-6)
        sprintf("%s vs others %s", f2(d$artic_pct[d$score_voice == x[1]][1], 1), f2(med_(d$artic_pct[d$score_voice != x[1]]), 1)) }), "named step > others", verdict_7e(r$E, r$Q),
      if (x[1] == "Tenor") "The score file labels this line tenor; he calls it the alto." else "")
}
mj <- function(p, o) H %>% filter(performer == p, organ == o, onset_beat >= ob("MI","71/1") - 1e-6, next_onset_beat <= ob("MI","75/1") + 1e-6)
r <- po(function(o) { d <- mj(p,o); a <- d$lift_sec[round(d$to_beat_in_bar) %in% c(1, 3) & abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]; b <- d$lift_sec[round(d$to_beat_in_bar) %in% c(2, 4) & abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]
  if (length(a) < 3 || length(b) < 3) NA else gt_s(median(a), median(b)) })
add("17-M03", p, "Chord pairs articulated: the gap between pairs (into beats 1 and 3) larger than within a pair (into 2 and 4)", "I/K (the hands: lifts 71-75)",
    both_txt(function(o) { d <- mj(p,o); sprintf("between %s vs within %s", ms(med_(d$lift_sec[round(d$to_beat_in_bar) %in% c(1,3) & abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6])),
      ms(med_(d$lift_sec[round(d$to_beat_in_bar) %in% c(2,4) & abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]))) }), "between > within", verdict_7e(r$E, r$Q))
p <- "28"
hs <- function(p, o, vs) med_((NV %>% filter(performer == p, organ == o, score_voice %in% vs, onset_beat >= ob("MI","71/1") - 1e-6, onset_beat < ob("MI","75/1")))$hold_share, 2)
r <- po(function(o) { m <- hs(p,o,c("Alto","Tenor")); b <- hs(p,o,"Pedal"); t <- hs(p,o,"Soprano"); if (is.na(m) || (is.na(b) && is.na(t))) NA else m < min(c(b, t), na.rm = TRUE) })
add("28-13", p, "Middle notes held for a smaller share of their written value than the bass and top notes", "J (played / written length at basic pace)",
    both_txt(function(o) sprintf("middle %s, bass %s, top %s", f2(hs(p,o,c("Alto","Tenor"))), f2(hs(p,o,"Pedal")), f2(hs(p,o,"Soprano")))), "middle < bass and top", verdict_7e(r$E, r$Q),
    "Bass (pedal) rarely captured at Emmanuel; there the comparison is with the top voice only.")
a <- hs(p,"E",c("Alto","Tenor")); b <- hs(p,"Q",c("Alto","Tenor")); d <- if (is.na(a) || is.na(b)) NA else a > b
add("28-13", p, "Possibly more legato (fuller middle notes) at Emmanuel", "J", sprintf("E %s; Q %s", f2(a), f2(b)), "E > Q", verdict_7e(d, d, TRUE), "'Possibly': hedged; both rooms count as dry.")
p <- "22"
ld <- function(p, o, inside) { d <- LD %>% filter(performer == p, organ == o); w <- d$onset_beat >= ob("MI","71/2") - 1e-6 & d$onset_beat <= ob("MI","75/1") + 1e-6; med_(d$lead_sec[if (inside) w else !w], 2) }
okq <- { a <- ld(p,"Q",TRUE); b <- ld(p,"Q",FALSE); if (is.na(a) || is.na(b)) NA else a < b }
add("22-10", p, "The walking pedal leads: pedal slightly more ahead of the hands than her usual (Queens')", "Q (pedal minus manual onset)",
    sprintf("Q 71-75 %s vs elsewhere %s (E %s vs %s)", ms(ld(p,"Q",TRUE)), ms(ld(p,"Q",FALSE)), ms(ld(p,"E",TRUE)), ms(ld(p,"E",FALSE))), "71-75 < elsewhere at Q", one(okq, "Queens'"),
    "No direction stated for 'hands as colours' (Y part); only the pedal lead is tested.")
pcv <- function(p, o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Pedal", onset_beat >= ob("MI","71/2") - 1e-6, next_onset_beat <= ob("MI","75/1") + 1e-6); if (nrow(d) < 6) NA_real_ else 100 * sd(d$ioi_sec) / mean(d$ioi_sec) }
add("22-10", p, "Steady pedal tempo", "L (CV of pedal IOIs 71-75)", sprintf("Q %s%% (E %s%%)", f2(pcv(p,"Q"),1), f2(pcv(p,"E"),1)), "descriptive (no comparator stated)", "descriptive only",
    sprintf("Group median at Queens' %s%%.", f2(median(sapply(unique(J$performer), function(x) pcv(x, "Q")), na.rm = TRUE), 1)))
p <- "09"
tr <- function(p, o) { d <- mj(p,o) %>% filter(bar >= 71, bar <= 74) %>% group_by(bar) %>% summarise(a = median(artic_pct), .groups = "drop"); if (nrow(d) < 4) NA_real_ else suppressWarnings(cor(d$bar, d$a, method = "spearman")) }
r <- po(function(o) { x <- tr(p,o); if (is.na(x)) NA else x > 0 })
add("09-M04", p, "Hands increasingly legato from 71 to 74 (articulation more joined bar by bar)", "K (the hands: median articulation per bar; Spearman with bar)",
    both_txt(function(o) { d <- mj(p,o) %>% filter(bar >= 71, bar <= 74) %>% group_by(bar) %>% summarise(a = median(artic_pct), .groups = "drop"); sprintf("%s (rho %s)", paste(f2(d$a,1), collapse = "/"), f2(tr(p,o))) }),
    "rho > 0", verdict_7e(r$E, r$Q), "Which passage he meant is flagged unclear in the claims file.")
r <- po(function(o) { a <- si(p,o,"75/1"); b <- c(si(p,o,"72/1"), si(p,o,"73/1"), si(p,o,"74/1")); x <- if (is.na(a) || all(is.na(b))) NA else gt_s(a, max(b, na.rm = TRUE))
  c1 <- span(p,o,"74/4","75/1"); c2 <- c(span(p,o,"71/4","72/1"), span(p,o,"72/4","73/1"), span(p,o,"73/4","74/1")); y <- if (is.na(c1) || all(is.na(c2))) NA else c1 > max(c2, na.rm = TRUE)
  if (is.na(x) && is.na(y)) NA else isTRUE(x) || isTRUE(y) })
add("09-M04", p, "The reset after 74: a gap or time before 75/1 longer than between bars 71-74", "I / H",
    both_txt(function(o) sprintf("silence before 72/73/74/75 %s/%s/%s/%s s; time 74/4-75/1 %s vs earlier bar ends %s", f2(si(p,o,"72/1")), f2(si(p,o,"73/1")), f2(si(p,o,"74/1")), f2(si(p,o,"75/1")),
      f2(span(p,o,"74/4","75/1")), f2(max(c(span(p,o,"71/4","72/1"), span(p,o,"72/4","73/1"), span(p,o,"73/4","74/1")), na.rm = TRUE)))), "75/1 > the others (gap or time)", verdict_7e(r$E, r$Q))
a <- tr(p,"E"); b <- tr(p,"Q"); d <- if (is.na(a) || is.na(b)) NA else b > a
add("09-M04", p, "He did this better at Queens' (the growth in legato clearer there)", "K", sprintf("rho E %s; Q %s", f2(a), f2(b)), "Q > E", verdict_7e(d, d, TRUE), "'Better' read as a clearer legato growth.")

## 12-10 (MIV 68-72: downbeats not emphasised; said after playing at Queens')
p <- "12"
sop4 <- function(p, o) NV4 %>% filter(performer == p, organ == o, score_voice == "Soprano", onset_beat >= bar_beat_to_onset_beat("MIV", 67, 3) - 1e-6, onset_beat < bar_beat_to_onset_beat("MIV", 74, 1)) %>% arrange(onset_beat) %>%
  mutate(ioi = lead(onset_sec) - onset_sec, wr = lead(onset_beat) - onset_beat, ratio = ioi / wr)
dbs <- sapply(c(68, 70, 72), function(b) bar_beat_to_onset_beat("MIV", b, 1))
r <- po(function(o) { d <- sop4(p,o) %>% filter(is.finite(ratio)); j <- J4 %>% filter(performer == p, organ == o, score_voice == "Soprano", next_onset_beat >= min(d$onset_beat), next_onset_beat <= max(d$onset_beat))
  if (nrow(d) < 8) NA else { dl <- d %>% filter(onset_beat %in% dbs); ot <- d %>% filter(!onset_beat %in% dbs, abs(wr - 1) < 1e-6)
    lt <- all(dl$ratio >= min(ot$ratio) & dl$ratio <= max(ot$ratio)); jl <- j$lift_sec[j$next_onset_beat %in% dbs]; jo <- j$lift_sec[!j$next_onset_beat %in% dbs]
    lg <- if (length(jl) == 0 || length(jo) < 3) TRUE else all(jl >= min(jo) & jl <= max(jo)); lt && lg } })
add("12-10", p, "The downbeats 68/1, 70/1, 72/1 not emphasised: within the range of the neighbouring top-voice notes in length and in the gap before them", "H/I (top voice 67-73)",
    both_txt(function(o) { d <- sop4(p,o) %>% filter(is.finite(ratio)); sprintf("downbeat IOI (s per beat) %s; other crotchets %s-%s", paste(f2(d$ratio[d$onset_beat %in% dbs]), collapse = "/"),
      f2(min(d$ratio[!d$onset_beat %in% dbs & abs(d$wr - 1) < 1e-6])), f2(max(d$ratio[!d$onset_beat %in% dbs & abs(d$wr - 1) < 1e-6]))) }), "within range", verdict_7e(r$E, r$Q))

## Set M points deferred earlier
hb <- function(p, o) mm(p,o,"hold_121_sec") / mm(p,o,"mean_beat_117_119")
gh <- function(o) median(sapply(unique(M$performer), function(x) hb(x, o)), na.rm = TRUE)
r <- po(function(o) { x <- hb("10", o); if (is.na(x)) NA else x >= 2 * TIME_RATIO_LO_7E })
add("10-05", "10", "Chord held its full written value (minim = 2 beats at the 117-119 tempo) at both", "J (hold in beats)", both_txt(function(o) f2(hb("10", o))), ">= 2 beats (2% tolerance)", verdict_7e(r$E, r$Q),
    sprintf("Group median %s (E) / %s (Q) beats.", f2(gh("E")), f2(gh("Q"))))
add("10-05", "10", "Any measurable difference in chord length and the rest after it that could reflect his comfort (easier at Queens')", "J / M",
    sprintf("hold E %s, Q %s beats; gap after: E not measurable, Q %s s", f2(hb("10","E")), f2(hb("10","Q")), f2(mm("10","Q","chorale_gap_sec"))), "descriptive", "descriptive only")
r <- po(function(o) { x <- hb("21", o); if (is.na(x)) NA else x >= 2 * TIME_RATIO_LO_7E && x <= 2.5 })
add("21-06", "21", "Held about the written minim, not much longer, at both", "J (hold in beats at the 117-119 tempo)", both_txt(function(o) f2(hb("21", o))), "2 to 2.5 beats ('about', within 25%)", verdict_7e(r$E, r$Q),
    sprintf("Every player holds this fermata chord far beyond the minim (group median %s / %s beats); he is near the group median. The 25%% band for 'about' is for KE to confirm.", f2(gh("E")), f2(gh("Q"))))
r <- po(function(o) { d <- J %>% filter(performer == "21", organ == o, abs(next_onset_beat - ob("MI","120/2")) < 1e-6); lo <- d$lift_sec[d$score_voice %in% c("Tenor","Pedal")]; hi <- d$lift_sec[d$score_voice %in% c("Soprano","Alto")]
  if (!length(lo) || !length(hi)) NA else gt_s(median(lo), median(hi)) })
add("21-06", "21", "The lower two voices start 120/2 afresh while the right hand continues (a gap before 120/2 in the lower voices only)", "I (lifts into 120/2 by voice)",
    both_txt(function(o) { d <- J %>% filter(performer == "21", organ == o, abs(next_onset_beat - ob("MI","120/2")) < 1e-6); sprintf("lower %s vs upper %s", ms(med_(d$lift_sec[d$score_voice %in% c("Tenor","Pedal")])), ms(med_(d$lift_sec[d$score_voice %in% c("Soprano","Alto")]))) }),
    "lower > upper", verdict_7e(r$E, r$Q))
r <- po(function(o) { x <- hb("20", o); if (is.na(x)) NA else x >= 4 * TIME_RATIO_LO_7E })
add("20-09", "20", "The chord held long, 'a good semibreve, roughly'", "J (hold in beats at the 117-119 tempo)", both_txt(function(o) f2(hb("20", o))), "at least a semibreve (4 beats)", verdict_7e(r$E, r$Q),
    sprintf("Read against his own tempo, not the group; group median %s / %s beats.", f2(gh("E")), f2(gh("Q"))))
bm <- function(p, o, b0, b1) mean(BL$beat_length_sec[BL$performer == p & BL$organ == o & BL$bar >= b0 & BL$bar <= b1], na.rm = TRUE)
r <- po(function(o) { a <- bm("20",o,117,119); b <- bm("20",o,114,116); if (is.na(a) || is.na(b)) NA else a >= TIME_RATIO_LO_7E * b })
add("20-09", "20", "No accelerando into 120: beats in 117-119 not shorter than in 114-116", "L", both_txt(function(o) sprintf("117-119 %s s vs 114-116 %s s", f2(bm("20",o,117,119),3), f2(bm("20",o,114,116),3))), ">= 0.98x", verdict_7e(r$E, r$Q))
for (pl in c("29", "06")) {
  r <- po(function(o) { a <- si(pl,o,"121/1"); b <- c(si(pl,o,"119/1"), si(pl,o,"120/1"), si(pl,o,"120/3")); if (is.na(a) || all(is.na(b))) NA else gt_s(a, 0) && gt_s(a, max(b, na.rm = TRUE)) })
  sub <- if (pl == "29") "A micro-lift before 121 (against the slur): a small gap before 121/1, more than at the bar lines and half-bars before" else "His 'delay' before the chord: a gap before 121/1 longer than before 119/1, 120/1, 120/3"
  add(if (pl == "29") "29-06" else "06-08", pl, sub, "I (silence beyond written rest)", both_txt(function(o) sprintf("before 119/1, 120/1, 120/3, 121/1: %s/%s/%s/%s s", f2(si(pl,o,"119/1")), f2(si(pl,o,"120/1")), f2(si(pl,o,"120/3")), f2(si(pl,o,"121/1")))),
      "121/1 > 0 and > the others", verdict_7e(r$E, r$Q), paste0("Group context: most players overlap into 121/1 (median -0.08 s E, -0.06 s Q).",
        if (pl == "06") " At both organs he holds the soprano F5 of 120/4 right through the 121 chord instead of re-striking the F5 written at 121/1 (a tie, as in some editions; 05 does the same), so there is no gap; his delay shows as time (next row)." else ""))
}
r <- po(function(o) { a <- span("06",o,"120/4","121/1"); b <- c(span("06",o,"120/1","120/2"), span("06",o,"120/2","120/3"), span("06",o,"120/3","120/4")); if (is.na(a) || any(is.na(b))) NA else a > TIME_RATIO_HI_7E * max(b) })
add("06-08", "06", "His 'delay' as time: the beat before 121/1 longer than the other beats of 120", "H", both_txt(function(o) sprintf("120/4-121/1 %s vs 120 beats %s/%s/%s", f2(span("06",o,"120/4","121/1")),
    f2(span("06",o,"120/1","120/2")), f2(span("06",o,"120/2","120/3")), f2(span("06",o,"120/3","120/4")))), "> the others by more than 2%", verdict_7e(r$E, r$Q), "He is unsure he did it.")
tr118 <- function(p, o) { d <- BL %>% filter(performer == p, organ == o, bar >= 118, bar <= 119) %>% arrange(onset_beat); if (nrow(d) < 5) NA_real_ else suppressWarnings(cor(seq_len(nrow(d)), d$beat_length_sec, method = "spearman")) }
r <- po(function(o) { x <- tr118("14", o); if (is.na(x)) NA else x > 0 })
add("14-M03", "14", "Gradual slowing through 118-119 (beats lengthening)", "L (Spearman of beat length with position)", both_txt(function(o) sprintf("rho %s", f2(tr118("14", o)))), "rho > 0", verdict_7e(r$E, r$Q),
    "Tested on direction; weak if |rho| < 0.5.")
add("14-M03", "14", "A longer hold of the fermata at 125 at Queens' than at Emmanuel", "J", "125 not captured at Emmanuel for any player", "Q > E", "not measurable at Emmanuel",
    "The chorale bars (122-125) have no captured notes at Emmanuel (single-manual capture).")
rk <- function(p, o) { d <- CH %>% filter(performer == p, organ == o) %>% arrange(desc(hold_sec)); w <- which(abs(d$onset_beat - ob("MI","121/1")) < 1e-6); if (!length(w)) NA_integer_ else w[1] }
r <- po(function(o) { x <- rk("11", o); if (is.na(x)) NA else x <= 3 })
add("11-07", "11", "121 among his longest holds ('the point I might wait longest on')", "J (rank of the 121 chord among his chord holds in MI)",
    both_txt(function(o) sprintf("rank %s of %s", rk("11", o), nrow(CH %>% filter(performer == "11", organ == o)))), "top 3", verdict_7e(r$E, r$Q),
    "Chords = onsets with 3 or more pitches; holds over 12 s excluded as capture artefacts.")
r <- po(function(o) { a <- bm("07",o,117,119); b <- mb("07",o); if (is.na(a) || is.na(b)) NA else a <= TIME_RATIO_HI_7E * b })
add("07-06", "07", "117 moving, pushing through the chromatic sequence: beats in 117-119 no longer than his basic pace", "L", both_txt(function(o) sprintf("117-119 %s s vs basic %s s", f2(bm("07",o,117,119),3), f2(mb("07",o),3))),
    "<= basic pace (2%)", verdict_7e(r$E, r$Q))
rh <- function(p, o) { d <- NV %>% filter(performer == p, organ == o, abs(onset_beat - ob("MI","121/1")) < 1e-6); s <- d$onset_sec[d$score_voice == "Soprano"]; l <- d$onset_sec[d$score_voice != "Soprano"]; if (!length(s) || !length(l)) NA_real_ else min(s) - min(l) }
r <- po(function(o) { x <- rh("07",o); if (is.na(x)) NA else x > MIN_SEC_7E })
add("07-06", "07", "An agogic accent in the right hand only before 121/1 (the top note placed after the others)", "Q (soprano onset minus earliest other onset at 121/1)",
    both_txt(function(o) ms(rh("07",o))), "> 20 ms (Hirsh 1959 threshold, as set Q)", verdict_7e(r$E, r$Q), "Read as a delayed top note; 'right hand only' could also mean a lengthened note before it.")
add("12-M02", "12", "120 heard as a group of four, the left-hand motif shaped (left-hand articulation in 120 differing from his usual)", "K",
    both_txt(function(o) sprintf("tenor in 120 %s vs his usual tenor %s", f2(med_((J %>% filter(performer == "12", organ == o, score_voice == "Tenor", bar == 120))$artic_pct), 1),
      f2(med_((J %>% filter(performer == "12", organ == o, score_voice == "Tenor"))$artic_pct), 1))), "descriptive (direction not stated)", "descriptive only")
okq <- { a <- si("12","Q","125/1"); b <- c(si("12","Q","122/1"), si("12","Q","123/1"), si("12","Q","124/1")); if (is.na(a) || all(is.na(b))) NA else a > max(b, na.rm = TRUE) }
add("12-M02", "12", "A lift to Clav. I at 125: a gap before 125/1", "I", sprintf("Q before 122/123/124/125: %s/%s/%s/%s s", f2(si("12","Q","122/1")), f2(si("12","Q","123/1")), f2(si("12","Q","124/1")), f2(si("12","Q","125/1"))),
    "125/1 > the other chorale bar lines", one(okq, "Queens'"), "Emmanuel: chorale not captured.")
add("22-M04", "22", "A wish for the chorale to overlap the chord; in these rooms probably a gap at both", "M (chorale gap)", sprintf("Q %s s; E not measurable", f2(mm("22","Q","chorale_gap_sec"))),
    "descriptive (a wish)", "qualitative only (a wish); Queens' gap reported", "Y: a wish, not a claim about what she did.")

## Fantasia 31-36 points now located in the score
units <- list(c("Soprano","31/2","32/1","32/4"), c("Alto 2","31/4","32/3","33/2"), c("Alto 1","32/2","33/1","34/1"), c("Soprano","32/4","33/3","34/3"))
uq <- function(p, o) { jf <- JF %>% filter(performer == p, organ == o)
  res <- lapply(units, function(u) { v <- jf %>% filter(score_voice == u[1]); w <- v$lift_sec[v$onset_beat >= ob("542a", u[2]) - 1e-6 & v$next_onset_beat <= ob("542a", u[3]) + 1e-6]
    a <- v$lift_sec[abs(v$onset_beat - ob("542a", u[3])) < 1e-6 & abs(v$next_onset_beat - ob("542a", u[4])) < 1e-6]; c(after = if (length(a)) a[1] else NA, within = med_(w)) })
  m <- do.call(rbind, res); m }
okE <- { m <- uq("21","E"); k <- !is.na(m[, "after"]) & !is.na(m[, "within"]); if (sum(k) < 2) NA else gt_s(median(m[k, "after"]), median(m[k, "within"])) }
add("21-03", "21", "Emmanuel: four-note chromatic units (A-Bb-B-C, D-Eb-E-F, G-Ab-A-Bb, C-C#-D-Eb) with a lift after each", "K (lift after each unit vs within)",
    paste(sapply(c("E","Q"), function(o) { m <- uq("21", o); sprintf("%s after %s vs within %s", o, ms(med_(m[, "after"])), ms(med_(m[, "within"]))) }), collapse = "; "), "after > within at E", one(okE, "Emmanuel"),
    "Units confirmed from his quote (rising chromatic lines in the soprano and both altos). For the chapter (KE, 17 Nov): he plays the same units at Queens' (lift after vs within above), so the units are not an organ adaptation; what he describes as changing at Queens' is the trills.")
## 08-M03 (KE, 17 Nov): the soprano ('en dessus'), two places, each tested on its own. Definition set before looking:
## 'attack the mi' = the soprano lift into that E larger than his usual (median) soprano join in the Fantasia at that organ.
esop <- function(o) JF %>% filter(performer == "08", organ == o, score_voice == "Soprano")
einto <- function(o, pos) { v <- esop(o)$lift_sec[abs(esop(o)$next_onset_beat - ob("542a", pos)) < 1e-6]; if (length(v)) v[1] else NA_real_ }
eus <- function(o) med_(esop(o)$lift_sec, 20)
epct <- function(o, v) if (is.na(v)) NA_real_ else 100 * mean(esop(o)$lift_sec < v)
for (pl in list(c("36/2.5-37/1 (E-D sharp-E into 37/1)", "37/1"), c("37/3.5-37/4 (E-D sharp-E into 37/4)", "37/4"))) {
  r <- po(function(o) { v <- einto(o, pl[2]); u <- eus(o); if (is.na(v) || is.na(u)) NA else gt_s(v, u) })
  add("08-M03", "08", sprintf("The dissonance attacked, soprano %s: the lift into the E larger than his usual soprano join", pl[1]), "K (soprano lift into the E)",
      paste(sapply(c("E","Q"), function(o) { v <- einto(o, pl[2]); sprintf("%s %s (his usual %s; more detached than %s%% of his soprano joins)", o, ms(v), ms(eus(o)), ifelse(is.na(v), "NA", round(epct(o, v)))) }), collapse = "; "),
      "lift into the E > usual", verdict_7e(r$E, r$Q),
      "Places set by KE, 17 Nov ('en dessus': the soprano). Each of the two places is a separate point.")
}
mtr <- function(p, o) { d <- MJ %>% filter(performer == p, organ == o); if (nrow(d) < 8) NA_real_ else suppressWarnings(cor(d$onset_beat, d$artic_pct, method = "spearman")) }
st_ <- function(p, o) SO$rho_trend[SO$performer == p & SO$organ == o][1]
tt <- function(x, up) if (is.na(x)) "NA" else if (abs(x) >= 0.5) up else "no clear trend"
add("23-03", "23", "Possibly a crescendo made through timing or articulation (she did not say she did): articulation closing up, or a progressive beat change, through 31-35", "K / L (trend)",
    both_txt(function(o) sprintf("manual articulation rho %s (%s); beat rho %s (%s)", f2(mtr("23",o)), tt(mtr("23",o), if (isTRUE(mtr("23",o) > 0)) "closing up" else "opening up"), f2(st_("23",o)), tt(st_("23",o), if (isTRUE(st_("23",o) < 0)) "quickening" else "slowing"))),
    "possible trace", "possible trace (descriptive)", "Conceptual; the crescendo she means is registration (X).")
# 19-03 shocks, 13-04 groups and 22-M01 dissonances: see step7e_located_places.R

res <- bind_rows(rows)
write_csv(res, output_path("organ_comparison", "summaries", "step7e_mi_claim_results.csv"))
for (i in seq_len(nrow(res))) cat(sprintf("%-12s %-60s | %s\n%13s%s\n", res$claim_id[i], substr(res$sub_prediction[i], 1, 60), res$result[i], "", substr(res$claimant_value[i], 1, 170)))
