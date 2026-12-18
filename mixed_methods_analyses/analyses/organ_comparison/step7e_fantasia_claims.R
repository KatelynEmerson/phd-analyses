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
# Step 7e: claim tests at named Fantasia places outside sets N and O, plus the
# Fantasia points deferred from N and O that these extractions now cover.
# One row per point. Spans = time between onsets / (written beats x the
# player's basic pace); 1 = basic pace. Silences beyond any written rest.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
SP <- rd("step7e_fantasia_spans.csv"); SI <- rd("step7e_fantasia_silences.csv"); J <- rd("step7e_fantasia_joins_by_voice.csv")
LD <- rd("step7e_fantasia_pedal_leads.csv"); L32 <- rd("step7e_fantasia_21_late_32nd.csv"); AS <- rd("step7e_fantasia_asynchrony.csv")
H <- rd("step7e_fantasia_joins_hands.csv") %>% filter(score_voice == "Hands")
N <- rd("step7e_setN_resolutions.csv"); B1 <- rd("step1b_median_tempo_paired.csv"); PL <- rd("stepP_added_notes_places.csv")
bb <- function(x) { s <- strsplit(x, "/")[[1]]; bar_beat_to_onset_beat("542a", as.numeric(s[1]), as.numeric(s[2])) }

sp <- function(p, o, from, to) { v <- SP$ratio[SP$performer == p & SP$organ == o & SP$from == from & SP$to == to]; if (length(v) == 0) NA_real_ else v[[1]] }
si <- function(p, o, pt) {
  hit <- which(SI$performer == p & SI$organ == o & SI$point == pt)
  if (length(hit) && "local_beat_n_spans" %in% names(SI)) lb_log_add_7e(p, o, pt, SI$local_beat_n_spans[hit[1]], SI$local_beat_window[hit[1]])
  if (length(hit) == 0) NA_real_ else SI$silence_before[hit[1]]
}
as_ <- function(p, o, pt, col) { v <- AS[[col]][AS$performer == p & AS$organ == o & AS$point == pt]; if (length(v) == 0) NA_real_ else v[[1]] }
gn <- function(p, o, bar, col) {
  idx <- which(N$performer == p & N$organ == o & N$bar == bar)
  if (col %in% c("local_beat_sec", "silence_beyond_written_sec") && length(idx) && "local_beat_n_spans" %in% names(N))
    lb_log_add_7e(p, o, sprintf("bar %s", bar), N$local_beat_n_spans[idx[1]], N$local_beat_window[idx[1]])
  if (length(idx) == 0) NA_real_ else N[[col]][idx[1]]
}
jn <- function(p, o) J %>% filter(performer == p, organ == o)
usual_artic <- function(p, o, pedal) { d <- if (pedal) jn(p, o) %>% filter(score_voice == "Pedal") else H %>% filter(performer == p, organ == o); if (nrow(d) < 5) NA_real_ else median(d$artic_pct) }
f2 <- function(x, k = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = k))
ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))
EQ <- function(fun, p) sprintf("E %s; Q %s", fun(p, "E"), fun(p, "Q"))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
nn <- function(...) { a <- c(...); if (any(is.na(a))) NA else TRUE }
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  force(value); force(result); force(comparison)
  lb <- lb_log_take_7e()
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
    claimant_value=value, comparison=comparison, result=result, notes=notes,
    local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window) }
spv <- function(p, pairs) paste(sapply(pairs, function(pr) sprintf("%s-%s E %s / Q %s", pr[1], pr[2], f2(sp(p,"E",pr[1],pr[2])), f2(sp(p,"Q",pr[1],pr[2])))), collapse = "; ")
siv <- function(p, pts) paste0("silence before ", paste(pts, collapse = "/"), " (s): E ", paste(sapply(pts, function(t) f2(si(p,"E",t))), collapse = "/"), "; Q ", paste(sapply(pts, function(t) f2(si(p,"Q",t))), collapse = "/"))
xt <- function(p) B1$extra_time_pct[B1$performer == p & B1$movement == "Fantasia"]
xt_note <- sprintf("Context: %d of %d players have negative extra time at Queens' in the Fantasia (group median %s points).",
  sum(B1$extra_time_pct[B1$movement == "Fantasia"] < 0), sum(B1$movement == "Fantasia"), f2(median(B1$extra_time_pct[B1$movement == "Fantasia"]), 1))

## 09-V01 (organ difference: more space at Queens')
p <- "09"
add("09-V01", p, "More space at Queens' = time at places more than a slower basic pace (Fantasia mean tempo drops more than median tempo at Queens')",
    "A (step 1b: extra time = mean change - median change)", sprintf("mean %s%%, median %s%%, extra %s points",
      f2(B1$mean_change_pct[B1$performer == p & B1$movement == "Fantasia"],1), f2(B1$median_change_pct[B1$performer == p & B1$movement == "Fantasia"],1), f2(xt(p),1)),
    "extra time < 0", if (xt(p) < 0) "holds" else "does not hold", xt_note)
r <- po(function(o) { a <- sp(p,o,"15/1","15/1.5"); b <- sp(p,o,"16/1","16/1.5"); if (is.na(nn(a,b))) NA else a > b })
add("09-V01", p, "15/1 given more time than 16/1", "H (span ratio)", spv(p, list(c("15/1","15/1.5"), c("16/1","16/1.5"))), "15/1 > 16/1", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- sp(p,o,"43/2","43/3"); b <- sp(p,o,"43/1","43/2"); c <- sp(p,o,"43/3","43/4"); if (is.na(nn(a,b,c))) NA else a > max(b, c) })
add("09-V01", p, "More time at 43/2 (breaking down to quavers to arrive at the 6/4 on beat 3)", "H (span ratio)", spv(p, list(c("43/1","43/2"), c("43/2","43/3"), c("43/3","43/4"))), "43/2 > neighbours", verdict_7e(r$E, r$Q))
add("09-V01", p, "Some effect at 44/1& (space before, more time, more onset asynchrony, or something else)", "H / I / Q",
    sprintf("time 44/1-44/1.5: E %s, Q %s; lift into 44/1&: E %s, Q %s; onset spread at 44/1&: E %s, Q %s (his usual E %s, Q %s)",
      f2(sp(p,"E","44/1","44/1.5")), f2(sp(p,"Q","44/1","44/1.5")), ms(gn(p,"E",44,"lift_into_resolution_sec")), ms(gn(p,"Q",44,"lift_into_resolution_sec")),
      ms(as_(p,"E","44/1.5","onset_spread_sec")), ms(as_(p,"Q","44/1.5","onset_spread_sec")), ms(as_(p,"E","44/1.5","usual_onset_spread_sec")), ms(as_(p,"Q","44/1.5","usual_onset_spread_sec"))),
    "open ('or something else')", "descriptive only")
pl <- list(c("15/1","15/1.5"), c("43/2","43/3")); okp <- sapply(pl, function(pr) { a <- sp(p,"Q",pr[1],pr[2]); b <- sp(p,"E",pr[1],pr[2]); if (is.na(nn(a,b))) NA else a > b })
d1 <- if (all(is.na(okp))) NA else all(okp[!is.na(okp)])
add("09-V01", p, "The organs compared: more time at these places (15/1, 43/2) at Queens' than at Emmanuel, relative to his basic pace", "H (span ratio)",
    spv(p, pl), "Q > E at every place measurable at both organs", verdict_7e(d1, d1, TRUE),
    sprintf("Places measurable at both organs: %s.", paste(sapply(pl, `[`, 1)[!is.na(okp)], collapse = ", ")))

## 09-V02 (organ difference)
add("09-V02", p, "More time at places at Queens', beyond his general slowing (step 1b)", "A (step 1b)", sprintf("extra %s points", f2(xt(p),1)), "extra time < 0",
    if (xt(p) < 0) "holds" else "does not hold", paste("Same Fantasia figure as 09-V01 (one measure, two claims).", xt_note))
d2 <- { a <- sp(p,"Q","20/4","21/1"); b <- sp(p,"E","20/4","21/1"); c <- sp(p,"Q","22/1","22/2"); d <- sp(p,"E","22/1","22/2"); if (is.na(nn(a,b,c,d))) NA else (a > b) && (c > d) }
add("09-V02", p, "Shown at 20/4-21/1 and 22/1: more time there at Queens' than at Emmanuel", "H (span ratio)", spv(p, list(c("20/4","21/1"), c("22/1","22/2"))), "Q > E at both", verdict_7e(d2, d2, TRUE))
r <- po(function(o) { a <- sp(p,o,"22/1","22/2"); b <- sp(p,o,"20/4","21/1"); if (is.na(nn(a,b))) NA else a > b })
add("09-V02", p, "22/1 the biggest moment: more time at 22/1 than at 20/4-21/1", "H", spv(p, list(c("20/4","21/1"), c("22/1","22/2"))), "22/1 > 20/4-21/1", verdict_7e(r$E, r$Q),
    "Group context: most players take their time into 21/1 (median 1.25x basic pace) and move through 22/1 (median 0.88-0.95).")
r <- po(function(o) { a <- sp(p,o,"24/1","24/3"); b <- sp(p,o,"22/1","22/2"); if (is.na(nn(a,b))) NA else a < b })
add("09-V02", p, "24 less: less time at 24 than at 22", "H", spv(p, list(c("22/1","22/2"), c("24/1","24/3"))), "24/1-24/3 < 22/1-22/2", verdict_7e(r$E, r$Q), "No onset at 24/2, so 24 is timed over two beats.")
r <- po(function(o) { a <- sp(p,o,"20/2.25","20/3"); b <- sp(p,o,"20/3","20/4"); if (is.na(nn(a,b))) NA else mean(c(a, b)) < 1 })
add("09-V02", p, "Moving forward from 20/2 to the end of 20 (shorter beats)", "L", spv(p, list(c("20/2.25","20/3"), c("20/3","20/4"))), "mean < 1 (faster than basic pace)", verdict_7e(r$E, r$Q))

## 15-01 (no organ difference)
p <- "15"
r <- po(function(o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", onset_beat >= bb("22/1"), onset_beat < bb("23/1")); u <- usual_artic(p,o,TRUE); if (nrow(d) == 0 || is.na(u)) NA else median(d$artic_pct) < u })
add("15-01", p, "Pedal in 22 more detached than his usual pedal articulation", "K (pedal joins, % of IOI)",
    EQ(function(p,o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", onset_beat >= bb("22/1"), onset_beat < bb("23/1")); sprintf("22: %s vs usual %s", if (nrow(d)) f2(median(d$artic_pct),1) else "NA", f2(usual_artic(p,o,TRUE),1)) }, p),
    "22 < usual", verdict_7e(r$E, r$Q), "Pedal at Emmanuel only through the coupler.")
r <- po(function(o) { a <- c(sp(p,o,"21/3","21/4"), sp(p,o,"21/4","22/1")); b <- c(sp(p,o,"21/1","21/2"), sp(p,o,"21/2","21/3")); if (any(is.na(c(a,b)))) NA else mean(a) < mean(b) })
add("15-01", p, "Moving forward into 22/1: the beats into 22/1 shorter than the beats before", "L", spv(p, list(c("21/1","21/2"), c("21/2","21/3"), c("21/3","21/4"), c("21/4","22/1"))),
    "mean(21/3-22/1) < mean(21/1-21/3)", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- jn(p,o) %>% filter(score_voice == "Tenor", onset_beat >= bb("22/1"), onset_beat < bb("23/1")); u <- usual_artic(p,o,FALSE); if (nrow(d) == 0 || is.na(u)) NA else median(d$artic_pct) < u })
add("15-01", p, "The figura corta in the inner voice (tenor) of 22 highlighted: more detached than his usual", "K (tenor joins in 22, % of IOI)",
    EQ(function(p,o) { d <- jn(p,o) %>% filter(score_voice == "Tenor", onset_beat >= bb("22/1"), onset_beat < bb("23/1")); sprintf("%s vs usual manual %s", if (nrow(d)) f2(median(d$artic_pct),1) else "NA", f2(usual_artic(p,o,FALSE),1)) }, p),
    "22 tenor < usual (the hands)", verdict_7e(r$E, r$Q), "Only the 'more detached' half tested; 'or its long note longer' not separately timed.")

## 19-02 (no organ difference)
p <- "19"
r <- po(function(o) { a <- si(p,o,"21/1"); b <- c(si(p,o,"22/1"), si(p,o,"23/1")); if (is.na(a) || all(is.na(b))) NA else gt_s(a, max(b, na.rm = TRUE)) })
add("19-02", p, "Space before 21/1: the silence before 21/1 longer than before the neighbouring bar lines (22/1, 23/1)", "I", siv(p, c("21/1","22/1","23/1","24/1")),
    "21/1 > 22/1 and 23/1", verdict_7e(r$E, r$Q), "24/1 left out of the reference places: his own claim says he articulates the pedal there (shown for context). No onset at 20/1. Group context: median silence before 21/1 is 0.15 s at Emmanuel, 0.06 s at Queens'.")
r <- po(function(o) { d <- H %>% filter(performer == p, organ == o, onset_beat >= bb("22/3"), onset_beat < bb("24/1")); if (nrow(d) < 4) NA else {
  a <- median(d$lift_sec[d$onset_beat < bb("23/2")]); b <- median(d$lift_sec[d$onset_beat >= bb("23/2")]); if (is.na(nn(a,b))) NA else gt_s(a, b) } })
add("19-02", p, "Gaps from the end of 22 into 23 shrinking, towards near-legato at the end of 23", "K (the hands, 22/3-24/1)",
    EQ(function(p,o) { d <- H %>% filter(performer == p, organ == o, onset_beat >= bb("22/3"), onset_beat < bb("24/1")); if (nrow(d) < 4) "NA" else sprintf("median lift 22/3-23/2 %s, 23/2-24/1 %s; Spearman %s",
      ms(median(d$lift_sec[d$onset_beat < bb("23/2")])), ms(median(d$lift_sec[d$onset_beat >= bb("23/2")])), f2(suppressWarnings(cor(d$onset_beat, d$lift_sec, method = "spearman")))) }, p),
    "second half < first half", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", abs(next_onset_beat - bb("24/1")) < 1e-6); u <- usual_artic(p,o,TRUE); if (nrow(d) == 0 || is.na(u)) NA else d$artic_pct[1] < u })
add("19-02", p, "Pedal articulated at 24/1 (the shock): more detached into 24/1 than his usual pedal", "K (pedal join 23/4-24/1)",
    EQ(function(p,o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", abs(next_onset_beat - bb("24/1")) < 1e-6); sprintf("%s vs usual %s", if (nrow(d)) f2(d$artic_pct[1],1) else "NA", f2(usual_artic(p,o,TRUE),1)) }, p),
    "< usual", verdict_7e(r$E, r$Q), "Pedal at Emmanuel only through the coupler.")

## 23-02 (no organ difference; organ mention was a slip)
p <- "23"
r <- po(function(o) { a <- sp(p,o,"20/4","21/1"); b <- c(sp(p,o,"20/3","20/4"), sp(p,o,"21/1","21/2")); if (is.na(a) || any(is.na(b))) NA else a > max(b) })
add("23-02", p, "Much time at 20 to 21: the beat before 21/1 longer than the beats around it", "H", spv(p, list(c("20/3","20/4"), c("20/4","21/1"), c("21/1","21/2"))), "20/4-21/1 > neighbours", verdict_7e(r$E, r$Q))
r <- po(function(o) { v <- L32$delay_ratio_21_32nd[L32$performer == p & L32$organ == o]; if (length(v) == 0 || is.na(v)) NA else v > 1 })
add("23-02", p, "A late start to the demisemiquavers of 21 (later than their place at the local tempo)", "H (21/1.25 onset delay / written delay at the 21/3-21/4 tempo)",
    EQ(function(p,o) f2(L32$delay_ratio_21_32nd[L32$performer == p & L32$organ == o]), p), "> 1", verdict_7e(r$E, r$Q),
    sprintf("Group context: median %s (E) / %s (Q): most players start them late.", f2(median(L32$delay_ratio_21_32nd[L32$organ == "E"], na.rm=TRUE)), f2(median(L32$delay_ratio_21_32nd[L32$organ == "Q"], na.rm=TRUE))))
st <- list(c("21/3","21/4"), c("21/4","22/1"), c("22/1","22/2"), c("22/2","22/3"), c("22/3","22/4"), c("22/4","23/1")); un <- list(c("20/3","20/4"), c("20/4","21/1"), c("21/1","21/2"), c("21/2","21/3"))
dev <- function(p, o, prs) { v <- sapply(prs, function(pr) sp(p,o,pr[1],pr[2])); if (any(is.na(v))) NA_real_ else mean(abs(log(v))) }
r <- po(function(o) { a <- dev(p,o,st); b <- dev(p,o,un); if (is.na(nn(a,b))) NA else a < b })
add("23-02", p, "Steady from the second half of 21 through 22: closer to her basic pace than at 20-21", "L (mean |log span ratio|)",
    EQ(function(p,o) sprintf("21/3-23/1 %s vs 20/3-21/3 %s", f2(dev(p,o,st)), f2(dev(p,o,un))), p), "21/3-23/1 < 20/3-21/3", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", onset_beat >= bb("22/3"), next_onset_beat <= bb("24/1") + 1e-6)
  a <- d$lift_sec[abs(d$next_onset_beat - bb("24/1")) < 1e-6]; b <- d$lift_sec[d$next_onset_beat < bb("24/1") - 1e-6]; if (length(a) == 0 || length(b) == 0) NA else gt_s(a[1], median(b)) })
add("23-02", p, "The heavy chromatic bass released in 24: a gap in the pedal at 24 longer than in 22-23", "K (pedal lifts)",
    EQ(function(p,o) { d <- jn(p,o) %>% filter(score_voice == "Pedal", onset_beat >= bb("22/3"), next_onset_beat <= bb("24/1") + 1e-6)
      a <- d$lift_sec[abs(d$next_onset_beat - bb("24/1")) < 1e-6]; b <- d$lift_sec[d$next_onset_beat < bb("24/1") - 1e-6]; sprintf("into 24/1 %s vs 22-23 %s", if (length(a)) ms(a[1]) else "NA", if (length(b)) ms(median(b)) else "NA") }, p),
    "into 24/1 > 22-23", verdict_7e(r$E, r$Q), "Pedal at Emmanuel only through the coupler.")

## 25-04 (organ difference)
p <- "25"
fs <- function(p, o) { d <- SP %>% filter(performer == p, organ == o, group == "half_21_23") %>% arrange(from_beat)
  d <- d %>% mutate(beat = floor(from_beat + 1e-9)) %>% group_by(beat) %>% filter(n() == 2) %>% summarise(r = ratio[1] / ratio[2], .groups = "drop")
  if (nrow(d) < 4 || all(is.na(d$r))) NA_real_ else median(d$r, na.rm = TRUE) }
fe <- fs(p,"E"); fq <- fs(p,"Q")
add("25-04", p, "Emmanuel: the first part of each beat longer (21-23)", "H (first half-beat / second half-beat)", sprintf("median E %s; Q %s", f2(fe), f2(fq)), "> 1 at E",
    one(if (is.na(fe)) NA else fe > 1, "Emmanuel"))
d3 <- if (is.na(nn(fe, fq))) NA else fe > fq
add("25-04", p, "... more so than at Queens'", "H", sprintf("median E %s; Q %s", f2(fe), f2(fq)), "E > Q", verdict_7e(d3, d3, TRUE))
whole <- function(p, o) SP %>% filter(performer == p, organ == o, group == "p20_25", from_beat >= bb("21/1") - 1e-6, to_beat <= bb("24/1") + 1e-6) %>% arrange(from_beat)
tq <- { d <- whole(p,"Q") %>% filter(!is.na(ratio)); if (nrow(d) < 6) NA_real_ else suppressWarnings(cor(seq_len(nrow(d)), d$ratio, method = "spearman")) }
add("25-04", p, "Queens': starts slow, then gets faster (21-23)", "L (trend of beat spans 21/1-24/1)", sprintf("Spearman rho Q %s (E %s)", f2(tq),
    f2({ d <- whole(p,"E") %>% filter(!is.na(ratio)); if (nrow(d) < 6) NA else suppressWarnings(cor(seq_len(nrow(d)), d$ratio, method = "spearman")) })), "rho < 0 at Q", one(if (is.na(tq)) NA else tq < 0, "Queens'"), "Tested on direction; the trend is weak if |rho| < 0.5.")
r <- po(function(o) { a <- sp(p,o,"23/4","24/1"); b <- whole(p,o) %>% filter(from_beat >= bb("22/1") - 1e-6, to_beat <= bb("23/4") + 1e-6) %>% pull(ratio); if (is.na(a) || all(is.na(b))) NA else a > median(b, na.rm = TRUE) })
add("25-04", p, "Slowing just before 24/1 (at both)", "H", EQ(function(p,o) sprintf("23/4-24/1 %s vs 22-23 median %s", f2(sp(p,o,"23/4","24/1")),
    f2(median(whole(p,o) %>% filter(from_beat >= bb("22/1") - 1e-6, to_beat <= bb("23/4") + 1e-6) %>% pull(ratio), na.rm = TRUE))), p), "23/4-24/1 > median of 22-23", verdict_7e(r$E, r$Q),
    "24/1 is a pedal-only onset: rarely captured at Emmanuel.")
r <- po(function(o) { d <- LD %>% filter(performer == p, organ == o); a <- d$lead_sec[d$onset_beat >= bb("22/3") - 1e-6 & d$onset_beat <= bb("24/1") + 1e-6]; b <- d$lead_sec[d$onset_beat < bb("22/3") - 1e-6 | d$onset_beat > bb("24/1") + 1e-6]
  if (length(a) < 2 || length(b) < 5) NA else lt_s(median(a), median(b)) })
add("25-04", p, "The bass leads from 22/3: pedal slightly earlier than usual (especially at Queens')", "Q (pedal minus manual onset)",
    EQ(function(p,o) { d <- LD %>% filter(performer == p, organ == o); a <- d$lead_sec[d$onset_beat >= bb("22/3") - 1e-6 & d$onset_beat <= bb("24/1") + 1e-6]; b <- d$lead_sec[d$onset_beat < bb("22/3") - 1e-6 | d$onset_beat > bb("24/1") + 1e-6]
      sprintf("22/3-24/1 %s vs elsewhere %s", if (length(a)) ms(median(a)) else "NA", if (length(b)) ms(median(b)) else "NA") }, p), "22/3-24/1 < elsewhere", verdict_7e(r$E, r$Q),
    "'Possibly' in the draft; KE's 15 Nov note asked whether 'the bass leads' is a lead in time.")

## 08-M03 (tested at each organ)
p <- "08"
r <- po(function(o) { a <- si(p,o,"21/1"); b <- si(p,o,"22/1"); c <- sp(p,o,"20/4","21/1"); d <- sp(p,o,"21/4","22/1")
  s1 <- if (is.na(nn(a,b))) NA else gt_s(a, b); t1 <- if (is.na(nn(c,d))) NA else c > d; if (is.na(s1) && is.na(t1)) NA else isTRUE(s1) || isTRUE(t1) })
add("08-M03", p, "A marked arrival at 21/1: a gap or time before it longer than before 22/1 (no onset at 20/1)", "I / H",
    paste(siv(p, c("21/1","22/1")), "|", spv(p, list(c("20/4","21/1"), c("21/4","22/1")))), "gap or time before 21/1 > before 22/1", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- si(p,o,"36/1"); b <- c(si(p,o,"35/1"), si(p,o,"37/1")); c <- sp(p,o,"35/4","36/1"); d <- c(sp(p,o,"34/4","35/1"), sp(p,o,"36/4","37/1"))
  s1 <- if (is.na(a) || any(is.na(b))) NA else gt_s(a, max(b)); t1 <- if (is.na(c) || any(is.na(d))) NA else c > max(d); if (is.na(s1) && is.na(t1)) NA else isTRUE(s1) || isTRUE(t1) })
add("08-M03", p, "A marked arrival at 36/1: a gap or time before it longer than before 35/1 and 37/1", "I / H",
    paste(siv(p, c("35/1","36/1","37/1")), "|", spv(p, list(c("34/4","35/1"), c("35/4","36/1"), c("36/4","37/1")))), "gap or time before 36/1 > neighbours", verdict_7e(r$E, r$Q))
add("08-M03", p, "21/1 and 36/1 alike, as the same event twice", "H", spv(p, list(c("20/4","21/1"), c("35/4","36/1"))), "descriptive", "descriptive only")
add("08-M03", p, "The dissonances towards 37 (E-D-E) attacked: a gap before each dissonant note larger than his usual", "K", NA, "-", "deferred (dissonant notes to be located in the score)")

## 01-V02 (organ difference: trills at Queens' only)
p <- "01"; tq <- PL$trill_runs[PL$performer == p & PL$organ == "Q" & PL$place == "Fantasia 31-35"]
add("01-V02", p, "Trills in 31-35 at Queens' and not at Emmanuel", "P", sprintf("trill runs Q %s; E %s (E: capture faults, for listening)", tq, PL$trill_runs[PL$performer == p & PL$organ == "E" & PL$place == "Fantasia 31-35"]),
    "Q >= 1, E none (by listening)", if (length(tq) == 0) "not measurable" else if (tq >= 1) "holds" else "does not hold",
    "KE's listening, 17 Nov: the four Queens' trills (33/2.33, 33/4.24, 34/2.29, 34/4.19) are real; none at Emmanuel (the blip at 33/4 is a capture fault).")
# 30 Nov 2026 (KE): the fixed expectation reads 'a gap, possibly extra time', but only the gap had been measured
# (KE: an error in her verification of the expectations). Corrected after the results were seen, by the rule already
# used for time into a named place (09-V01 V4, V7): more time into 39/1 than the other beats of 38, by 2%.
# Before: "does not hold at Queens' (not recorded at Emmanuel)" (gap only).
b38 <- function(p, o, skip_first = FALSE) { v <- c(if (!skip_first) sp(p,o,"38/1","38/2"), sp(p,o,"38/2","38/3"), sp(p,o,"38/3","38/4")); v <- v[!is.na(v)]; if (length(v) < 2) NA_real_ else median(v) }
r <- po(function(o) { a <- si(p,o,"39/1"); b <- c(si(p,o,"38/1"), si(p,o,"40/1"))
  tg <- if (is.na(a) || all(is.na(b))) NA else gt_s(a, max(b, na.rm = TRUE))
  ti <- { x <- sp(p,o,"38/4","39/1"); m <- b38(p,o); if (is.na(x) || is.na(m)) NA else x > m * TIME_RATIO_HI_7E }
  t <- c(tg, ti); if (all(is.na(t))) NA else any(t, na.rm = TRUE) })
add("01-V02", p, "Space (a gap, possibly extra time) between the end of 38 and 39/1", "I / H",
    paste0(siv(p, c("38/1","39/1","40/1")), "; time into 39/1 (38/4-39/1) ", EQ(function(p,o) sprintf("%s vs the other beats of 38 %s", f2(sp(p,o,"38/4","39/1")), f2(b38(p,o))), p)),
    "gap before 39/1 > before 38/1 and 40/1 (20 ms), or time into 39/1 > the other beats of 38 (x 1.02)", verdict_7e(r$E, r$Q),
    "He calls this his ideal and 'doesn't know whether he did'. Corrected 30 Nov (KE): the 'extra time' in the fixed wording had not been measured; now read by the time-into rule (09-V01 V4, V7). Was: does not hold at Queens' (not recorded at Emmanuel).")
# 30 Nov 2026 (KE): the agogic accent he would ideally make on 38 was in his statement and flagged in the 15 Nov audit,
# but left out of the expectations (KE's verification error). Added after the results were seen; 'time on' rule (as 09-V02 F4).
r <- po(function(o) { x <- sp(p,o,"38/1","38/2"); m <- b38(p,o, skip_first = TRUE); if (is.na(x) || is.na(m)) NA else x > m * TIME_RATIO_HI_7E })
add("01-V02", p, "Agogic accent on 38 (ideal): more time on 38/1 than on the other beats of 38", "H",
    EQ(function(p,o) sprintf("38/1-38/2 %s vs 38/2-38/4 %s", f2(sp(p,o,"38/1","38/2")), f2(b38(p,o, skip_first = TRUE))), p),
    "time on 38/1 > the other beats of 38 (x 1.02)", verdict_7e(r$E, r$Q),
    "Added 30 Nov (KE), after the results were seen: in his statement ('I'm very happy to have an agogic accent on that [38]... I don't know if I did') and flagged in the 15 Nov audit, but left out of the expectations.")

## 11-01: added octaves (set P sends octave claims to listening)
add("11-01", "11", "Added lower octave (E flat) at 15-16 at Emmanuel and not at Queens'", "P (octaves): KE's listening, 17 Nov", "E: lower E flat heard; Q: absent", "E yes, Q no", "holds",
    "Set P's automatic octave rule fires for every Queens' player, so it is not used; organ difference claimed.")
add("11-01", "11", "The low D (pedal an octave down) at 20/1, which he now always plays", "P (octaves): KE's listening, 17 Nov", "E: low D heard; Q: low D heard", "both organs", "holds at both",
    "Notes below C3 may not be captured at Emmanuel.")

## Points deferred from set N, now measurable
p <- "11"
r <- po(function(o) { a <- SP %>% filter(performer == p, organ == o, group == "p37_40", from_beat >= bb("39/1") - 1e-6) %>% pull(ratio); b <- SP %>% filter(performer == p, organ == o, group == "p37_40", to_beat <= bb("39/1") + 1e-6) %>% pull(ratio)
  if (sum(!is.na(a)) < 3 || sum(!is.na(b)) < 3) NA else mean(abs(log(a)), na.rm = TRUE) < mean(abs(log(b)), na.rm = TRUE) })
add("11-01", p, "Back in tempo at 39/1 (after a possibly free 37-38)", "L (mean |log span ratio| 39/1-41/1 vs 37/1-39/1)",
    EQ(function(p,o) { a <- SP %>% filter(performer == p, organ == o, group == "p37_40", from_beat >= bb("39/1") - 1e-6) %>% pull(ratio); b <- SP %>% filter(performer == p, organ == o, group == "p37_40", to_beat <= bb("39/1") + 1e-6) %>% pull(ratio)
      sprintf("39-40 %s vs 37-38 %s", f2(mean(abs(log(a)), na.rm=TRUE)), f2(mean(abs(log(b)), na.rm=TRUE))) }, p), "39-40 closer to basic pace than 37-38", verdict_7e(r$E, r$Q))
p <- "25"
r <- po(function(o) { a <- sp(p,o,"8/4.625","9/1"); b <- sp(p,o,"8/4","8/4.625"); if (is.na(nn(a,b))) NA else a > b })
add("25-01", p, "A delay before 9/1: the last demisemiquavers of 8 (E flat-D-C sharp) longer than the ones before", "H", spv(p, list(c("8/4","8/4.625"), c("8/4.625","9/1"))), "last three > first five", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- sp(p,o,"15/1","15/1.5"); b <- sp(p,o,"16/1","16/1.5"); if (is.na(nn(a,b))) NA else a > b })
add("25-01", p, "15/1 longer than 16/1", "H", spv(p, list(c("15/1","15/1.5"), c("16/1","16/1.5"))), "15/1 > 16/1", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c(sp(p,o,"15/4","16/1"), sp(p,o,"16/4","17/1")); oth <- SP %>% filter(performer == p, organ == o, group == "p14_17", !(from %in% c("15/4","16/4"))) %>% pull(ratio)
  if (any(is.na(a)) || sum(!is.na(oth)) < 3) NA else min(a) > median(oth, na.rm = TRUE) })
add("25-01", p, "More time before 16/1 and before 17/1 than before the other beats in 14-17", "H",
    EQ(function(p,o) sprintf("15/4-16/1 %s, 16/4-17/1 %s, others median %s", f2(sp(p,o,"15/4","16/1")), f2(sp(p,o,"16/4","17/1")),
      f2(median(SP %>% filter(performer == p, organ == o, group == "p14_17", !(from %in% c("15/4","16/4"))) %>% pull(ratio), na.rm = TRUE))), p), "both > median of the others", verdict_7e(r$E, r$Q))
p <- "21"
r <- po(function(o) { a <- c(as_(p,o,"15/1.5","offset_spread_sec"), as_(p,o,"44/1.5","offset_spread_sec")); u <- as_(p,o,"15/1.5","usual_offset_spread_sec"); if (any(is.na(c(a,u)))) NA else lt_s(max(a), u) })
add("21-01", p, "Sharp release: a more synchronous release of the 15 and 44 resolutions (smaller offset spread than his usual)", "Q (offset spread)",
    EQ(function(p,o) sprintf("15 %s, 44 %s, usual %s", ms(as_(p,o,"15/1.5","offset_spread_sec")), ms(as_(p,o,"44/1.5","offset_spread_sec")), ms(as_(p,o,"15/1.5","usual_offset_spread_sec"))), p),
    "both < usual", verdict_7e(r$E, r$Q), "Group context: at 44 nearly every player releases far more together than usual.")
p <- "17"
r <- po(function(o) { u <- { d <- H %>% filter(performer == p, organ == o, abs((next_onset_beat - onset_beat) - 0.5) < 1e-6); if (nrow(d) < 10) NA_real_ else median(d$lift_sec) }
  s <- sapply(c(9, 15, 24, 25), function(b) gn(p,o,b,"silence_beyond_written_sec")); if (is.na(u) || all(is.na(s))) NA else all(sapply(s[!is.na(s)], function(z) gt_s(z, u))) })
add("17-M01", p, "Then a cut-off and a breath: more silence after each resolution than his usual between quavers", "I",
    EQ(function(p,o) { u <- { d <- H %>% filter(performer == p, organ == o, abs((next_onset_beat - onset_beat) - 0.5) < 1e-6); if (nrow(d) < 10) NA_real_ else median(d$lift_sec) }
      sprintf("after 9/15/24/25 %s; usual quaver lift %s", paste(sapply(c(9,15,24,25), function(b) ms(gn(p,o,b,"silence_beyond_written_sec"))), collapse = "/"), ms(u)) }, p),
    "every measurable bar > usual", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- c(as_(p,o,"44/1","onset_spread_sec"), as_(p,o,"44/1.5","onset_spread_sec")); u <- as_(p,o,"44/1","usual_onset_spread_sec"); b <- c(as_(p,o,"44/1","offset_spread_sec"), as_(p,o,"44/1.5","offset_spread_sec")); v <- as_(p,o,"44/1","usual_offset_spread_sec")
  x <- if (any(is.na(c(a,u)))) NA else lt_s(max(a), u); y <- if (any(is.na(c(b,v)))) NA else lt_s(max(b), v); if (is.na(x) && is.na(y)) NA else isTRUE(x) || isTRUE(y) })
add("17-M01", p, "44 'hard', together: smaller onset or offset spread than his usual", "Q",
    EQ(function(p,o) sprintf("onset %s/%s (usual %s); offset %s/%s (usual %s)", ms(as_(p,o,"44/1","onset_spread_sec")), ms(as_(p,o,"44/1.5","onset_spread_sec")), ms(as_(p,o,"44/1","usual_onset_spread_sec")),
      ms(as_(p,o,"44/1","offset_spread_sec")), ms(as_(p,o,"44/1.5","offset_spread_sec")), ms(as_(p,o,"44/1","usual_offset_spread_sec"))), p),
    "onset or offset spread at 44 < usual", verdict_7e(r$E, r$Q), "Group context: at 44 nearly every player releases far more together than usual.")
p <- "30"
r <- po(function(o) { a <- as_(p,o,"35/1","offset_spread_sec"); u <- as_(p,o,"35/1","usual_offset_spread_sec"); if (is.na(nn(a,u))) NA else lt_s(a, u) })
add("30-02", p, "Abrupt stop may show as a more synchronous release of the 35 chord", "Q (offset spread)",
    EQ(function(p,o) sprintf("%s vs usual %s", ms(as_(p,o,"35/1","offset_spread_sec")), ms(as_(p,o,"35/1","usual_offset_spread_sec"))), p), "< usual", verdict_7e(r$E, r$Q), "A possible trace.")

res <- bind_rows(rows)
write_csv(res, output_path("organ_comparison", "summaries", "step7e_fantasia_claim_results.csv"))
cat("Rows:", nrow(res), "\n"); print(count(res, result), n = 40)
