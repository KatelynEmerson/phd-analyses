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
# Step 7e: Fugue 39-42 claims (Point 6): 02-07, 06-06, 22-03, 07-02.
# Joins per voice from step7e_fugue_places.R; articulation % of IOI, + = overlap.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
J <- read_csv(output_path("organ_comparison", "summaries", "step7e_fugue_joins_by_voice.csv"), show_col_types = FALSE)
H <- read_csv(output_path("organ_comparison", "summaries", "step7e_fugue_joins_hands.csv"), show_col_types = FALSE) %>% filter(score_voice == "Hands")
husual <- function(p, o) { x <- H$artic_pct[H$performer == p & H$organ == o]; if (length(x) < 20) NA_real_ else median(x) }
f1 <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = 1))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
med <- function(p, o, cond, min_n = 3) { d <- J %>% filter(performer == p, organ == o) %>% filter({{ cond }}); if (nrow(d) < min_n) NA_real_ else median(d$artic_pct) }
# the same in lifts (s), for the 20 ms minimum (KE, 17 Nov)
ms <- function(x) ifelse(is.na(x) | !is.finite(x), "NA", paste0(round(1000 * x), " ms"))
medl <- function(p, o, cond, min_n = 3) { d <- J %>% filter(performer == p, organ == o) %>% filter({{ cond }}); if (nrow(d) < min_n) NA_real_ else median(d$lift_sec) }
rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
    claimant_value=value, comparison=comparison, result=result, notes=notes) }
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
gmed <- function(o, cls) median(J$artic_pct[J$organ == o & J$in_39_42 & J$join_class == cls])

## 02-07 (organ difference: Queens' slurred, contrasting; Emmanuel square)
p <- "02"
contrast <- function(o) { a <- med(p,o, in_39_42 & join_class == "chromatic rise"); b <- med(p,o, in_39_42 & join_class == "repeated note", 2); if (is.na(a) || is.na(b)) NA_real_ else a - b }
cE <- contrast("E"); cQ <- contrast("Q")
cv <- sprintf("chromatic / repeated: E %s / %s; Q %s / %s", f1(med(p,"E", in_39_42 & join_class == "chromatic rise")), f1(med(p,"E", in_39_42 & join_class == "repeated note", 2)),
              f1(med(p,"Q", in_39_42 & join_class == "chromatic rise")), f1(med(p,"Q", in_39_42 & join_class == "repeated note", 2)))
add("02-07", p, "Queens': legato chromatic ascents against detached repeated-note figures", "K (chromatic minus repeated, points)", paste(cv, sprintf("; contrast Q %s", f1(cQ))),
    "contrast > 0 at Q (repeated notes more detached than the chromatic ascents by at least 20 ms)", one({ a <- medl(p,"Q", in_39_42 & join_class == "chromatic rise"); b <- medl(p,"Q", in_39_42 & join_class == "repeated note", 2); if (is.na(a) || is.na(b)) NA else gt_s(b, a) }, "Queens'"))
d <- if (is.na(cE) || is.na(cQ)) NA else cQ > cE
add("02-07", p, "The contrast larger at Queens' than at Emmanuel", "K / D", sprintf("contrast E %s; Q %s", f1(cE), f1(cQ)), "Q > E", verdict_7e(d, d, TRUE),
    sprintf("Group context (median of all 39-42 joins): chromatic %s / repeated %s at E; %s / %s at Q.", f1(gmed("E","chromatic rise")), f1(gmed("E","repeated note")), f1(gmed("Q","chromatic rise")), f1(gmed("Q","repeated note"))))
uE <- med(p,"E", in_39_42 & upper); uQ <- med(p,"Q", in_39_42 & upper); d <- if (is.na(uE) || is.na(uQ)) NA else uE < uQ
add("02-07", p, "Emmanuel 'square': the upper voices more detached than at Queens'", "K (all upper-voice joins)", sprintf("E %s; Q %s", f1(uE), f1(uQ)), "E < Q", verdict_7e(d, d, TRUE))
rng <- function(o) { d <- J %>% filter(performer == p, organ == o, in_39_42, upper); if (nrow(d) < 8) NA_real_ else unname(quantile(d$artic_pct, .9) - quantile(d$artic_pct, .1)) }
d <- if (is.na(rng("E")) || is.na(rng("Q"))) NA else rng("Q") > rng("E")
add("02-07", p, "More grades of touch at Queens' ('a fancier thing'): wider range in 39-42", "D (90th - 10th percentile, upper voices)", sprintf("E %s; Q %s", f1(rng("E")), f1(rng("Q"))), "Q > E", verdict_7e(d, d, TRUE))
sl <- med(p,"Q", in_39_42 & upper & abs(to_beat_in_bar - 1) < 1e-6, 1)
add("02-07", p, "Queens': slurs across the beat into the downbeat (overlap into 40/1 and similar)", "K (upper-voice joins landing on beat 1)",
    sprintf("Q %s (E %s)", f1(sl), f1(med(p,"E", in_39_42 & upper & abs(to_beat_in_bar - 1) < 1e-6, 1))), "> 0 at Q", one(if (is.na(sl)) NA else sl > 0, "Queens'"))
tE <- med(p,"E", in_39_42 & join_class == "tenor"); tQ <- med(p,"Q", in_39_42 & join_class == "tenor"); d <- if (is.na(tE) || is.na(tQ)) NA else tQ > tE
add("02-07", p, "Left hand more legato at Queens' than at Emmanuel", "K (tenor joins)", sprintf("E %s; Q %s", f1(tE), f1(tQ)), "Q > E", verdict_7e(d, d, TRUE),
    sprintf("Group context: the left hand is more joined at Emmanuel for most players (median %s vs %s).", f1(gmed("E","tenor")), f1(gmed("Q","tenor"))))
r <- po(function(o) { d <- J %>% filter(performer == p, organ == o, in_39_42, join_class == "tenor", abs(next_onset_beat - onset_beat - 0.25) < 1e-6)
  if (nrow(d) < 8) NA else { b <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]; w <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) > 1e-6]; if (length(b) < 3 || length(w) < 3) NA else gt_s(median(b), median(w)) } })
add("02-07", p, "Left hand phrased in fours (automatically): a larger gap into each beat than within the group of four semiquavers", "K (tenor lifts, ms)",
    paste(sapply(c("E","Q"), function(o) { d <- J %>% filter(performer == p, organ == o, in_39_42, join_class == "tenor", abs(next_onset_beat - onset_beat - 0.25) < 1e-6)
      b <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]; w <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) > 1e-6]
      sprintf("%s into beat %s vs within %s ms", o, if (length(b)) round(1000*median(b)) else "NA", if (length(w)) round(1000*median(w)) else "NA") }), collapse = "; "),
    "into beat > within", verdict_7e(r$E, r$Q), "No organ difference stated for this point.")

## 06-06 (organ difference)
p <- "06"
chE <- med(p,"E", in_39_42 & join_class == "chromatic rise"); chQ <- med(p,"Q", in_39_42 & join_class == "chromatic rise")
d <- { a <- medl(p,"E", in_39_42 & join_class == "chromatic rise"); b <- medl(p,"Q", in_39_42 & join_class == "chromatic rise"); if (is.na(a) || is.na(b)) NA else lt_s(b, a) }   # more joined at Q: smaller lift by 20 ms
add("06-06", p, "Queens': rising chromatic lines near legato, more joined than at Emmanuel", "K (chromatic joins)", sprintf("E %s; Q %s (%% of IOI); lifts E %s, Q %s", f1(chE), f1(chQ), ms(medl(p,"E", in_39_42 & join_class == "chromatic rise")), ms(medl(p,"Q", in_39_42 & join_class == "chromatic rise"))), "Q more joined (lift smaller by 20 ms)", verdict_7e(d, d, TRUE))
ct <- function(o) { a <- med(p,o, in_39_42 & join_class == "chromatic rise"); b <- med(p,o, in_39_42 & join_class %in% c("repeated note","fourth")); if (is.na(a) || is.na(b)) NA_real_ else a - b }
ctl <- function(o) { a <- medl(p,o, in_39_42 & join_class == "chromatic rise"); b <- medl(p,o, in_39_42 & join_class %in% c("repeated note","fourth")); if (is.na(a) || is.na(b)) NA_real_ else b - a }
d <- if (is.na(ctl("E")) || is.na(ctl("Q"))) NA else gt_s(ctl("Q"), ctl("E"))   # contrast in lifts (ms), 20 ms minimum
add("06-06", p, "A bigger contrast at Queens' between the chromatic lines and the repeated notes and fourths", "K / D (chromatic minus repeated+fourths, points)",
    sprintf("E %s; Q %s (points); in lifts E %s, Q %s", f1(ct("E")), f1(ct("Q")), ms(ctl("E")), ms(ctl("Q"))), "Q > E (by 20 ms in lifts)", verdict_7e(d, d, TRUE))
add("06-06", p, "Emmanuel: chromatic lines long but a bit detached", "K (chromatic joins)", sprintf("E %s", f1(chE)), "< 0 at E (a lift of at least 20 ms)", one({ a <- medl(p,"E", in_39_42 & join_class == "chromatic rise"); if (is.na(a)) NA else gt_s(a, 0) }, "Emmanuel"))

## 22-03 (no organ difference; she doubts she managed it)
p <- "22"
r <- po(function(o) { a <- J %>% filter(performer == p, organ == o, next_onset_beat <= bar_beat_to_onset_beat("542b", 42, 1) + 1e-6, in_39_42)
  ch <- a$artic_pct[a$join_class == "chromatic rise"]; ot <- a$artic_pct[a$join_class != "chromatic rise"]; if (length(ch) < 3 || length(ot) < 5) NA else median(ch) > median(ot) })
add("22-03", p, "The chromatic line over-legato: more overlap than in the other voices (39-41)", "K",
    paste(sapply(c("E","Q"), function(o) { a <- J %>% filter(performer == p, organ == o, next_onset_beat <= bar_beat_to_onset_beat("542b", 42, 1) + 1e-6, in_39_42)
      sprintf("%s chromatic %s vs others %s", o, f1(median(a$artic_pct[a$join_class == "chromatic rise"])), f1(median(a$artic_pct[a$join_class != "chromatic rise"]))) }), collapse = "; "),
    "chromatic > others", verdict_7e(r$E, r$Q), "She doubts she managed it at either organ: read descriptively alongside.")
r <- po(function(o) { a <- med(p,o, in_39_42 & join_class == "chromatic rise"); u <- husual(p,o); if (is.na(a) || is.na(u)) NA else a > u })
add("22-03", p, "... and more overlap than her usual", "K", paste(sapply(c("E","Q"), function(o) sprintf("%s chromatic %s vs usual (whole Fugue, the hands) %s", o,
    f1(med(p,o, in_39_42 & join_class == "chromatic rise")), f1(husual(p,o)))), collapse = "; "), "chromatic > usual", verdict_7e(r$E, r$Q))

## 07-02 (no organ difference)
p <- "07"
r <- po(function(o) { a <- med(p,o, in_39_42 & join_class == "repeated note", 2); b <- med(p,o, in_39_42 & upper & join_class != "repeated note"); if (is.na(a) || is.na(b)) NA else a < b })
add("07-02", p, "Repeated notes in the upper voices separated more than his other upper-voice notes in 39-42", "K",
    paste(sapply(c("E","Q"), function(o) sprintf("%s repeated %s vs other upper %s", o, f1(med(p,o, in_39_42 & join_class == "repeated note", 2)), f1(med(p,o, in_39_42 & upper & join_class != "repeated note")))), collapse = "; "),
    "repeated < other", verdict_7e(r$E, r$Q))
r <- po(function(o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Soprano", abs(next_onset_beat - bar_beat_to_onset_beat("542b", 39, 4.5)) < 1e-6)
  b <- med(p,o, in_39_42 & upper & join_class != "repeated note"); if (nrow(d) == 0 || is.na(b)) NA else d$artic_pct[1] < b })
add("07-02", p, "A big space before 39/4& (the repeated B flat)", "K (soprano join 39/4-39/4&)",
    paste(sapply(c("E","Q"), function(o) { d <- J %>% filter(performer == p, organ == o, score_voice == "Soprano", abs(next_onset_beat - bar_beat_to_onset_beat("542b", 39, 4.5)) < 1e-6)
      sprintf("%s %s vs other upper %s", o, if (nrow(d)) f1(d$artic_pct[1]) else "NA", f1(med(p,o, in_39_42 & upper & join_class != "repeated note"))) }), collapse = "; "), "< other upper", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- med(p,o, in_39_42 & join_class == "tenor"); b <- med(p,o, in_39_42 & upper); if (is.na(a) || is.na(b)) NA else a > b })
add("07-02", p, "The tenor 'meanders': less articulated than the upper voices", "K",
    paste(sapply(c("E","Q"), function(o) sprintf("%s tenor %s vs upper %s", o, f1(med(p,o, in_39_42 & join_class == "tenor")), f1(med(p,o, in_39_42 & upper)))), collapse = "; "), "tenor > upper", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- med(p,o, !in_39_42 & join_class == "repeated note", 5); b <- med(p,o, in_39_42 & join_class == "repeated note", 2); if (is.na(a) || is.na(b)) NA else a > b })
add("07-02", p, "His general practice (not separating repeated notes much, especially in a dry acoustic): repeated notes elsewhere in the Fugue less separated than in 39-42", "K",
    paste(sapply(c("E","Q"), function(o) sprintf("%s elsewhere %s vs 39-42 %s", o, f1(med(p,o, !in_39_42 & join_class == "repeated note", 5)), f1(med(p,o, in_39_42 & join_class == "repeated note", 2)))), collapse = "; "),
    "elsewhere > 39-42", verdict_7e(r$E, r$Q))

res <- bind_rows(rows)
# Alignment gaps (KE to decide whether to repair): takes with no aligned notes in 39/3-43/1.
gap_note <- c(`02` = "No aligned notes in Fugue 39-42 in 02's Emmanuel take (an alignment gap: the take runs bars 1-115). Repairable in the alignment?",
              `07` = "No aligned notes in Fugue 39-42 in either of 07's takes (an alignment gap: both takes run bars 1-115). Repairable in the alignment?")
res <- res %>% mutate(notes = ifelse(player %in% names(gap_note) & grepl("not measurable", result),
                                     trimws(paste(notes, gap_note[player])), notes))
write_csv(res, output_path("organ_comparison", "summaries", "step7e_fugue3942_claim_results.csv"))
cat("Rows:", nrow(res), "\n")
for (i in seq_len(nrow(res))) cat(sprintf("%-14s %-62s | %s\n%15s%s\n", res$claim_id[i], substr(res$sub_prediction[i], 1, 62), res$result[i], "", substr(res$claimant_value[i], 1, 160)))
