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
# Step 7e: Fugue entry claims: 06-05, 14-06, 09-M01, 11-M01,
# 21-M01; plus the qualitative-only / not-measurable rows 12-05,
# 08-M02 (no calculation, reported with the quote).
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
E <- rd("step7e_fugue_entries.csv") %>% mutate(time_into = ifelse(time_into > 0.1, time_into, NA), time_on = ifelse(time_on > 0.1, time_on, NA))
WJ <- rd("step7e_fugue_entry_joins.csv"); RUNS <- rd("stepP_added_notes_runs.csv") %>% filter(piece == "542b")
f2 <- function(x, k = 2) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = k)); ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))
one <- function(ok, organ_name) if (is.na(ok)) paste("not measurable at", organ_name) else paste(if (ok) "holds" else "does not hold", "at", organ_name)
po <- function(fn) list(E = fn("E"), Q = fn("Q"))
rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both", measure=measure,
    claimant_value=value, comparison=comparison, result=result, notes=notes) }
ev <- function(p, o, ids, col) E %>% filter(performer == p, organ == o, entry_id %in% ids) %>% pull({{ col }})
oth <- function(p, o, ids, col) E %>% filter(performer == p, organ == o, !(entry_id %in% ids)) %>% pull({{ col }})

## 06-05: pick-ups to 44, 51, 101 = entries 9, 10, 16 (no organ difference)
p <- "06"; ids <- c(9, 10, 16)
r <- po(function(o) { cmp <- function(col) { a <- ev(p,o,ids,{{col}}); b <- oth(p,o,ids,{{col}}); if (sum(!is.na(a)) == 0 || sum(!is.na(b)) < 3) NA else median(a, na.rm=TRUE) > TIME_RATIO_HI_7E * median(b, na.rm=TRUE) }
  v <- c(cmp(time_into), cmp(time_on), cmp(voice_lift_before)); if (all(is.na(v))) NA else any(v, na.rm = TRUE) })
add("06-05", p, "The hidden entries brought out (pick-ups to 44, 51, 101): a gap before, or more time before or on the entry note, than at his other entries", "H / I",
    paste(sapply(c("E","Q"), function(o) sprintf("%s time into %s vs %s; time on %s vs %s; gap in the voice %s vs %s", o,
      f2(median(ev(p,o,ids,time_into), na.rm=TRUE)), f2(median(oth(p,o,ids,time_into), na.rm=TRUE)), f2(median(ev(p,o,ids,time_on), na.rm=TRUE)), f2(median(oth(p,o,ids,time_on), na.rm=TRUE)),
      ms(median(ev(p,o,ids,voice_lift_before), na.rm=TRUE)), ms(median(oth(p,o,ids,voice_lift_before), na.rm=TRUE)))), collapse = " | "),
    "any of the three more than 2% above his other entries (medians; step 1 threshold)", verdict_7e(r$E, r$Q),
    sprintf("Context, same entries, group median time into: E %s, Q %s (other entries E %s, Q %s).", f2(median(E$time_into[E$organ=="E" & E$entry_id %in% ids], na.rm=TRUE)),
      f2(median(E$time_into[E$organ=="Q" & E$entry_id %in% ids], na.rm=TRUE)), f2(median(E$time_into[E$organ=="E" & !E$entry_id %in% ids], na.rm=TRUE)), f2(median(E$time_into[E$organ=="Q" & !E$entry_id %in% ids], na.rm=TRUE))))

## 14-06 (organ difference: ornaments at entries at Emmanuel, not at Queens')
p <- "14"
orn_at <- function(o) { st <- E %>% filter(performer == p, organ == o) %>% select(entry_id, onset_beat)
  r <- RUNS %>% filter(performer == p, organ == o); sum(sapply(st$onset_beat, function(b) any(r$onset_beat >= b - 0.25 & r$onset_beat <= b + 1))) }
oq <- orn_at("Q"); oe <- orn_at("E")
# KE's listening (17 Nov) settles the Emmanuel side, where the capture misses ornaments and six entries.
add("14-06", p, "No ornaments on the first note of entries at Queens'", "P (MIDI) + KE's listening, 17 Nov",
    sprintf("MIDI: entries with an ornament run Q %d. Listening: only one, the cadential ornament at 110/2 just before the tenor entry at 110/2&; otherwise 'MUCH fewer' than at Emmanuel", oq),
    "none (or almost none) at Q", "holds at Queens'", "One cadential ornament just before entry 18.")
add("14-06", p, "Ornaments on the first note of entries at Emmanuel", "P + KE's listening, 17 Nov",
    "Listening: ornaments at 5 of 18 entries. ON the first note: 21/4& (entry 5, soprano, dotted passing tone), 43/4& (entry 9, soprano, dotted passing tone), 100/4& (entry 16, tenor: 'lots of ornaments'). JUST BEFORE: 36/2& (added passing tone in the soprano before the tenor entry at 36/4&, entry 8), 110/2 (before the tenor entry at 110/2&, entry 18)",
    "ornaments at the entries", "holds at Emmanuel",
    "The MIDI found none, because entries 9-11 and 16-18 were played on an uncaptured manual and the capture misses short ornaments. Other Emmanuel runs by ear: trills at 6/4 and 31/4 (towards the end of a subject, not its start), 77/1 (written trill; the 76/4& run) and 114/4.6 (the very end); 19/4 and 70 are capture faults.")
add("14-06", p, "More ornaments at the entries at Emmanuel than at Queens' (the organ difference she claims)", "KE's listening, 17 Nov",
    "Emmanuel: 5 of 18 entries ornamented on or just before the first note; Queens': 1 (cadential, 110/2)", "E > Q", "holds")

## 09-M01 (organ difference: heavier at Emmanuel, lighter at Queens')
p <- "09"; ids <- c(9, 10)
r <- po(function(o) { a <- ev(p,o,ids,first_artic); u <- E$usual_manual_artic[E$performer == p & E$organ == o][1]; if (all(is.na(a)) || is.na(u)) NA else median(a, na.rm=TRUE) < u })
add("09-M01", p, "Entries from within the texture (43/44, 50/51) heavier: their first note more detached than his usual", "K (first note into note 2, % of IOI)",
    paste(sapply(c("E","Q"), function(o) sprintf("%s %s vs usual %s", o, f2(median(ev(p,o,ids,first_artic), na.rm=TRUE),1), f2(E$usual_manual_artic[E$performer == p & E$organ == o][1],1))), collapse = "; "),
    "< usual", verdict_7e(r$E, r$Q))
a <- median(ev(p,"E",ids,first_artic), na.rm=TRUE); b <- median(ev(p,"Q",ids,first_artic), na.rm=TRUE); d <- if (is.na(a) || is.na(b)) NA else a < b
add("09-M01", p, "... more so at Emmanuel than at Queens' ('lighter' at Queens')", "K", sprintf("E %s; Q %s", f2(a,1), f2(b,1)), "E < Q", verdict_7e(d, d, TRUE),
    "KE allowed an exception to Chapter 3's 80% bound (17 Nov: extremes are what we want, examined carefully), but the check failed: the about -90% at entries 9 and 10 is not his touch. The score in notes.csv does not match what players play there: the G5 at 43/4.75 (beat 170.25) is played by 6 of 59; at 50/4.5 the A3 is played as E3 by 32 (A3 by 11) and the G5 at 50/4.75 as A5 by 37. Second notes are missing or mismatched, for KE to check against the print (Chapter 3 data). Not counted.")
add("09-M01", p, "A 'heavier attack' might show as a wider or narrower onset spread at the entry", "Q (onset spread)",
    paste(sapply(c("E","Q"), function(o) sprintf("%s entries 9/10 %s vs his other entries %s", o, ms(median(ev(p,o,ids,onset_spread), na.rm=TRUE)), ms(median(oth(p,o,ids,onset_spread), na.rm=TRUE)))), collapse = "; "),
    "possible trace", "descriptive only", "Not measurable from key timing: the attack itself (X part).")

## 11-M01 (no organ difference; perhaps clearer at Emmanuel)
p <- "11"
r <- po(function(o) { a <- ev(p,o,10,upper_lift_around); u <- E$usual_upper_lift[E$performer == p & E$organ == o][1]; if (all(is.na(a)) || is.na(u)) NA else gt_s(a[1], u) })
add("11-M01", p, "At 51: more gaps in the right hand around the entry than his usual right-hand gaps", "I/K (upper-voice lifts 50/4-51/2)",
    paste(sapply(c("E","Q"), function(o) sprintf("%s %s vs usual %s", o, ms(ev(p,o,10,upper_lift_around)[1]), ms(E$usual_upper_lift[E$performer == p & E$organ == o][1]))), collapse = "; "), "> usual", verdict_7e(r$E, r$Q))
r <- po(function(o) { a <- ev(p,o,9,other_lift_around); u <- E$usual_manual_lift[E$performer == p & E$organ == o][1]; if (all(is.na(a)) || is.na(u)) NA else gt_s(a[1], u) })
add("11-M01", p, "At 43: the other hand articulated more around the entry (the soprano enters, so the other voices)", "I/K (lifts in the other voices 43/4-44/2)",
    paste(sapply(c("E","Q"), function(o) sprintf("%s %s vs usual %s", o, ms(ev(p,o,9,other_lift_around)[1]), ms(E$usual_manual_lift[E$performer == p & E$organ == o][1]))), collapse = "; "), "> usual", verdict_7e(r$E, r$Q),
    "The draft said 'the right hand at 51 (and 43)'; at 43 the entry is in the soprano, so his 'other hand' is read as the other voices.")

## 21-M01 (no organ difference)
p <- "21"
r <- po(function(o) { d <- WJ %>% filter(performer == p, organ == o); a <- d$lift_sec[d$next_on_beat]; b <- d$lift_sec[!d$next_on_beat]; if (length(a) < 5 || length(b) < 5) NA else gt_s(median(a), median(b)) })
add("21-M01", p, "No slur across the beat in the subject: a larger gap before each note that starts a beat than within the beat", "K (within-entry lifts)",
    paste(sapply(c("E","Q"), function(o) { d <- WJ %>% filter(performer == p, organ == o); sprintf("%s into beat %s vs within %s", o, ms(median(d$lift_sec[d$next_on_beat])), ms(median(d$lift_sec[!d$next_on_beat]))) }), collapse = "; "),
    "into beat > within", verdict_7e(r$E, r$Q), "Read across all his entries (he varies them 'by ear').")
r <- po(function(o) { d <- WJ %>% filter(performer == p, organ == o) %>% mutate(bt = floor(from_beat_pos + 1e-9)); a <- d$artic_pct[d$bt %in% c(2, 4)]; b <- d$artic_pct[d$bt %in% c(1, 3)]
  if (length(a) < 5 || length(b) < 5) NA else median(a) > median(b) })
add("21-M01", p, "Beats 2 and 4 given weight (notes on beats 2 and 4 held fuller than on 1 and 3)", "K (within-entry articulation by beat)",
    paste(sapply(c("E","Q"), function(o) { d <- WJ %>% filter(performer == p, organ == o) %>% mutate(bt = floor(from_beat_pos + 1e-9)); sprintf("%s beats 2/4 %s vs 1/3 %s", o, f2(median(d$artic_pct[d$bt %in% c(2,4)]),1), f2(median(d$artic_pct[d$bt %in% c(1,3)]),1)) }), collapse = "; "),
    "2/4 > 1/3", verdict_7e(r$E, r$Q), "'Weight' read as a fuller (longer-held) note; not measurable: weight as force (X).")
r <- po(function(o) { a <- ev(p,o,5,time_on); b <- oth(p,o,5,time_on); if (all(is.na(a)) || sum(!is.na(b)) < 3) NA else a[1] > TIME_RATIO_HI_7E * median(b, na.rm = TRUE) })
add("21-M01", p, "The first note of an entry sometimes longer (e.g. the quaver at the end of 21, in a full texture)", "H (time on the first note, entry 5)",
    paste(sapply(c("E","Q"), function(o) sprintf("%s entry 5 %s vs his other entries %s", o, f2(ev(p,o,5,time_on)[1]), f2(median(oth(p,o,5,time_on), na.rm = TRUE)))), collapse = "; "),
    "entry 5 more than 2% above the others", verdict_7e(r$E, r$Q), "'Sometimes': the named example is tested; across entries it is descriptive.")

## No calculation (quoted)
add("12-05", "12", "Hadn't considered entry position or emergence from the texture", "Y", "-", "-", "qualitative only (quoted, not tested)")
add("08-M02", "08", "Today: entry at 50-51 marked by a manual change; normally left hidden", "X", "-", "-", "not measurable from key timing (manual change)")

res <- bind_rows(rows)
write_csv(res, output_path("organ_comparison", "summaries", "step7e_fugue_entry_claim_results.csv"))
for (i in seq_len(nrow(res))) cat(sprintf("%-12s %-60s | %s\n%13s%s\n", res$claim_id[i], substr(res$sub_prediction[i], 1, 60), res$result[i], "", substr(res$claimant_value[i], 1, 170)))
