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
# Step 7e: per-claim results for claims using Set N (Fantasia resolutions).
# One row per point in the claim (KE, 16 Nov). Verdicts per organ, combined
# with verdict_7e(): Queens' first; Emmanuel only where its notes either side
# were captured. Measures (step7e_setN.R):
#   resolution_to_dissonance  = resolution's sounding length / dissonance quaver (< 1 = resolution shorter)
#   lift_into_resolution_sec  = resolution onset - latest release of the notes written to end there (< 0 = overlap/legato)
#   silence_beyond_written_sec = next written onset - resolution's release, minus the written rest there
#     at the local beat (one-beat spans; NA if that beat is not measurable, or the next note wasn't captured)
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")

N <- read_csv(output_path("organ_comparison", "summaries", "step7e_setN_resolutions.csv"), show_col_types = FALSE)
# 'Legato' read against the player's own touch in the piece (KE, 16 Nov): a join counts as legato when its
# lift is smaller than the median lift (strictly: 'at least a little less detached', KE 17 Nov) of the player's hands across the Fantasia at that organ.
HF <- read_csv(output_path("organ_comparison", "summaries", "step7e_fantasia_joins_hands.csv"), show_col_types = FALSE) %>% filter(score_voice == "Hands")
hlift <- function(p, o) { x <- HF$lift_sec[HF$performer == p & HF$organ == o]; if (length(x) < 20) NA_real_ else median(x) }
hpct <- function(p, o, v) { x <- HF$lift_sec[HF$performer == p & HF$organ == o]; if (length(x) < 20 || is.na(v)) NA_real_ else 100 * mean(x <= v) }
g <- function(p, o, bar, col) {
  idx <- which(N$performer == p & N$organ == o & N$bar == bar)
  v <- if (length(idx) == 0) NA_real_ else N[[col]][idx[1]]
  if (col %in% c("local_beat_sec", "silence_beyond_written_sec") && length(idx) && "local_beat_n_spans" %in% names(N))
    lb_log_add_7e(p, o, sprintf("bar %s", bar), N$local_beat_n_spans[idx[1]], N$local_beat_window[idx[1]])
  v
}
f2 <- function(x) ifelse(is.na(x), "NA", sprintf("%.2f", x))
vals <- function(p, col, bars) {
  paste0("E ", paste(sapply(bars, function(b) f2(g(p,"E",b,col))), collapse = "/"),
         "; Q ", paste(sapply(bars, function(b) f2(g(p,"Q",b,col))), collapse = "/"),
         " (bars ", paste(bars, collapse = "/"), ")")
}

rows <- list()
add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e())
  force(value); force(result); force(comparison)
  lb <- lb_log_take_7e()
  rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player, sub_prediction=subpred, organ="both",
                                     measure=measure, claimant_value=value, comparison=comparison,
                                     result=result, notes=notes,
                                     local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window)
}
per_organ <- function(fn) list(E = fn("E"), Q = fn("Q"))

## 02-01 (organ difference claimed)
p <- "02"; bars <- c(9, 15, 24, 25)
pooled <- function(o) { v <- sapply(bars, function(b) g(p,o,b,"resolution_to_dissonance")); if (all(is.na(v))) NA_real_ else median(v, na.rm=TRUE) }
rE <- pooled("E"); rQ <- pooled("Q")
add("02-01", p, "Emmanuel: resolution shorter than the dissonance (uneven pair)",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", bars),
    "median over bars 9/15/24/25 at E < 1",
    verdict_7e(chk_7e(function(x) x < 1, rE), NA, FALSE) %>% sub(" \\(Queens' not measurable\\)", "", .),
    sprintf("Median at E %s. Bars 15 and 24 rarely captured at E (bass/pedal at x/1).", f2(rE)))
diffok <- chk_7e(function(a, b) a < b, rE, rQ)
add("02-01", p, "Resolution shortened more at Emmanuel; pair more even (not shortened) at Queens'",
    "resolution_to_dissonance", sprintf("median E %s; Q %s", f2(rE), f2(rQ)),
    "median at E < median at Q",
    verdict_7e(diffok, diffok, TRUE),
    "Tested as the direction of his 'I definitely did... shortened more at E'. At Queens' his resolutions sound longer than the dissonance (ratio > 1), not just 'even'.")
po <- per_organ(function(o) chk_7e(function(a, b, c) gt_s(a, b) && gt_s(a, c), g(p,o,9,"silence_beyond_written_sec"), g(p,o,15,"silence_beyond_written_sec"), g(p,o,24,"silence_beyond_written_sec")))
add("02-01", p, "Bar 9 a complete stop: more silence after it than after 15 and 24, which run on",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(9, 15, 24)),
    "silence(9) > silence(15) and > silence(24)", verdict_7e(po$E, po$Q))

## 11-01 (organ difference only for the octave, set P; none here)
p <- "11"
po <- per_organ(function(o) chk_7e(function(a, b, c, d) gt_s(min(a, b), max(c, d)),
      g(p,o,9,"silence_beyond_written_sec"), g(p,o,14,"silence_beyond_written_sec"),
      g(p,o,15,"silence_beyond_written_sec"), g(p,o,16,"silence_beyond_written_sec")))
add("11-01", p, "9 and 14 arrivals followed by a stop; 15 and 16 continue (less silence)",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(9, 14, 15, 16)),
    "min(9, 14) > max(15, 16)", verdict_7e(po$E, po$Q),
    "He is unsure what he does at the resolutions: read descriptively (Cautions column).")
po <- per_organ(function(o) { r44 <- g(p,o,44,"resolution_to_dissonance"); oth <- sapply(c(9,14,15,16), function(b) g(p,o,b,"resolution_to_dissonance"))
      if (is.na(r44) || all(is.na(oth))) NA else abs(r44 - 1) < median(abs(oth - 1), na.rm = TRUE) })
add("11-01", p, "44: the two chords equal, more proportionately equal than the other resolutions",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", c(44, 9, 14, 15, 16)),
    "|r44 - 1| < median |r - 1| of 9/14/15/16", verdict_7e(po$E, po$Q))
add("11-01", p, "Back in tempo at 39/1", "L (tempo shape)", NA, "-", "deferred (bespoke batch)")

## 26-01 (no organ difference: both rooms 'dry')
p <- "26"
po <- per_organ(function(o) chk_7e(function(x) x < 1, g(p,o,9,"resolution_to_dissonance")))
add("26-01", p, "Strong-weak at 9: dissonance longer than its resolution",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", 9), "< 1", verdict_7e(po$E, po$Q))
po <- per_organ(function(o) { v <- sapply(c(15, 16, 44), function(b) g(p,o,b,"resolution_to_dissonance")); v <- v[!is.na(v)]; if (length(v) == 0) NA else mean(v < 1) > 0.5 })
add("26-01", p, "Strong-weak 'and similar' (15, 16, 44): dissonance longer than resolution",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", c(15, 16, 44)), "most of the measured bars < 1", verdict_7e(po$E, po$Q),
    "Context: at 16 almost every player holds the resolution through (group median above 1), so 16 works against any strong-weak claim.")
add("26-01", p, "Transitional: less silence after these resolutions than after her phrase ends",
    "I (silence)", NA, "-", "deferred (bespoke batch: needs her phrase-end silences)")

## 25-01 (no organ difference)
p <- "25"
po <- per_organ(function(o) chk_7e(function(x) x < 1, g(p,o,14,"resolution_to_dissonance")))
add("25-01", p, "14/1 (appoggiatura) longer than 14/1& (resolution)",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", 14), "< 1", verdict_7e(po$E, po$Q))
po <- per_organ(function(o) chk_7e(function(a, b, c) gt_s(a, b) && gt_s(a, c), g(p,o,14,"silence_beyond_written_sec"), g(p,o,15,"silence_beyond_written_sec"), g(p,o,16,"silence_beyond_written_sec")))
add("25-01", p, "A stop after 14: more silence than after 15 and 16",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(14, 15, 16)), "silence(14) > silence(15), silence(16)", verdict_7e(po$E, po$Q),
    sprintf("Resolution at 14 held for %s / %s %% of its IOI (E/Q): he says held 'at least its full value'.", f2(g(p,"E",14,"resolution_release_pct_of_ioi")), f2(g(p,"Q",14,"resolution_release_pct_of_ioi"))))
po <- per_organ(function(o) chk_7e(function(x) x < 1, g(p,o,9,"resolution_to_dissonance")))
add("25-01", p, "Decrescendo to the resolution (agreed when prompted): resolution shorter at 9",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", 9), "< 1", verdict_7e(po$E, po$Q),
    "Agreed when prompted, not volunteered.")
for (s in c("Delay before 9/1 (last demisemiquavers of 8 longer, or a gap before 9/1)",
            "15/1 longer than 16/1", "More time before 16/1 and before 17/1 than before the other beats in 14-17"))
  add("25-01", p, s, "H/I", NA, "-", "deferred (bespoke batch)")

## 21-01 (no organ difference)
p <- "21"
po <- per_organ(function(o) chk_7e(function(a, b, c) gt_s(b, a) && gt_s(c, a), g(p,o,14,"silence_beyond_written_sec"), g(p,o,15,"silence_beyond_written_sec"), g(p,o,44,"silence_beyond_written_sec")))
add("21-01", p, "15 and 44 released short: more silence after them than after 14",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(14, 15, 44)), "silence(15), silence(44) > silence(14)", verdict_7e(po$E, po$Q))
po <- per_organ(function(o) chk_7e(function(a, b) gt_s(a, b), g(p,o,9,"silence_beyond_written_sec"), g(p,o,14,"silence_beyond_written_sec")))
add("21-01", p, "A gap after the 9 arrival: more silence than after 14",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(9, 14)), "silence(9) > silence(14)", verdict_7e(po$E, po$Q))
po <- per_organ(function(o) { v <- sapply(c(9, 14, 15, 44), function(b) g(p,o,b,"silence_beyond_written_sec")); if (any(is.na(v))) NA else lt_s(v[2], min(v[-2])) })
add("21-01", p, "14 played through: the least silence of 9/14/15/44",
    "silence_beyond_written_sec", vals(p, "silence_beyond_written_sec", c(9, 14, 15, 44)), "14 is the minimum", verdict_7e(po$E, po$Q))
add("21-01", p, "Sharp release shows as a more synchronous release (smaller offset spread)", "Q (asynchrony)", NA, "-", "deferred (bespoke batch)")

## 17-M01 (no organ difference)
p <- "17"
for (b in c(9, 15, 24, 25)) local({
  bar <- b
  po <- per_organ(function(o) chk_7e(function(x, u) lt_s(x, u), g(p,o,bar,"lift_into_resolution_sec"), hlift(p,o)))
  add("17-M01", p, sprintf("Bar %d: resolution joined to the dissonance (legato)", bar),
      "lift_into_resolution_sec, against his own touch", sprintf("E %s ms (his usual %s ms; more joined than %s%% of his joins); Q %s ms (his usual %s ms; more joined than %s%%) (bar %d)",
        ifelse(is.na(g(p,"E",bar,"lift_into_resolution_sec")),"NA",round(1000*g(p,"E",bar,"lift_into_resolution_sec"))), round(1000*hlift(p,"E")), round(100 - hpct(p,"E",g(p,"E",bar,"lift_into_resolution_sec"))),
        ifelse(is.na(g(p,"Q",bar,"lift_into_resolution_sec")),"NA",round(1000*g(p,"Q",bar,"lift_into_resolution_sec"))), round(1000*hlift(p,"Q")), round(100 - hpct(p,"Q",g(p,"Q",bar,"lift_into_resolution_sec"))), bar),
      "smaller than his usual (median) lift in the Fantasia (hands)", verdict_7e(po$E, po$Q),
      "Legato read against his own touch in this piece (KE, 16 Nov), not as a join to the millisecond.")
  po <- per_organ(function(o) chk_7e(function(x) x < 1, g(p,o,bar,"resolution_to_dissonance")))
  add("17-M01", p, sprintf("Bar %d: resolution shorter than the dissonance", bar),
      "resolution_to_dissonance", vals(p, "resolution_to_dissonance", bar), "< 1", verdict_7e(po$E, po$Q))
})
add("17-M01", p, "Then a cut-off and a breath: more silence after each resolution than his usual between quavers",
    "I (silence)", vals(p, "silence_beyond_written_sec", c(9, 15, 24, 25)), "-", "deferred (bespoke batch: needs his usual quaver-to-quaver silence)")
po <- per_organ(function(o) chk_7e(function(x) gt_s(x, 0), g(p,o,44,"lift_into_resolution_sec")))
add("17-M01", p, "44: the two chords detached", "lift_into_resolution_sec", vals(p, "lift_into_resolution_sec", 44), "> 0 (a lift)", verdict_7e(po$E, po$Q))
po <- per_organ(function(o) { r44 <- g(p,o,44,"resolution_to_dissonance"); oth <- sapply(c(9,15,24,25), function(b) g(p,o,b,"resolution_to_dissonance"))
      if (is.na(r44) || all(is.na(oth))) NA else abs(r44 - 1) < median(abs(oth - 1), na.rm = TRUE) })
add("17-M01", p, "44: the two chords closer to equal length than the dissonance-resolution pairs",
    "resolution_to_dissonance", vals(p, "resolution_to_dissonance", c(44, 9, 15, 24, 25)), "|r44 - 1| < median |r - 1| of 9/15/24/25", verdict_7e(po$E, po$Q))
add("17-M01", p, "44 'hard', together: smaller onset or offset spread", "Q (asynchrony)", NA, "-", "deferred (bespoke batch)")

results <- bind_rows(rows)
write_csv(results, output_path("organ_comparison", "summaries", "step7e_setN_claim_results.csv"))
cat("Rows:", nrow(results), "\n"); print(count(results, result), n = 30)
