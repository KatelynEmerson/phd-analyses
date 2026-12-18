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
# Step 7e: provisional tests at places located from the players' own words (17 Nov), for KE to confirm.
#  19-03  harmonic shocks = the minor-to-major turns at 31/4 (G; added by KE 17 Nov) and on beats 2 and 4 of 32-34 (C, F, Bb, Eb, Ab, C#;
#            from the score's sounding pitch classes); 'a tiny bit of space': the beats INTO the shock
#            beats (x/1 and x/3) longer than the other beats of 32-34, and/or the hands' lift into them larger.
#  13-04    groups: A-Bb-B-C from 31/2 and Ab ... C-C#-D-Eb from 32/3 (KE, 17 Nov: the recording cuts out; she means
#            A-Bb-B natural-C); 'more time or a gap at the start of each group': beats into 31/2 and 32/3, and the
#            hands' lift into them, against the other beats of 31-33.
#  22-M01 dissonances = the rising semitone steps of the chromatic lines in 31-34 ('try to make myself the
#            dissonance' by over-legato): those joins more overlapped than her usual touch.
#  26-01 'they very rarely stop': count of stops after the dissonance-resolution quaver pairs on 1 / 1& (KE, 17 Nov),
#            against the group; '[25] a little more formal':
#            more time or silence at 25 than at 9, 15, 16 and 24.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
B <- one_beat_spans_7e(rd("step7e_setO_beats.csv")); H <- rd("step7e_fantasia_joins_hands.csv") %>% filter(score_voice == "Hands")
JV <- rd("step7e_fantasia_joins_by_voice.csv"); N <- rd("step7e_setN_resolutions.csv"); SP <- rd("step7e_fantasia_spans.csv")
notes <- load_notes_7e() %>% filter(movement == "542a")
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
na <- read_csv(file.path(root, "input", "notes.csv"), col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
bl <- beat_lengths_7e(beat_grid_7e(notes))
b <- function(bar, beat) bar_beat_to_onset_beat("542a", bar, beat)
f2 <- function(x, k = 2) ifelse(is.na(x) | !is.finite(x), "NA", formatC(x, format = "f", digits = k)); ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))
po <- function(fn) list(E = fn("E"), Q = fn("Q")); both <- function(fn) paste(sapply(c("E","Q"), function(o) paste(o, fn(o))), collapse = "; ")
rows <- list(); add <- function(id, player, subpred, measure, value, comparison, result, notes = "") { notes <- paste0(notes, near_note_7e()); force(value); force(result); force(comparison); lb <- lb_log_take_7e(); rows[[length(rows)+1]] <<- tibble(claim_id=id, player=player,
  sub_prediction=subpred, organ="both", measure=measure, claimant_value=value, comparison=comparison, result=result, notes=notes,
  local_beat_n_spans=lb$local_beat_n_spans, local_beat_window=lb$local_beat_window) }
into <- function(p, o, targets, bars) { d <- B %>% filter(performer == p, organ == o, bar %in% bars) %>% mutate(end = onset_beat + 1)
  list(a = d$ratio_to_mean[sapply(d$end, function(e) any(abs(e - targets) < 1e-6))], b = d$ratio_to_mean[!sapply(d$end, function(e) any(abs(e - targets) < 1e-6))]) }
liftinto <- function(p, o, targets, lo, hi) { d <- H %>% filter(performer == p, organ == o, next_onset_beat >= lo - 1e-6, next_onset_beat <= hi + 1e-6)
  w <- sapply(d$next_onset_beat, function(e) any(abs(e - targets) < 1e-6)); list(a = d$lift_sec[w], b = d$lift_sec[!w]) }

## 19-03 shocks
sh <- c(b(31,4), b(32,2), b(32,4), b(33,2), b(33,4), b(34,2), b(34,4))
r <- po(function(o) { t <- into("19", o, sh, 31:34); l <- liftinto("19", o, sh, b(31,1), b(35,1))
  x <- if (length(t$a) < 3 || length(t$b) < 3) NA else mean(t$a) > TIME_RATIO_HI_7E * mean(t$b); y <- if (length(l$a) < 3 || length(l$b) < 3) NA else median(l$a) > median(l$b) + MIN_SEC_7E
  if (is.na(x) && is.na(y)) NA else isTRUE(x) || isTRUE(y) })
add("19-03", "19", "A tiny bit of space at the harmonic shocks (the minor-to-major turns at 31/4, 32/2, 32/4, 33/2, 33/4, 34/2, 34/4), 'without losing flow'", "H / I (located 17 Nov, for KE)",
    both(function(o) { t <- into("19", o, sh, 31:34); l <- liftinto("19", o, sh, b(31,1), b(35,1)); sprintf("beats into the shocks %s vs others %s; hands' lift into the shocks %s vs others %s",
      f2(mean(t$a)), f2(mean(t$b)), ms(median(l$a)), ms(median(l$b))) }), "more time (> 2%) or more lift (> 20 ms) into the shocks", verdict_7e(r$E, r$Q),
    "Places located by Claude from the score's harmony and his words ('C minor to major... F minor more notably, to F major... B-flat minor'), 31/4 (G minor to major) added by KE, 17 Nov.")
## 13-04 groups
gs <- c(b(31,2), b(32,3))
r <- po(function(o) { t <- into("13", o, gs, 31:33); l <- liftinto("13", o, gs, b(31,1), b(34,1))
  x <- if (length(t$a) < 2 || length(t$b) < 3) NA else mean(t$a) > TIME_RATIO_HI_7E * mean(t$b); y <- if (length(l$a) < 1 || length(l$b) < 3) NA else median(l$a) > median(l$b) + MIN_SEC_7E
  if (is.na(x) && is.na(y)) NA else isTRUE(x) || isTRUE(y) })
add("13-04", "13", "Groups follow the harmony (A-Bb-B-C from 31/2; Ab... C-C#-D-Eb from 32/3): more time or a gap at the start of each group than within", "H / I (located 17 Nov, for KE)",
    both(function(o) { t <- into("13", o, gs, 31:33); l <- liftinto("13", o, gs, b(31,1), b(34,1)); sprintf("beats into the group starts %s vs others %s; hands' lift %s vs %s", f2(mean(t$a)), f2(mean(t$b)), ms(median(l$a)), ms(median(l$b))) }),
    "more time (> 2%) or more lift (> 20 ms) at the group starts", verdict_7e(r$E, r$Q),
    "Her 'A, B flat, C, E-natural to the C' is the soprano A-Bb-B natural-C (31/2-32/1): confirmed by KE, 17 Nov (the recording cuts out).")
## 22-M01 chromatic steps
semis <- function(p, o) JV %>% filter(performer == p, organ == o, score_voice != "Pedal", onset_beat >= b(31,1) - 1e-6, next_onset_beat <= b(35,1) + 1e-6, interval == 1)
r <- po(function(o) { a <- semis("22", o)$artic_pct; u <- median(H$artic_pct[H$performer == "22" & H$organ == o]); if (length(a) < 3 || is.na(u)) NA else median(a) > u })
add("22-M01", "22", "Over-legato into the dissonances: the rising semitone steps of the chromatic lines in 31-34 more overlapped than her usual touch", "K (located 17 Nov, for KE)",
    both(function(o) sprintf("semitone steps %s (n %d) vs her usual %s", f2(median(semis("22", o)$artic_pct),1), nrow(semis("22", o)), f2(median(H$artic_pct[H$performer == "22" & H$organ == o]),1))),
    "steps > usual", verdict_7e(r$E, r$Q), "Asked where the dissonances are ('mostly triads'), she answers 'the chromaticism... try to make myself the dissonance' with over-legato. She doubts she managed it.")
## 26-01
bars <- 2:49
own <- map2_dfr(rep("26", 2), c("E", "Q"), function(p, o) { n1 <- notes %>% filter(performer == p, organ == o); a1 <- na %>% filter(performer == p, organ == o)
  tibble(organ = o, bar = bars) %>% mutate(
    det = map(bar, ~ local_beat_detail_7e(bl, p, o, b(.x, 1))),
    local_beat_n_spans = map_int(det, "local_beat_n_spans"),
    local_beat_window = map_int(det, "local_beat_window"),
    s = map2_dbl(bar, det, ~ silence_before_beyond_written_7e(n1, a1, p, o, "542a", .x, 1, .y$local_beat_sec))) %>%
    select(-det) })
gN <- function(o, bar, col) {
  idx <- which(N$performer == "26" & N$organ == o & N$bar == bar)
  v <- if (length(idx)) N[[col]][idx[1]] else NA
  if (col %in% c("local_beat_sec", "silence_beyond_written_sec") && length(idx) && "local_beat_n_spans" %in% names(N))
    lb_log_add_7e("26", o, sprintf("bar %s", bar), N$local_beat_n_spans[idx[1]], N$local_beat_window[idx[1]])
  v
}
# 'They very rarely stop' (KE, 17 Nov: keep as the analysis): at every dissonance-resolution quaver pair on 1 / 1&
# in the Fantasia (step7e_resolution_pairs.R: 9, 15, 16, 20, 24, 25, 37, 38, 43, 44, 45), count the stops (silence
# after the resolution of at least a quarter of the local beat). Holds when her share of stops is below the group
# median at that organ; her rank among the players is reported.
RP <- rd("step7e_fantasia_resolution_pairs.csv") %>% filter(bar != 14, !is.na(silence_after_sec)) %>%
  mutate(stop = silence_after_sec >= 0.25 * local_beat_sec) %>% group_by(performer, organ) %>%
  summarise(n = n(), stops = sum(stop), share = stops / n, stop_bars = paste(bar[stop], collapse = ", "), .groups = "drop") %>% filter(n >= 8)
rp <- function(o) { d <- RP %>% filter(organ == o); s <- d %>% filter(performer == "26")
  list(s = s, med = median(d$share), rank = sum(d$share < s$share) + 1, ties = sum(d$share == s$share), N = nrow(d)) }
r <- po(function(o) { x <- rp(o); if (nrow(x$s) == 0) NA else x$s$share < x$med })
add("26-01", "26", "Transitional, 'they very rarely stop': fewer stops after the dissonance-resolution quaver pairs on 1 / 1& (11 in the Fantasia) than most players", "I (count of stops >= a quarter of the local beat; KE, 17 Nov)",
    both(function(o) { x <- rp(o); sprintf("stops after %d of %d (%s); group median share %.0f%%; fewest-stops rank %d of %d%s", x$s$stops, x$s$n, ifelse(x$s$stop_bars == "", "none", paste("bars", x$s$stop_bars)), 100 * x$med, x$rank, x$N,
      ifelse(x$ties > 1, sprintf(" (joint with %d others)", x$ties - 1), "")) }),
    "her share of stops < group median", verdict_7e(r$E, r$Q),
    "Read as KE asked (17 Nov): count where the dissonance-resolution quavers on beats 1 and 1& occur. Replaces the earlier readings (against her own bar lines; against her own phrase transitions, step7e_phrase_transitions.R), which did not hold: within her own playing the resolutions are still where she breathes most, but she stops there less than any other player.")
r <- po(function(o) { a <- gN(o, 25, "silence_beyond_written_sec"); o2 <- sapply(c(9, 15, 16, 24), function(x) gN(o, x, "silence_beyond_written_sec"))
  t25 <- gN(o, 25, "ioi_dissonance_sec") / gN(o, 25, "local_beat_sec"); to <- sapply(c(9, 15, 16, 24), function(x) gN(o, x, "ioi_dissonance_sec") / gN(o, x, "local_beat_sec"))
  s1 <- if (is.na(a) || all(is.na(o2))) NA else a > max(o2, na.rm = TRUE); s2 <- if (is.na(t25) || all(is.na(to))) NA else t25 > TIME_RATIO_HI_7E * max(to, na.rm = TRUE)
  if (is.na(s1) && is.na(s2)) NA else isTRUE(s1) || isTRUE(s2) })
add("26-01", "26", "'Sometimes they expand out... a little more formal' (her bar 25): more time or silence at 25 than at 9, 15, 16, 24", "H / I (located 17 Nov, for KE)",
    both(function(o) sprintf("silence after 25 %s s vs 9/15/16/24 %s", f2(gN(o, 25, "silence_beyond_written_sec")), paste(sapply(c(9,15,16,24), function(x) f2(gN(o, x, "silence_beyond_written_sec"))), collapse = "/"))),
    "25 larger than the others", verdict_7e(r$E, r$Q), "The '[25]' is KE's annotation of where she pointed.")
res <- bind_rows(rows); write_csv(res, output_path("organ_comparison", "summaries", "step7e_located_claim_results.csv"))
for (i in seq_len(nrow(res))) cat(sprintf("%-12s %s\n   -> %s\n   %s\n", res$claim_id[i], substr(res$sub_prediction[i], 1, 90), res$result[i], substr(res$claimant_value[i], 1, 230)))
