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
# Step 7e: GROUP READINGS (KE, 18 Nov). The main verdicts read each claim against the player's own playing
# (KE, 16 Nov). Here, beside them, the same points read against the group: the claimant's value at that place
# compared with the median of the OTHER players at the same place and organ, with the claimant's rank among all
# measurable players (1 = furthest in the claimed direction). Same minimums as the main tests: 20 ms for times
# in seconds, 2% for time ratios; articulation in % of IOI has no minimum (as in the main test it mirrors).
# The absolute legato reading (the first, 16 Nov definition: an overlap or a lift of 1 ms or less) was removed on 18 Nov (KE):
# legato stays relative. absolute() is kept but switched off (INCLUDE_ABSOLUTE); the earlier version is step7e_group_readings_INACTIVE_with_absolute.R.
# First batch: the 16 claims whose verdicts changed when definitions were revised (claude/ch5_verdict_changes_2026-11-18.md).
# Output: step7e_group_readings.csv (one row per point, with the main verdict alongside).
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
# BL is one-beat spans, for beat-length summaries. BL_raw keeps every span.
# GAP prices a written rest from BL_raw: local_beat_7e keeps the one-beat spans.
BL_raw <- list(); BL <- list()
for (mv in c("542a", "MI")) {
  BL_raw[[mv]] <- beat_lengths_7e(beat_grid_7e(allnotes %>% filter(movement == mv)))
  BL[[mv]] <- one_beat_spans_7e(BL_raw[[mv]])
}
JV <- list(`542a` = rd("step7e_fantasia_joins_by_voice.csv"), MI = rd("step7e_MI_joins_by_voice.csv"))
HH <- list(`542a` = rd("step7e_fantasia_joins_hands.csv") %>% filter(score_voice == "Hands"), MI = rd("step7e_MI_joins_hands.csv") %>% filter(score_voice == "Hands"))
N <- rd("step7e_setN_resolutions.csv"); SO <- rd("step7e_setO_summary.csv"); M <- rd("step7e_setM_120_122.csv")
L32 <- rd("step7e_fantasia_21_late_32nd.csv"); MIC <- rd("step7e_MI_chord_holds.csv")

ob <- function(mv, x) { s <- as.numeric(strsplit(x, "/")[[1]]); bar_beat_to_onset_beat(mv, s[1], s[2]) }
nn <- function(...) { x <- c(...); if (length(x) == 0 || any(is.na(x))) NA else TRUE }
f2 <- function(x, k = 2) ifelse(is.na(x) | !is.finite(x), "NA", formatC(x, format = "f", digits = k))
ms <- function(x) ifelse(is.na(x) | !is.finite(x), "NA", paste0(round(1000 * x), " ms"))
MB <- function(p, o, mv) median(BL[[mv]]$beat_length_sec[BL[[mv]]$performer == p & BL[[mv]]$organ == o])
MB_raw <- function(p, o, mv) median(BL_raw[[mv]]$beat_length_sec[BL_raw[[mv]]$performer == p & BL_raw[[mv]]$organ == o])
SPAN <- function(p, o, mv, a, b) span_ratio_7e(allnotes, p, o, mv, ob(mv, a), ob(mv, b), MB(p, o, mv))
GAP <- function(p, o, mv, x) { s <- as.numeric(strsplit(x, "/")[[1]]); t <- ob(mv, x)
  d <- local_beat_detail_7e(BL_raw[[mv]], p, o, t)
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

## ---------------- extra inputs (all players) ----------------
OWN <- rd("step7e_setM_own_baselines.csv"); MS <- rd("step7e_MI_silences.csv"); MBT <- one_beat_spans_7e(rd("step7e_MI_beats.csv"))
JF <- JV[["542a"]]
mainres <- bind_rows(lapply(c("step7e_point_list_results.csv", "step7e_setO_claim_results.csv", "step7e_setM_claim_results.csv", "step7e_setN_claim_results.csv",
  "step7e_mi_claim_results.csv", "step7e_fantasia_claim_results.csv", "step7e_located_claim_results.csv", "step7e_fugue3942_claim_results.csv", "step7e_fugue_entry_claim_results.csv"), function(f) rd(f) %>% mutate(across(everything(), as.character)))) %>% mutate(sub_prediction_raw = sub_prediction) %>%
  mutate(sub_prediction = if_else(!is.na(point) & point != "", paste0(point, ": ", sub_prediction), sub_prediction))
.last_sub <- NA_character_
main <- function(id, pat) { w <- which(mainres$claim_id == id & grepl(pat, mainres$sub_prediction, fixed = TRUE) & !grepl("^deferred|^needs", mainres$result))
  if (length(w)) { .last_sub <<- mainres$sub_prediction_raw[w[1]]; mainres$result[w[1]] } else { .last_sub <<- NA_character_; "(not found)" } }
PLAYERS <- sort(unique(allnotes$performer))

## ---------------- engine ----------------
# comps: list of components, each list(f = function(p, o) value, dir = "gt"/"lt", kind = "sec"/"ratio"/"none", lab = "...").
# combine = "any" (either component in the claimed direction) or "all".
cmp1 <- function(x, m, dir, kind) { if (is.na(x) || is.na(m)) return(NA)
  if (kind == "sec") { if (dir == "gt") gt_s(x, m) else lt_s(x, m) }
  else if (kind == "ratio") { if (dir == "gt") x > m * MIN_T else x < m / MIN_T }
  else if (kind == "pct") { if (dir == "gt") x - m >= MIN_PCT else m - x >= MIN_PCT }       # articulation in % of IOI: 2 points (KE, 18 Nov)
  else if (kind == "rdiff") { if (dir == "gt") x - m >= MIN_RD else m - x >= MIN_RD }       # differences of time ratios: 0.02 (the 2% time minimum)
  else { if (dir == "gt") x > m else x < m } }                                               # rho, slope, CV: no minimum agreed
MIN_PCT <- 2; MIN_RD <- MIN_TIME_RATIO_7E   # 2 percentage points of the IOI; 0.02 on a time ratio (STEP7E_NO_TIME_MIN)
fmt1 <- function(x, kind) if (kind == "sec") ms(x) else f2(x)
grows <- list()
gr <- function(id, pt, sub, claimant, comps, combine = "any", main_result, note = "", orgdiff = FALSE) { force(main_result); msub <- .last_sub
  old_who <- .lb_log$who; .lb_log$who <- claimant; on.exit(.lb_log$who <- old_who, add = TRUE)
  per <- lapply(c("E", "Q"), function(o) {
    parts <- lapply(comps, function(cp) {
      vals <- sapply(PLAYERS, function(q) { v <- tryCatch(cp$f(q, o), error = function(e) NA_real_); if (length(v) == 0) NA_real_ else as.numeric(v[1]) })
      x <- vals[[claimant]]; oth <- vals[names(vals) != claimant]; m <- md(oth); n <- sum(!is.na(vals))
      rk <- if (is.na(x)) NA_integer_ else if (cp$dir == "gt") sum(vals > x, na.rm = TRUE) + 1L else sum(vals < x, na.rm = TRUE) + 1L
      opp <- cmp1(x, m, if (cp$dir == "gt") "lt" else "gt", cp$kind)
      list(ok = cmp1(x, m, cp$dir, cp$kind), opp = opp, rk = rk, n = n, txt = sprintf("%s%s (others' median %s; rank %s of %d)", if (length(comps) > 1) paste0(cp$lab, " ") else "",
        fmt1(x, cp$kind), fmt1(m, cp$kind), ifelse(is.na(rk), "NA", rk), n)) })
    oks <- sapply(parts, `[[`, "ok"); ok <- if (all(is.na(oks))) NA else if (combine == "any") any(oks, na.rm = TRUE) else (if (any(is.na(oks))) NA else all(oks))
    opps <- sapply(parts, `[[`, "opp")
    # plain category (18 Nov): 'more than most' = in the claimed direction beyond the minimum; 'less than most' = the
    # opposite direction beyond the minimum (on every part); otherwise 'about the same as most'.
    cat <- if (is.na(ok)) "not measured" else if (ok) "more than most" else if (all(!is.na(opps)) && all(opps)) "less than most" else "about the same as most"
    rks <- sapply(parts, function(z) if (is.na(z$rk)) "NA" else paste0(z$rk, " of ", z$n))
    list(ok = ok, cat = cat, rank = paste(rks, collapse = " / "), txt = paste(sapply(parts, `[[`, "txt"), collapse = "; ")) })
  res <- if (orgdiff) verdict_7e(per[[2]]$ok, per[[2]]$ok, TRUE) else verdict_7e(per[[1]]$ok, per[[2]]$ok)
  lb <- lb_log_take_7e()
  grows[[length(grows) + 1]] <<- tibble(claim_id = id, point = pt, sub_prediction = sub, reading = "group", claimant_value = paste0("E: ", per[[1]]$txt, " | Q: ", per[[2]]$txt),
    result = res, main_result = main_result, same = same_verdict(res, main_result), notes = paste0(note, near_note_7e()), main_sub_prediction = msub,
    cat_E = if (orgdiff) NA_character_ else per[[1]]$cat, cat_Q = per[[2]]$cat, rank_E = if (orgdiff) NA_character_ else per[[1]]$rank, rank_Q = per[[2]]$rank, orgdiff = orgdiff,
    local_beat_n_spans = lb$local_beat_n_spans, local_beat_window = lb$local_beat_window) }
INCLUDE_ABSOLUTE <- FALSE
absolute <- function(id, pt, sub, f, main_result, note = "") { if (!INCLUDE_ABSOLUTE) return(invisible(NULL)); force(main_result); msub <- .last_sub
  r <- po(function(o) { x <- f(o); if (is.na(x)) NA else x <= 0.001 })
  res <- verdict_7e(r$E, r$Q)
  grows[[length(grows) + 1]] <<- tibble(claim_id = id, point = pt, sub_prediction = sub, reading = "absolute (overlap or lift <= 1 ms)",
    claimant_value = both(function(o) ms(f(o))), result = res, main_result = main_result, same = same_verdict(res, main_result), notes = note, main_sub_prediction = msub) }
# Same verdict = the same organs hold (wording aside).
held_at <- function(r) { r <- tolower(r); if (grepl("^holds at both|^holds$|^holds \\(", r)) "EQ" else if (grepl("^holds at queens' only|^holds at queens'", r)) "Q" else if (grepl("^holds at emmanuel only|^holds at emmanuel", r)) "E"
  else if (grepl("^does not hold|^not measurable", r)) "-" else r }
same_verdict <- function(a, b) held_at(a) == held_at(b)

## ---------------- per-place value functions ----------------
# Claims about one organ only are read at that organ only (KE, 18 Nov).
only <- function(f, org) function(p, o) if (o == org) f(p, o) else NA_real_
SO_ <- function(col) function(p, o) gS(p, o, col)
N_ <- function(bar, col) function(p, o) gN(p, o, bar, col)
OWN_ <- function(col, okstatus = NULL) function(p, o) { x <- OWN[[col]][OWN$performer == p & OWN$organ == o]; if (!length(x)) return(NA_real_)
  if (!is.null(okstatus)) { st <- OWN[[okstatus]][OWN$performer == p & OWN$organ == o]; if (is.na(st[1]) || st[1] != "ok") return(NA_real_) }; x[1] }
MSI <- function(pt) function(p, o) {
  hit <- which(MS$performer == p & MS$organ == o & MS$point == pt)
  if (length(hit) && "local_beat_n_spans" %in% names(MS)) lb_log_add_7e(p, o, pt, MS$local_beat_n_spans[hit[1]], MS$local_beat_window[hit[1]])
  if (length(hit)) MS$silence_before[hit[1]] else NA_real_
}
mvF <- "542a"; mvM <- "MI"

## ================= A. towards 'holds' =================
gr("02-03", "", "Pedal not especially legato at Queens' (31-35)", "02",
   list(list(f = only(SO_("pedal_median_artic_pct"), "Q"), dir = "lt", kind = "pct", lab = "pedal %")), main_result = main("02-03", "Pedal not especially legato"),
   note = "Queens' is the organ he describes. % of IOI, + = overlap; lower = less joined.")
gr("28-08", "", "Time on the 121 chord", "28", list(list(f = OWN_("hold_121_beats"), dir = "gt", kind = "ratio", lab = "beats")),
   main_result = main("28-08", "Time on the 121 chord"))
gr("28-08", "", "Time after it, breathing and listening (Queens')", "28", list(list(f = OWN_("chorale_gap_sec", "chorale_gap_status"), dir = "gt", kind = "sec", lab = "gap")),
   main_result = main("28-08", "Time after it"), note = "Emmanuel: chorale not captured.")
gr("27-M03", "", "'Un peu le stop' at the augmented sixth: the chord held long", "27", list(list(f = OWN_("hold_121_beats"), dir = "gt", kind = "ratio", lab = "beats")),
   main_result = main("27-M03", "Un peu le stop"))
gr("21-01", "", "14 played through: little silence after the 14 resolution", "21", list(list(f = N_(14, "silence_beyond_written_sec"), dir = "lt", kind = "sec", lab = "14")),
   main_result = main("21-01", "14 played through"))
gr("21-01", "", "15 and 44 released short: more silence after them", "21",
   list(list(f = N_(15, "silence_beyond_written_sec"), dir = "gt", kind = "sec", lab = "15"), list(f = N_(44, "silence_beyond_written_sec"), dir = "gt", kind = "sec", lab = "44")),
   combine = "all", main_result = main("21-01", "15 and 44 released short"))
stop35 <- list(list(f = SO_("silence_before_35"), dir = "gt", kind = "sec", lab = "break before 35/1"), list(f = SO_("time_35_to_upbeat_ratio"), dir = "gt", kind = "ratio", lab = "35/1 to 35/2& (x steady)"))
for (pp_ in list(c("19-03", "19", "abrupt stop at 35"), c("30-02", "30", "abrupt stop at 35"), c("27-M02", "27", "deliberate stop at 35")))
  gr(pp_[1], "", sprintf("An %s: a break before 35/1, or a release after it (KE's widened definition)", pp_[3]), pp_[2], stop35, "any",
     main_result = main(pp_[1], "stop at 35"), note = "Either part counts, as in the main test.")
for (b in c(9, 15, 24, 25)) {
  gr("17-M01", if (b %in% c(9, 24)) "L1" else "L3", sprintf("Bar %d: resolution joined", b), "17", list(list(f = N_(b, "lift_into_resolution_sec"), dir = "lt", kind = "sec", lab = "lift")),
     main_result = if (b %in% c(9, 24)) main("17-M01", sprintf("L1: Bar %d", b)) else main("17-M01", "L3:"), note = if (b %in% c(15, 25)) "Main verdict is L3 (bars 15 and 25 together)." else "")
  absolute("17-M01", if (b %in% c(9, 24)) "L1" else "L3", sprintf("Bar %d: resolution joined", b), function(o) gN("17", o, b, "lift_into_resolution_sec"),
     main_result = if (b %in% c(9, 24)) main("17-M01", sprintf("L1: Bar %d", b)) else main("17-M01", "L3:"), note = "The first test (16 Nov).") }
grows[[length(grows) + 1]] <- tibble(claim_id = "26-01", point = "S4", sub_prediction = "Transitional, 'they very rarely stop'", reading = "group",
  claimant_value = "Already a group reading: fewest stops at the 11 resolution pairs (E 0 of 9, rank 1; Q 3 of 11, joint fewest).", result = main("26-01", "rarely stop"),
  main_result = main("26-01", "rarely stop"), main_sub_prediction = .last_sub, same = TRUE, notes = "The own-playing reading (her resolution stops against her own phrase transitions) does not hold at either organ (17 Nov).")
fr_rho <- function(p, o) { d <- HH[[mvM]] %>% filter(performer == p, organ == o, next_onset_beat >= ob(mvM, "71/1"), next_onset_beat < ob(mvM, "75/1")); if (nrow(d) < 6) NA_real_ else suppressWarnings(cor(d$next_onset_beat, d$artic_pct, method = "spearman")) }
gr("09-M04", "M6", "The growth in legato clearer at Queens' (Q rho minus E rho, hands 71-74)", "09",
   list(list(f = function(p, o) if (o == "Q") fr_rho(p, "Q") - fr_rho(p, "E") else NA_real_, dir = "gt", kind = "none", lab = "Q - E")), main_result = main("09-M04", "M6:"),
   note = "An organ difference, so one value per player (shown under Q).", orgdiff = TRUE)
b2223 <- c("22/1", "22/2", "22/3", "22/4", "23/1", "23/2", "23/3"); nxt <- function(z) { s <- as.numeric(strsplit(z, "/")[[1]]); if (s[2] == 4) sprintf("%d/1", s[1] + 1) else sprintf("%d/%d", s[1], s[2] + 1) }
gr("23-02", "R6", "'24 it's really releasing': more time around 24/1, or a stop after the 24 resolution", "23",
   list(list(f = function(p, o) { a <- suppressWarnings(max(c(SPAN(p, o, mvF, "23/4", "24/1"), SPAN(p, o, mvF, "24/1", "24/2")), na.rm = TRUE)); if (!is.finite(a)) return(NA_real_); b <- md(sapply(b2223, function(z) SPAN(p, o, mvF, z, nxt(z)))); a / b }, dir = "gt", kind = "ratio", lab = "time at 24/1 / 22-23 beats"),
        list(f = function(p, o) gN(p, o, 24, "silence_beyond_written_sec"), dir = "gt", kind = "sec", lab = "silence after 24")), "any", main_result = main("23-02", "R6:"))

## ================= B. towards 'does not hold', or narrowed =================
esl <- function(pos) function(p, o) { d <- JF %>% filter(performer == p, organ == o, score_voice == "Soprano", abs(next_onset_beat - ob(mvF, pos)) < 1e-6); if (nrow(d)) d$lift_sec[1] else NA_real_ }
gr("08-M03", "", "The dissonance attacked: soprano lift into the E at 37/1", "08", list(list(f = esl("37/1"), dir = "gt", kind = "sec", lab = "lift")), main_result = main("08-M03", "36/2.5-37/1"))
gr("08-M03", "", "The dissonance attacked: soprano lift into the E at 37/4", "08", list(list(f = esl("37/4"), dir = "gt", kind = "sec", lab = "lift")), main_result = main("08-M03", "37/3.5-37/4"))
gr("06-08", "", "His 'delay' before the chord: a gap before 121/1", "06", list(list(f = MSI("121/1"), dir = "gt", kind = "sec", lab = "gap")), main_result = main("06-08", "His 'delay' before the chord"),
   note = "He holds the soprano F through the chord (a tie), so his value is a large overlap.")
bmM <- function(p, o, b1, b2) { d <- BL[[mvM]] %>% filter(performer == p, organ == o, bar >= b1, bar <= b2); if (nrow(d) < 4) NA_real_ else mean(d$beat_length_sec) }
gr("07-06", "E1", "Pushing 117-119: beats shorter than in 114-116 (ratio)", "07", list(list(f = function(p, o) bmM(p, o, 117, 119) / bmM(p, o, 114, 116), dir = "lt", kind = "ratio", lab = "117-119 / 114-116")),
   main_result = main("07-06", "E1:"))
gr("09-M04", "M2", "Increasing legato in the hands across 71-74 (trend rho)", "09", list(list(f = fr_rho, dir = "gt", kind = "none", lab = "rho")), main_result = main("09-M04", "M2:"),
   note = "The main test also needs 74 more joined than 71 by 20 ms; this reading uses the trend only.")
gr("17-M01", "L7", "44 'hard', together: onset and offset spread of both chords", "17",
   list(list(f = function(p, o) max(SPR(p, o, mvF, "44/1"), SPR(p, o, mvF, "44/1.5")), dir = "lt", kind = "sec", lab = "onset spread"),
        list(f = function(p, o) max(SPR(p, o, mvF, "44/1", "off"), SPR(p, o, mvF, "44/1.5", "off")), dir = "lt", kind = "sec", lab = "offset spread")), "all", main_result = main("17-M01", "L7:"))
gr("15-01", "La3", "Pedal more detached in 22", "15", list(list(f = function(p, o) { a <- LIFTS(p, o, mvF, "Pedal", "22/1", "23/1"); if (length(a) < 2) NA_real_ else median(a) }, dir = "gt", kind = "sec", lab = "pedal lift")),
   main_result = main("15-01", "La3:"))
rb <- c(9, 15, 16, 24, 25, 44)
gr("26-01", "S3", "Strong-weak, slurred: joined into the resolution (median of her six bars), and the resolution shorter than the dissonance", "26",
   list(list(f = function(p, o) md(sapply(rb, function(b) gN(p, o, b, "lift_into_resolution_sec"))), dir = "lt", kind = "sec", lab = "lift"),
        list(f = function(p, o) md(sapply(rb, function(b) gN(p, o, b, "resolution_to_dissonance"))), dir = "lt", kind = "rdiff", lab = "resolution/dissonance")), "all", main_result = main("26-01", "S3:"))
absolute("26-01", "S3", "Strong-weak, slurred: joined into the resolution (median of her six bars)", function(o) md(sapply(rb, function(b) gN("26", o, b, "lift_into_resolution_sec"))),
   main_result = main("26-01", "S3:"), note = "Joins only; the main test also needs the resolution shorter.")


## ================= C. second batch (18 Nov): every other point read against the player's own playing =================
## Rule: the group reading compares the claimant's value AT THE NAMED PLACE with the other players' values at that place
## (for contrasts such as '15/1 more than 16/1', the 15/1 value). Points that are score-based (written lengths, 'in time'),
## presence checks (ornaments, octaves), listening, non-directional or already group-based are listed as such, not re-read.
B0 <- one_beat_spans_7e(rd("step7e_setO_beats.csv")); NVM <- rd("step7e_MI_notes_by_voice.csv"); SKB <- rd("step7e_25_04_bass_all_players.csv")
na_row <- function(id, pt, sub, why, main_result) { force(main_result); msub <- .last_sub; grows[[length(grows) + 1]] <<- tibble(claim_id = id, point = pt, sub_prediction = sub, reading = "not re-read",
  claimant_value = why, result = "-", main_result = main_result, same = NA, notes = "", main_sub_prediction = msub) }
S_ <- function(a, b, mv = mvF) function(p, o) SPAN(p, o, mv, a, b)
G_ <- function(x, mv = mvF) function(p, o) GAP(p, o, mv, x)
c_ <- function(f, dir, kind, lab) list(f = f, dir = dir, kind = kind, lab = lab)

## ---- point lists, remaining points ----
fpl <- list(c("20/4", "21/1"), c("22/1", "22/2"), c("24/1", "24/3"), c("35/1", "36/1"))
gr("09-V02", "F1 (= V1)", "More time at Queens' than at Emmanuel at his named places (median Q/E ratio)", "09",
   list(c_(function(p, o) if (o == "Q") md(sapply(fpl, function(x) SPAN(p, "Q", mvF, x[1], x[2]) / SPAN(p, "E", mvF, x[1], x[2]))) else NA_real_, "gt", "ratio", "Q/E")),
   main_result = main("09-V02", "F1"), orgdiff = TRUE)
gr("09-V02", "F2 (= V2)", "15/1 emphasised: time before or on it, or a gap before it", "09",
   list(c_(S_("14/4", "15/1"), "gt", "ratio", "time into"), c_(S_("15/1", "15/1.5"), "gt", "ratio", "time on"), c_(G_("15/1"), "gt", "sec", "gap")), main_result = main("09-V02", "F2"))
gr("09-V02", "F3", "Riding up the quarter figures: 20/2.25-20/4 quick", "09", list(c_(S_("20/2.25", "20/4"), "lt", "ratio", "span")), main_result = main("09-V02", "F3"))
gr("09-V02", "F4", "Landing on the E flat at 21/1: a gap or time before it", "09", list(c_(G_("21/1"), "gt", "sec", "gap"), c_(S_("20/4", "21/1"), "gt", "ratio", "time into")), main_result = main("09-V02", "F4"))
gr("09-V02", "F5", "22/1 a big moment: time before or on it, or a gap before it", "09",
   list(c_(G_("22/1"), "gt", "sec", "gap"), c_(S_("21/4", "22/1"), "gt", "ratio", "time into"), c_(S_("22/1", "22/2"), "gt", "ratio", "time on")), main_result = main("09-V02", "F5"))
gr("09-V02", "F6", "24 less: less time around 24/1 and no more silence before it", "09",
   list(c_(S_("23/4", "24/1"), "lt", "ratio", "time into"), c_(G_("24/1"), "lt", "sec", "gap")), "all", main_result = main("09-V02", "F6"))
gr("09-V02", "F7", "A stop at 35 (KE's definition)", "09", stop35, "any", main_result = main("09-V02", "F7"), note = "The main test also needs more time in bar 35; this reading uses the stop only.")
gr("09-V01", "V3", "Breaking down into quavers on 43/2: beat 2 of 43 long", "09", list(c_(S_("43/2", "43/3"), "gt", "ratio", "span")), main_result = main("09-V01", "V3"))
gr("09-V01", "V4", "Arriving at the 6/4 on 43/3: time or a gap before it", "09", list(c_(S_("43/2", "43/3"), "gt", "ratio", "time into"), c_(G_("43/3"), "gt", "sec", "gap")), main_result = main("09-V01", "V4"))
gr("09-V01", "V5", "The second quaver of 44 accented: longer in proportion, or lifted into", "09",
   list(c_(N_(44, "resolution_to_dissonance"), "gt", "rdiff", "ratio"), c_(N_(44, "lift_into_resolution_sec"), "gt", "sec", "lift")), main_result = main("09-V01", "V5"))
na_row("09-V01", "V6", "The rest of 44 even and unremarkable", "Non-directional ('unremarkable'): no group direction.", main("09-V01", "V6"))
gr("09-V01", "V7", "Landing on the diminished chord (47/4.5 or 48/1): time or a gap before it", "09",
   list(c_(S_("47/4.5", "48/1"), "gt", "ratio", "time into"), c_(G_("48/1"), "gt", "sec", "gap")), main_result = main("09-V01", "V7"))
for (b in c(9, 15, 24, 25)) na_row("17-M01", "L2", sprintf("Bar %d: resolution shorter than the dissonance", b), "Score-based (< 1, the written proportion): not an own-playing reading.", main("17-M01", sprintf("L2: Bar %d", b)))
gr("17-M01", "L5", "44: the two chords detached", "17", list(c_(N_(44, "lift_into_resolution_sec"), "gt", "sec", "lift")), main_result = main("17-M01", "L5"))
gr("17-M01", "L6", "44: the two chords close to equal (|ratio - 1|)", "17", list(c_(function(p, o) abs(gN(p, o, 44, "resolution_to_dissonance") - 1), "lt", "rdiff", "|r - 1|")), main_result = main("17-M01", "L6"))
for (b in c(9, 15, 24, 25)) local({
  bar <- b
  na_row("17-M01", "L8", sprintf("Bar %d: not resting on the resolution", bar), "Score-based (against the written quaver).", main("17-M01", sprintf("L8: Bar %d", bar)))
})
for (b in c(9, 15, 24, 25)) local({
  bar <- b
  gr("17-M01", "L9", sprintf("Bar %d: a cut-off and a breath after the resolution", bar), "17", list(c_(N_(bar, "silence_beyond_written_sec"), "gt", "sec", "silence beyond the written rest")),
     main_result = main("17-M01", sprintf("L9: Bar %d", bar)))
})
na_row("26-01", "S1", "Resolutions held", "Already includes a group comparison (held at least the written length, or longer than other players).", main("26-01", "S1"))
gr("26-01", "S5", "At 9 she goes straight on: little silence after the resolution and no held-back next beat", "26",
   list(c_(N_(9, "silence_beyond_written_sec"), "lt", "sec", "silence"), c_(S_("9/2", "9/3"), "lt", "ratio", "next beat")), "all", main_result = main("26-01", "S5"))
gr("26-01", "S6", "25 'expands out': more time on the 25 dissonance", "26", list(c_(function(p, o) gN(p, o, 25, "ioi_dissonance_sec") / gN(p, o, 25, "local_beat_sec"), "gt", "ratio", "time on")),
   main_result = main("26-01", "S6"), note = "The main test also needs no stop after it.")
gr("15-01", "La1", "Moving towards the B flat: the beats into 22/1 quick", "15", list(c_(function(p, o) mean(c(SPAN(p, o, mvF, "21/3", "21/4"), SPAN(p, o, mvF, "21/4", "22/1"))), "lt", "ratio", "beats")), main_result = main("15-01", "La1"))
gr("15-01", "La2", "The figura corta (tenor 22/2.5-22/3) detached", "15", list(c_(function(p, o) md(LIFTS(p, o, mvF, "Tenor", "22/2.75", "22/3")), "gt", "sec", "tenor lift")), main_result = main("15-01", "La2"))
gr("15-01", "La4", "The tenor figure in 17/4 detached", "15", list(c_(function(p, o) md(LIFTS(p, o, mvF, "Tenor", "17/4.5", "18/1")), "gt", "sec", "tenor lift")), main_result = main("15-01", "La4"))
gr("15-01", "La6", "A marked arrival at 36/1: a gap or time before it", "15", list(c_(G_("36/1"), "gt", "sec", "gap"), c_(S_("35/4", "36/1"), "gt", "ratio", "time into")), main_result = main("15-01", "La6"))
gr("23-02", "R2", "The E flat4 at 21/1 late (delay ratio)", "23", list(c_(function(p, o) { v <- L32$delay_ratio_21_32nd[L32$performer == p & L32$organ == o]; if (length(v)) v[1] else NA_real_ }, "gt", "ratio", "delay")),
   main_result = main("23-02", "R2"))
gr("23-02", "R3", "21/3-22/1 steady: beats close to the basic pace (mean |span - 1|)", "23",
   list(c_(function(p, o) md(abs(sapply(c("21/3", "21/4"), function(z) SPAN(p, o, mvF, z, nxt(z))) - 1)), "lt", "rdiff", "|span - 1|")), main_result = main("23-02", "R3"))
gr("23-02", "R5", "'Bass is heavy': the pedal in 21-23 joined", "23", list(c_(function(p, o) md(LIFTS(p, o, mvF, "Pedal", "21/1", "24/1")), "lt", "sec", "pedal lift")), main_result = main("23-02", "R5"),
   note = "The main test also allows 'or slower'.")
absolute("23-02", "R5", "'Bass is heavy': the pedal in 21-23 joined", function(o) md(LIFTS("23", o, mvF, "Pedal", "21/1", "24/1")), main_result = main("23-02", "R5"))
hbM <- function(p, o, b) md(HL(p, o, mvM, sprintf("%d/1", b), sprintf("%d/4.99", b)))
gr("09-M04", "M1", "Light hands at the start of 71: hands more detached than the pedal (difference)", "09",
   list(c_(function(p, o) md(HL(p, o, mvM, "71/1", "72/1")) - md(LIFTS(p, o, mvM, "Pedal", "71/1", "72/1")), "gt", "sec", "hands - pedal")), main_result = main("09-M04", "M1"))
gr("09-M04", "M3", "Aiming for the dissonance in 74: time into or on 74/1, or a gap before it", "09",
   list(c_(S_("73/4", "74/1", mvM), "gt", "ratio", "time into"), c_(S_("74/1", "74/2", mvM), "gt", "ratio", "time on"), c_(G_("74/1", mvM), "gt", "sec", "gap")), main_result = main("09-M04", "M3"))
gr("09-M04", "M4", "Reset at 75: hands' articulation changes from 74 (|lift 75 - lift 74|)", "09", list(c_(function(p, o) abs(hbM(p, o, 75) - hbM(p, o, 74)), "gt", "sec", "change")),
   main_result = main("09-M04", "M4"), note = "The main test also allows a change in timing.")
gr("09-M04", "M5", "A marked landing on V at 71/1: time or a gap before it", "09", list(c_(S_("70/4", "71/1", mvM), "gt", "ratio", "time into"), c_(G_("71/1", mvM), "gt", "sec", "gap")), main_result = main("09-M04", "M5"))
rhM <- function(p, o) { d <- NVM %>% filter(performer == p, organ == o, abs(onset_beat - ob(mvM, "121/1")) < 1e-6); s <- d$onset_sec[d$score_voice == "Soprano"]; l <- d$onset_sec[d$score_voice != "Soprano"]
  if (!length(s) || !length(l)) NA_real_ else min(s) - min(l) }
gr("07-06", "E3", "An agogic accent in the right hand: the soprano placed after the others at 121/1", "07", list(c_(rhM, "gt", "sec", "soprano delay")), main_result = main("07-06", "E3"))
ten120 <- function(p, o) { d <- JV[[mvM]] %>% filter(performer == p, organ == o, next_onset_beat >= ob(mvM, "120/1") - 1e-6, next_onset_beat <= ob(mvM, "121/1") + 1e-6)
  t <- d$lift_sec[d$score_voice == "Tenor"]; r <- d$lift_sec[d$score_voice != "Tenor"]; if (!length(t) || !length(r)) NA_real_ else abs(median(t) - median(r)) }
gr("07-06", "E4", "The tenor brought out in 120: its joins different from the other voices", "07", list(c_(ten120, "gt", "sec", "|tenor - others|")), main_result = main("07-06", "E4"))
na_row("07-06", "E2", "A large rallentando in 120", "Already a group reading (more slowing than the group median).", main("07-06", "E2"))
gr("07-06", "E5", "Longer fermata at Emmanuel than at Queens' (E/Q hold)", "07", list(c_(function(p, o) if (o == "Q") OWN_("hold_121_beats")(p, "E") / OWN_("hold_121_beats")(p, "Q") else NA_real_, "gt", "ratio", "E/Q")),
   main_result = main("07-06", "E5"), orgdiff = TRUE)
na_row("10-05", "G1", "The chord held its full value", "Score-based (at least the written 2 beats).", main("10-05", "G1"))

## ---- set O (Fantasia 31-35) ----
gr("02-03", "", "No dwelling: beat 2 (the harmonic events) no longer than beats 3-4", "02", list(c_(function(p, o) gS(p, o, "mean_ratio_beat2") / gS(p, o, "mean_ratio_other"), "lt", "ratio", "beat 2 / others")),
   main_result = main("02-03", "No dwelling"))
na_row("02-03", "", "Not ornamented", "Presence check (added notes and listening).", main("02-03", "Not ornamented"))
# 30 Nov 2026 (KE): reclassified as read with the playing (his words name no means at 36/1), so no group reading.
na_row("02-03", "", "The 36 downbeat lands", "Reclassified 30 Nov: read with the playing (no means named).", main("02-03", "The 36 downbeat lands"))
leapc <- list(c_(SO_("leap_median_lift_sec"), "gt", "sec", "lift at leaps"), c_(function(p, o) gS(p, o, "leap_median_ioi_sec") / gS(p, o, "nonleap_median_ioi_sec"), "gt", "ratio", "IOI at leaps / elsewhere"))
gr("04-01", "", "A small break or extra time at each pedal leap", "04", leapc, main_result = main("04-01", "pedal leap"))
gr("19-03", "", "Weight on each pedal leap: time or separation at the leaps", "19", leapc, main_result = main("19-03", "Weight on each pedal leap"))
gr("19-03", "", "Hands more joined than the pedal (pedal lift minus hands' lift)", "19", list(c_(function(p, o) gS(p, o, "pedal_median_lift_sec") - gS(p, o, "manual_median_lift_sec"), "gt", "sec", "pedal - hands")),
   main_result = main("19-03", "Hands more joined than the pedal"))
gr("21-03", "", "Emmanuel: a little time at each reset (x/2)", "21", list(c_(only(SO_("mean_ratio_beat2"), "E"), "gt", "ratio", "beat 2")), main_result = main("21-03", "a little time at each reset"))
b344 <- function(p, o) { v <- B0$ratio_to_mean[B0$performer == p & B0$organ == o & B0$bar == 34 & B0$beat_in_bar == 4]; if (length(v)) v[1] else NA_real_ }
gr("21-03", "", "Emmanuel: holds back before the final chord (beat 34/4 long)", "21", list(c_(only(b344, "E"), "gt", "ratio", "34/4")), main_result = main("21-03", "holds back before the final chord"))
na_row("21-03", "", "Queens': one or two ascents trilled", "Presence check (trill runs).", main("21-03", "ascents trilled"))
na_row("30-02", "", "No added notes in 31-34", "Presence check.", main("30-02", "No added notes"))
na_row("13-04", "", "Trills added", "Presence check (listening at Emmanuel).", main("13-04", "Trills added"))
gr("13-04", "", "A sudden end at 35: no slowing into 35 (bar 34 / bars 31-33)", "13", list(c_(function(p, o) gS(p, o, "mean_ratio_bar34") / gS(p, o, "mean_ratio_bar31_33"), "lt", "ratio", "34 / 31-33")),
   main_result = main("13-04", "A sudden end at 35"))
gr("27-M02", "", "Very even beats in 31-34 (beat CV)", "27", list(c_(SO_("cv_31_34"), "lt", "none", "CV %")), main_result = main("27-M02", "Very even beats"))
gr("27-M02", "", "... and more even at Queens' than at Emmanuel (CV Q - E)", "27", list(c_(function(p, o) if (o == "Q") gS(p, "Q", "cv_31_34") - gS(p, "E", "cv_31_34") else NA_real_, "lt", "rdiff", "Q - E")),
   main_result = main("27-M02", "smaller than at Emmanuel"), orgdiff = TRUE)
gr("25-M01", "", "Getting faster towards 35 (slope of beat lengths)", "25", list(c_(SO_("slope_ratio_per_beat"), "lt", "none", "slope")), main_result = main("25-M01", "Getting faster"))
gr("25-M01", "", "The beats of the first two bars almost equal (CV 31-32)", "25", list(c_(SO_("cv_31_32"), "lt", "none", "CV %")), main_result = main("25-M01", "first two bars almost equal"))
gr("25-M01", "", "At 35 a big release: silence after 35/1", "25", list(c_(SO_("silence_after_35_1"), "gt", "sec", "silence")), main_result = main("25-M01", "big release"))
gr("15-M03", "", "Queens': little silence before 35/1 (slurred into it)", "15", list(c_(only(SO_("silence_before_35"), "Q"), "lt", "sec", "silence")), main_result = main("15-M03", "less silence before 35/1 than before"))
gr("15-M03", "", "Queens': really legato in 34 (hands' articulation, % of IOI)", "15", list(c_(only(SO_("manual_34_median_artic_pct"), "Q"), "gt", "pct", "%")), main_result = main("15-M03", "really legato in 34"))
absolute("15-M03", "", "Queens': really legato in 34 (an overlap)", function(o) -gS("15", o, "manual_34_median_artic_pct") / 1000, main_result = main("15-M03", "really legato in 34"),
   note = "Absolute: overlap or touching (articulation >= 0% of IOI); value shown as minus % / 1000, so <= 1 ms means >= -1% of IOI.")
gr("15-M03", "", "Less silence before 35/1 at Queens' than at Emmanuel (Q - E)", "15", list(c_(function(p, o) if (o == "Q") gS(p, "Q", "silence_before_35") - gS(p, "E", "silence_before_35") else NA_real_, "lt", "sec", "Q - E")),
   main_result = main("15-M03", "Less silence before 35/1 at Queens' than at Emmanuel"), orgdiff = TRUE)

## ---- set M (MI 117-122) ----
gapQ <- list(c_(OWN_("chorale_gap_sec", "chorale_gap_status"), "gt", "sec", "gap"))
for (pp_ in list(c("01-08", "01"), c("06-08", "06"), c("11-07", "11"), c("16-11", "16"), c("17-05", "17"), c("18-12", "18"), c("21-06", "21"),
                 c("23-06", "23"), c("26-10", "26"), c("29-06", "29"), c("20-09", "20")))
  gr(pp_[1], "", "At Queens', a wait before the chorale (gap)", pp_[2], gapQ, main_result = { r <- mainres %>% filter(claim_id == pp_[1], grepl("chorale|wait|breath|Space before|gone enough|reset", sub_prediction), grepl("Queens'", result)); .last_sub <<- if (nrow(r)) r$sub_prediction_raw[1] else NA_character_; if (nrow(r)) r$result[1] else "(not found)" },
     note = "Emmanuel: chorale not captured.")
slowc <- list(c_(function(p, o) gM(p, o, "slowing_ratio_120"), "gt", "ratio", "120 / 117-119"))
for (pp_ in list(c("17-05", "17", "Slowing into 121"), c("18-12", "18", "Slowing in 120"), c("26-10", "26", "Broadening into the fermata"), c("05-M01", "05", "Ritardando into 121")))
  gr(pp_[1], "", pp_[3], pp_[2], slowc, main_result = main(pp_[1], pp_[3]))
holdc <- list(c_(OWN_("hold_121_beats"), "gt", "ratio", "beats"))
for (pp_ in list(c("16-11", "16", "The chord held"), c("18-12", "18", "The chord held a little longer"), c("05-M01", "05", "The 121 chord held")))
  gr(pp_[1], "", pp_[3], pp_[2], holdc, main_result = main(pp_[1], pp_[3]))
gr("06-08", "", "Soft touch on the 121 chord: a spread chord (onset spread)", "06", list(c_(function(p, o) SPR(p, o, mvM, "121/1"), "gt", "sec", "onset spread")), main_result = main("06-08", "Soft touch"))
gr("06-08", "", "Soft release: a staggered release of the 121 chord (offset spread)", "06", list(c_(function(p, o) SPR(p, o, mvM, "121/1", "off"), "gt", "sec", "offset spread")), main_result = main("06-08", "Soft release"))
gr("11-07", "", "A slight pull-back in 120 at Emmanuel", "11", list(c_(function(p, o) if (o == "E") gM(p, "E", "slowing_ratio_120") else NA_real_, "gt", "ratio", "120 / 117-119")),
   main_result = main("11-07", "pull-back"), orgdiff = FALSE, note = "Emmanuel only (his claim); the 'less at Queens'' part is not re-read.")
cvM <- function(p, o, b0, b1) { x <- MBT$beat_length_sec[MBT$performer == p & MBT$organ == o & MBT$bar >= b0 & MBT$bar <= b1]; if (length(x) < 4) NA_real_ else 100 * sd(x) / mean(x) }
gr("11-07", "", "115-119 steady (beat CV)", "11", list(c_(function(p, o) cvM(p, o, 115, 119), "lt", "none", "CV %")), main_result = main("11-07", "115-119 steady"))
gr("17-05", "", "The ritardando stays on the beat: no gap before 121/1", "17", list(c_(MSI("121/1"), "lt", "sec", "gap")), main_result = main("17-05", "stays on the beat"))
na_row("17-05", "", "A short fermata", "Already a group reading (below the group median).", main("17-05", "short fermata"))
na_row("20-09", "", "Only a little slowing in 120", "Already a group reading (below the group median).", main("20-09", "Only a little slowing"))
gr("27-M03", "", "Different in 120 at the two organs (|slowing Q - slowing E|)", "27", list(c_(function(p, o) if (o == "Q") abs(gM(p, "Q", "slowing_ratio_120") - gM(p, "E", "slowing_ratio_120")) else NA_real_, "gt", "rdiff", "|Q - E|")),
   main_result = main("27-M03", "Different in 120"), orgdiff = TRUE)
gr("26-10", "", "... without much slowing earlier (117-119 / 114-116)", "26", list(c_(function(p, o) bmM(p, o, 117, 119) / bmM(p, o, 114, 116), "lt", "ratio", "117-119 / 114-116")),
   main_result = main("26-10", "without much slowing earlier"))

## ---- set N (Fantasia resolutions) ----
na_row("02-01", "", "Emmanuel: resolution shorter than the dissonance", "Score-based (< 1).", main("02-01", "Emmanuel: resolution shorter"))
bpool <- function(p, o) md(sapply(c(9, 15, 24, 25), function(b) gN(p, o, b, "resolution_to_dissonance")))
gr("02-01", "", "Resolution shortened more at Emmanuel (median ratio Q - E)", "02", list(c_(function(p, o) if (o == "Q") bpool(p, "Q") - bpool(p, "E") else NA_real_, "gt", "rdiff", "Q - E")),
   main_result = main("02-01", "shortened more at Emmanuel"), orgdiff = TRUE)
gr("02-01", "", "Bar 9 a complete stop (silence after 9)", "02", list(c_(N_(9, "silence_beyond_written_sec"), "gt", "sec", "silence")), main_result = main("02-01", "Bar 9 a complete stop"))
gr("11-01", "", "9 and 14 arrivals followed by a stop (the smaller of the two silences)", "11", list(c_(function(p, o) min(gN(p, o, 9, "silence_beyond_written_sec"), gN(p, o, 14, "silence_beyond_written_sec")), "gt", "sec", "silence")),
   main_result = main("11-01", "9 and 14 arrivals"))
gr("11-01", "", "44: the two chords equal (|ratio - 1|)", "11", list(c_(function(p, o) abs(gN(p, o, 44, "resolution_to_dissonance") - 1), "lt", "rdiff", "|r - 1|")), main_result = main("11-01", "44: the two chords equal"))
na_row("25-01", "", "14/1 longer than 14/1&", "Score-based (< 1).", main("25-01", "14/1 (appoggiatura)"))
gr("25-01", "", "A stop after 14 (silence)", "25", list(c_(N_(14, "silence_beyond_written_sec"), "gt", "sec", "silence")), main_result = main("25-01", "A stop after 14"))
na_row("25-01", "", "Decrescendo to the resolution", "Score-based (< 1).", main("25-01", "Decrescendo"))
gr("21-01", "", "A gap after the 9 arrival (silence)", "21", list(c_(N_(9, "silence_beyond_written_sec"), "gt", "sec", "silence")), main_result = main("21-01", "A gap after the 9 arrival"))

## ---- located places ----
HF_ <- HH[["542a"]]
into_ <- function(p, o, targets, bars) { d <- B0 %>% filter(performer == p, organ == o, bar %in% bars) %>% mutate(end = onset_beat + 1); w <- sapply(d$end, function(e) any(abs(e - targets) < 1e-6)); if (sum(w) < 2) NA_real_ else mean(d$ratio_to_mean[w]) }
lift_ <- function(p, o, targets, lo, hi) { d <- HF_ %>% filter(performer == p, organ == o, next_onset_beat >= lo - 1e-6, next_onset_beat <= hi + 1e-6); w <- sapply(d$next_onset_beat, function(e) any(abs(e - targets) < 1e-6)); if (sum(w) < 1) NA_real_ else median(d$lift_sec[w]) }
sh <- sapply(list(c(31,4), c(32,2), c(32,4), c(33,2), c(33,4), c(34,2), c(34,4)), function(x) bar_beat_to_onset_beat("542a", x[1], x[2]))
gr("19-03", "", "A tiny bit of space at the harmonic shocks: time or lift into them", "19",
   list(c_(function(p, o) into_(p, o, sh, 31:34), "gt", "ratio", "beats into"), c_(function(p, o) lift_(p, o, sh, sh[1] - 3, sh[7] + 1), "gt", "sec", "lift into")), main_result = main("19-03", "harmonic shocks (the minor-to-major"))
gs_ <- sapply(list(c(31,2), c(32,3)), function(x) bar_beat_to_onset_beat("542a", x[1], x[2]))
gr("13-04", "", "Groups follow the harmony: time or lift at the group starts", "13",
   list(c_(function(p, o) into_(p, o, gs_, 31:33), "gt", "ratio", "beats into"), c_(function(p, o) lift_(p, o, gs_, gs_[1] - 1, gs_[2] + 1), "gt", "sec", "lift into")), main_result = main("13-04", "Groups follow the harmony"))
semis_ <- function(p, o) { d <- JF %>% filter(performer == p, organ == o, score_voice != "Pedal", onset_beat >= ob(mvF, "31/1") - 1e-6, next_onset_beat <= ob(mvF, "35/1") + 1e-6, interval == 1); if (nrow(d) < 3) NA_real_ else median(d$lift_sec) }
gr("22-M01", "", "Over-legato into the dissonances: the rising semitone steps in 31-34 joined", "22", list(c_(semis_, "lt", "sec", "lift")), main_result = main("22-M01", "Over-legato into the dissonances"),
   note = "Read here in lifts (ms); the main test uses % of IOI.")
absolute("22-M01", "", "Over-legato: the semitone steps overlapped", function(o) semis_("22", o), main_result = main("22-M01", "Over-legato into the dissonances"))

## ---- 25-04 bass (18 Nov) ----
skb <- function(col) function(p, o) { v <- SKB[[col]][SKB$performer == p & SKB$organ == o]; if (length(v)) v[1] else NA_real_ }
skm <- rd("step7e_25_04_bass.csv"); skr <- function(pt) { .last_sub <<- skm$sub_prediction[skm$point == pt][1]; skm$result[skm$point == pt][1] }
gr("25-04", "B1", "The bass leads from 22/3: pedal earlier against the hands", "25", list(c_(skb("async"), "lt", "sec", "pedal - hands")), main_result = skr("B1"))
gr("25-04", "B2", "... or tighter (|pedal - hands|)", "25", list(c_(skb("abs_async"), "lt", "sec", "|pedal - hands|")), main_result = skr("B2"))
gr("25-04", "B3", "... or the pedal more joined", "25", list(c_(skb("lift"), "lt", "sec", "pedal lift")), main_result = skr("B3"))


## ---- the other claim scripts: their helpers are loaded into their own environments (re-running them rewrites their own outputs unchanged) ----
## For pattern claims (one kind of note against another in the same passage) the group reading compares the claimant's contrast with the other players' contrasts.
envof <- function(f) { e <- new.env(); invisible(capture.output(sys.source(file.path("analyses/organ_comparison", f), envir = e))); e }
eM <- envof("step7e_mi_claims.R"); eF <- envof("step7e_fantasia_claims.R"); eG <- envof("step7e_fugue3942_claims.R"); eN <- envof("step7e_fugue_entry_claims.R")
mdn <- function(x) if (sum(!is.na(x)) == 0) NA_real_ else median(x, na.rm = TRUE)

## MI (step7e_mi_claims.R)
p12_pd <- function(p, o) { d <- eM$pd(p, o, "31/1", "34/1"); bw <- d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6]; wi <- d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]; if (length(bw) < 2 || length(wi) < 3) NA_real_ else median(bw) - median(wi) }
gr("12-03", "", "Lifts between the pedal groups of four (between minus within)", "12", list(c_(p12_pd, "gt", "sec", "between - within")), main_result = main("12-03", "Lifts between the groups"))
p12_31 <- function(p, o) { d <- eM$J %>% filter(performer == p, organ == o, score_voice == "Pedal"); a <- d$lift_sec[abs(d$next_onset_beat - ob(mvM, "31/2")) < 1e-6]; b <- d$lift_sec[abs(d$next_onset_beat - ob(mvM, "31/1")) < 1e-6]; if (!length(a) || !length(b)) NA_real_ else a[1] - b[1] }
gr("12-03", "", "The 31 downbeat belongs to the previous phrase (gap after 31/1 minus gap before)", "12", list(c_(p12_31, "gt", "sec", "after - before")), main_result = main("12-03", "The 31 downbeat"))
p12_hands <- function(p, o) { d <- eM$H %>% filter(performer == p, organ == o, onset_beat >= ob(mvM, "31/1") - 1e-6, next_onset_beat <= ob(mvM, "34/1") + 1e-6); a <- d$lift_sec[abs(d$to_beat_in_bar - 2) < 1e-6]; b <- d$lift_sec[abs(d$to_beat_in_bar - 2) > 1e-6]
  if (length(a) < 2 || length(b) < 3) NA_real_ else median(a) - median(b) }
gr("12-03", "", "The same grouping in the hands (into beat 2 minus others)", "12", list(c_(p12_hands, "gt", "sec", "beat 2 - others")), main_result = main("12-03", "Perhaps a little of the same grouping"))
gr("09-02", "", "Left hand lighter in 32 than in 33 (tenor lift 32 minus 33)", "09", list(c_(function(p, o) eM$lhl(p, o, 32) - eM$lhl(p, o, 33), "gt", "sec", "32 - 33")), main_result = main("09-02", "Left hand more detached"))
gr("09-02", "", "Time added on the third statement (statement 3 / the longer of 1 and 2)", "09", list(c_(function(p, o) eM$stm(p, o, eM$st[[3]]) / max(eM$stm(p, o, eM$st[[1]]), eM$stm(p, o, eM$st[[2]])), "gt", "ratio", "3 / max(1, 2)")),
   main_result = main("09-02", "Time added on the third"))
gr("11-04", "", "32 and 33 alike (difference between the statements)", "11", list(c_(function(p, o) eM$dif(eM$prof(p, o, eM$st[[1]]), eM$prof(p, o, eM$st[[2]])), "lt", "rdiff", "difference")), main_result = main("11-04", "32 and 33 alike"))
gr("11-04", "", "A little articulation at 34/2 (soprano lift)", "11", list(c_(function(p, o) eM$sl(p, o, "34/2"), "gt", "sec", "lift")), main_result = main("11-04", "A little articulation"))
na_row("11-04", "", "Moving on into the cadences without accelerating", "Two-sided ('moving on' but 'not accelerating'): no single group direction.", main("11-04", "Moving on into the cadences"))
gr("11-04", "", "The moving on clearer at 114 than at 35 (114 minus 35)", "11", list(c_(function(p, o) eM$c114(p, o) - eM$c35(p, o), "lt", "rdiff", "114 - 35")), main_result = main("11-04", "clearer at 114"))
for (x in list(c("Tenor", "72/1", "72/2"), c("Tenor", "73/3", "73/4"), c("Alto", "74/1", "74/2"))) {
  fx <- local({ x <- x; function(p, o) { d <- eM$J %>% filter(performer == p, organ == o, abs(onset_beat - ob(mvM, x[2])) < 1e-6, abs(next_onset_beat - ob(mvM, x[3])) < 1e-6)
    a <- d$lift_sec[d$score_voice == x[1]]; b <- d$lift_sec[d$score_voice != x[1]]; if (!length(a) || !length(b)) NA_real_ else a[1] - median(b) } })
  gr("17-M03", "", sprintf("Dissonant note joined to its resolution, %s %s-%s (lift minus the chord's other lifts)", x[1], x[2], x[3]), "17", list(c_(fx, "lt", "sec", "named - others")),
     main_result = main("17-M03", sprintf("%s %s-%s", x[1], x[2], x[3]))) }
lpair <- function(p, o) { d <- eM$mj(p, o); w <- abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6; a <- d$lift_sec[w & round(d$to_beat_in_bar) %in% c(1, 3)]; b <- d$lift_sec[w & round(d$to_beat_in_bar) %in% c(2, 4)]
  if (length(a) < 3 || length(b) < 3) NA_real_ else median(a) - median(b) }
gr("17-M03", "", "Chord pairs articulated (between minus within)", "17", list(c_(lpair, "gt", "sec", "between - within")), main_result = main("17-M03", "Chord pairs"))
thmid <- function(p, o) { m <- eM$hs(p, o, c("Alto", "Tenor")); ot <- c(eM$hs(p, o, "Pedal"), eM$hs(p, o, "Soprano")); if (is.na(m) || all(is.na(ot))) NA_real_ else m - min(ot, na.rm = TRUE) }
gr("28-13", "", "Middle notes held for a smaller share than the outer voices (middle minus outer)", "28", list(c_(thmid, "lt", "rdiff", "middle - outer")), main_result = main("28-13", "Middle notes"))
gr("28-13", "", "More legato at Emmanuel (middle-voice share E minus Q)", "28", list(c_(function(p, o) if (o == "Q") eM$hs(p, "E", c("Alto", "Tenor")) - eM$hs(p, "Q", c("Alto", "Tenor")) else NA_real_, "gt", "rdiff", "E - Q")),
   main_result = main("28-13", "Possibly more legato"), orgdiff = TRUE)
gr("22-10", "", "The walking pedal leads at Queens' (pedal minus hands, 71-75)", "22", list(c_(function(p, o) if (o == "Q") eM$ld(p, "Q", TRUE) else NA_real_, "lt", "sec", "pedal - hands")),
   main_result = main("22-10", "walking pedal leads"))
na_row("12-10", "", "The downbeats not emphasised", "Non-directional (within the range of the neighbours).", main("12-10", "downbeats"))
na_row("21-06", "", "Held about the written minim", "Score-based (2 to 2.5 written beats).", main("21-06", "Held about the written minim"))
q120 <- function(p, o) { d <- eM$J %>% filter(performer == p, organ == o, abs(next_onset_beat - ob(mvM, "120/2")) < 1e-6); lo <- d$lift_sec[d$score_voice %in% c("Tenor", "Pedal")]; hi <- d$lift_sec[d$score_voice %in% c("Soprano", "Alto")]
  if (!length(lo) || !length(hi)) NA_real_ else median(lo) - median(hi) }
gr("21-06", "", "The lower voices start 120/2 afresh (lower minus upper lift)", "21", list(c_(q120, "gt", "sec", "lower - upper")), main_result = main("21-06", "lower two voices"))
na_row("20-09", "", "The chord held a good semibreve", "Score-based (at least 4 written beats).", main("20-09", "good semibreve"))
gr("20-09", "", "No accelerando into 120 (117-119 / 114-116)", "20", list(c_(function(p, o) bmM(p, o, 117, 119) / bmM(p, o, 114, 116), "gt", "ratio", "117-119 / 114-116")), main_result = main("20-09", "No accelerando"))
gr("29-06", "", "A micro-lift before 121 (gap)", "29", list(c_(MSI("121/1"), "gt", "sec", "gap")), main_result = main("29-06", "micro-lift"))
gr("06-08", "", "His 'delay' as time: the beat before 121/1", "06", list(c_(function(p, o) eM$span(p, o, "120/4", "121/1"), "gt", "ratio", "span")), main_result = main("06-08", "delay' as time"))
gr("14-M03", "", "Gradual slowing through 118-119 (trend rho)", "14", list(c_(function(p, o) eM$tr118(p, o), "gt", "none", "rho")), main_result = main("14-M03", "Gradual slowing"))
gr("11-07", "", "121 among his longest holds (hold in beats)", "11", holdc, main_result = main("11-07", "longest holds"))
quq <- function(p, o) { m <- eM$uq(p, o); k <- !is.na(m[, "after"]) & !is.na(m[, "within"]); if (sum(k) < 2) NA_real_ else median(m[k, "after"]) - median(m[k, "within"]) }
gr("21-03", "", "Emmanuel: four-note chromatic units (lift after minus within)", "21", list(c_(function(p, o) if (o == "E") quq(p, o) else NA_real_, "gt", "sec", "after - within")),
   main_result = main("21-03", "four-note chromatic units"))

## Fantasia (step7e_fantasia_claims.R)
gr("19-02", "", "Space before 21/1 (gap)", "19", list(c_(function(p, o) eF$si(p, o, "21/1"), "gt", "sec", "gap")), main_result = main("19-02", "Space before 21/1"))
mshr <- function(p, o) { d <- eF$H %>% filter(performer == p, organ == o, onset_beat >= eF$bb("22/3"), onset_beat < eF$bb("24/1")); if (nrow(d) < 4) NA_real_ else median(d$lift_sec[d$onset_beat < eF$bb("23/2")]) - median(d$lift_sec[d$onset_beat >= eF$bb("23/2")]) }
gr("19-02", "", "Gaps from 22 into 23 shrinking (first half minus second half)", "19", list(c_(mshr, "gt", "sec", "shrink")), main_result = main("19-02", "Gaps from the end of 22"))
mp24 <- function(p, o) { d <- eF$jn(p, o) %>% filter(score_voice == "Pedal", abs(next_onset_beat - eF$bb("24/1")) < 1e-6); if (nrow(d)) d$artic_pct[1] else NA_real_ }
gr("19-02", "", "Pedal articulated at 24/1 (% of IOI)", "19", list(c_(mp24, "lt", "pct", "%")), main_result = main("19-02", "Pedal articulated at 24/1"))
gr("25-04", "", "Emmanuel: the first part of each beat longer (21-23)", "25", list(c_(function(p, o) if (o == "E") eF$fs(p, "E") else NA_real_, "gt", "rdiff", "first / second half")), main_result = main("25-04", "first part of each beat longer"))
gr("25-04", "", "... more so than at Queens' (E minus Q)", "25", list(c_(function(p, o) if (o == "Q") eF$fs(p, "E") - eF$fs(p, "Q") else NA_real_, "gt", "rdiff", "E - Q")), main_result = main("25-04", "more so than at Queens'"), orgdiff = TRUE)
srho <- function(p, o) { d <- eF$whole(p, o) %>% filter(!is.na(ratio)); if (nrow(d) < 6) NA_real_ else suppressWarnings(cor(seq_len(nrow(d)), d$ratio, method = "spearman")) }
gr("25-04", "", "Queens': starts slow, then gets faster (trend rho)", "25", list(c_(function(p, o) if (o == "Q") srho(p, o) else NA_real_, "lt", "none", "rho")), main_result = main("25-04", "starts slow"))
gr("25-04", "", "Slowing just before 24/1 (span 23/4-24/1)", "25", list(c_(function(p, o) eF$sp(p, o, "23/4", "24/1"), "gt", "ratio", "span")), main_result = main("25-04", "Slowing just before 24/1"))
gr("08-M03", "", "A marked arrival at 21/1: a gap or time before it", "08", list(c_(function(p, o) eF$si(p, o, "21/1"), "gt", "sec", "gap"), c_(function(p, o) eF$sp(p, o, "20/4", "21/1"), "gt", "ratio", "time into")),
   main_result = main("08-M03", "arrival at 21/1"))
gr("08-M03", "", "A marked arrival at 36/1: a gap or time before it", "08", list(c_(function(p, o) eF$si(p, o, "36/1"), "gt", "sec", "gap"), c_(function(p, o) eF$sp(p, o, "35/4", "36/1"), "gt", "ratio", "time into")),
   main_result = main("08-M03", "arrival at 36/1"))
na_row("01-V02", "", "Trills at Queens' and not at Emmanuel", "Presence check (listening).", main("01-V02", "Trills"))
# 30 Nov 2026 (KE): the 'extra time' part is now measured in the main test, so it is read against the group too (as 08-M03); the agogic accent on 38 added.
gr("01-V02", "", "Space between the end of 38 and 39/1: a gap or time into 39/1", "01", list(c_(function(p, o) eF$si(p, o, "39/1"), "gt", "sec", "gap"), c_(function(p, o) eF$sp(p, o, "38/4", "39/1"), "gt", "ratio", "time into")), main_result = main("01-V02", "Space (a gap"))
# 30 Nov 2026 (KE): 06-03 made testable (no metric hierarchy in 31-34): |beat 1 / other beats - 1|, smaller = flatter.
gr("06-03", "", "No metric hierarchy in 31-34: |beat 1 / other beats - 1|", "06", list(c_(function(p, o) abs(gS(p, o, "mean_ratio_beat1") / gS(p, o, "mean_ratio_other") - 1), "lt", "rdiff", "|ratio - 1|")), main_result = main("06-03", "Continuous line"))
gr("01-V02", "", "Agogic accent on 38: time on 38/1", "01", list(c_(function(p, o) eF$sp(p, o, "38/1", "38/2"), "gt", "ratio", "time on")), main_result = main("01-V02", "Agogic accent on 38"))
na_row("11-01", "", "Added lower octave at 15-16", "Presence check (listening).", main("11-01", "Added lower octave"))
na_row("11-01", "", "The low D at 20/1", "Presence check (listening).", main("11-01", "low D"))
g39 <- function(p, o) { a <- eF$SP %>% filter(performer == p, organ == o, group == "p37_40", from_beat >= eF$bb("39/1") - 1e-6) %>% pull(ratio); if (sum(!is.na(a)) < 3) NA_real_ else mean(abs(log(a)), na.rm = TRUE) }
gr("11-01", "", "Back in tempo at 39/1 (mean |log span| 39-41)", "11", list(c_(g39, "lt", "rdiff", "|log span|")), main_result = main("11-01", "Back in tempo"))
gr("25-01", "", "A delay before 9/1 (span 8/4.625-9/1)", "25", list(c_(function(p, o) eF$sp(p, o, "8/4.625", "9/1"), "gt", "ratio", "span")), main_result = main("25-01", "A delay before 9/1"))
gr("25-01", "", "15/1 long (span 15/1-15/1.5)", "25", list(c_(function(p, o) eF$sp(p, o, "15/1", "15/1.5"), "gt", "ratio", "span")), main_result = main("25-01", "15/1 longer than 16/1"))
gr("25-01", "", "More time before 16/1 and 17/1 (the smaller of the two spans)", "25", list(c_(function(p, o) min(eF$sp(p, o, "15/4", "16/1"), eF$sp(p, o, "16/4", "17/1")), "gt", "ratio", "span")),
   main_result = main("25-01", "More time before 16/1"))
gr("21-01", "", "Sharp release of the 15 and 44 resolutions (the larger offset spread)", "21", list(c_(function(p, o) max(eF$as_(p, o, "15/1.5", "offset_spread_sec"), eF$as_(p, o, "44/1.5", "offset_spread_sec")), "lt", "sec", "offset spread")),
   main_result = main("21-01", "Sharp release"))
gr("30-02", "", "A synchronous release of the 35 chord (offset spread)", "30", list(c_(function(p, o) eF$as_(p, o, "35/1", "offset_spread_sec"), "lt", "sec", "offset spread")), main_result = main("30-02", "synchronous release"))
na_row("25-04", "", "The bass leads from 22/3 (earlier row)", "Replaced by points B1-B3 (18 Nov), read above.", main("25-04", "The bass leads"))

## Fugue 39-42 (step7e_fugue3942_claims.R)
bcon <- function(p, o) { a <- eG$medl(p, o, in_39_42 & join_class == "chromatic rise"); b <- eG$medl(p, o, in_39_42 & join_class == "repeated note", 2); if (is.na(a) || is.na(b)) NA_real_ else b - a }
gr("02-07", "", "Queens': legato chromatic ascents against detached repeated notes (repeated minus chromatic lift)", "02", list(c_(function(p, o) if (o == "Q") bcon(p, o) else NA_real_, "gt", "sec", "contrast")),
   main_result = main("02-07", "legato chromatic ascents"))
gr("02-07", "", "Queens': slurs across the beat into the downbeat (% of IOI)", "02", list(c_(function(p, o) if (o == "Q") eG$med(p, o, in_39_42 & upper & abs(to_beat_in_bar - 1) < 1e-6, 1) else NA_real_, "gt", "pct", "%")),
   main_result = main("02-07", "slurs across the beat"))
bfour <- function(p, o) { d <- eG$J %>% filter(performer == p, organ == o, in_39_42, join_class == "tenor", abs(next_onset_beat - onset_beat - 0.25) < 1e-6); if (nrow(d) < 8) return(NA_real_)
  b <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) < 1e-6]; w <- d$lift_sec[abs(d$to_beat_in_bar - round(d$to_beat_in_bar)) > 1e-6]; if (length(b) < 3 || length(w) < 3) NA_real_ else median(b) - median(w) }
gr("02-07", "", "Left hand phrased in fours (into beat minus within)", "02", list(c_(bfour, "gt", "sec", "into beat - within")), main_result = main("02-07", "phrased in fours"))
dch <- function(p, o) eG$medl(p, o, in_39_42 & join_class == "chromatic rise")
gr("06-06", "", "Queens': chromatic lines more joined than at Emmanuel (lift Q minus E)", "06", list(c_(function(p, o) if (o == "Q") dch(p, "Q") - dch(p, "E") else NA_real_, "lt", "sec", "Q - E")),
   main_result = main("06-06", "rising chromatic lines near legato"), orgdiff = TRUE)
dct <- function(p, o) { a <- dch(p, o); b <- eG$medl(p, o, in_39_42 & join_class %in% c("repeated note", "fourth")); if (is.na(a) || is.na(b)) NA_real_ else b - a }
gr("06-06", "", "A bigger contrast at Queens' (contrast Q minus E)", "06", list(c_(function(p, o) if (o == "Q") dct(p, "Q") - dct(p, "E") else NA_real_, "gt", "sec", "Q - E")),
   main_result = main("06-06", "bigger contrast"), orgdiff = TRUE)
gr("06-06", "", "Emmanuel: chromatic lines a bit detached (lift)", "06", list(c_(function(p, o) if (o == "E") dch(p, "E") else NA_real_, "gt", "sec", "lift")), main_result = main("06-06", "long but a bit detached"))
rch <- function(p, o) { a <- eG$J %>% filter(performer == p, organ == o, next_onset_beat <= bar_beat_to_onset_beat("542b", 42, 1) + 1e-6, in_39_42); ch <- a$artic_pct[a$join_class == "chromatic rise"]; ot <- a$artic_pct[a$join_class != "chromatic rise"]
  if (length(ch) < 3 || length(ot) < 5) NA_real_ else median(ch) - median(ot) }
gr("22-03", "", "The chromatic line over-legato against the other voices (chromatic minus others, %)", "22", list(c_(rch, "gt", "pct", "contrast")), main_result = main("22-03", "more overlap than in the other voices"))
gr("22-03", "", "The chromatic line over-legato (% of IOI)", "22", list(c_(function(p, o) eG$med(p, o, in_39_42 & join_class == "chromatic rise"), "gt", "pct", "%")), main_result = main("22-03", "more overlap than her usual"))
absolute("22-03", "", "The chromatic line overlapped (lift)", function(o) eG$medl("22", o, in_39_42 & join_class == "chromatic rise"), main_result = main("22-03", "more overlap than her usual"))

## Fugue entries (step7e_fugue_entry_claims.R)
dent <- function(col) function(p, o) mdn(eN$ev(p, o, c(9, 10, 16), {{ col }}))
gr("06-05", "", "The hidden entries brought out (pick-ups to 44, 51, 101): time into or on, or a gap before", "06",
   list(c_(function(p, o) mdn(eN$ev(p, o, c(9, 10, 16), time_into)), "gt", "ratio", "time into"), c_(function(p, o) mdn(eN$ev(p, o, c(9, 10, 16), time_on)), "gt", "ratio", "time on"),
        c_(function(p, o) mdn(eN$ev(p, o, c(9, 10, 16), voice_lift_before)), "gt", "sec", "lift before")), main_result = main("06-05", "hidden entries"))
na_row("14-06", "", "Ornaments at the entries (three points)", "Presence check (listening).", main("14-06", "Ornaments on the first note"))
gr("11-M01", "", "At 51: right-hand gaps around the entry (lift)", "11", list(c_(function(p, o) eN$ev(p, o, 10, upper_lift_around)[1], "gt", "sec", "lift")), main_result = main("11-M01", "At 51"))
gr("11-M01", "", "At 43: the other hand articulated around the entry (lift)", "11", list(c_(function(p, o) eN$ev(p, o, 9, other_lift_around)[1], "gt", "sec", "lift")), main_result = main("11-M01", "At 43"))
qb <- function(p, o) { d <- eN$WJ %>% filter(performer == p, organ == o); a <- d$lift_sec[d$next_on_beat]; b <- d$lift_sec[!d$next_on_beat]; if (length(a) < 5 || length(b) < 5) NA_real_ else median(a) - median(b) }
gr("21-M01", "", "No slur across the beat (lift into the beat minus within)", "21", list(c_(qb, "gt", "sec", "into beat - within")), main_result = main("21-M01", "No slur across the beat"))
q24 <- function(p, o) { d <- eN$WJ %>% filter(performer == p, organ == o) %>% mutate(bt = floor(from_beat_pos + 1e-9)); a <- d$artic_pct[d$bt %in% c(2, 4)]; b <- d$artic_pct[d$bt %in% c(1, 3)]; if (length(a) < 5 || length(b) < 5) NA_real_ else median(a) - median(b) }
gr("21-M01", "", "Beats 2 and 4 given weight (fuller: 2/4 minus 1/3, %)", "21", list(c_(q24, "gt", "pct", "2/4 - 1/3")), main_result = main("21-M01", "Beats 2 and 4"))
gr("21-M01", "", "The first note of entry 5 longer (time on)", "21", list(c_(function(p, o) eN$ev(p, o, 5, time_on)[1], "gt", "ratio", "time on")), main_result = main("21-M01", "first note of an entry"))

## ---------------- output ----------------
out <- bind_rows(grows)
write_csv(out, output_path("organ_comparison", "summaries", "step7e_group_readings.csv"))
rr <- out %>% filter(reading != "not re-read")
cat(sprintf("\n%d points re-read (%d group, %d absolute); %d differ from the main (own-playing) verdict. %d listed as not re-read.\n\n", nrow(rr), sum(rr$reading == "group"), sum(rr$reading != "group"), sum(!rr$same, na.rm = TRUE), sum(out$reading == "not re-read")))
for (i in seq_len(nrow(out))) cat(sprintf("%-13s %-4s %-9s | own: %-45s | %s: %s%s\n   %s\n", out$claim_id[i], out$point[i], if (is.na(out$same[i])) "-" else if (out$same[i]) "same" else "DIFFERS", substr(out$main_result[i], 1, 45),
  substr(out$reading[i], 1, 8), out$result[i], "", substr(out$claimant_value[i], 1, 230)))
