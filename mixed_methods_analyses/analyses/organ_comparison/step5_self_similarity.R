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
# Step 5 (Chapter 6 outline v4, section 6): how alike are a player's two performances?
# Also step 2b: note-level timing variation, E vs Q.
#
# Written 14 Nov 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step5_self_similarity.R
#
# MEASURE (borrowed from Chapter 4, not re-defined). Chapter 4's performer
# agreement (organ_score_expression/analyses/performer_agreement.R) builds, for
# each recording, a note-by-note profile and correlates profiles between players:
#   - IOI profile: log_note_relative_tempo (each note's IOI scaled by its written
#     length and the performance's median beat; 0 = in time), |value| <= 0.8;
#   - articulation profile: gap_pct_of_ioi on notes abutted in the score, |value| <= 80;
#   - Chapter 4's v1 note sample (labelled voices, single iso-run role, complete
#     predictors), keys onset_beat x pitch x written duration x voice;
#   - each recording z-scored within performer x movement x organ.
# This script reuses Chapter 4's own reader and helpers (sourced from
# organ_score_expression) and copies its note_sample() rule, so the profiles are
# the same as Chapter 4's.
#
# QUESTION (Chapter 6's, not Chapter 4's). For each player and movement:
#   self r        = r(player's Emmanuel profile, same player's Queens' profile)
#   cross-organ r = mean over other players j of the mean of r(E_i, Q_j) and
#                   r(Q_i, E_j): how like another player's performance on the
#                   OTHER organ. This is the fair baseline for self r, because it
#                   compares across the same instrument change and the same
#                   capture conditions.
#   same-organ r  = mean over j of the mean of r(E_i, E_j) and r(Q_i, Q_j):
#                   Chapter 4's Table S3 quantity (agreement within one organ),
#                   broken down by player; reported for reference.
# If self r clearly exceeds cross-organ r, the shape of a player's interpretation
# travels with them across the instruments.
#
# NOTE SAMPLE (changed 14 Nov, KE): MAIN uses ALL captured notes in every voice
# (keys onset_beat x pitch x written duration), with only the measure's own
# rules. Chapter 4's v1 sample (labelled voices etc.) is kept as
# CHECK_chapter3_sample, and is the version checked against Chapter 4's table.
#
# Versions (labelled in every file and figure):
#   MAIN    Pearson r, all captured notes.
#   CHECK_chapter3_sample   Chapter 4's v1 note sample (the profiles described above).
#   CHECK_detrended   a smooth trend (loess, span 0.3 of the movement) removed
#                     from each profile first: does local, phrase-by-phrase shaping match?
#   CHECK_no_final_2_bars   without the last 2 bars of each movement.
#   Spearman rho for MAIN is written beside r in the tables.
# Correlations use score notes present in both profiles of a pair; a pair needs
# at least 20 shared notes (Chapter 4's per-player minimum).
#
# STEP 2b: SD of log_note_relative_tempo per performance, on the IOI notes
# present at both organs for that player (MAIN; CHECK without final 2 bars).
# Note-to-note timing variation, beside IBI CV (beat-to-beat; step 2).
#
# Outputs (output/organ_comparison/):
#   summaries/step5_self_similarity_players.csv
#   summaries/step5_self_similarity_by_movement.csv
#   summaries/step5_check_against_chapter3.csv
#   summaries/step2b_note_timing_variation_paired.csv
#   summaries/step2b_note_timing_variation_by_movement.csv
#   figures/organ_differences/step5_self_vs_cross_organ_MAIN.png (.pdf)
#   figures/organ_differences/step2b_note_timing_variation_MAIN.png (.pdf)

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")

PA_ROOT <- getwd()
SE_ROOT <- score_expression_root()
PIECES <- c("542a", "542b", "MI", "MIV")
MIN_SHARED <- 20L
FINAL_BARS <- 2

# --- Chapter 4's reader, helpers and note sample (run inside its repo) ----------
# PA_ROOT is restored if a later line stops, so the session is not left in SE_ROOT.
tryCatch({
setwd(SE_ROOT)
source("setup/_interpretation_note_features.R")
source("analyses/_score_feature_v1_helpers.R")
NOTE_FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat",
  "gap_pct_of_ioi", "log_note_relative_tempo", "note_ioi_sec",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)
note_sample <- function(df, dv, abut = FALSE, abs_cut = NULL) {   # copied from Chapter 3
  out <- recode_v1_predictors(df) %>% filter(is.finite(.data[[dv]]), !is.na(performer))
  if (abut) out <- filter_interpretation_abutted_articulation(out)
  out <- out %>% filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>% filter_iso_run_single_role()
  if (!is.null(abs_cut)) out <- filter(out, abs(.data[[dv]]) <= abs_cut)
  out
}
message("Reading Chapter 3 note features...")
raw <- read_interpretation_note_features(columns = NOTE_FEATURE_COLS) %>% filter(movement %in% PIECES)
ioi_raw <- note_sample(raw, "log_note_relative_tempo", abs_cut = 0.8)
art_raw <- note_sample(raw, "gap_pct_of_ioi", abut = TRUE, abs_cut = 80)
# ALL-NOTES sample (KE, 14 Nov): every captured note in every voice, labelled or
# not. Only the measure's own rules apply (finite value; the abs cut; for
# articulation, score-abutted notes). Chapter 4's masks (labelled voice, single
# iso-run role, complete predictors) exist for its models and are not needed here.
ioi_all <- raw %>% filter(is.finite(log_note_relative_tempo), !is.na(performer),
                          abs(log_note_relative_tempo) <= 0.8) %>% mutate(voice_f = "all")
art_all <- raw %>% filter(is.finite(gap_pct_of_ioi), !is.na(performer)) %>%
  filter_interpretation_abutted_articulation() %>% filter(abs(gap_pct_of_ioi) <= 80) %>%
  mutate(voice_f = "all")
ch3_by_organ_path <- file.path(SE_ROOT, "output", "analyses", "models", "performer_agreement", "performer_agreement_by_organ.csv")
ch3_by_organ <- if (file.exists(ch3_by_organ_path)) read_csv(ch3_by_organ_path, show_col_types = FALSE) else NULL
# ASYNCHRONY (added 9 Dec 2026, KE): Chapter 4's chord-event measure, spread as % of the
# performance's median crotchet (performer_agreement.R, async_sample), one row per chord
# event (highest pitch), chords of >= 2 captured pitches. All chord events, no Chapter 4
# predictor masks (as for the ALL-NOTES sample above). Results go to separate files
# (step5_self_similarity_async_*.csv) so that the IOI/Articulation outputs read by step 8 are unchanged.
raw_async <- read_interpretation_note_features(columns = c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat", "pitch_score",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec", "performance_sec_per_beat"
)) %>% filter(movement %in% PIECES)
async_events <- function(d, beat_col, spread_col, n_col) {
  d %>%
    filter(is.finite(.data[[spread_col]]), !is.na(performer), .data[[n_col]] >= 2) %>%
    mutate(spread_pct_crotchet = 100 * .data[[spread_col]] / performance_sec_per_beat) %>%
    filter(is.finite(spread_pct_crotchet)) %>%
    group_by(performance, .data[[beat_col]]) %>%
    slice_max(order_by = pitch_score, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    # the event's beat is the profile unit; pitch and duration are held constant so
    # prep() keys one unit per chord event
    transmute(movement, performer, organ, onset_beat = .data[[beat_col]], pitch_score = 0,
              duration_beat = 0, voice_f = "all", n_pitches = .data[[n_col]], spread_pct_crotchet)
}
onset_async_all <- async_events(raw_async, "onset_beat", "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches")
offset_async_all <- async_events(raw_async, "offset_beat", "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches")
rm(raw_async)
}, finally = {
  setwd(PA_ROOT)
})
rm(raw)
# Chapter 4's files define their own output_path(); restore this repo's helpers.
source("analyses/_figure_file.R"); source("analyses/_piece_labels.R"); source("tools/output_paths.R")

KEYS <- c("onset_beat", "pitch_score", "duration_beat", "voice_f")
bar_of <- function(onset_beat, movement) floor((onset_beat + if_else(movement == "542b", 1.5, 0)) / 4) + 1

prep <- function(d, dv, family) {
  d %>%
    transmute(family = family, movement, performer, organ, onset_beat, pitch_score, duration_beat,
              voice_f = as.character(voice_f), y = .data[[dv]]) %>%
    group_by(family, movement, performer, organ, onset_beat, pitch_score, duration_beat, voice_f) %>%
    summarise(y = mean(y), .groups = "drop") %>%
    mutate(unit = paste(onset_beat, pitch_score, duration_beat, voice_f, sep = "|"),
           bar = bar_of(onset_beat, movement))
}
prof <- bind_rows(prep(ioi_all, "log_note_relative_tempo", "IOI"),
                  prep(art_all, "gap_pct_of_ioi", "Articulation"))          # MAIN: all notes
prof_ch3 <- bind_rows(prep(ioi_raw, "log_note_relative_tempo", "IOI"),
                      prep(art_raw, "gap_pct_of_ioi", "Articulation"))      # CHECK: Chapter 3's sample
last_bar <- prof %>% group_by(movement) %>% summarise(last_bar = max(bar), .groups = "drop")

zs <- function(x) if (length(x) > 1 && sd(x) > 0) (x - mean(x)) / sd(x) else rep(NA_real_, length(x))
detrend <- function(y, x) {
  if (length(y) < 30) return(rep(NA_real_, length(y)))
  fit <- tryCatch(stats::loess(y ~ x, span = 0.3, degree = 1), error = function(e) NULL)
  if (is.null(fit)) return(rep(NA_real_, length(y)))
  y - stats::predict(fit, newdata = data.frame(x = x))
}

make_version <- function(p, version) {
  if (version == "CHECK_no_final_2_bars") {
    p <- p %>% left_join(last_bar, by = "movement") %>% filter(bar <= last_bar - FINAL_BARS) %>% select(-last_bar)
  }
  p <- p %>% group_by(family, movement, performer, organ) %>% mutate(v = zs(y)) %>% ungroup()
  if (version == "CHECK_detrended") {
    p <- p %>% group_by(family, movement, performer, organ) %>% arrange(onset_beat, .by_group = TRUE) %>%
      mutate(v = zs(detrend(v, onset_beat))) %>% ungroup()
  }
  p %>% filter(is.finite(v)) %>% mutate(version = version)
}

# Matrix version: one column per performance (player_organ), one row per score
# note; pairwise-complete Pearson r, kept only where a pair shares >= MIN_SHARED notes.
similarity <- function(pv) {
  out <- list()
  for (key in split(pv, list(pv$family, pv$movement), drop = TRUE)) {
    w <- key %>% mutate(col = paste(performer, organ, sep = "__")) %>% select(unit, col, v) %>%
      pivot_wider(names_from = col, values_from = v)
    m <- as.matrix(w[, -1])
    ok <- !is.na(m); nshared <- crossprod(ok * 1)
    r <- suppressWarnings(cor(m, use = "pairwise.complete.obs")); r[nshared < MIN_SHARED] <- NA
    players <- unique(key$performer)
    has <- function(p, o) paste(p, o, sep = "__") %in% colnames(m)
    g <- function(p1, o1, p2, o2) if (has(p1, o1) && has(p2, o2)) r[paste(p1, o1, sep = "__"), paste(p2, o2, sep = "__")] else NA_real_
    for (i in players) {
      if (!has(i, "E") || !has(i, "Q")) next
      ei <- paste(i, "E", sep = "__"); qi <- paste(i, "Q", sep = "__")
      both <- ok[, ei] & ok[, qi]
      rho <- if (sum(both) >= MIN_SHARED) suppressWarnings(cor(m[both, ei], m[both, qi], method = "spearman")) else NA_real_
      others <- setdiff(players, i)
      cross <- map_dbl(others, function(j) { x <- c(g(i, "E", j, "Q"), g(i, "Q", j, "E")); if (any(is.finite(x))) mean(x, na.rm = TRUE) else NA_real_ })
      same_e <- map_dbl(others, function(j) g(i, "E", j, "E"))
      same_q <- map_dbl(others, function(j) g(i, "Q", j, "Q"))
      same  <- map_dbl(others, function(j) { x <- c(g(i, "E", j, "E"), g(i, "Q", j, "Q")); if (any(is.finite(x))) mean(x, na.rm = TRUE) else NA_real_ })
      out[[length(out) + 1]] <- tibble(
        version = key$version[1], family = key$family[1], movement = key$movement[1], performer = i,
        n_shared_notes_self = sum(both), self_r = r[ei, qi], self_rho = rho,
        cross_organ_r = mean(cross, na.rm = TRUE), cross_organ_r_q10 = unname(quantile(cross, .1, na.rm = TRUE)),
        cross_organ_r_q90 = unname(quantile(cross, .9, na.rm = TRUE)),
        same_organ_r = mean(same, na.rm = TRUE),
        same_organ_r_q10 = unname(quantile(same, .1, na.rm = TRUE)),
        same_organ_r_q90 = unname(quantile(same, .9, na.rm = TRUE)),
        same_E_r = mean(same_e, na.rm = TRUE),
        same_E_r_q90 = unname(quantile(same_e, .9, na.rm = TRUE)),
        same_Q_r = mean(same_q, na.rm = TRUE),
        same_Q_r_q90 = unname(quantile(same_q, .9, na.rm = TRUE)))
    }
  }
  bind_rows(out)
}

message("Computing similarity (four versions)...")
players <- bind_rows(
  map_dfr(c("MAIN", "CHECK_detrended", "CHECK_no_final_2_bars"),
          function(v) similarity(make_version(prof, v))),
  similarity(make_version(prof_ch3, "MAIN") %>% mutate(version = "CHECK_chapter3_sample"))) %>%
  mutate(self_minus_cross = self_r - cross_organ_r,
         self_minus_same = self_r - same_organ_r,
         self_above_q90_of_others = self_r > cross_organ_r_q90,
         self_above_same = self_r > same_organ_r,
         self_above_same_q90_of_others = self_r > same_organ_r_q90,
         self_above_same_E_mean = self_r > same_E_r,
         self_above_same_Q_mean = self_r > same_Q_r,
         self_above_same_E_q90 = self_r > same_E_r_q90,
         self_above_same_Q_q90 = self_r > same_Q_r_q90)

by_mov <- players %>% filter(is.finite(self_r)) %>%
  group_by(version, family, movement) %>%
  summarise(players = n(), median_self_r = median(self_r), median_cross_organ_r = median(cross_organ_r),
            median_same_organ_r = median(same_organ_r),
            n_self_above_cross = sum(self_r > cross_organ_r),
            n_self_above_q90_of_others = sum(self_above_q90_of_others),
            n_self_above_same = sum(self_above_same),
            n_self_above_same_q90_of_others = sum(self_above_same_q90_of_others),
            n_self_above_same_E_mean = sum(self_above_same_E_mean),
            n_self_above_same_Q_mean = sum(self_above_same_Q_mean),
            n_self_above_same_E_q90 = sum(self_above_same_E_q90),
            n_self_above_same_Q_q90 = sum(self_above_same_Q_q90),
            median_self_minus_cross = median(self_minus_cross),
            median_self_minus_same = median(self_minus_same),
            median_shared_notes = median(n_shared_notes_self), .groups = "drop")

# Check: same-organ pairwise r against Chapter 4's table (CHECK_chapter3_sample only; pair means
# can differ slightly because Chapter 4 averages all pairs, here per player first).
chk <- NULL
if (!is.null(ch3_by_organ)) {
  mine <- players %>% filter(version == "CHECK_chapter3_sample") %>% group_by(family, movement) %>%
    summarise(my_same_organ_r = mean(same_organ_r, na.rm = TRUE), .groups = "drop")
  ch3 <- ch3_by_organ %>% filter(family %in% c("IOI", "Articulation"), piece %in% PIECES) %>%
    group_by(family, movement = piece) %>% summarise(ch3_pairwise_r_mean_of_organs = mean(pairwise_r), .groups = "drop")
  chk <- left_join(mine, ch3, by = c("family", "movement"))
  write_piece_csv(chk, output_path("organ_comparison", "summaries", "step5_check_against_chapter3.csv"))
}
write_piece_csv(players, output_path("organ_comparison", "summaries", "step5_self_similarity_players.csv"))
write_piece_csv(by_mov, output_path("organ_comparison", "summaries", "step5_self_similarity_by_movement.csv"))

# --- Asynchrony (added 9 Dec 2026, KE) --------------------------------------------
# Same comparison as above for onset and offset asynchrony. Versions: MAIN, the two
# existing checks, and CHECK_ranks (spreads ranked within each performance, so a few
# very large spreads cannot dominate a Pearson r).
prof_async <- bind_rows(prep(onset_async_all, "spread_pct_crotchet", "Onset asynchrony"),
                        prep(offset_async_all, "spread_pct_crotchet", "Offset asynchrony"))
prof_async_rank <- prof_async %>% group_by(family, movement, performer, organ) %>%
  mutate(y = rank(y)) %>% ungroup()
players_async <- bind_rows(
  map_dfr(c("MAIN", "CHECK_detrended", "CHECK_no_final_2_bars"),
          function(v) similarity(make_version(prof_async, v))),
  similarity(make_version(prof_async_rank, "MAIN") %>% mutate(version = "CHECK_ranks"))) %>%
  mutate(self_minus_cross = self_r - cross_organ_r,
         self_minus_same = self_r - same_organ_r,
         self_above_same = self_r > same_organ_r)
by_mov_async <- players_async %>% filter(is.finite(self_r)) %>%
  group_by(version, family, movement) %>%
  summarise(players = n(), median_self_r = median(self_r), median_cross_organ_r = median(cross_organ_r),
            median_same_organ_r = median(same_organ_r),
            n_self_above_same = sum(self_above_same),
            median_self_minus_same = median(self_minus_same),
            median_shared_chords = median(n_shared_notes_self), .groups = "drop")
write_piece_csv(players_async, output_path("organ_comparison", "summaries", "step5_self_similarity_async_players.csv"))
write_piece_csv(by_mov_async, output_path("organ_comparison", "summaries", "step5_self_similarity_async_by_movement.csv"))
print(by_mov_async %>% filter(version %in% c("MAIN", "CHECK_ranks")), n = Inf, width = Inf)

pl <- players %>% filter(version == "MAIN", is.finite(self_r)) %>%
  mutate(movement_lab = factor(piece_display_label(movement), levels = piece_display_label(PIECES)),
         family = factor(family, levels = c("IOI", "Articulation")))
p <- ggplot(pl, aes(cross_organ_r, self_r)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey50", linetype = "dashed") +
  geom_point(aes(colour = movement), size = 1.9, alpha = 0.85) +
  facet_grid(family ~ movement_lab) +
  scale_colour_manual(values = c("542a" = "#FF3A2F", "542b" = "#C65314", "MI" = "#C13AFF", "MIV" = "#5F56D6"), guide = "none") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "How alike are a player's two performances? (MAIN)",
       subtitle = "One point per player. Above the dashed line = more like their own performance on the other organ\nthan like other players' performances on that organ (note-level profiles, all captured notes; Pearson r).",
       x = "Like other players across the organs (mean r)", y = "Like themselves across the organs (r)") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), plot.title.position = "plot")
f <- output_path("organ_comparison", "figures", "organ_differences", "step5_self_vs_cross_organ_MAIN.png")
save_figure(f, p, width = 11, height = 6.4, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", f), p, width = 11, height = 6.4)

# --- Step 2b: note-level timing variation ---------------------------------------
ioi <- prof %>% filter(family == "IOI")
sd_version <- function(d, version) {
  if (version == "CHECK_no_final_2_bars") d <- d %>% left_join(last_bar, by = "movement") %>% filter(bar <= last_bar - FINAL_BARS)
  both <- d %>% group_by(movement, performer, unit) %>% filter(n_distinct(organ) == 2) %>% ungroup()
  both %>% group_by(movement, performer, organ) %>% summarise(n_notes = n(), sd_log_ioi = sd(y), .groups = "drop") %>%
    mutate(version = version)
}
sd2b <- bind_rows(sd_version(ioi, "MAIN"), sd_version(ioi, "CHECK_no_final_2_bars"),
                  sd_version(prof_ch3 %>% filter(family == "IOI"), "CHECK_chapter3_sample")) %>%
  pivot_wider(names_from = organ, values_from = c(n_notes, sd_log_ioi)) %>%
  filter(!is.na(sd_log_ioi_E), !is.na(sd_log_ioi_Q)) %>%
  mutate(diff = sd_log_ioi_Q - sd_log_ioi_E, ratio = sd_log_ioi_Q / sd_log_ioi_E)
by2b <- sd2b %>% group_by(version, movement) %>%
  summarise(players = n(), median_notes = median(n_notes_E), more_variable_at_Q = sum(diff > 0),
            median_sd_E = median(sd_log_ioi_E), median_sd_Q = median(sd_log_ioi_Q),
            median_ratio_Q_over_E = median(ratio), .groups = "drop")
write_piece_csv(sd2b, output_path("organ_comparison", "summaries", "step2b_note_timing_variation_paired.csv"))
write_piece_csv(by2b, output_path("organ_comparison", "summaries", "step2b_note_timing_variation_by_movement.csv"))

pl2 <- sd2b %>% filter(version == "MAIN") %>%
  group_by(movement) %>%
  mutate(strip = sprintf("%s\nmore variable at Queens': %d of %d", piece_display_label(movement), sum(diff > 0), n())) %>%
  ungroup() %>% mutate(strip = factor(strip, levels = unique(strip[order(match(movement, PIECES))]))) %>%
  pivot_longer(c(sd_log_ioi_E, sd_log_ioi_Q), names_to = "organ", values_to = "sd") %>%
  mutate(organ = factor(recode(organ, sd_log_ioi_E = "Emmanuel", sd_log_ioi_Q = "Queens'"), levels = c("Emmanuel", "Queens'")),
         dir = factor(if_else(diff > 0, "More variable at Queens'", "Less variable at Queens'"),
                      levels = c("Less variable at Queens'", "More variable at Queens'")))
p2 <- ggplot(pl2, aes(organ, sd, group = performer, colour = dir)) +
  geom_line(linewidth = 0.6, alpha = 0.85) + geom_point(size = 1.8) +
  facet_wrap(~ strip, scales = "free_y", nrow = 1) +
  scale_colour_manual(values = c("Less variable at Queens'" = "grey65", "More variable at Queens'" = "#2F86F0"), name = NULL) +
  labs(title = "Note-level timing variation at each organ, per player (MAIN)",
       subtitle = "SD of log relative IOI (Chapter 3's measure), all notes captured at both organs (take 1). Blue = more variable at Queens'.",
       x = NULL, y = "SD of log relative IOI") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title.position = "plot", strip.text = element_text(size = 9))
f2 <- output_path("organ_comparison", "figures", "organ_differences", "step2b_note_timing_variation_MAIN.png")
save_figure(f2, p2, width = 11, height = 4.8, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", f2), p2, width = 11, height = 4.8)

# --- Step 2b diagnostics: is the lower note-level SD at Queens' capture noise? ---
# Notes present at both organs for the player, with the same next same-track
# onset (same score distance) at both.
dg <- ioi_all %>%
  transmute(movement, performer, organ, onset_beat, pitch_score, duration_beat, y = log_note_relative_tempo,
            delta = round(score_gap_beat + duration_beat, 4),
            dev_ms = 1000 * note_ioi_sec * (1 - exp(log_note_relative_tempo))) %>%   # actual - in-time IOI
  filter(is.finite(delta), delta > 0) %>%
  group_by(movement, performer, organ, onset_beat, pitch_score, duration_beat) %>% slice(1) %>% ungroup() %>%
  group_by(movement, performer, onset_beat, pitch_score, duration_beat) %>%
  filter(n_distinct(organ) == 2, n_distinct(delta) == 1) %>% ungroup() %>%
  mutate(next_onset_distance = case_when(delta <= 0.25 ~ "1 semiquaver or less", delta <= 0.5 ~ "2 quaver",
                                         delta <= 1 ~ "3 crotchet", TRUE ~ "4 longer"))
# (a) Extra spread at Emmanuel, in ms, by distance to the next onset. Fixed
# timing noise (capture or motor) predicts a constant extra ms; expressive
# variation predicts extra ms that grows with the IOI.
d_a <- dg %>% group_by(movement, next_onset_distance, performer, organ) %>%
  summarise(n = n(), sd_ms = sd(dev_ms), sd_log = sd(y), .groups = "drop") %>% filter(n >= 30) %>%
  pivot_wider(names_from = organ, values_from = c(n, sd_ms, sd_log)) %>% filter(!is.na(sd_ms_E), !is.na(sd_ms_Q)) %>%
  group_by(movement, next_onset_distance) %>%
  summarise(players = n(), median_notes = median(n_E), median_sd_ms_E = median(sd_ms_E), median_sd_ms_Q = median(sd_ms_Q),
            median_extra_ms_at_E = median(sign(sd_ms_E^2 - sd_ms_Q^2) * sqrt(abs(sd_ms_E^2 - sd_ms_Q^2))),
            more_variable_at_Q_log = sum(sd_log_Q > sd_log_E), .groups = "drop") %>% mutate(check = "a_extra_ms_by_next_onset_distance")
# (b) Lag-1 correlation between an onset's IOI deviation and the next onset's.
# Independent onset noise makes this negative (a late onset lengthens one IOI
# and shortens the next).
on <- dg %>% group_by(movement, performer, organ, onset_beat) %>% summarise(y = mean(y), delta = min(delta), .groups = "drop")
d_b <- on %>% mutate(next_beat = round(onset_beat + delta, 4)) %>%
  inner_join(on %>% transmute(movement, performer, organ, next_beat = round(onset_beat, 4), y_next = y),
             by = c("movement", "performer", "organ", "next_beat")) %>%
  group_by(movement, performer, organ) %>% summarise(n = n(), lag1 = cor(y, y_next), .groups = "drop") %>%
  pivot_wider(names_from = organ, values_from = c(n, lag1)) %>% filter(!is.na(lag1_E), !is.na(lag1_Q)) %>%
  group_by(movement) %>% summarise(players = n(), median_lag1_E = median(lag1_E), median_lag1_Q = median(lag1_Q),
                                   more_negative_at_E = sum(lag1_E < lag1_Q), .groups = "drop") %>% mutate(check = "b_lag1_correlation")
# (c) Articulation spread, same players and notes: is Emmanuel noisier there too?
d_c <- prof %>% filter(family == "Articulation") %>% group_by(movement, performer, unit) %>% filter(n_distinct(organ) == 2) %>%
  group_by(movement, performer, organ) %>% summarise(sd_art = sd(y), .groups = "drop") %>%
  pivot_wider(names_from = organ, values_from = sd_art) %>% filter(!is.na(E), !is.na(Q)) %>%
  group_by(movement) %>% summarise(players = n(), median_sd_art_E = median(E), median_sd_art_Q = median(Q),
                                   more_variable_at_Q = sum(Q > E), .groups = "drop") %>% mutate(check = "c_articulation_sd")
write_piece_csv(bind_rows(d_a, d_b, d_c), output_path("organ_comparison", "summaries", "step2b_diagnostics.csv"))

options(width = 220)
print(d_a %>% mutate(across(where(is.numeric), ~ round(.x, 2))), n = Inf, width = Inf)
print(d_b %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
print(d_c %>% mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf)
print(by_mov %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
if (!is.null(chk)) print(chk)
print(by2b %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
