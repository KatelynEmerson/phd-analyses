# Appendix Table B13. Asynchrony refits against the frozen piece models.
#
# Three refits of the four piece models (Fantasia, Fugue, MI, MIV):
#   offset, drop a chord whose SD of pitch times is > 1 s and > 5 times the
#     median SD of the other players at that written offset (53 chords);
#   offset, the same rule at 2 s (14 chords);
#   onset, keep every chord and scale its range so the SD is at most 200 ms.
# The model outcome is that range, as a percentage of the performance-median
# crotchet. Scaling the range by min(1, 0.2 / SD) caps the SD at 200 ms.
# A player who recorded both organs contributes the median of those two SDs.
# The other-player median is then the median across the remaining players.
#
# The table keeps every piece-level term that changes sign or significance
# (clustered p < .05) in any of the three refits, plus Chord size in every
# piece. The Fugue Phrase-start row is the display copy of Cadential
# resolution and is not repeated.
#
# Run from the organ_score_expression project root:
#   Rscript analyses/asynchrony_refit_b13.R
#
# Writes:
#   output/analyses/summaries/table_b13_asynchrony_refits.tsv

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c(
  "performer", "player", "performers", "dropped_performer",
  "leave_one_out_most_influential", "largest_departure", "largest_mismatch",
  "strongest_negative", "strongest_positive", "source_name"
)
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) {
    return(d)
  }
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) {
      d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
    }
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})
source("setup/_interpretation_note_features.R")
source("analyses/_score_feature_v1_helpers.R")

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "offset_beat",
  "pitch_score", "onset_sec", "offset_sec", "duration_beat", "score_gap_beat",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type", "release_observed"
)

PIECE_LAB <- c("542a" = "Fantasia (542a)", "542b" = "Fugue (542b)", "MI" = "MI", "MIV" = "MIV")

raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

pitch_times <- function(df, time_col, beat_col, observed_release_only) {
  notes <- df
  if (observed_release_only) notes <- notes %>% filter(release_observed %in% TRUE)
  notes %>%
    filter(is.finite(.data[[time_col]]), is.finite(pitch_score)) %>%
    group_by(performance, beat = .data[[beat_col]], pitch_score) %>%
    summarise(event_time = mean(.data[[time_col]]), .groups = "drop")
}

sd_by_chord <- function(times) {
  times %>%
    group_by(performance, beat) %>%
    filter(n() >= 2) %>%
    summarise(sd_sec = stats::sd(event_time), .groups = "drop")
}

v1_events <- function(df, spread_col, n_col, beat_col, beat_on_col, beat_f_col) {
  members <- df %>%
    filter(is.finite(.data[[spread_col]])) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_col]]),
      spread_pct_crotchet = 100 * .data[[spread_col]] / performance_sec_per_beat
    )
  recoded <- recode_v1_predictors(members, beat_on_col, beat_f_col)
  recoded$n_pitches <- members$n_pitches
  recoded$spread_pct_crotchet <- members$spread_pct_crotchet
  recoded %>%
    highest_pitch_per_event(beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
}

other_median <- function(d) {
  per_player <- d %>%
    group_by(movement, beat, performer) %>%
    summarise(sd_player = median(sd_sec), .groups = "drop") %>%
    group_by(movement, beat) %>%
    mutate(
      med_other = vapply(seq_len(n()), function(i) {
        others <- sd_player[-i]
        if (!length(others)) NA_real_ else stats::median(others)
      }, numeric(1))
    ) %>%
    ungroup()
  d %>%
    left_join(
      per_player %>% select(movement, beat, performer, med_other),
      by = c("movement", "beat", "performer")
    )
}

onset <- v1_events(
  raw, "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
  "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
) %>%
  mutate(beat = onset_beat) %>%
  inner_join(sd_by_chord(pitch_times(raw, "onset_sec", "onset_beat", FALSE)),
             by = c("performance", "beat")) %>%
  other_median()

offset <- v1_events(
  raw, "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
  "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
) %>%
  mutate(beat = offset_beat) %>%
  inner_join(sd_by_chord(pitch_times(raw, "offset_sec", "offset_beat", TRUE)),
             by = c("performance", "beat")) %>%
  other_median()

stopifnot(nrow(onset) == 111440L, nrow(offset) == 110500L)

flag_at <- function(d, sd_cut) {
  is.finite(d$sd_sec) & is.finite(d$med_other) &
    d$sd_sec > sd_cut & d$sd_sec > 5 * d$med_other
}

offset$flag_1000 <- flag_at(offset, 1)
offset$flag_2000 <- flag_at(offset, 2)
stopifnot(sum(offset$flag_1000) == 53L, sum(offset$flag_2000) == 14L)
stopifnot(all(offset$flag_2000 <= offset$flag_1000))

flag_counts <- bind_rows(
  offset %>% filter(flag_1000) %>% mutate(rule = "1000 ms"),
  offset %>% filter(flag_2000) %>% mutate(rule = "2000 ms")
) %>%
  count(rule, movement = as.character(movement), organ = as.character(organ), name = "n_chords")
message("Flagged chords")
print(flag_counts, n = 20)

refit_piece <- function(fit_rows) {
  map_dfr(PIECES, function(pc) {
    d <- fit_rows %>% filter(as.character(movement) == pc)
    ft <- suppressMessages(fit_v1(
      d, pc, "spread_pct_crotchet",
      include_movement = FALSE, chord_grain = TRUE, cluster = TRUE
    ))
    drop_v1_joint_copies(ft$tidy) %>%
      transmute(
        slice = as.character(slice),
        term,
        estimate = estimate,
        p = p.value,
        n = ft$n,
        adj_r2 = ft$glance$adj.r.squared
      )
  })
}

load_frozen <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    filter(slice %in% PIECES) %>%
    drop_v1_joint_copies() %>%
    transmute(
      slice = as.character(slice),
      term,
      estimate = estimate,
      p = p.value
    )
}

changed_keys <- function(old, new) {
  full_join(
    old %>% rename(b0 = estimate, p0 = p),
    new %>% select(slice, term, b1 = estimate, p1 = p),
    by = c("slice", "term")
  ) %>%
    mutate(
      sig0 = !is.na(p0) & p0 < 0.05,
      sig1 = !is.na(p1) & p1 < 0.05,
      sign_change = !is.na(b0) & !is.na(b1) & ((b0 > 0 & b1 < 0) | (b0 < 0 & b1 > 0)),
      sig_change = sig0 != sig1
    ) %>%
    filter(sign_change | sig_change) %>%
    distinct(slice, term)
}

message("refitting")
fit_1000 <- refit_piece(offset %>% filter(!flag_1000))
fit_2000 <- refit_piece(offset %>% filter(!flag_2000))
onset_cap <- onset %>%
  mutate(
    scale_sd = pmin(1, 0.2 / sd_sec),
    scale_sd = if_else(is.finite(scale_sd), scale_sd, 1),
    spread_pct_crotchet = spread_pct_crotchet * scale_sd
  )
stopifnot(all(onset$sd_sec * onset_cap$scale_sd <= 0.2 + 1e-8))
fit_cap <- refit_piece(onset_cap)

frozen_off <- load_frozen("output/analyses/models/score_feature/offset_asynchrony_v1_coefs.csv")
frozen_on <- load_frozen("output/analyses/models/score_feature/onset_asynchrony_v1_coefs.csv")
frozen_off_glance <- read_csv(
  "output/analyses/models/score_feature/offset_asynchrony_v1_glance.csv",
  show_col_types = FALSE
) %>%
  filter(slice %in% PIECES) %>%
  transmute(slice = as.character(slice), n = n, adj_r2 = adj.r.squared)
frozen_on_glance <- read_csv(
  "output/analyses/models/score_feature/onset_asynchrony_v1_glance.csv",
  show_col_types = FALSE
) %>%
  filter(slice %in% PIECES) %>%
  transmute(slice = as.character(slice), n = n, adj_r2 = adj.r.squared)

keys_1000 <- changed_keys(frozen_off, fit_1000)
keys_2000 <- changed_keys(frozen_off, fit_2000)
keys_cap <- changed_keys(frozen_on, fit_cap)
message("53-chord refit: ", nrow(keys_1000), " terms change sign or significance, of which ",
        nrow(changed_keys(frozen_off, fit_1000) %>%
               inner_join(
                 full_join(
                   frozen_off %>% rename(b0 = estimate, p0 = p),
                   fit_1000 %>% select(slice, term, p1 = p),
                   by = c("slice", "term")
                 ) %>% filter(!is.na(p0), !is.na(p1), (p0 < 0.05) != (p1 < 0.05)),
                 by = c("slice", "term")
               )),
        " change significance")

sig_1000 <- full_join(
  frozen_off %>% rename(b0 = estimate, p0 = p),
  fit_1000 %>% select(slice, term, b1 = estimate, p1 = p),
  by = c("slice", "term")
) %>%
  filter(!is.na(p0), !is.na(p1), (p0 < 0.05) != (p1 < 0.05))
message("Significance changes under the 53-chord refit: ", nrow(sig_1000))
print(sig_1000 %>% transmute(slice, term, b0 = round(b0, 3), p0 = signif(p0, 3),
                             b1 = round(b1, 3), p1 = signif(p1, 3)), n = 20)

keep <- bind_rows(keys_1000, keys_2000, keys_cap) %>%
  distinct(slice, term) %>%
  bind_rows(tibble(slice = PIECES, term = "n_pitches_z")) %>%
  distinct(slice, term)

term_order <- c("(Intercept)", names(coef_term_labels_v1))
label_of <- function(term) {
  ifelse(term == "(Intercept)", "Intercept",
         ifelse(term == "n_pitches_z", "Chord size", unname(coef_term_labels_v1[term])))
}

fmt_beta <- function(b, p) {
  ifelse(is.na(b), "", sprintf("%+.3f%s", b, case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )))
}
fmt_p <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.001, "<.001", sub("^0", "", sprintf("%.3f", p))))
}
fmt_n <- function(n) ifelse(is.na(n), "", format(n, big.mark = ",", trim = TRUE))
fmt_r <- function(r) ifelse(is.na(r), "", sub("^0", "", sprintf("%.3f", r)))

cell <- function(fit, slice, term, what) {
  row <- fit %>% filter(.data$slice == .env$slice, .data$term == .env$term)
  if (!nrow(row)) return("")
  if (what == "beta") fmt_beta(row$estimate[[1]], row$p[[1]]) else fmt_p(row$p[[1]])
}
frozen_cell <- function(fit, slice, term, what) cell(fit, slice, term, what)

rows <- list()
for (pc in PIECES) {
  rows[[length(rows) + 1L]] <- tibble(
    piece = unname(PIECE_LAB[pc]), predictor = "",
    offset_frozen_b = "", offset_frozen_p = "",
    offset_1000_b = "", offset_1000_p = "",
    offset_2000_b = "", offset_2000_p = "",
    onset_frozen_b = "", onset_frozen_p = "",
    onset_capped_b = "", onset_capped_p = ""
  )
  terms <- keep %>%
    filter(slice == pc) %>%
    mutate(ord = match(term, term_order)) %>%
    arrange(ord)
  for (i in seq_len(nrow(terms))) {
    tm <- terms$term[[i]]
    rows[[length(rows) + 1L]] <- tibble(
      piece = unname(PIECE_LAB[pc]),
      predictor = label_of(tm),
      offset_frozen_b = frozen_cell(frozen_off, pc, tm, "beta"),
      offset_frozen_p = frozen_cell(frozen_off, pc, tm, "p"),
      offset_1000_b = cell(fit_1000, pc, tm, "beta"),
      offset_1000_p = cell(fit_1000, pc, tm, "p"),
      offset_2000_b = cell(fit_2000, pc, tm, "beta"),
      offset_2000_p = cell(fit_2000, pc, tm, "p"),
      onset_frozen_b = frozen_cell(frozen_on, pc, tm, "beta"),
      onset_frozen_p = frozen_cell(frozen_on, pc, tm, "p"),
      onset_capped_b = cell(fit_cap, pc, tm, "beta"),
      onset_capped_p = cell(fit_cap, pc, tm, "p")
    )
  }
  off_n <- frozen_off_glance %>% filter(slice == pc)
  on_n <- frozen_on_glance %>% filter(slice == pc)
  n1000 <- fit_1000 %>% filter(slice == pc) %>% slice(1)
  n2000 <- fit_2000 %>% filter(slice == pc) %>% slice(1)
  ncap <- fit_cap %>% filter(slice == pc) %>% slice(1)
  rows[[length(rows) + 1L]] <- tibble(
    piece = unname(PIECE_LAB[pc]), predictor = "n",
    offset_frozen_b = fmt_n(off_n$n), offset_frozen_p = "",
    offset_1000_b = fmt_n(n1000$n), offset_1000_p = "",
    offset_2000_b = fmt_n(n2000$n), offset_2000_p = "",
    onset_frozen_b = fmt_n(on_n$n), onset_frozen_p = "",
    onset_capped_b = fmt_n(ncap$n), onset_capped_p = ""
  )
  rows[[length(rows) + 1L]] <- tibble(
    piece = unname(PIECE_LAB[pc]), predictor = "Adjusted R2",
    offset_frozen_b = fmt_r(off_n$adj_r2), offset_frozen_p = "",
    offset_1000_b = fmt_r(n1000$adj_r2), offset_1000_p = "",
    offset_2000_b = fmt_r(n2000$adj_r2), offset_2000_p = "",
    onset_frozen_b = fmt_r(on_n$adj_r2), onset_frozen_p = "",
    onset_capped_b = fmt_r(ncap$adj_r2), onset_capped_p = ""
  )
}

table_b13 <- bind_rows(rows)
out <- "output/analyses/summaries/table_b13_asynchrony_refits.tsv"
readr::write_tsv(table_b13, out)
message("wrote ", out)

spotlight <- function(slice, term) {
  bind_rows(
    tibble(refit = "frozen", fit = list(frozen_off)),
    tibble(refit = "1000", fit = list(fit_1000)),
    tibble(refit = "2000", fit = list(fit_2000))
  ) %>%
    rowwise() %>%
    mutate(
      row = list(fit %>% filter(slice == .env$slice, term == .env$term))
    ) %>%
    ungroup() %>%
    transmute(
      refit,
      beta = map_dbl(row, "estimate"),
      p = map_dbl(row, "p")
    )
}
message("Fantasia offset On beat 1")
print(spotlight("542a", "is_on_beat"))
message("Fugue offset Ascending-next")
print(spotlight("542b", "ascending_next_z"))
