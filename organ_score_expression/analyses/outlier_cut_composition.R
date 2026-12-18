# What the frozen IOI and articulation cuts remove.
#
# IOI: |log_note_relative_tempo| > 0.8 on the sample behind
# output/analyses/outliers/score_feature/ioi_v1_outlier_cut_by_piece.csv
# (finite log, complete v1 predictors, labelled voice, one iso-run role).
# Longer = log < -0.8. Shorter = log > 0.8.
#
# Articulation: |gap_pct_of_ioi| > 80 on the abutted sample behind
# articulation_v1_outlier_cut_by_piece.csv. Positive = over-legato,
# negative = a gap. The script stops if the rebuilt fitted n leaves
# those frozen files.
#
# A score position is one written note (piece, partid, onset, pitch).
# The share "also beyond the cut" is the proportion of performances of
# that note in this sample, including the row itself. Shared means at
# least 25% or at least 50% of those performances are beyond the cut.
# Isolated is the rest (under 25%).
#
# The next note, for a lengthened IOI, is the note or notes in this
# sample that begin at its next same-track onset (the end of that IOI).
# If several begin together, their log relative IOIs are averaged by
# the median. Performed IOI is note_ioi_sec.
# A phrase end is the last onset of a level-1 phrase on either slot.
# A cadential resolution is the model's PAC/IAC flag.
#
# Run from the organ_score_expression project root:
#   Rscript analyses/outlier_cut_composition.R
#
# Writes:
#   output/analyses/summaries/outlier_cut_composition.csv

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

suppressPackageStartupMessages(library(tidyverse))

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

IOI_CUT <- 0.8
GAP_CUT <- 80

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "partid",
  "onset_beat", "pitch_score", "track", "next_onset_beat", "note_ioi_sec",
  "duration_beat", "score_gap_beat",
  "log_note_relative_tempo", "gap_pct_of_ioi",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_end", "phrase_l1b_is_end",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

model_sample <- function(df, dv, abut) {
  d <- df %>% filter(is.finite(.data[[dv]]))
  if (abut) {
    d <- d %>% filter_interpretation_abutted_articulation()
  }
  d %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
}

expect_fit <- function(family) {
  path <- file.path(
    "output/analyses/outliers/score_feature",
    paste0(family, "_v1_outlier_cut_by_piece.csv")
  )
  read_csv(path, show_col_types = FALSE) %>%
    transmute(movement = as.character(movement), n_fit)
}

mark_positions <- function(d) {
  d %>%
    mutate(
      pos = paste(
        movement, partid,
        round(onset_beat, 5), round(pitch_score, 3),
        sep = "|"
      )
    ) %>%
    group_by(pos) %>%
    mutate(
      n_perf = n_distinct(performance),
      n_beyond_perf = n_distinct(performance[beyond]),
      pct_perf_beyond = n_beyond_perf / n_perf
    ) %>%
    ungroup()
}

attach_next_onset_log <- function(d) {
  at_onset <- d %>%
    group_by(performance, track, onset_key = round(onset_beat, 5)) %>%
    summarise(next_log = median(log_note_relative_tempo), .groups = "drop")
  d %>%
    mutate(next_key = round(next_onset_beat, 5)) %>%
    left_join(at_onset, by = c("performance", "track", "next_key" = "onset_key"))
}

raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)
prepared <- recode_v1_predictors(raw) %>%
  mutate(
    phrase_end = phrase_l1_is_end %in% TRUE | phrase_l1b_is_end %in% TRUE,
    cadence = is_cadence == 1L,
    ioi_ms = note_ioi_sec * 1000
  )

ioi <- model_sample(prepared, "log_note_relative_tempo", FALSE) %>%
  attach_next_onset_log() %>%
  mutate(
    beyond = abs(log_note_relative_tempo) > IOI_CUT,
    direction = case_when(
      log_note_relative_tempo < -IOI_CUT ~ "longer",
      log_note_relative_tempo > IOI_CUT ~ "shorter",
      TRUE ~ "inside"
    )
  ) %>%
  mark_positions()

art <- model_sample(prepared, "gap_pct_of_ioi", TRUE) %>%
  mutate(
    beyond = abs(gap_pct_of_ioi) > GAP_CUT,
    direction = case_when(
      gap_pct_of_ioi > GAP_CUT ~ "overlegato",
      gap_pct_of_ioi < -GAP_CUT ~ "gap",
      TRUE ~ "inside"
    )
  ) %>%
  mark_positions()

ioi_fit <- ioi %>%
  filter(!beyond) %>%
  count(movement = as.character(movement), name = "n_fit")
art_fit <- art %>%
  filter(!beyond) %>%
  count(movement = as.character(movement), name = "n_fit")
stopifnot(all(ioi_fit$n_fit == expect_fit("ioi")$n_fit[match(ioi_fit$movement, expect_fit("ioi")$movement)]))
stopifnot(all(art_fit$n_fit == expect_fit("articulation")$n_fit[match(art_fit$movement, expect_fit("articulation")$movement)]))

piece_rates <- function(d, family) {
  d %>%
    group_by(family = family, piece = as.character(movement)) %>%
    summarise(
      n = n(),
      n_beyond = sum(beyond),
      pct_beyond = 100 * mean(beyond),
      .groups = "drop"
    )
}

direction_organ <- function(d, family) {
  d %>%
    filter(beyond) %>%
    count(
      family = family,
      piece = as.character(movement),
      organ,
      direction,
      name = "n"
    ) %>%
    group_by(family, piece) %>%
    mutate(pct_of_beyond = 100 * n / sum(n)) %>%
    ungroup()
}

organ_base <- function(d, family) {
  d %>%
    group_by(family = family, piece = as.character(movement), organ) %>%
    summarise(n_organ = n(), n_beyond = sum(beyond), .groups = "drop") %>%
    mutate(pct_of_organ = 100 * n_beyond / n_organ)
}

shared_shares <- function(d, family) {
  beyond <- d %>% filter(beyond)
  bind_rows(
    beyond %>% mutate(direction = "beyond"),
    beyond
  ) %>%
    group_by(family = family, piece = as.character(movement), direction) %>%
    summarise(
      n = n(),
      pct_ge_25 = 100 * mean(pct_perf_beyond >= 0.25),
      pct_ge_50 = 100 * mean(pct_perf_beyond >= 0.50),
      pct_isolated = 100 * mean(pct_perf_beyond < 0.25),
      pct_one_performance = 100 * mean(n_beyond_perf == 1),
      .groups = "drop"
    )
}

ioi_ms <- function(d, family, directions) {
  d %>%
    filter(direction %in% directions, is.finite(ioi_ms), ioi_ms > 0) %>%
    group_by(family = family, piece = as.character(movement), direction) %>%
    summarise(
      n = n(),
      median_ioi_ms = median(ioi_ms),
      pct_lt_30ms = 100 * mean(ioi_ms < 30),
      pct_lt_50ms = 100 * mean(ioi_ms < 50),
      .groups = "drop"
    )
}

art_tail <- art %>%
  filter(direction == "overlegato", is.finite(ioi_ms), ioi_ms > 0) %>%
  mutate(
    band = case_when(
      gap_pct_of_ioi > 1000 ~ "gt_1000",
      gap_pct_of_ioi > 200 ~ "200_to_1000",
      TRUE ~ "80_to_200"
    )
  ) %>%
  group_by(piece = as.character(movement), band) %>%
  summarise(
    n = n(),
    median_ioi_ms = median(ioi_ms),
    pct_lt_30ms = 100 * mean(ioi_ms < 30),
    pct_lt_50ms = 100 * mean(ioi_ms < 50),
    .groups = "drop"
  )

next_log <- ioi %>%
  filter(direction == "longer") %>%
  group_by(piece = as.character(movement)) %>%
  summarise(
    n_longer = n(),
    n_with_next = sum(is.finite(next_log)),
    median_next_log = median(next_log, na.rm = TRUE),
    pct_next_gt_0.3 = 100 * mean(next_log > 0.3, na.rm = TRUE),
    .groups = "drop"
  )

context_rates <- function(d, family) {
  tagged <- bind_rows(
    d %>% mutate(group = "sample"),
    d %>% filter(beyond) %>% mutate(group = "beyond"),
    d %>% filter(direction != "inside") %>% mutate(group = direction)
  )
  tagged %>%
    group_by(family = family, piece = as.character(movement), group) %>%
    summarise(
      n = n(),
      pct_phrase_end = 100 * mean(phrase_end),
      pct_cadence = 100 * mean(cadence),
      .groups = "drop"
    )
}

out <- list(
  piece = piece_rates(ioi, "IOI") %>%
    bind_rows(piece_rates(art, "Articulation")),
  direction_organ = direction_organ(ioi, "IOI") %>%
    bind_rows(direction_organ(art, "Articulation")),
  organ_base = organ_base(ioi, "IOI") %>%
    bind_rows(organ_base(art, "Articulation")),
  shared = shared_shares(ioi, "IOI") %>%
    bind_rows(shared_shares(art, "Articulation")),
  ioi_ms = ioi_ms(ioi, "IOI", "shorter") %>%
    bind_rows(ioi_ms(art, "Articulation", c("overlegato", "gap"))),
  next_log = next_log %>% mutate(family = "IOI"),
  art_tail = art_tail %>% mutate(family = "Articulation"),
  context = context_rates(ioi, "IOI")
)

flat <- bind_rows(
  out$piece %>% mutate(table = "piece_pct", .before = 1),
  out$direction_organ %>% mutate(table = "direction_organ", .before = 1),
  out$organ_base %>% mutate(table = "organ_base", .before = 1),
  out$shared %>% mutate(table = "shared_position", .before = 1),
  out$ioi_ms %>% mutate(table = "performed_ioi_ms", .before = 1),
  out$next_log %>% mutate(table = "next_log", .before = 1),
  out$art_tail %>% mutate(table = "articulation_ioi_by_gap_band", .before = 1),
  out$context %>% mutate(table = "phrase_cadence", .before = 1)
)

path <- output_summary("analyses", "outlier_cut_composition.csv")
write_csv(flat, path)
message("Wrote ", path)
for (nm in names(out)) {
  cat("\n== ", nm, " ==\n", sep = "")
  print(as.data.frame(out[[nm]]), row.names = FALSE)
}
