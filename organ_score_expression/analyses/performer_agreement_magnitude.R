suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

GAP_OUTLIER_CUT <- 80
IOI_OUTLIER_CUT <- 0.8

NOTE_FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat",
  "gap_pct_of_ioi", "log_note_relative_tempo",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

ASYNC_FEATURE_COLS <- c(
  NOTE_FEATURE_COLS,
  "offset_beat", "offset_is_on_beat", "offset_metrical_beat",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat"
)

note_sample <- function(df, dv, abut = FALSE, abs_cut = NULL) {
  out <- recode_v1_predictors(df) %>%
    filter(is.finite(.data[[dv]]), !is.na(performer))
  if (abut) {
    out <- filter_interpretation_abutted_articulation(out)
  }
  out <- out %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
  if (!is.null(abs_cut)) {
    out <- filter(out, abs(.data[[dv]]) <= abs_cut)
  }
  out
}

async_sample <- function(df, spread_sec_col, n_pitches_col, beat_col, beat_on_col, beat_f_col) {
  members <- df %>%
    filter(is.finite(.data[[spread_sec_col]]), !is.na(performer)) %>%
    mutate(
      n_pitches = as.numeric(.data[[n_pitches_col]]),
      spread_pct_crotchet = 100 * .data[[spread_sec_col]] / performance_sec_per_beat
    )
  recoded_beat <- recode_v1_predictors(members, beat_on_col, beat_f_col)
  recoded_beat$n_pitches <- members$n_pitches
  recoded_beat$spread_pct_crotchet <- members$spread_pct_crotchet
  highest_pitch_per_event(recoded_beat, beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
}

avg_organs <- function(d, keys, dv) {
  d %>%
    group_by(across(all_of(c("movement", "performer", keys)))) %>%
    summarise("{dv}" := mean(.data[[dv]]), .groups = "drop")
}

pairwise_abs <- function(mat) {
  if (ncol(mat) < 2L) {
    return(tibble(pair = NA_character_, mad = NA_real_, n_shared = NA_integer_))
  }
  comb <- utils::combn(seq_len(ncol(mat)), 2, simplify = FALSE)
  out <- lapply(comb, function(idx) {
    x <- mat[, idx[1]]
    y <- mat[, idx[2]]
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 2L) {
      return(NULL)
    }
    tibble(
      pair = paste0(colnames(mat)[idx[1]], "_", colnames(mat)[idx[2]]),
      mad = mean(abs(x[ok] - y[ok])),
      n_shared = sum(ok)
    )
  })
  bind_rows(out)
}

wide_magnitude <- function(d, keys, dv) {
  wide <- d %>%
    tidyr::pivot_wider(
      id_cols = all_of(keys),
      names_from = performer,
      values_from = all_of(dv)
    )
  ycols <- setdiff(names(wide), keys)
  keep <- vapply(wide[ycols], function(x) {
    sum(is.finite(x)) >= 20L && stats::sd(x, na.rm = TRUE) > 1e-8
  }, logical(1))
  mat <- as.matrix(wide[ycols[keep]])
  storage.mode(mat) <- "double"
  per_pair <- pairwise_abs(mat)
  n_units_ge2 <- if (ncol(mat) == 0L) 0L else sum(rowSums(is.finite(mat)) >= 2L)
  tibble(
    n_score_units = n_units_ge2,
    n_performers = ncol(mat),
    n_pairs = nrow(per_pair),
    typical_pair_mad = mean(per_pair$mad, na.rm = TRUE),
    median_pair_mad = stats::median(per_pair$mad, na.rm = TRUE),
    mean_pair_shared_units = mean(per_pair$n_shared, na.rm = TRUE)
  )
}

summarise_slice <- function(d, keys, family, piece, dv, unit_label) {
  d <- d %>%
    group_by(across(all_of(c("performer", keys)))) %>%
    summarise("{dv}" := mean(.data[[dv]]), .groups = "drop")
  wm <- wide_magnitude(d, keys, dv)
  wm %>%
    mutate(
      family = family,
      piece = piece,
      unit = unit_label
    ) %>%
    select(family, piece, unit, everything())
}

message("Reading interpretation note features (agreement magnitude)…")
raw_notes <- read_interpretation_note_features(columns = NOTE_FEATURE_COLS) %>%
  filter(movement %in% PIECES)
raw_async <- read_interpretation_note_features(columns = ASYNC_FEATURE_COLS) %>%
  filter(movement %in% PIECES)

art_raw <- note_sample(raw_notes, "gap_pct_of_ioi", abut = TRUE, abs_cut = GAP_OUTLIER_CUT)
ioi_raw <- note_sample(raw_notes, "log_note_relative_tempo", abs_cut = IOI_OUTLIER_CUT)
onset_raw <- async_sample(
  raw_async, "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
  "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
)
offset_raw <- async_sample(
  raw_async, "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
  "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
)

NOTE_KEYS <- c("onset_beat", "pitch_score", "duration_beat", "voice_f")
ONSET_KEYS <- c("onset_beat", "voice_f")
OFFSET_KEYS <- c("offset_beat", "voice_f")

families <- list(
  list(name = "IOI", data = ioi_raw, dv = "log_note_relative_tempo", keys = NOTE_KEYS, unit = "log relative IOI"),
  list(name = "Articulation", data = art_raw, dv = "gap_pct_of_ioi", keys = NOTE_KEYS, unit = "percent IOI"),
  list(name = "Onset asynchrony", data = onset_raw, dv = "spread_pct_crotchet", keys = ONSET_KEYS, unit = "percent crotchet"),
  list(name = "Offset asynchrony", data = offset_raw, dv = "spread_pct_crotchet", keys = OFFSET_KEYS, unit = "percent crotchet")
)

GROUP_ORDER <- c("All", "Bach", "Mendelssohn", PIECES)
group_pieces <- list(
  All = PIECES,
  Bach = c("542a", "542b"),
  Mendelssohn = c("MI", "MIV"),
  `542a` = "542a",
  `542b` = "542b",
  MI = "MI",
  MIV = "MIV"
)

rows <- list()
for (fam in families) {
  by_piece <- lapply(PIECES, function(pc) {
    avg_organs(filter(fam$data, movement == pc), fam$keys, fam$dv) %>%
      mutate(movement = pc)
  })
  names(by_piece) <- PIECES
  for (g in GROUP_ORDER) {
    pcs <- group_pieces[[g]]
    stacked <- bind_rows(by_piece[pcs])
    keys_g <- if (length(pcs) > 1L) c("movement", fam$keys) else fam$keys
    rows[[length(rows) + 1L]] <- summarise_slice(
      stacked, keys_g, fam$name, g, fam$dv, fam$unit
    )
  }
}

tab <- bind_rows(rows) %>%
  mutate(
    family = factor(family, levels = modelled_technique_levels),
    slice = factor(piece, levels = GROUP_ORDER)
  ) %>%
  arrange(family, slice)

write_csv(tab, output_model("analyses", "performer_agreement_magnitude.csv"))

fmt <- function(x, digits = 3) ifelse(is.na(x), "—", sprintf(paste0("%.", digits, "f"), x))

compact <- tab %>%
  filter(piece %in% c("All", PIECES)) %>%
  transmute(
    Technique = as.character(family),
    Repertoire = as.character(piece),
    Unit = unit,
    `Typical pair MAD` = fmt(typical_pair_mad, 3),
    `Median pair MAD` = fmt(median_pair_mad, 3),
    `Mean shared units/pair` = fmt(mean_pair_shared_units, 1)
  )

write_tsv(compact, output_summary("analyses", "performer_agreement_magnitude.tsv"))

md <- c(
  "# Magnitude companion to performer agreement",
  "",
  "Typical-pair mean absolute difference (MAD) in native units, using the same event definitions as performer agreement.",
  "",
  "| Technique | Repertoire | Unit | Typical pair MAD | Median pair MAD | Mean shared units/pair |",
  "|---|---|---|---:|---:|---:|"
)
for (i in seq_len(nrow(compact))) {
  md <- c(md, sprintf(
    "| %s | %s | %s | %s | %s | %s |",
    compact$Technique[i], compact$Repertoire[i], compact$Unit[i],
    compact$`Typical pair MAD`[i], compact$`Median pair MAD`[i],
    compact$`Mean shared units/pair`[i]
  ))
}
md <- c(
  md,
  "",
  "Interpretation: pairwise r captures shared shape; MAD captures size differences in native units."
)
writeLines(md, output_summary("analyses", "performer_agreement_magnitude.md"))

print(tab %>% select(family, piece, unit, n_score_units, n_performers, n_pairs, typical_pair_mad, median_pair_mad), n = Inf)
