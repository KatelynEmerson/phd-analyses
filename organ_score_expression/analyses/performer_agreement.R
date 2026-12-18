# Performer consistency on v1 outcomes, by technique × piece (and × organ).
#
# Question: how alike are players' *profiles* (the shape of articulation / IOI /
# asynchrony across the score), not how alike their overall level is.
# Each recording is z-scored within performer × piece [× organ].
#
# Lead numbers:
#   pairwise_r  — typical player-to-player Pearson r (Jones & Friberg also report this)
#   icc_shared  — lmer y_z ~ (1 | score_unit); share of leftover variance that is
#                 the consensus contour
# Companion:
#   cronbach_alpha — reliability of the *mean* profile (Jones's 0.88). High whenever
#                    n performers is large, even if pairwise_r is modest.
#
# Piece rows: average Emmanuel and Queens' within performer, then z-score.
# Organ rows: each building separately (no averaging).
# Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lme4)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

if (!requireNamespace("psych", quietly = TRUE)) {
  stop("Install psych for Cronbach's alpha.")
}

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

mean_pairwise_r <- function(mat) {
  if (ncol(mat) < 2L) {
    return(NA_real_)
  }
  cormat <- stats::cor(mat, use = "pairwise.complete.obs")
  mean(cormat[lower.tri(cormat)], na.rm = TRUE)
}

cronbach_alpha <- function(mat) {
  if (ncol(mat) < 2L || nrow(mat) < 2L) {
    return(NA_real_)
  }
  al <- try(
    suppressWarnings(
      psych::alpha(as.data.frame(mat), check.keys = FALSE)
    ),
    silent = TRUE
  )
  if (inherits(al, "try-error")) {
    return(NA_real_)
  }
  unname(al$total$raw_alpha)
}

icc_shared <- function(d) {
  d <- d %>% filter(is.finite(y_z), !is.na(unit), !is.na(performer))
  n_u <- n_distinct(d$unit)
  n_p <- n_distinct(d$performer)
  if (n_u < 5L || n_p < 2L) {
    return(NA_real_)
  }
  fit <- try(
    lmer(y_z ~ 1 + (1 | unit), data = d, REML = TRUE),
    silent = TRUE
  )
  if (inherits(fit, "try-error")) {
    return(NA_real_)
  }
  vc <- as.data.frame(VarCorr(fit))
  var_u <- vc$vcov[vc$grp == "unit"][1]
  var_e <- sigma(fit)^2
  as.numeric(var_u / (var_u + var_e))
}

wide_metrics <- function(d, keys) {
  wide <- d %>%
    tidyr::pivot_wider(
      id_cols = all_of(keys),
      names_from = performer,
      values_from = y_z
    )
  ycols <- setdiff(names(wide), keys)
  keep <- vapply(wide[ycols], function(x) {
    s <- stats::sd(x, na.rm = TRUE)
    sum(is.finite(x)) >= 20L && is.finite(s) && s > 1e-8
  }, logical(1))
  mat <- as.data.frame(wide[ycols[keep]])
  n_units <- sum(rowSums(is.finite(as.matrix(mat))) >= 2L)
  list(
    n_score_units = n_units,
    n_performers = ncol(mat),
    pairwise_r = mean_pairwise_r(mat),
    cronbach_alpha = cronbach_alpha(mat)
  )
}

add_unit <- function(d, keys) {
  d %>%
    mutate(unit = apply(across(all_of(keys)), 1, paste, collapse = "|"))
}

summarise_slice <- function(d, keys, family, piece, organ) {
  d <- d %>%
    group_by(across(all_of(c("performer", keys)))) %>%
    summarise(y_z = mean(y_z), .groups = "drop") %>%
    add_unit(keys)
  wm <- wide_metrics(d, keys)
  tibble(
    family = family,
    piece = piece,
    organ = organ,
    n_score_units = wm$n_score_units,
    n_performers = wm$n_performers,
    pairwise_r = wm$pairwise_r,
    icc_shared = icc_shared(d),
    cronbach_alpha = wm$cronbach_alpha
  )
}

z_then <- function(d, dv, groups) {
  d %>%
    group_by(across(all_of(groups))) %>%
    mutate(y_z = scale_vec(.data[[dv]])) %>%
    ungroup() %>%
    filter(is.finite(y_z))
}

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

message("Reading interpretation note features (agreement)…")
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

avg_organs <- function(d, keys, dv) {
  d %>%
    group_by(across(all_of(c("movement", "performer", keys)))) %>%
    summarise("{dv}" := mean(.data[[dv]]), .groups = "drop")
}

families <- list(
  list(name = "IOI", data = ioi_raw, dv = "log_note_relative_tempo", keys = NOTE_KEYS),
  list(name = "Articulation", data = art_raw, dv = "gap_pct_of_ioi", keys = NOTE_KEYS),
  list(name = "Onset asynchrony", data = onset_raw, dv = "spread_pct_crotchet", keys = ONSET_KEYS),
  list(name = "Offset asynchrony", data = offset_raw, dv = "spread_pct_crotchet", keys = OFFSET_KEYS)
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

prep_piece_player_mean <- function(d, keys, dv, pc) {
  avg_organs(filter(d, movement == pc), keys, dv) %>%
    z_then(dv, "performer") %>%
    mutate(movement = pc)
}

rows_table2 <- list()
rows_organ <- list()
for (fam in families) {
  by_piece <- lapply(PIECES, function(pc) {
    prep_piece_player_mean(fam$data, fam$keys, fam$dv, pc)
  })
  names(by_piece) <- PIECES
  for (g in GROUP_ORDER) {
    pcs <- group_pieces[[g]]
    stacked <- bind_rows(by_piece[pcs])
    keys_g <- if (length(pcs) > 1L) c("movement", fam$keys) else fam$keys
    rows_table2[[length(rows_table2) + 1L]] <- summarise_slice(
      stacked, keys_g, fam$name, g, "both"
    )
  }
  for (pc in PIECES) {
    d_pc <- filter(fam$data, movement == pc)
    for (og in c("E", "Q")) {
      d_og <- filter(d_pc, organ == og) %>%
        z_then(fam$dv, "performer")
      rows_organ[[length(rows_organ) + 1L]] <- summarise_slice(
        d_og, fam$keys, fam$name, pc, og
      )
    }
  }
}

table2 <- bind_rows(rows_table2) %>%
  mutate(
    family = factor(
      family,
      levels = modelled_technique_levels
    ),
    slice = factor(piece, levels = GROUP_ORDER)
  ) %>%
  arrange(family, slice)

organ_tab <- bind_rows(rows_organ) %>%
  mutate(
    family = factor(
      family,
      levels = modelled_technique_levels
    ),
    piece = factor(piece, levels = PIECES),
    organ_lab = recode(as.character(organ), E = "Emmanuel", Q = "Queens'")
  ) %>%
  arrange(family, piece, organ)

write_csv(table2, output_model("analyses", "performer_agreement_table2.csv"))
write_csv(organ_tab, output_model("analyses", "performer_agreement_by_organ.csv"))

fmt_r <- function(x) ifelse(is.na(x), "—", sub("^0", "", sprintf("%.3f", x)))
compact <- table2 %>%
  filter(slice %in% c("All", PIECES)) %>%
  select(family, slice, n_score_units, pairwise_r, cronbach_alpha) %>%
  pivot_wider(
    names_from = slice,
    values_from = c(n_score_units, pairwise_r, cronbach_alpha)
  ) %>%
  mutate(
    family = factor(family, levels = modelled_technique_levels)
  ) %>%
  arrange(family)
compact_tsv <- compact %>%
  transmute(
    Technique = as.character(family),
    `n (All)` = as.character(n_score_units_All),
    `Pairwise r (All)` = fmt_r(pairwise_r_All),
    `Cronbach’s α (All)` = fmt_r(cronbach_alpha_All),
    `542a r` = fmt_r(pairwise_r_542a),
    `542b r` = fmt_r(pairwise_r_542b),
    `MI r` = fmt_r(pairwise_r_MI),
    `MIV r` = fmt_r(pairwise_r_MIV)
  )
write_tsv(compact_tsv, output_summary("analyses", "performer_agreement_compact.tsv"))
write_csv(compact, output_model("analyses", "performer_agreement_compact.csv"))

fmt <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x))
fmt3 <- function(x) ifelse(is.na(x), "—", sprintf("%.3f", x))

agreement_table_title <- c(
  IOI = "Performer agreement on IOI profiles",
  Articulation = "Performer agreement on articulation profiles",
  `Onset asynchrony` = "Performer agreement on onset-asynchrony profiles",
  `Offset asynchrony` = "Performer agreement on offset-asynchrony profiles"
)

md <- c(
  "# Performer agreement (Jones & Friberg Table 2 analogue)",
  "",
  "Jones and Friberg (2023, Table 2) reported, for piano dynamics: number of notes, Cronbach’s α (reliability of the **mean** profile), and mean pairwise correlation (typical pair of pianists). Their all-melody row was α = 0.880, pairwise *r* = 0.291, *n* = 1701.",
  "",
  "These agreement numbers do not depend on the v1 predictor set. One column per performer (Emmanuel and Queens’ averaged when both exist). Each player is z-scored **within piece** before stacking, so overall level is not agreement. α will look high with ~30 players; pairwise *r* is the Jones number that means “how much do players agree.”",
  "",
  "**Performer agreement across techniques (corpus and by piece)**",
  "",
  "| Technique | n (total) | Pairwise r (All) | Cronbach’s α (All) | 542a r | 542b r | MI r | MIV r |",
  "|---|---:|---:|---:|---:|---:|---:|---:|"
)
for (i in seq_len(nrow(compact_tsv))) {
  md <- c(md, sprintf(
    "| %s | %s | %s | %s | %s | %s | %s | %s |",
    compact_tsv$Technique[i],
    compact_tsv$`n (All)`[i],
    compact_tsv$`Pairwise r (All)`[i],
    compact_tsv$`Cronbach’s α (All)`[i],
    compact_tsv$`542a r`[i],
    compact_tsv$`542b r`[i],
    compact_tsv$`MI r`[i],
    compact_tsv$`MIV r`[i]
  ))
}
md <- c(md, "")

for (fam_name in levels(table2$family)) {
  sub <- table2 %>% filter(family == fam_name)
  md <- c(
    md,
    paste0("**", unname(agreement_table_title[fam_name]), "**"),
    "",
    "| Repertoire | Units | α | Pairwise r |",
    "|---|---:|---:|---:|"
  )
  for (i in seq_len(nrow(sub))) {
    md <- c(md, sprintf(
      "| %s | %d | %s | %s |",
      as.character(sub$slice[i]),
      sub$n_score_units[i],
      fmt3(sub$cronbach_alpha[i]),
      fmt3(sub$pairwise_r[i])
    ))
  }
  md <- c(md, "")
}

md <- c(
  md,
  "## By organ (extra)",
  "",
  "Not in Jones (one piano). Pairwise *r* and shared ICC if you want building-specific consistency.",
  "",
  "| Family | Piece | Organ | n units | n players | Pairwise *r* | ICC shared | Cronbach’s α |",
  "|---|---|---|---:|---:|---:|---:|---:|"
)
for (i in seq_len(nrow(organ_tab))) {
  md <- c(md, sprintf(
    "| %s | %s | %s | %d | %d | %s | %s | %s |",
    organ_tab$family[i], organ_tab$piece[i], organ_tab$organ_lab[i],
    organ_tab$n_score_units[i], organ_tab$n_performers[i],
    fmt(organ_tab$pairwise_r[i]), fmt(organ_tab$icc_shared[i]),
    fmt(organ_tab$cronbach_alpha[i])
  ))
}

md_path <- output_summary("analyses", "performer_agreement.md")
writeLines(md, md_path)
message(md_path)
print(table2 %>% select(family, slice, n_score_units, n_performers, cronbach_alpha, pairwise_r), n = Inf)

