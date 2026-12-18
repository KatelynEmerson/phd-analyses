# Jones & Friberg (2023) analogue: predict the *mean* performance profile
# from v1 score features with OLS and radial SVR.
#
# Jones predicted overall-average piano dynamics (across pianists) with SVR
# from 48 score features (R² = 0.66). Organ has no dynamics; the analogue is
# the mean IOI / articulation / onset-offset spread curve. This is a ceiling
# check, not a replacement for the OLS forests.
#
# y = mean across performances of that score unit (organs collapsed).
# X = v1 score features (no organ, no piece intercept).
# Quote 10-fold CV R²; in-sample OLS is the optimistic companion.
# Group “independent contribution” matches Jones Table 7: SVR 10-fold CV
# R²(full) − R²(without that v1 band). Interval is Ascending-next and
# Descending-next (semitones to the next attack), not their pitch-height family.
# Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

if (!requireNamespace("e1071", quietly = TRUE)) {
  stop("Install e1071 for radial SVR.")
}

GAP_OUTLIER_CUT <- 80
IOI_OUTLIER_CUT <- 0.8
K_FOLD <- 10L
SEED <- 542L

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

mean_profile <- function(d, keys, dv, extra = character()) {
  keep <- intersect(c(predictor_firsts(), extra), names(d))
  d %>%
    group_by(across(all_of(c("movement", keys)))) %>%
    summarise(
      "{dv}" := mean(.data[[dv]]),
      n_performances = n(),
      across(all_of(keep), first),
      .groups = "drop"
    )
}

r2_obs <- function(y, pred) {
  ok <- is.finite(y) & is.finite(pred)
  y <- y[ok]
  pred <- pred[ok]
  sst <- sum((y - mean(y))^2)
  if (!is.finite(sst) || sst < 1e-12) {
    return(NA_real_)
  }
  1 - sum((y - pred)^2) / sst
}

make_xy <- function(avg, dv, chord_grain) {
  mf <- prepare_v1_model_frame(avg, dv, include_movement = FALSE, chord_grain = chord_grain)
  drop_terms <- unique(c(
    "organ",
    "movement",
    one_level_factors(mf, c("voice_f", "iso_run_f", "metrical_beat_f"))
  ))
  form <- v1_formula(
    include_movement = FALSE,
    chord_grain = chord_grain,
    drop_terms = drop_terms
  )
  mm <- model.matrix(form, data = mf)
  x <- mm[, colnames(mm) != "(Intercept)", drop = FALSE]
  list(y = mf$y_z, x = x, n_features = ncol(x), drop_terms = drop_terms)
}

fold_ids <- function(n, k, seed) {
  set.seed(seed)
  sample(rep(seq_len(k), length.out = n))
}

fold_ids_by_bar <- function(movement, beat, k, seed) {
  bar <- paste(movement, floor(as.numeric(beat) / 4))
  bars <- unique(bar)
  fold_ids(length(bars), k, seed)[match(bar, bars)]
}

# model.matrix names the on-beat × beat columns with ":". A formula would
# read that colon as an interaction of two other columns, so rename first.
safe_colnames <- function(x) {
  colnames(x) <- gsub(":", "_x_", colnames(x), fixed = TRUE)
  x
}

ols_insample <- function(y, x) {
  d <- as.data.frame(safe_colnames(x))
  d$y <- y
  fit <- lm(y ~ ., data = d)
  r2_obs(y, as.numeric(fitted(fit)))
}

cv_ols <- function(y, x, folds) {
  d <- as.data.frame(safe_colnames(x))
  d$y <- y
  pred <- rep(NA_real_, length(y))
  for (k in sort(unique(folds))) {
    tes <- folds == k
    fit <- lm(y ~ ., data = d[!tes, , drop = FALSE])
    pred[tes] <- as.numeric(predict(
      fit,
      newdata = d[tes, setdiff(names(d), "y"), drop = FALSE]
    ))
  }
  r2_obs(y, pred)
}

cv_svr <- function(y, x, folds) {
  pred <- rep(NA_real_, length(y))
  d <- as.data.frame(safe_colnames(x))
  d$y <- y
  for (k in sort(unique(folds))) {
    tes <- folds == k
    fit <- e1071::svm(
      y ~ .,
      data = d[tr <- !tes, , drop = FALSE],
      kernel = "radial",
      scale = TRUE
    )
    pred[tes] <- as.numeric(predict(fit, newdata = d[tes, names(d) != "y", drop = FALSE]))
  }
  r2_obs(y, pred)
}

CONTRIB_GROUPS <- c(
  "Metre", "Isochronous run", "Phrase", "Voice", "Interval", "Chord", "Note duration"
)

column_group <- function(cn) {
  cn <- gsub("_x_", ":", cn, fixed = TRUE)
  cn <- ifelse(grepl(":", cn, fixed = TRUE), "is_on_beat", cn)
  g <- unname(coef_term_section[cn])
  ifelse(is.na(g), "Other", g)
}

drop_group_x <- function(x, group) {
  cg <- column_group(colnames(x))
  keep <- cg != group
  if (!any(cg == group) || !any(keep)) {
    return(NULL)
  }
  x[, keep, drop = FALSE]
}

ols_term_unique <- function(y, x) {
  full <- ols_insample(y, x)
  cn <- colnames(x)
  tibble(
    term = cn,
    term_lab = {
      labs <- unname(coef_term_labels_v1[cn])
      dplyr::if_else(is.na(labs), cn, labs)
    },
    section = column_group(cn),
    unique_ols_r2 = vapply(seq_along(cn), function(i) {
      full - ols_insample(y, x[, -i, drop = FALSE])
    }, numeric(1))
  )
}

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

message("Reading interpretation note features (mean-profile SVR)…")
raw_notes <- read_interpretation_note_features(columns = NOTE_FEATURE_COLS) %>%
  filter(movement %in% PIECES)
raw_async <- read_interpretation_note_features(columns = ASYNC_FEATURE_COLS) %>%
  filter(movement %in% PIECES)

families <- list(
  list(
    name = "IOI", dv = "log_note_relative_tempo", chord = FALSE,
    keys = c("onset_beat", "pitch_score", "duration_beat", "voice_f"),
    extra = character(),
    data = note_sample(raw_notes, "log_note_relative_tempo", abs_cut = IOI_OUTLIER_CUT)
  ),
  list(
    name = "Articulation", dv = "gap_pct_of_ioi", chord = FALSE,
    keys = c("onset_beat", "pitch_score", "duration_beat", "voice_f"),
    extra = character(),
    data = note_sample(raw_notes, "gap_pct_of_ioi", abut = TRUE, abs_cut = GAP_OUTLIER_CUT)
  ),
  list(
    name = "Onset asynchrony", dv = "spread_pct_crotchet", chord = TRUE,
    keys = c("onset_beat", "voice_f"),
    extra = "n_pitches",
    data = async_sample(
      raw_async, "onset_asynchrony_spread_sec", "onset_asynchrony_n_pitches",
      "onset_beat", "onset_is_on_beat", "onset_metrical_beat"
    )
  ),
  list(
    name = "Offset asynchrony", dv = "spread_pct_crotchet", chord = TRUE,
    keys = c("offset_beat", "voice_f"),
    extra = "n_pitches",
    data = async_sample(
      raw_async, "offset_asynchrony_spread_sec", "offset_asynchrony_n_pitches",
      "offset_beat", "offset_is_on_beat", "offset_metrical_beat"
    )
  )
)

rows <- list()
contrib_rows <- list()
term_rows <- list()
for (fam in families) {
  avg_all <- mean_profile(fam$data, fam$keys, fam$dv, fam$extra)
  for (g in GROUP_ORDER) {
    pcs <- group_pieces[[g]]
    avg <- filter(avg_all, movement %in% pcs) %>%
      mutate(organ = factor("E", levels = c("E", "Q")))
    if (g == "All") {
      warn_composer_style_pool(paste("Jones SVR", fam$name, "All"))
    }
    xy <- make_xy(avg, fam$dv, fam$chord)
    stopifnot(nrow(avg) == length(xy$y))
    folds <- fold_ids_by_bar(avg$movement, avg[[fam$keys[1]]], K_FOLD, SEED)
    message(fam$name, " / ", g, " n=", length(xy$y), " p=", xy$n_features)
    ols_r2 <- ols_insample(xy$y, xy$x)
    ols_cv_r2 <- cv_ols(xy$y, xy$x, folds)
    svr_cv_r2 <- cv_svr(xy$y, xy$x, folds)
    rows[[length(rows) + 1L]] <- tibble(
      family = fam$name,
      slice = g,
      n = length(xy$y),
      n_features = xy$n_features,
      ols_r2 = ols_r2,
      ols_cv_r2 = ols_cv_r2,
      svr_cv_r2 = svr_cv_r2
    )
    cg <- column_group(colnames(xy$x))
    for (band in CONTRIB_GROUPS) {
      n_drop <- sum(cg == band)
      xw <- drop_group_x(xy$x, band)
      if (is.null(xw)) {
        svr_wo <- NA_real_
        ols_wo <- NA_real_
      } else {
        message("  drop ", band, " (", n_drop, " cols)")
        svr_wo <- cv_svr(xy$y, xw, folds)
        ols_wo <- ols_insample(xy$y, xw)
      }
      contrib_rows[[length(contrib_rows) + 1L]] <- tibble(
        family = fam$name,
        slice = g,
        group = band,
        n_features_in_group = n_drop,
        svr_cv_r2_full = svr_cv_r2,
        svr_cv_r2_without = svr_wo,
        svr_independent_r2 = svr_cv_r2 - svr_wo,
        ols_r2_full = ols_r2,
        ols_independent_r2 = ols_r2 - ols_wo
      )
    }
    if (g == "All") {
      term_rows[[length(term_rows) + 1L]] <- ols_term_unique(xy$y, xy$x) %>%
        mutate(family = fam$name, .before = 1)
    }
  }
}

out <- bind_rows(rows) %>%
  mutate(
    family = factor(
      family,
      levels = modelled_technique_levels
    ),
    slice = factor(slice, levels = GROUP_ORDER)
  ) %>%
  arrange(family, slice)

contrib <- bind_rows(contrib_rows) %>%
  mutate(
    family = factor(family, levels = modelled_technique_levels),
    slice = factor(slice, levels = GROUP_ORDER),
    group = factor(group, levels = CONTRIB_GROUPS)
  ) %>%
  arrange(family, slice, group)

terms <- bind_rows(term_rows) %>%
  mutate(family = factor(family, levels = modelled_technique_levels)) %>%
  arrange(family, desc(unique_ols_r2))

write_csv(out, output_model("analyses", "jones_mean_profile_svr.csv"))
write_csv(contrib, output_model("analyses", "jones_mean_profile_group_contrib.csv"))
write_csv(terms, output_model("analyses", "jones_mean_profile_term_unique_ols.csv"))

pct <- function(x) ifelse(is.na(x), "—", sprintf("%.1f%%", 100 * x))

rank_sentence <- function(fam) {
  d <- contrib %>%
    filter(family == fam, slice == "All", is.finite(svr_independent_r2)) %>%
    arrange(desc(svr_independent_r2))
  if (nrow(d) == 0) {
    return("")
  }
  bits <- sprintf("%s (%s)", as.character(d$group), pct(d$svr_independent_r2))
  paste0(
    "**", fam, ".** The highest independent contribution was from ",
    bits[1],
    if (length(bits) > 1) paste0(", followed by ", paste(bits[-1], collapse = ", ")),
    "."
  )
}

md <- c(
  "# Mean-profile prediction (Jones & Friberg SVR analogue)",
  "",
  "Jones and Friberg (2023) predicted **overall-average piano dynamics** (across pianists) from 48 score features with support-vector regression (**R² = 66%**). Their Table 7 independent contributions: pitch 37.3%, phrasing 12.3%, timing 2.8%, meter 0.7% (drop-one-group SVR 10-fold CV R²).",
  "",
  "This corpus has no dynamics (organ). The analogue is the **mean technique curve**: one row per score note (or chord event), *y* = mean across all take-1 Emmanuel and Queens' performances. Predictors are the **v1 score features only** (no organ dummy, no piece intercept). Jones’s 66% is a black-box fit of the consensus curve; signed slopes stay on the OLS forests.",
  "",
  "Quote **SVR 10-fold CV R²**. OLS in-sample R² is optimistic; OLS CV is the linear ceiling on the same folds. Radial kernel, e1071 defaults (`cost = 1`). Feature count includes the rest-start flag (`note_after_rest`).",
  "",
  "**Prediction of the mean technique profile from v1 score features**",
  "",
  "| Technique | Repertoire | n | Features | OLS R² | OLS CV R² | SVR CV R² |",
  "|---|---|---:|---:|---:|---:|---:|"
)
for (i in seq_len(nrow(out))) {
  fam_lab <- as.character(out$family[i])
  if (i > 1L && fam_lab == as.character(out$family[i - 1L])) {
    fam_lab <- ""
  }
  md <- c(md, sprintf(
    "| %s | %s | %d | %d | %s | %s | %s |",
    fam_lab,
    as.character(out$slice[i]),
    out$n[i],
    out$n_features[i],
    pct(out$ols_r2[i]),
    pct(out$ols_cv_r2[i]),
    pct(out$svr_cv_r2[i])
  ))
}

md <- c(
  md,
  "",
  "## Independent contribution of predictor groups",
  "",
  "Same method as Jones Table 7: train SVR on all v1 features, then again after dropping one **forest band**, same 10 folds. Contribution = R²(full) − R²(without group), reported in percentage points. Groups overlap, so the parts do not add to the full R². Negative means the model did slightly better without that band (overfit / shared variance).",
  "",
  "v1 bands vs Jones families: **Interval** is Ascending-next and Descending-next (not their high-loud / pitch-height contour). **Phrase** ≈ phrasing. **Note duration** = written log duration (their timing/duration rules, not performed IOI). **Metre** ≈ meter. Extra here: iso-run role, SATB–Pedal, harmony/cadence.",
  "",
  "Lead with the All-repertoire row (organs collapsed). Ranked by SVR independent contribution:",
  ""
)
for (fam in modelled_technique_levels) {
  md <- c(md, rank_sentence(fam), "")
}

md <- c(
  md,
  "All-repertoire independent contribution (SVR ΔR²):",
  "",
  paste0(
    "| Technique | Full SVR R² | ",
    paste(CONTRIB_GROUPS, collapse = " | "),
    " |"
  ),
  paste0(
    "|---|---:|",
    paste(rep("---:", length(CONTRIB_GROUPS)), collapse = "|"),
    "|"
  )
)
all_c <- contrib %>% filter(slice == "All")
for (fam in modelled_technique_levels) {
  d <- all_c %>% filter(family == fam)
  full <- d$svr_cv_r2_full[1]
  cells <- vapply(CONTRIB_GROUPS, function(g) {
    pct(d$svr_independent_r2[d$group == g])
  }, character(1))
  md <- c(md, sprintf(
    "| %s | %s | %s |",
    fam, pct(full), paste(cells, collapse = " | ")
  ))
}

md <- c(
  md,
  "",
  "Highest single **OLS** unique R² on the All mean profile (drop-one term; companion to Jones’s semipartial *sr*, not the SVR groups):",
  ""
)
for (fam in modelled_technique_levels) {
  top <- terms %>%
    filter(family == fam) %>%
    slice_head(n = 3)
  bits <- sprintf("%s (%s)", top$term_lab, pct(top$unique_ols_r2))
  md <- c(md, paste0("- **", fam, ":** ", paste(bits, collapse = "; ")))
}

md <- c(
  md,
  "",
  "All / Bach / Mendelssohn rows pool pieces; read those with the usual composer-style caution. Piece-level drop-group numbers are in `jones_mean_profile_group_contrib.csv`.",
  ""
)
writeLines(md, output_summary("analyses", "jones_mean_profile_svr.md"))
print(out, n = Inf)
print(all_c, n = Inf)
message(output_summary("analyses", "jones_mean_profile_svr.md"))
