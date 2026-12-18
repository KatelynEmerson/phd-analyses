# Shared performer OLS: one lm per player, piece-frozen predictor z-scores,
# outcomes in musical units. Not a mixed model.
#
# Metre is is_on_beat * metrical_beat_f. Stored rows are the reported
# contrasts (on beat k vs within it; within beats 2–4 vs within beat 1),
# not the raw interaction coefficients.
#
# Source from the project root after pins and the v1 contract.

source("analyses/_figure_file.R")

MIN_PERFORMER_N <- 80

NOTE_FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "onset_beat",
  "duration_beat", "score_gap_beat",
  "gap_pct_of_ioi", "log_note_relative_tempo",
  "n_distinct_pitches_at_onset",
  "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "release_observed", "score_voice",
  "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

ASYNC_FEATURE_COLS <- c(
  "pitch_score", "offset_beat", "performance_sec_per_beat",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "offset_is_on_beat", "offset_metrical_beat"
)

performer_ols_families <- list(
  articulation = list(
    dv = "gap_pct_of_ioi",
    abut = TRUE,
    abs_cut = GAP_OUTLIER_CUT,
    chord_grain = FALSE,
    label = "Articulation",
    unit = "gap, % of IOI (positive = over-legato)"
  ),
  ioi = list(
    dv = "log_note_relative_tempo",
    abut = FALSE,
    abs_cut = IOI_OUTLIER_CUT,
    chord_grain = FALSE,
    label = "IOI",
    unit = "log note IOI (positive = faster / shorter IOI)"
  ),
  onset_asynchrony = list(
    dv = "spread_pct_crotchet",
    chord_grain = TRUE,
    spread_sec_col = "onset_asynchrony_spread_sec",
    n_pitches_col = "onset_asynchrony_n_pitches",
    beat_col = "onset_beat",
    beat_on_col = "onset_is_on_beat",
    beat_f_col = "onset_metrical_beat",
    label = "Onset asynchrony",
    unit = "onset spread, % of median crotchet (positive = more rolled)"
  ),
  offset_asynchrony = list(
    dv = "spread_pct_crotchet",
    chord_grain = TRUE,
    spread_sec_col = "offset_asynchrony_spread_sec",
    n_pitches_col = "offset_asynchrony_n_pitches",
    beat_col = "offset_beat",
    beat_on_col = "offset_is_on_beat",
    beat_f_col = "offset_metrical_beat",
    label = "Offset asynchrony",
    unit = "offset spread, % of median crotchet (positive = more rolled)"
  )
)

read_score_note_table <- function(columns) {
  path <- file.path(
    score_expression_root(),
    "input",
    "df_interpretation_note_features.parquet"
  )
  arrow::read_parquet(path, col_select = tidyselect::all_of(columns))
}

asynchrony_v1_sample <- function(df, spec) {
  members <- df %>%
    filter(is.finite(.data[[spec$spread_sec_col]]), !is.na(performer)) %>%
    mutate(
      n_pitches = as.numeric(.data[[spec$n_pitches_col]]),
      spread_pct_crotchet = 100 * .data[[spec$spread_sec_col]] /
        performance_sec_per_beat
    )
  recoded <- recode_v1_predictors(members, spec$beat_on_col, spec$beat_f_col)
  recoded$n_pitches <- members$n_pitches
  recoded$spread_pct_crotchet <- members$spread_pct_crotchet
  highest_pitch_per_event(recoded, spec$beat_col) %>%
    filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
    filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()
}

family_sample <- function(df, spec) {
  if (isTRUE(spec$chord_grain)) {
    asynchrony_v1_sample(df, spec)
  } else {
    v1_note_sample(df, spec$dv, abs_cut = spec$abs_cut, abut = spec$abut)
  }
}

predictor_scales <- function(df, chord_grain) {
  scales <- v1_predictor_scales(df)
  if (isTRUE(chord_grain)) {
    scales$n_pitches <- list(
      center = mean(df$n_pitches, na.rm = TRUE),
      scale = stats::sd(df$n_pitches, na.rm = TRUE)
    )
  }
  scales
}

prepare_mf <- function(df, dv, scales, include_organ, chord_grain) {
  mf <- v1_apply_predictor_scales(df, scales, dv)
  if (isTRUE(chord_grain)) {
    freeze <- function(x, center, scale) {
      if (!is.finite(scale) || scale < 1e-12) {
        return(rep(0, length(x)))
      }
      as.numeric((x - center) / scale)
    }
    mf$n_pitches_z <- freeze(
      mf$n_pitches, scales$n_pitches$center, scales$n_pitches$scale
    )
  }
  mf$iso_run_f <- droplevels(mf$iso_run_f)
  mf$voice_f <- droplevels(mf$voice_f)
  mf$organ <- droplevels(mf$organ)
  mf$metrical_beat_f <- droplevels(mf$metrical_beat_f)
  drop <- one_level_factors(
    mf, c("voice_f", "iso_run_f", "organ", "metrical_beat_f")
  )
  if (!include_organ) {
    drop <- union(drop, "organ")
  }
  if (!("interior" %in% levels(mf$iso_run_f))) {
    drop <- union(drop, "iso_run_f")
  } else {
    mf$iso_run_f <- relevel(mf$iso_run_f, ref = "interior")
  }
  if (!("Soprano" %in% levels(mf$voice_f))) {
    drop <- union(drop, "voice_f")
  }
  if (!("1" %in% levels(mf$metrical_beat_f))) {
    drop <- union(drop, "metrical_beat_f")
  }
  list(mf = mf, drop_terms = drop)
}

tidy_v1_performer <- function(fit) {
  td <- broom::tidy(fit)
  reported <- tryCatch(
    report_metre_on_beat_shifts(fit, td, cluster = NULL),
    error = function(e) {
      message("Metre contrasts left as fitted terms: ", conditionMessage(e))
      td
    }
  )
  reported %>% select(term, estimate, std.error, statistic, p.value)
}

# model.matrix uses treatment coding. Reported metre βs are a reparameterization:
# is_on_beat is on beat 1 only, and on_vs_inside_beat_k replaces the interaction.
reported_metre_design <- function(mm) {
  cn <- colnames(mm)
  inter_for <- function(k) {
    a <- paste0("is_on_beat:metrical_beat_f", k)
    b <- paste0("metrical_beat_f", k, ":is_on_beat")
    if (a %in% cn) a else if (b %in% cn) b else NA_character_
  }
  inters <- vapply(2:4, inter_for, character(1))
  if (!"is_on_beat" %in% cn || anyNA(inters)) {
    return(mm)
  }
  mm[, "is_on_beat"] <- mm[, "is_on_beat"] - rowSums(mm[, inters, drop = FALSE])
  for (k in 2:4) {
    colnames(mm)[colnames(mm) == inters[[k - 1L]]] <- paste0("on_vs_inside_beat_", k)
  }
  mm
}

fit_ols <- function(df, dv, scales, include_organ, chord_grain) {
  prepared <- prepare_mf(df, dv, scales, include_organ, chord_grain)
  fit <- lm(
    v1_formula(
      include_movement = FALSE,
      chord_grain = isTRUE(chord_grain),
      drop_terms = prepared$drop_terms,
      lhs = "y"
    ),
    data = prepared$mf
  )
  list(fit = fit, drop_terms = prepared$drop_terms, n = nrow(prepared$mf))
}

cadence_counts <- function(df, event_beat_col = "onset_beat") {
  cad <- df %>% filter(is_cadence == 1L)
  tibble(
    n_cadence_notes = nrow(cad),
    n_cadence_events = n_distinct(cad[[event_beat_col]])
  )
}

cluster_performers <- function(coefs) {
  wide <- coefs %>%
    filter(term != "(Intercept)") %>%
    select(performer, term, estimate) %>%
    pivot_wider(names_from = term, values_from = estimate)
  if (nrow(wide) < 2) {
    return(wide$performer)
  }
  mat <- as.matrix(wide[, -1, drop = FALSE])
  rownames(mat) <- wide$performer
  keep <- colSums(is.finite(mat)) >= 2
  mat <- mat[, keep, drop = FALSE]
  if (ncol(mat) < 1) {
    return(wide$performer)
  }
  cors <- stats::cor(t(mat), use = "pairwise.complete.obs")
  cors[!is.finite(cors)] <- 0
  hc <- stats::hclust(stats::as.dist(1 - cors), method = "complete")
  hc$labels[hc$order]
}

plot_beta_heatmap <- function(df, value_col, title, subtitle, fill_lab) {
  ggplot(df, aes(term_lab, performer, fill = .data[[value_col]])) +
    geom_tile() +
    scale_fill_gradient2(
      low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0,
      na.value = "grey92", name = fill_lab
    ) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    theme_bw(base_size = 10) +
    theme(
      axis.text.x = element_text(angle = 55, hjust = 1, size = 7),
      axis.text.y = element_text(size = 8)
    )
}

stem <- function(piece, family_name) {
  paste0("performer_ols_", piece, "_", family_name)
}

run_performer_ols_slice <- function(raw, piece, family_name, spec) {
  message(piece, " ", spec$label, "…")
  sample_df <- family_sample(raw, spec)
  if (nrow(sample_df) == 0) {
    message("No rows for ", piece, " ", spec$label)
    return(invisible(NULL))
  }
  chord_grain <- isTRUE(spec$chord_grain)
  event_beat_col <- if (chord_grain) spec$beat_col else "onset_beat"
  scales <- predictor_scales(sample_df, chord_grain)
  piece_y_sd <- stats::sd(sample_df[[spec$dv]], na.rm = TRUE)
  piece_fit <- fit_ols(
    sample_df, spec$dv, scales,
    include_organ = TRUE, chord_grain = chord_grain
  )
  piece_tidy <- tidy_v1_performer(piece_fit$fit) %>%
    mutate(piece_estimate = estimate) %>%
    select(term, piece_estimate)

  eligibility <- sample_df %>%
    group_by(performer) %>%
    summarise(
      n = n(),
      n_organs = n_distinct(organ),
      outcome_mean = mean(.data[[spec$dv]]),
      outcome_sd = stats::sd(.data[[spec$dv]]),
      .groups = "drop"
    ) %>%
    left_join(
      sample_df %>%
        group_by(performer) %>%
        group_modify(~ cadence_counts(.x, event_beat_col)) %>%
        ungroup(),
      by = "performer"
    ) %>%
    mutate(
      piece = piece,
      family = family_name,
      grain = if (chord_grain) "chord" else "note",
      eligible = n >= MIN_PERFORMER_N,
      min_n = MIN_PERFORMER_N
    )

  fits <- lapply(eligibility$performer[eligibility$eligible], function(player) {
    one <- sample_df %>% filter(performer == player)
    info <- eligibility %>% filter(performer == player)
    include_organ <- info$n_organs >= 2
    fitted <- tryCatch(
      fit_ols(
        one, spec$dv, scales,
        include_organ = include_organ, chord_grain = chord_grain
      ),
      error = function(e) e
    )
    if (inherits(fitted, "error")) {
      return(list(performer = player, error = conditionMessage(fitted)))
    }
    list(
      performer = player,
      tidy = tidy_v1_performer(fitted$fit) %>% mutate(
        performer = player,
        piece = piece,
        family = family_name,
        n = fitted$n,
        n_organs = info$n_organs,
        include_organ = include_organ,
        outcome_mean = info$outcome_mean,
        outcome_sd = info$outcome_sd,
        piece_y_sd = piece_y_sd,
        estimate_over_piece_sd = estimate / piece_y_sd,
        noticeable = term != "(Intercept)" & abs(estimate / piece_y_sd) >= 0.1,
        dropped_terms = paste(fitted$drop_terms, collapse = ";"),
        fit_error = NA_character_
      ),
      glance = glance(fitted$fit) %>% mutate(
        performer = player,
        piece = piece,
        family = family_name,
        n = fitted$n,
        sigma = sigma,
        dropped_terms = paste(fitted$drop_terms, collapse = ";")
      ),
      cadence = cadence_counts(one, event_beat_col) %>% mutate(performer = player)
    )
  })

  errors <- bind_rows(lapply(fits, function(x) {
    if (is.null(x$error)) return(NULL)
    tibble(
      performer = x$performer, piece = piece, family = family_name,
      fit_error = x$error
    )
  }))
  coefs <- bind_rows(lapply(fits, function(x) x$tidy))
  if (nrow(coefs) > 0) {
    coefs <- coefs %>%
      left_join(piece_tidy, by = "term") %>%
      mutate(deviation = estimate - piece_estimate)
  }
  glances <- bind_rows(lapply(fits, function(x) x$glance))
  if (nrow(glances) > 0) {
    glances <- glances %>%
      left_join(bind_rows(lapply(fits, function(x) x$cadence)), by = "performer")
  }

  prefix <- stem(piece, family_name)
  write_csv(
    eligibility,
    output_path("performer_ols", "summaries", paste0(prefix, "_eligibility.csv"))
  )
  write_csv(coefs, output_path("performer_ols", "models", paste0(prefix, "_coefs.csv")))
  write_csv(glances, output_path("performer_ols", "models", paste0(prefix, "_glance.csv")))
  if (nrow(errors) > 0) {
    write_csv(
      errors,
      output_path("performer_ols", "models", paste0(prefix, "_fit_errors.csv"))
    )
  }

  n_eligible <- sum(eligibility$eligible)
  if (nrow(coefs) == 0) {
    message("No eligible fits for ", piece, " ", spec$label)
    return(list(eligibility = eligibility, coefs = coefs, glances = glances))
  }

  order_players <- cluster_performers(coefs)
  term_levels <- intersect(names(coef_term_labels_v1), unique(coefs$term))
  plot_df <- coefs %>%
    filter(term != "(Intercept)", term %in% term_levels) %>%
    mutate(
      performer = factor(performer, levels = rev(order_players)),
      term_lab = factor(
        label_coef_term(term),
        levels = unname(coef_term_labels_v1[term_levels])
      )
    )
  heat_h <- max(8, 0.22 * n_distinct(plot_df$performer))
  heat <- plot_beta_heatmap(
    plot_df, "estimate",
    title = paste(piece, spec$label, "β by performer"),
    subtitle = paste(
      "Musical units:", spec$unit,
      ". Rows clustered by correlation distance. Grey: term not estimated."
    ),
    fill_lab = "β"
  )
  save_figure(
    output_path("performer_ols", "figures", "beta_heatmaps", paste0(prefix, "_beta_heatmap.png")),
    heat, width = 12, height = heat_h, dpi = 150, bg = "white"
  )
  dev <- plot_beta_heatmap(
    plot_df, "deviation",
    title = paste(piece, spec$label, "β minus the piece OLS"),
    subtitle = "Same units and row order as the β heatmap. Shared score effects drop out.",
    fill_lab = "β − piece β"
  )
  save_figure(
    output_path(
      "performer_ols", "figures", "deviation_heatmaps",
      paste0(prefix, "_deviation_heatmap.png")
    ),
    dev, width = 12, height = heat_h, dpi = 150, bg = "white"
  )
  message(
    piece, " ", spec$label, ": ", n_eligible,
    " performers fitted; piece R² = ",
    sprintf("%.3f", glance(piece_fit$fit)$r.squared)
  )
  list(eligibility = eligibility, coefs = coefs, glances = glances)
}

write_asynchrony_extremes <- function(elig_list, coef_list) {
  elig <- bind_rows(elig_list)
  if (nrow(elig) == 0) {
    return(invisible(NULL))
  }
  intercepts <- bind_rows(coef_list) %>%
    filter(term == "(Intercept)") %>%
    select(piece, family, performer, intercept = estimate, intercept_deviation = deviation)
  extremes <- elig %>%
    left_join(intercepts, by = c("piece", "family", "performer")) %>%
    group_by(piece, family) %>%
    mutate(
      n_in_slice = n(),
      rank_mean_spread = rank(-outcome_mean, ties.method = "min"),
      rank_sd_spread = rank(-outcome_sd, ties.method = "min"),
      pct_mean_spread = percent_rank(outcome_mean),
      z_mean_spread = as.numeric(scale(outcome_mean))
    ) %>%
    ungroup() %>%
    arrange(family, piece, rank_mean_spread)
  write_csv(
    extremes,
    output_path("performer_ols", "summaries", "performer_ols_asynchrony_extremes.csv")
  )

  plot_df <- extremes %>%
    mutate(
      family_lab = recode(
        family,
        onset_asynchrony = "Onset asynchrony",
        offset_asynchrony = "Offset asynchrony"
      ),
      y_id = paste(piece, family, performer, sep = "\n")
    ) %>%
    group_by(piece, family) %>%
    mutate(y_id = fct_reorder(y_id, outcome_mean)) %>%
    ungroup()
  p <- ggplot(plot_df, aes(outcome_mean, y_id)) +
    geom_point(colour = "grey25", size = 1.8, alpha = 0.85) +
    scale_y_discrete(labels = function(x) sub(".*\n", "", x)) +
    facet_grid(family_lab ~ piece, scales = "free_y") +
    labs(
      title = "Mean chord-spread by performer",
      subtitle = paste(
        "v1 asynchrony sample (one row per chord event, no spread cut).",
        "Eligibility for OLS is n ≥", MIN_PERFORMER_N, "events."
      ),
      x = "Mean spread (% of performance-median crotchet)",
      y = NULL
    ) +
    theme_bw(base_size = 10) +
    theme(axis.text.y = element_text(size = 6))
  n_perf <- n_distinct(plot_df$performer)
  save_figure(
    output_path(
      "performer_ols", "figures", "asynchrony_spread",
      "performer_ols_asynchrony_mean_spread.png"
    ),
    p,
    width = 12,
    height = max(10, 0.28 * n_perf),
    dpi = 150,
    bg = "white"
  )
  invisible(extremes)
}

run_performer_ols <- function(pieces, family_names = names(performer_ols_families)) {
  unknown <- setdiff(family_names, names(performer_ols_families))
  if (length(unknown)) {
    stop("Unknown families: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  need_async <- any(family_names %in% c("onset_asynchrony", "offset_asynchrony"))
  columns <- NOTE_FEATURE_COLS
  if (need_async) {
    columns <- unique(c(columns, ASYNC_FEATURE_COLS))
  }
  message("Reading note rows…")
  raw_all <- read_score_note_table(columns) %>%
    filter(movement %in% pieces)

  async_elig <- list()
  async_coefs <- list()
  i <- 1L
  for (piece in pieces) {
    piece_raw <- raw_all %>% filter(movement == piece)
    for (family_name in family_names) {
      spec <- performer_ols_families[[family_name]]
      out <- run_performer_ols_slice(piece_raw, piece, family_name, spec)
      if (need_async && family_name %in% c("onset_asynchrony", "offset_asynchrony") &&
          !is.null(out)) {
        async_elig[[i]] <- out$eligibility
        async_coefs[[i]] <- out$coefs
        i <- i + 1L
      }
    }
  }
  if (need_async) {
    write_asynchrony_extremes(async_elig, async_coefs)
  }
  message("Done.")
}
