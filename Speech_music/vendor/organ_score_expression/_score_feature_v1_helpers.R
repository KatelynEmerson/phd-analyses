# Shared v1 score-feature recoding, formula, and three-table fit.
# IOI, articulation, and asynchrony scripts source this from project root.

PIECES <- c("542a", "542b", "MI", "MIV")

as_01 <- function(x) {
  if (is.logical(x)) {
    return(as.integer(x))
  }
  as.integer(as.numeric(x) != 0)
}

# 1 when the value is TRUE or 1; NA stays false for the OR, not for the result.
flag_is_on <- function(x) {
  !is.na(x) & (x == TRUE | x == 1)
}

# Model phrase-start. Parquet phrase_l1_is_start is the primary slot only.
# An elided boundary is the last onset of that phrase and the first onset of
# the next, and the next phrase is stored on phrase_l1b_*. Either slot means
# this onset begins a level-1 phrase. NA only when the note is in no phrase
# (both slots missing), so those rows still drop out of the complete-case sample.
# Idempotent if called again while phrase_l1b_is_start is still on the frame.
phrase_l1_model_is_start <- function(primary, secondary) {
  if (is.null(secondary)) {
    stop(
      "phrase_l1b_is_start is required so elided phrase starts enter the dummy.",
      call. = FALSE
    )
  }
  out <- rep(NA_integer_, length(primary))
  known <- !is.na(primary) | flag_is_on(secondary)
  out[known] <- as.integer(flag_is_on(primary)[known] | flag_is_on(secondary)[known])
  out
}

collapse_iso_run <- function(x) {
  x <- as.character(x)
  out <- dplyr::case_when(
    is.na(x) | x %in% c("", "not_in_run") ~ "not_in_run",
    grepl(";", x, fixed = TRUE) | x == "multi" ~ "multi",
    x %in% c("group_start", "interior", "penultimate", "terminator") ~ x,
    TRUE ~ "not_in_run"
  )
  factor(
    out,
    levels = c(
      "interior", "group_start", "penultimate", "terminator", "not_in_run", "multi"
    )
  )
}

# Paper definition of an isochronous run (decided 2026-11-16): at least two
# equal notes followed by a Terminator. The builder still keeps the hand-listed
# unterminated groups (iso_run_unterminated_group_ids) as cells with no
# Terminator, so the parquet describes the score; the models treat their notes
# as not_in_run. Judged on the builder's score-level run columns, not on the
# roles visible in the table: a Terminator shared by two runs carries a joined
# cell id, and dual-role notes are dropped as "multi", so grouping the visible
# roles by cell id makes complete runs look partial.
iso_run_meets_definition <- function(n_run_notes, terminator_duration_beat) {
  !is.na(terminator_duration_beat) & !is.na(n_run_notes) & n_run_notes >= 2
}

apply_iso_run_definition <- function(iso_run_f, n_run_notes, terminator_duration_beat) {
  in_run <- iso_run_f %in% c("group_start", "interior", "penultimate", "terminator")
  fails <- in_run & !iso_run_meets_definition(n_run_notes, terminator_duration_beat)
  iso_run_f[fails] <- "not_in_run"
  iso_run_f
}

collapse_voice <- function(x) {
  x <- as.character(x)
  out <- dplyr::case_when(
    is.na(x) | x == "" ~ "other",
    x %in% c("Soprano", "Alto", "Tenor", "Bass", "Pedal") ~ x,
    grepl("^Alto", x) & !grepl(";", x, fixed = TRUE) ~ "Alto",
    grepl(";", x, fixed = TRUE) ~ "other",
    TRUE ~ "other"
  )
  factor(out, levels = c("Soprano", "Alto", "Tenor", "Bass", "Pedal", "other"))
}

filter_labelled_voice <- function(df) {
  df %>% filter(voice_f != "other")
}

filter_iso_run_single_role <- function(df) {
  df %>% filter(iso_run_f != "multi")
}

recode_v1_predictors <- function(df, beat_on_col = "onset_is_on_beat", beat_f_col = "onset_metrical_beat") {
  # Ascending-next / Descending-next are outgoing semitones in that direction
  # (0 when the step does not go that way, including unison). They share the
  # SD of unsigned |Δpitch| and are not centered, so the slopes are comparable.
  # leap_semitones remains that unsigned size, used only as the shared SD.
  # leap_missing = note before rest (or line end); note_after_rest = incoming
  # interval NA. Both stay in Phrase. A shared strand whose voices disagree
  # on sign is filled 0; those labels contain ";" and leave as voice other.
  if (!"score_voice_interval_to_next_signed_semitones" %in% names(df)) {
    stop(
      "Missing score_voice_interval_to_next_signed_semitones. ",
      "Rebuild input/df_interpretation_note_features.parquet.",
      call. = FALSE
    )
  }
  iso_cols <- c("iso_run_n_run_notes", "iso_run_terminator_duration_beat")
  missing_iso <- setdiff(iso_cols, names(df))
  if (length(missing_iso) > 0) {
    stop(
      "Missing ", paste(missing_iso, collapse = ", "), ". ",
      "Add them to the columns read from the parquet (iso-run definition, 2026-11-16).",
      call. = FALSE
    )
  }
  leap <- df$score_voice_interval_to_next_semitones
  signed <- df$score_voice_interval_to_next_signed_semitones
  from_prev <- df$score_voice_interval_from_prev_semitones
  signed <- dplyr::if_else(is.na(leap) | is.na(signed), 0, signed)
  df %>%
    mutate(
      organ = factor(organ, levels = c("E", "Q")),
      movement = factor(movement, levels = PIECES),
      log_duration_beat = log(pmax(duration_beat, 1e-6)),
      is_in_chord = as.integer(n_distinct_pitches_at_onset >= 2L),
      is_on_beat = as_01(.data[[beat_on_col]]),
      metrical_beat_f = factor(as.integer(.data[[beat_f_col]]), levels = 1:4),
      iso_run_f = apply_iso_run_definition(
        collapse_iso_run(iso_run_role),
        iso_run_n_run_notes, iso_run_terminator_duration_beat
      ),
      voice_f = collapse_voice(score_voice),
      phrase_l1_is_start = phrase_l1_model_is_start(
        phrase_l1_is_start, phrase_l1b_is_start
      ),
      phrase_l1_is_primary_peak = as_01(phrase_l1_is_primary_peak),
      phrase_l1_is_primary_valley = as_01(phrase_l1_is_primary_valley),
      phrase_l1_is_secondary_peak = as_01(phrase_l1_is_secondary_peak),
      phrase_l1_is_secondary_valley = as_01(phrase_l1_is_secondary_valley),
      in_diminished_chord = as_01(in_diminished_chord),
      is_cadence = as.integer(as.character(cadence_type) %in% c("PAC", "IAC")),
      note_after_rest = as.integer(is.na(from_prev)),
      leap_missing = as.integer(is.na(leap)),
      leap_semitones = dplyr::if_else(is.na(leap), 0, leap),
      ascending_next = pmax(signed, 0),
      descending_next = pmax(-signed, 0)
    )
}

highest_pitch_per_event <- function(df, beat_col) {
  df %>%
    group_by(performance, .data[[beat_col]]) %>%
    slice_max(order_by = pitch_score, n = 1, with_ties = FALSE) %>%
    ungroup()
}

PRED_KEEP_NOTE <- c(
  "is_on_beat", "metrical_beat_f", "log_duration_beat", "is_in_chord",
  "iso_run_f", "voice_f",
  "ascending_next", "descending_next", "leap_semitones", "leap_missing", "note_after_rest",
  "phrase_l1_position", "phrase_l1_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "is_cadence"
)

PRED_KEEP_CHORD <- c(
  "is_on_beat", "metrical_beat_f", "log_duration_beat", "n_pitches",
  "iso_run_f", "voice_f",
  "ascending_next", "descending_next", "leap_semitones", "leap_missing", "note_after_rest",
  "phrase_l1_position", "phrase_l1_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "is_cadence"
)

scale_vec <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (!is.finite(s) || s < 1e-12) {
    return(rep(0, length(x)))
  }
  as.numeric(scale(x))
}

z_stat <- function(x) {
  list(center = mean(x, na.rm = TRUE), scale = stats::sd(x, na.rm = TRUE))
}

freeze_z <- function(x, center, scale) {
  if (!is.finite(scale) || scale < 1e-12) {
    return(rep(0, length(x)))
  }
  as.numeric((x - center) / scale)
}

v1_z_scales <- function(df, dv, chord_grain = FALSE) {
  # center 0: Ascending-next and Descending-next are divided by SD(|interval|)
  # and not centered, so 0 stays "no step that way".
  out <- list(
    y = z_stat(df[[dv]]),
    log_duration = z_stat(df$log_duration_beat),
    leap = list(
      center = 0,
      scale = stats::sd(df$leap_semitones, na.rm = TRUE),
      magnitude_center = mean(df$leap_semitones, na.rm = TRUE)
    ),
    phrase = z_stat(df$phrase_l1_position)
  )
  if (isTRUE(chord_grain)) {
    out$n_pitches <- z_stat(df$n_pitches)
  }
  out
}

prepare_v1_model_frame <- function(
  df,
  dv,
  include_movement = FALSE,
  chord_grain = FALSE,
  scales = NULL
) {
  if (is.null(scales)) {
    scales <- v1_z_scales(df, dv, chord_grain = chord_grain)
  }
  out <- df %>%
    mutate(
      y_z = freeze_z(.data[[dv]], scales$y$center, scales$y$scale),
      log_duration_z = freeze_z(
        log_duration_beat, scales$log_duration$center, scales$log_duration$scale
      ),
      leap_z = freeze_z(
        leap_semitones, scales$leap$magnitude_center, scales$leap$scale
      ),
      ascending_next_z = freeze_z(
        ascending_next, scales$leap$center, scales$leap$scale
      ),
      descending_next_z = freeze_z(
        descending_next, scales$leap$center, scales$leap$scale
      ),
      phrase_l1_position_z = freeze_z(
        phrase_l1_position, scales$phrase$center, scales$phrase$scale
      )
    )
  if (chord_grain) {
    out$n_pitches_z <- freeze_z(
      out$n_pitches, scales$n_pitches$center, scales$n_pitches$scale
    )
  }
  out$iso_run_f <- relevel(droplevels(out$iso_run_f), ref = "interior")
  out$voice_f <- droplevels(out$voice_f)
  out$organ <- droplevels(out$organ)
  out$metrical_beat_f <- droplevels(out$metrical_beat_f)
  if (include_movement) {
    out$movement <- droplevels(out$movement)
  }
  out
}

v1_formula <- function(
  include_movement = FALSE,
  chord_grain = FALSE,
  drop_terms = character(),
  lhs = "y_z"
) {
  chord_term <- if (chord_grain) "n_pitches_z" else "is_in_chord"
  # On-beat × beat, so the on-beat shift can differ by beat.
  # Not an additive on-beat flag, and not 1+3. Reported rows are built
  # in report_metre_on_beat_shifts().
  if ("metrical_beat_f" %in% drop_terms && "is_on_beat" %in% drop_terms) {
    metre_term <- character()
  } else if ("metrical_beat_f" %in% drop_terms) {
    metre_term <- "is_on_beat"
  } else if ("is_on_beat" %in% drop_terms) {
    metre_term <- "metrical_beat_f"
  } else {
    metre_term <- "is_on_beat * metrical_beat_f"
  }
  terms <- c(
    metre_term,
    "iso_run_f",
    "phrase_l1_position_z", "phrase_l1_is_start",
    "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
    "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
    "note_after_rest", "leap_missing",
    "voice_f",
    "ascending_next_z", "descending_next_z",
    chord_term, "in_diminished_chord", "is_cadence",
    "log_duration_z"
  )
  if (include_movement) {
    terms <- c(terms, "movement")
  }
  terms <- setdiff(terms, setdiff(drop_terms, c("is_on_beat", "metrical_beat_f")))
  as.formula(paste(lhs, "~", paste(terms, collapse = " + ")))
}

one_level_factors <- function(mf, names) {
  keep <- names[names %in% names(mf)]
  keep[vapply(keep, function(nm) {
    x <- mf[[nm]]
    is.factor(x) && nlevels(x) < 2L
  }, logical(1))]
}

cluster_vector_for_fit <- function(fit, mf, cluster_col = "performer") {
  if (!cluster_col %in% names(mf)) {
    return(NULL)
  }
  used <- model.frame(fit)
  idx <- suppressWarnings(as.integer(rownames(used)))
  if (length(idx) != nrow(used) || anyNA(idx)) {
    idx <- match(rownames(used), rownames(mf))
  }
  if (anyNA(idx)) {
    stop("Could not align cluster ids with the fitted rows.")
  }
  mf[[cluster_col]][idx]
}

tidy_cluster_cr1 <- function(fit, cluster) {
  if (!requireNamespace("sandwich", quietly = TRUE)) {
    stop("Install sandwich for cluster-robust standard errors.")
  }
  cluster <- droplevels(factor(cluster))
  n_cl <- nlevels(cluster)
  V <- sandwich::vcovCL(fit, cluster = cluster, type = "HC1")
  se <- sqrt(diag(V))
  est <- coef(fit)
  nm <- names(est)
  se <- se[nm]
  statistic <- as.numeric(est / se)
  df <- n_cl - 1
  tibble(
    term = nm,
    std.error = as.numeric(se),
    statistic = statistic,
    p.value = as.numeric(2 * stats::pt(-abs(statistic), df = df)),
    cluster_df = df,
    se_type = "CR1_performer",
    n_clusters = n_cl
  )
}

add_wald_ci <- function(td, residual_df = NA_real_) {
  td %>%
    mutate(
      ci_df = dplyr::if_else(
        se_type == "CR1_performer" & is.finite(cluster_df),
        cluster_df,
        residual_df
      ),
      ci_crit = dplyr::if_else(
        is.finite(ci_df) & ci_df > 0,
        stats::qt(0.975, ci_df),
        stats::qnorm(0.975)
      ),
      conf.low = estimate - ci_crit * std.error,
      conf.high = estimate + ci_crit * std.error
    )
}

forest_interval <- function(td, interval = c("se", "ci95")) {
  interval <- match.arg(interval)
  if (identical(interval, "ci95")) {
    if (!all(c("conf.low", "conf.high") %in% names(td)) ||
        all(is.na(td$conf.low))) {
      td <- add_wald_ci(td)
    }
    td %>% mutate(.xmin = conf.low, .xmax = conf.high)
  } else {
    td %>% mutate(.xmin = estimate - std.error, .xmax = estimate + std.error)
  }
}

# The fit is is_on_beat * metrical_beat. Forests report the on-beat shift at
# each beat (versus within that same beat), not the interaction residual.
report_metre_on_beat_shifts <- function(fit, td, cluster = NULL) {
  b <- stats::coef(fit)
  nm <- names(b)
  inter_name <- function(k) {
    a <- paste0("is_on_beat:metrical_beat_f", k)
    alt <- paste0("metrical_beat_f", k, ":is_on_beat")
    if (a %in% nm) a else if (alt %in% nm) alt else NA_character_
  }
  inters <- vapply(2:4, inter_name, character(1))
  if (!"is_on_beat" %in% nm || anyNA(inters)) {
    return(td)
  }
  V_ols <- stats::vcov(fit)
  df_ols <- stats::df.residual(fit)
  V_show <- V_ols
  df_show <- df_ols
  se_type <- "OLS"
  n_clusters <- NA_integer_
  cluster_df <- NA_real_
  if (!is.null(cluster)) {
    V_show <- sandwich::vcovCL(fit, cluster = cluster, type = "HC1")
    n_clusters <- nlevels(droplevels(factor(cluster)))
    cluster_df <- n_clusters - 1
    df_show <- cluster_df
    se_type <- "CR1_performer"
  }
  lincom <- function(parts, V, df) {
    vn <- rownames(V)
    if (!all(parts %in% vn)) {
      stop("Metre contrast uses a coefficient the fit dropped: ", paste(setdiff(parts, vn), collapse = ", "))
    }
    # Use only these coefficients. A full-vector product is NA wherever an
    # aliased coefficient (for example a phrase valley that is all zeros)
    # sits in the covariance matrix, because 0 * NA is NA.
    if (anyNA(b[parts])) {
      stop("Metre contrast uses a coefficient the fit dropped: ", paste(parts[is.na(b[parts])], collapse = ", "))
    }
    est <- sum(b[parts])
    ones <- rep(1, length(parts))
    se <- sqrt(as.numeric(t(ones) %*% V[parts, parts, drop = FALSE] %*% ones))
    stat <- est / se
    list(
      estimate = est,
      std.error = se,
      statistic = stat,
      p.value = as.numeric(2 * stats::pt(-abs(stat), df = df))
    )
  }
  tmpl <- td[1, , drop = FALSE]
  rows <- lapply(2:4, function(k) {
    parts <- c("is_on_beat", inters[[k - 1L]])
    show <- lincom(parts, V_show, df_show)
    ols <- lincom(parts, V_ols, df_ols)
    tmpl %>%
      dplyr::mutate(
        term = paste0("on_vs_inside_beat_", k),
        estimate = show$estimate,
        std.error = show$std.error,
        statistic = show$statistic,
        p.value = show$p.value,
        ols_std.error = ols$std.error,
        ols_statistic = ols$statistic,
        ols_p.value = ols$p.value,
        abs_estimate = abs(show$estimate),
        noticeable = abs(show$estimate) >= 0.1,
        se_type = se_type,
        n_clusters = n_clusters,
        cluster_df = cluster_df
      )
  })
  dplyr::bind_rows(
    dplyr::filter(td, !.data$term %in% inters),
    dplyr::bind_rows(rows)
  )
}

# Fugue (542b): cadential resolution and Phrase-start are the same events
# (36 of 37 phrase starts fall on a cadential resolution; VIF 31-95), so both
# cannot be estimated together. Agreed 2026-11-16: fit one term there
# (is_cadence) and show that same estimate in both the Cadential resolution
# and the Phrase-start rows, marked by joint_term. The opening phrase start,
# the only one without a cadential resolution, joins the reference.
v1_joint_triad_phrase_slices <- c("542b")

v1_joint_drop_terms <- function(slice) {
  if (as.character(slice) %in% v1_joint_triad_phrase_slices) "phrase_l1_is_start" else character()
}

v1_add_joint_term_rows <- function(td, slice) {
  td$joint_term <- NA_character_
  td$is_joint_copy <- FALSE
  if (!as.character(slice) %in% v1_joint_triad_phrase_slices || !"is_cadence" %in% td$term) {
    return(td)
  }
  label <- "Cadential resolution and Phrase-start: one term (same events in the Fugue)"
  td$joint_term[td$term == "is_cadence"] <- label
  dplyr::bind_rows(
    td,
    td %>%
      dplyr::filter(term == "is_cadence") %>%
      dplyr::mutate(term = "phrase_l1_is_start", is_joint_copy = TRUE)
  )
}

# Drop the display-only copy rows before anything that counts or correlates
# coefficients across terms (so the Fugue cadential-resolution estimate is used once).
drop_v1_joint_copies <- function(coefs) {
  if (!"is_joint_copy" %in% names(coefs)) {
    return(coefs)
  }
  dplyr::filter(coefs, !(as.logical(.data$is_joint_copy) %in% TRUE))
}

fit_v1 <- function(
  df,
  slice,
  dv,
  include_movement = FALSE,
  chord_grain = FALSE,
  cluster = FALSE,
  scales = NULL
) {
  mf <- prepare_v1_model_frame(
    df, dv,
    include_movement = include_movement,
    chord_grain = chord_grain,
    scales = scales
  )
  drop_terms <- one_level_factors(
    mf, c("voice_f", "iso_run_f", "organ", "metrical_beat_f", "movement")
  )
  joint_drop <- v1_joint_drop_terms(slice)
  fit <- lm(
    v1_formula(
      include_movement,
      chord_grain = chord_grain,
      drop_terms = c(drop_terms, joint_drop)
    ),
    data = mf
  )
  gl <- glance(fit)
  cl_used <- NULL
  td <- tidy(fit) %>%
    mutate(
      slice = slice,
      ols_std.error = std.error,
      ols_statistic = statistic,
      ols_p.value = p.value,
      abs_estimate = abs(estimate),
      noticeable = abs_estimate >= 0.1 & term != "(Intercept)",
      se_type = "OLS",
      n_clusters = NA_integer_,
      cluster_df = NA_real_,
      .before = 1
    )
  if (isTRUE(cluster)) {
    cl <- cluster_vector_for_fit(fit, mf)
    n_cl <- length(unique(cl[!is.na(cl)]))
    if (is.null(cl) || n_cl < 2L) {
      warning(
        "cluster=TRUE but performer has < 2 levels in slice ", slice,
        "; keeping OLS SEs.",
        call. = FALSE
      )
    } else {
      if (anyNA(cl)) {
        stop("performer is NA on fitted rows; cannot cluster.")
      }
      cr <- tidy_cluster_cr1(fit, cl)
      cl_used <- cl
      message(
        "CR1 performer clusters: slice=", slice,
        " n=", nobs(fit), " G=", n_cl
      )
      td <- td %>%
        select(-std.error, -statistic, -p.value, -se_type, -n_clusters, -cluster_df) %>%
        left_join(cr, by = "term")
    }
  }
  td <- report_metre_on_beat_shifts(fit, td, cl_used)
  td <- v1_add_joint_term_rows(td, slice)
  list(
    fit = fit,
    glance = gl,
    tidy = td,
    n = nobs(fit),
    mf = mf,
    drop_terms = drop_terms,
    joint_drop_terms = joint_drop,
    se_type = unique(td$se_type),
    n_clusters = td$n_clusters[[1]]
  )
}

coef_term_labels_v1 <- c(
  is_on_beat = "On beat 1 (vs within it)",
  on_vs_inside_beat_2 = "On beat 2 (vs within it)",
  on_vs_inside_beat_3 = "On beat 3 (vs within it)",
  on_vs_inside_beat_4 = "On beat 4 (vs within it)",
  metrical_beat_f2 = "Within beat 2 (vs within beat 1)",
  metrical_beat_f3 = "Within beat 3 (vs within beat 1)",
  metrical_beat_f4 = "Within beat 4 (vs within beat 1)",
  iso_run_fgroup_start = "Run-start",
  iso_run_fpenultimate = "Penultimate (vs interior)",
  iso_run_fterminator = "Terminator (vs interior)",
  iso_run_fnot_in_run = "Not-in-run",
  phrase_l1_is_start = "Phrase-start",
  phrase_l1_position_z = "Phrase position",
  phrase_l1_is_primary_peak = "Peak",
  phrase_l1_is_primary_valley = "Valley",
  phrase_l1_is_secondary_peak = "Second peak",
  phrase_l1_is_secondary_valley = "Second valley",
  note_after_rest = "Post-rest",
  leap_missing = "Pre-rest",
  voice_fAlto = "Alto (vs soprano)",
  voice_fTenor = "Tenor (vs soprano)",
  voice_fBass = "Bass (vs soprano)",
  voice_fPedal = "Pedal (vs soprano)",
  ascending_next_z = "Ascending-next",
  descending_next_z = "Descending-next",
  is_in_chord = "In-chord",
  n_pitches_z = "Chord size",
  in_diminished_chord = "Diminished",
  is_cadence = "Cadential resolution",
  log_duration_z = "Note duration (log, SD)",
  organQ = "Queens' (vs Emmanuel)",
  movement542b = "542b (vs 542a)",
  movementMI = "MI (vs 542a)",
  movementMIV = "MIV (vs 542a)"
)

coef_term_section <- c(
  is_on_beat = "Metre",
  on_vs_inside_beat_2 = "Metre",
  on_vs_inside_beat_3 = "Metre",
  on_vs_inside_beat_4 = "Metre",
  metrical_beat_f2 = "Metre",
  metrical_beat_f3 = "Metre",
  metrical_beat_f4 = "Metre",
  iso_run_fgroup_start = "Isochronous run",
  iso_run_fpenultimate = "Isochronous run",
  iso_run_fterminator = "Isochronous run",
  iso_run_fnot_in_run = "Isochronous run",
  phrase_l1_is_start = "Phrase",
  phrase_l1_position_z = "Phrase",
  phrase_l1_is_primary_peak = "Phrase",
  phrase_l1_is_primary_valley = "Phrase",
  phrase_l1_is_secondary_peak = "Phrase",
  phrase_l1_is_secondary_valley = "Phrase",
  note_after_rest = "Phrase",
  leap_missing = "Phrase",
  voice_fAlto = "Voice",
  voice_fTenor = "Voice",
  voice_fBass = "Voice",
  voice_fPedal = "Voice",
  ascending_next_z = "Interval",
  descending_next_z = "Interval",
  is_in_chord = "Chord",
  n_pitches_z = "Chord",
  in_diminished_chord = "Chord",
  is_cadence = "Chord",
  log_duration_z = "Note duration",
  organQ = "Context",
  movement542b = "Context",
  movementMI = "Context",
  movementMIV = "Context"
)

SECTION_ORDER <- c(
  "Metre", "Isochronous run", "Phrase", "Voice", "Interval", "Chord",
  "Note duration", "Context", "Other"
)

TERM_ORDER <- unname(coef_term_labels_v1[names(coef_term_section)])

label_coef_term <- function(term) {
  out <- unname(coef_term_labels_v1[term])
  dplyr::if_else(is.na(out), term, out)
}

plotmath_quote <- function(x) {
  gsub("'", "\u2019", x, fixed = TRUE)
}

layout_v1_coefs <- function(td) {
  present <- unique(unname(label_coef_term(td$term[td$term != "(Intercept)"])))
  y_top <- c(intersect(TERM_ORDER, present), setdiff(present, TERM_ORDER))
  y_levels <- rev(y_top)
  firsts <- tibble(term = names(coef_term_section), term_lab = TERM_ORDER) %>%
    mutate(section = unname(coef_term_section[term])) %>%
    filter(term_lab %in% y_top) %>%
    group_by(section) %>%
    slice(1) %>%
    ungroup()
  td %>%
    filter(term != "(Intercept)") %>%
    mutate(
      section = unname(coef_term_section[term]),
      section = dplyr::if_else(is.na(section), "Other", section),
      term_lab = unname(label_coef_term(term)),
      section = factor(section, levels = SECTION_ORDER),
      term_lab = factor(term_lab, levels = y_levels),
      section_first = as.character(term_lab) %in% firsts$term_lab
    )
}

y_labels_with_sections <- function(laid, fontsize = 11) {
  # fontsize kept so call sites stay valid. Predictor names are plain axis
  # text (hjust = 0) so they share Beat 2’s left edge; section names are
  # facet strips (see v1_section_facet()).
  function(breaks) breaks
}

v1_section_facet <- function(col_facet = NULL, pad_section = TRUE) {
  args <- list(
    scales = "free_y",
    space = "free_y",
    switch = "y",
    labeller = ggplot2::labeller(
      # Trailing spaces keep the band name off the first predictor.
      # The overlay figures omit them so the name can sit beside the block.
      section = if (pad_section) function(x) paste0(x, "      ") else function(x) x
    )
  )
  form <- if (is.null(col_facet)) {
    section ~ .
  } else if (identical(col_facet, "organ_slice")) {
    section ~ organ_lab + slice
  } else if (identical(col_facet, "piece")) {
    section ~ piece
  } else {
    section ~ slice
  }
  do.call(ggplot2::facet_grid, c(list(form), args))
}

v1_section_strip_theme <- function(y_size) {
  ggplot2::theme(
    strip.text.y.left = ggplot2::element_text(
      angle = 0,
      face = "italic",
      hjust = 1,
      vjust = 1,
      size = y_size,
      margin = ggplot2::margin(t = 0, r = 12, b = 0, l = 0)
    ),
    strip.placement = "outside",
    strip.background.y = ggplot2::element_blank(),
    panel.spacing.y = grid::unit(0.2, "lines"),
    axis.text.y = ggplot2::element_text(hjust = 0, size = y_size)
  )
}

set_strip_text_y <- function(gr, y, vjust) {
  if (inherits(gr, "text")) {
    gr$y <- y
    gr$vjust <- vjust
    return(gr)
  }
  if (!is.null(gr$children) && length(gr$children)) {
    for (nm in names(gr$children)) {
      gr$children[[nm]] <- set_strip_text_y(gr$children[[nm]], y, vjust)
    }
  }
  if (!is.null(gr$grobs) && length(gr$grobs)) {
    for (j in seq_along(gr$grobs)) {
      gr$grobs[[j]] <- set_strip_text_y(gr$grobs[[j]], y, vjust)
    }
  }
  gr
}

shift_strip_text_x <- function(gr, dx) {
  if (inherits(gr, "text")) {
    gr$x <- gr$x + dx
    return(gr)
  }
  if (!is.null(gr$children) && length(gr$children)) {
    for (nm in names(gr$children)) {
      gr$children[[nm]] <- shift_strip_text_x(gr$children[[nm]], dx)
    }
  }
  if (!is.null(gr$grobs) && length(gr$grobs)) {
    for (j in seq_along(gr$grobs)) {
      gr$grobs[[j]] <- shift_strip_text_x(gr$grobs[[j]], dx)
    }
  }
  gr
}

axis_label_native_y <- function(gr) {
  if (inherits(gr, "text") && !is.null(gr$y) && grid::is.unit(gr$y)) {
    if (all(grid::unitType(gr$y) == "native")) {
      return(as.numeric(gr$y))
    }
  }
  out <- numeric()
  if (!is.null(gr$children) && length(gr$children)) {
    for (nm in names(gr$children)) {
      out <- c(out, axis_label_native_y(gr$children[[nm]]))
    }
  }
  if (!is.null(gr$grobs) && length(gr$grobs)) {
    for (j in seq_along(gr$grobs)) {
      out <- c(out, axis_label_native_y(gr$grobs[[j]]))
    }
  }
  out
}

resolve_gtable_heights_cm <- function(heights, fig_width_in, fig_height_in) {
  tf <- tempfile(
    pattern = "v1_forest_heights_",
    tmpdir = "output/analyses/figures",
    fileext = ".png"
  )
  grDevices::png(tf, width = fig_width_in, height = fig_height_in, units = "in", res = 150)
  on.exit({
    grDevices::dev.off()
    unlink(tf)
  }, add = TRUE)
  types <- grid::unitType(heights)
  is_null <- types == "null"
  fixed_cm <- vapply(seq_along(heights), function(i) {
    if (is_null[i]) {
      0
    } else {
      grid::convertHeight(heights[i], "cm", valueOnly = TRUE)
    }
  }, numeric(1))
  remain <- fig_height_in * 2.54 - sum(fixed_cm)
  null_w <- vapply(seq_along(heights), function(i) {
    if (is_null[i]) as.numeric(heights[i]) else 0
  }, numeric(1))
  if (sum(null_w) > 0) {
    fixed_cm[is_null] <- remain * null_w[is_null] / sum(null_w)
  }
  fixed_cm
}

# Distance from the top of the figure to a label centre, in cm.
label_centre_from_top_cm <- function(row_top_cm, row_height_cm, native_y) {
  row_top_cm + (1 - native_y) * row_height_cm
}

align_v1_section_strips <- function(g, on_block_line = FALSE,
                                    fig_width_in = NULL, fig_height_in = NULL) {
  # Facet strips fill the panel height; pin the band name to the first
  # (top) predictor instead of vertically centering it.
  # on_block_line: place the name midway between the previous family's last
  # predictor and this family's first predictor, and shift it right so its
  # right edge matches the predictor names.
  ix <- grep("^strip-l", g$layout$name)
  strip_shift <- grid::unit(0, "cm")
  if (on_block_line && length(ix)) {
    strip_col <- min(g$layout$l[grepl("^strip-l", g$layout$name)])
    axis_col <- min(g$layout$l[grepl("^axis-l", g$layout$name)])
    if (is.finite(strip_col) && is.finite(axis_col) && axis_col > strip_col) {
      strip_shift <- sum(g$widths[(strip_col + 1):axis_col]) - grid::unit(0.14, "cm")
    }
  }
  strip_y <- NULL
  if (on_block_line && length(ix) && !is.null(fig_height_in) && !is.null(fig_width_in)) {
    heights_cm <- resolve_gtable_heights_cm(g$heights, fig_width_in, fig_height_in)
    row_top_cm <- c(0, cumsum(heights_cm)[-length(heights_cm)])
    ord <- order(g$layout$t[ix])
    ix_ord <- ix[ord]
    first_y <- last_y <- rep(NA_real_, length(ix_ord))
    panel_row <- g$layout$t[ix_ord]
    for (k in seq_along(ix_ord)) {
      axis_name <- paste0("axis-l-", k)
      axis_i <- which(g$layout$name == axis_name)
      if (!length(axis_i)) {
        next
      }
      ys <- axis_label_native_y(g$grobs[[axis_i[1]]])
      if (!length(ys)) {
        next
      }
      row <- panel_row[k]
      first_y[k] <- label_centre_from_top_cm(row_top_cm[row], heights_cm[row], max(ys))
      last_y[k] <- label_centre_from_top_cm(row_top_cm[row], heights_cm[row], min(ys))
    }
    header_rows <- which(grepl("^strip-t", g$layout$name))
    header_centre <- NA_real_
    if (length(header_rows)) {
      header_row <- g$layout$t[header_rows[1]]
      header_centre <- row_top_cm[header_row] + heights_cm[header_row] / 2
    }
    strip_y <- vapply(seq_along(ix_ord), function(k) {
      row <- panel_row[k]
      upper <- if (k == 1) header_centre else last_y[k - 1]
      if (!is.finite(upper) || !is.finite(first_y[k]) || heights_cm[row] <= 0) {
        return(1)
      }
      mid <- (upper + first_y[k]) / 2
      # Nothing sits above the first family, so give its name the same distance
      # from its first predictor as the second family's name has.
      if (k == 1 && length(first_y) > 1 && is.finite(first_y[2]) && is.finite(last_y[1])) {
        mid <- first_y[1] - (first_y[2] - last_y[1]) / 2
      }
      1 - (mid - row_top_cm[row]) / heights_cm[row]
    }, numeric(1))
    names(strip_y) <- g$layout$name[ix_ord]
  }
  for (i in ix) {
    gt <- g$grobs[[i]]
    if (!inherits(gt, "gtable") || !length(gt$grobs)) {
      next
    }
    if (on_block_line) {
      y_npc <- 1
      if (!is.null(strip_y) && g$layout$name[i] %in% names(strip_y)) {
        y_npc <- unname(strip_y[[g$layout$name[i]]])
      }
      gt$grobs[[1]] <- set_strip_text_y(
        gt$grobs[[1]],
        grid::unit(y_npc, "npc"),
        0.5
      )
      gt$grobs[[1]] <- shift_strip_text_x(gt$grobs[[1]], strip_shift)
    } else {
      inner <- gt$grobs[[1]]
      gt$grobs[[1]] <- grid::grobTree(
        inner,
        vp = grid::viewport(y = grid::unit(1, "npc"), just = "top")
      )
    }
    gt$layout$clip <- "off"
    g$grobs[[i]] <- gt
    g$layout$clip[i] <- "off"
  }
  g
}

# Widths of a gtable row, in cm, once null panel columns have shared the
# leftover space in a figure of fig_width_in inches.
resolve_gtable_widths_cm <- function(widths, fig_width_in) {
  types <- grid::unitType(widths)
  abs_cm <- vapply(seq_along(widths), function(k) {
    if (types[k] == "null") 0 else grid::convertWidth(widths[k], "cm", valueOnly = TRUE)
  }, numeric(1))
  null_w <- vapply(seq_along(widths), function(k) {
    if (types[k] == "null") as.numeric(widths[k]) else 0
  }, numeric(1))
  remain <- fig_width_in * 2.54 - sum(abs_cm)
  if (sum(null_w) > 0) {
    abs_cm <- abs_cm + remain * null_w / sum(null_w)
  }
  abs_cm
}

# Bottom legend is one line. Cluster-robust p stays at the left edge of the
# panels; the Technique block starts at the left edge of panel_index
# (3 = MI in the four-piece forests).
place_technique_legend_at_panel <- function(g, fig_width_in, panel_index = 3L) {
  i <- which(g$layout$name == "guide-box-bottom")
  if (!length(i)) {
    return(g)
  }
  col_cm <- resolve_gtable_widths_cm(g$widths, fig_width_in)
  panel_cols <- sort(unique(g$layout$l[grepl("^panel-\\d+-1$", g$layout$name)]))
  if (length(panel_cols) < panel_index) {
    return(g)
  }
  target <- panel_cols[panel_index]
  offset_from_first <- sum(col_cm[seq(panel_cols[1], target - 1)])
  box <- g$grobs[[i]]
  lay <- box$layout
  guide_cols <- sort(unique(lay$l[lay$name == "guides"]))
  if (length(guide_cols) < 2) {
    return(g)
  }
  tech_col <- max(guide_cols)
  widths_cm <- grid::convertWidth(box$widths, "cm", valueOnly = TRUE)
  before_tech <- sum(widths_cm[seq_len(tech_col - 1)])
  gap_cols <- setdiff(seq(min(guide_cols), tech_col), guide_cols)
  if (!length(gap_cols)) {
    return(g)
  }
  # Never pull the Technique legend left: it would cover the last p-value label.
  widths_cm[gap_cols[1]] <- widths_cm[gap_cols[1]] +
    max(offset_from_first - before_tech, 0.6)
  box$widths <- grid::unit(widths_cm, "cm")
  box$vp$width <- grid::unit(sum(widths_cm), "cm")
  # Start under the first panel, or further left if the row is too wide to fit.
  room_cm <- sum(col_cm[seq(panel_cols[1], max(panel_cols))])
  box$vp$x <- grid::unit(min(0, room_cm - sum(widths_cm)), "cm")
  box$vp$justification <- c(0, 0.5)
  box$vp$valid.just <- c(0, 0.5)
  g$grobs[[i]] <- box
  g$layout$clip[i] <- "off"
  g
}

save_v1_forest <- function(filename, plot, width, height, dpi = 150, split_legend = FALSE,
                           on_block_line = FALSE) {
  path <- output_fig("analyses", filename)
  g <- align_v1_section_strips(
    ggplot2::ggplotGrob(plot),
    on_block_line = on_block_line,
    fig_width_in = width,
    fig_height_in = height
  )
  if (split_legend) {
    g <- place_technique_legend_at_panel(g, width)
  }
  ggplot2::ggsave(path, g, width = width, height = height, dpi = dpi, bg = "white")
  path
}

v1_forest_theme <- function(base_size = 10, y_size = 8) {
  theme_bw(base_size = base_size) +
    theme(
      axis.text.y = element_text(size = y_size, hjust = 0),
      strip.background = element_rect(fill = "grey95", colour = NA),
      strip.background.y = element_blank(),
      strip.text.y.left = element_text(
        angle = 0, face = "italic", hjust = 1, vjust = 1, size = y_size,
        margin = margin(t = 0, r = 12, b = 0, l = 0)
      ),
      strip.placement = "outside",
      panel.spacing.x = unit(0.4, "lines"),
      panel.spacing.y = unit(0.25, "lines"),
      legend.position = "bottom"
    )
}

v1_overlay_forest_theme <- function(base_size = 21, y_size = 21, legend_position = "right") {
  roll <- "Times New Roman"
  legend_bottom <- identical(legend_position, "bottom")
  v1_forest_theme(base_size, y_size) +
    theme(
      text = element_text(family = roll),
      # Predictor names sit fully left of the panel. hjust 0 anchors them on
      # the axis and draws them into the trees; family strips stay put.
      axis.text.y = element_text(
        family = roll,
        size = y_size,
        hjust = 1,
        margin = margin(r = 8)
      ),
      # Family name sits midway between the previous family's last predictor
      # and this family's first predictor, right-aligned with the predictor
      # names. Bold italic, 2 pt above the other figure text.
      strip.text.y.left = element_text(
        family = roll,
        angle = 0, face = "bold.italic", hjust = 1, vjust = 0.5, size = y_size + 2,
        margin = margin(t = 0, r = 8, b = 0, l = 0)
      ),
      # Room for the family name between one block's last predictor and the next.
      panel.spacing.y = unit(1.25, "lines"),
      plot.title = element_text(
        family = roll, size = base_size + 3, face = "bold", margin = margin(b = 8)
      ),
      plot.subtitle = element_text(
        family = roll,
        size = base_size,
        lineheight = 1.25,
        hjust = 0,
        margin = margin(b = 12)
      ),
      plot.margin = margin(12, 14, 8, 10),
      strip.text.x = element_text(family = roll, size = base_size + 1, face = "bold"),
      axis.text.x = element_text(family = roll, size = base_size),
      axis.title.x = element_text(
        family = roll, size = base_size + 1, margin = margin(t = 8)
      ),
      legend.position = legend_position,
      legend.direction = if (legend_bottom) "horizontal" else "vertical",
      legend.box = if (legend_bottom) "horizontal" else "vertical",
      legend.box.just = "left",
      legend.justification = "left",
      legend.title.position = if (legend_bottom) "left" else "top",
      legend.title = element_text(
        family = roll, size = base_size, face = "bold", hjust = 0
      ),
      legend.text = element_text(
        family = roll, size = base_size - 1, margin = margin(l = 2, r = 4)
      ),
      legend.key.size = unit(0.55, "cm"),
      legend.key.spacing.x = unit(if (legend_bottom) 0.35 else 0.2, "cm"),
      legend.key.spacing.y = unit(0.2, "cm"),
      legend.spacing.y = unit(if (legend_bottom) 0 else 1.4, "cm"),
      legend.spacing.x = unit(if (legend_bottom) 1.4 else 0.4, "cm"),
      legend.margin = if (legend_bottom) {
        margin(t = 2, r = 6, b = 2, l = 0)
      } else {
        margin(t = 2, r = 6, b = 2, l = 6)
      },
      legend.box.margin = if (legend_bottom) margin(t = 6, l = 0) else margin(l = 6)
    )
}

# Forest point colour. |β| ≥ 0.1 stays a table flag only (not drawn on plots).
# Navy vs mid-blue were too close at marker size; keep four steps with a
# larger lightness/chroma jump between p < 0.001 and p < 0.01.
p_value_colours <- c(
  "p < 0.001" = "#071A33",
  "p < 0.01" = "#2B7DE0",
  "p < 0.05" = "#9EC9EE",
  "p ≥ 0.05" = "#B0B0B0"
)

p_value_band <- function(p) {
  factor(
    dplyr::case_when(
      is.na(p) ~ NA_character_,
      p < 0.001 ~ "p < 0.001",
      p < 0.01 ~ "p < 0.01",
      p < 0.05 ~ "p < 0.05",
      TRUE ~ "p ≥ 0.05"
    ),
    levels = names(p_value_colours)
  )
}

forest_se_type <- function(td) {
  st <- unique(na.omit(td$se_type))
  if (length(st) == 1L) st else "mixed"
}

v1_coef_subtitle <- function(title, extra = NULL, se_type = "CR1_performer") {
  base <- switch(
    se_type,
    CR1_performer = paste(
      "Colour and bars: CR1 cluster-robust inference (performer clusters, t on G−1).",
      "Bars ±1 SE. β is still OLS. CR2 is infeasible at note grain."
    ),
    OLS = paste(
      "Players averaged out; colour and bars are ordinary OLS.",
      "Bars ±1 SE."
    ),
    paste("Colour and bars follow se_type in the coefficient table. Bars ±1 SE.")
  )
  if (is.null(extra)) base else paste(base, extra)
}

register_times_for_plotmath <- function() {
  # Plotmath measures through the PostScript font list. Alias the installed
  # Times New Roman face so an italic p can be drawn in that family.
  fonts <- names(grDevices::pdfFonts())
  if (!"Times New Roman" %in% fonts) {
    grDevices::pdfFonts("Times New Roman" = grDevices::pdfFonts("Times")[[1]])
  }
}

scale_colour_p_value <- function(se_type = "CR1_performer") {
  register_times_for_plotmath()
  nm <- if (identical(se_type, "OLS")) {
    expression(bold("OLS ") * italic(p) * bold("-value"))
  } else {
    expression(bold("Cluster-robust ") * italic(p))
  }
  scale_colour_manual(
    values = p_value_colours,
    limits = names(p_value_colours),
    labels = c(
      expression(italic(p) < 0.001),
      expression(italic(p) < 0.01),
      expression(italic(p) < 0.05),
      expression(italic(p) >= 0.05)
    ),
    drop = FALSE,
    name = nm
  )
}

plot_v1_coefs <- function(td, title, x_lab) {
  se_type <- forest_se_type(td)
  terms <- layout_v1_coefs(td %>% filter(is.finite(estimate))) %>%
    mutate(
      p_band = p_value_band(p.value),
      section = droplevels(section)
    )
  ggplot(terms, aes(estimate, term_lab, colour = p_band)) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_pointrange(aes(xmin = estimate - std.error, xmax = estimate + std.error)) +
    scale_colour_p_value(se_type) +
    scale_y_discrete() +
    v1_section_facet() +
    labs(
      title = title,
      subtitle = v1_coef_subtitle(title, se_type = se_type),
      x = x_lab,
      y = NULL
    ) +
    v1_forest_theme(10, 8)
}

plot_v1_coefs_by_piece <- function(coefs, title, x_lab) {
  td <- coefs %>%
    filter(slice %in% PIECES, term != "(Intercept)")
  se_type <- forest_se_type(td)
  terms_keep <- unique(td$term)
  laid <- tidyr::crossing(slice = factor(PIECES, levels = PIECES), term = terms_keep) %>%
    left_join(td, by = c("slice", "term")) %>%
    layout_v1_coefs() %>%
    mutate(
      p_band = p_value_band(p.value),
      section = droplevels(section)
    )
  ggplot(laid, aes(estimate, term_lab, colour = p_band)) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_pointrange(aes(xmin = estimate - std.error, xmax = estimate + std.error)) +
    scale_colour_p_value(se_type) +
    scale_y_discrete() +
    v1_section_facet("slice") +
    labs(
      title = title,
      subtitle = v1_coef_subtitle(
        title,
        extra = "Empty row: that level is absent in the piece.",
        se_type = se_type
      ),
      x = x_lab,
      y = NULL
    ) +
    v1_forest_theme(9, 7)
}

organ_display <- function(x) {
  factor(
    dplyr::recode(as.character(x), E = "Emmanuel", Q = "Queens'"),
    levels = c("Emmanuel", "Queens'")
  )
}

# Piece overlay: one forest, several techniques. Shape separates technique;
# colour and interval follow the same p-value scale as the single-technique forests.
plot_v1_technique_forest <- function(td, title, subtitle, x_lab, legend_position = "right") {
  se_type <- forest_se_type(td)
  tech_levels <- levels(td$technique)
  if (is.null(tech_levels)) {
    tech_levels <- unique(as.character(td$technique))
  }
  terms_keep <- unique(td$term)
  laid <- tidyr::crossing(
    slice = factor(PIECES, levels = PIECES),
    term = terms_keep,
    technique = factor(tech_levels, levels = tech_levels)
  ) %>%
    left_join(td, by = c("slice", "term", "technique")) %>%
    layout_v1_coefs() %>%
    forest_interval("ci95") %>%
    mutate(
      p_band = p_value_band(p.value),
      section = droplevels(section),
      # The thesis calls BWV 542a and 542b the Fantasia and the Fugue.
      slice = factor(slice, levels = PIECES, labels = c("Fantasia", "Fugue", "MI", "MIV"))
    )
  # Filled squares (onset asynchrony, pch 15) read larger than circles/diamonds
  # at the same ggplot size; keep them at 3/4 of the other markers.
  overlay_point_size <- 0.8
  overlay_sizes <- setNames(
    ifelse(tech_levels == "Onset asynchrony", overlay_point_size * 0.75, overlay_point_size),
    tech_levels
  )
  ggplot2::ggplot(
    laid,
    ggplot2::aes(
      estimate, term_lab,
      colour = p_band,
      shape = technique,
      size = technique,
      group = technique
    )
  ) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.3) +
    ggplot2::geom_pointrange(
      ggplot2::aes(xmin = .xmin, xmax = .xmax),
      position = ggplot2::position_dodge(width = 0.25),
      linewidth = 0.4
    ) +
    scale_colour_p_value(se_type) +
    ggplot2::scale_shape_manual(
      values = playing_technique_shapes[tech_levels],
      limits = tech_levels,
      drop = FALSE,
      name = "Technique"
    ) +
    ggplot2::scale_size_manual(
      values = overlay_sizes,
      limits = tech_levels,
      drop = FALSE,
      guide = "none"
    ) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(
        order = 1,
        nrow = if (identical(legend_position, "bottom")) 1 else NULL,
        ncol = if (identical(legend_position, "bottom")) NULL else 1,
        override.aes = list(shape = 16, linewidth = 0.5)
      ),
      shape = ggplot2::guide_legend(
        order = 2,
        nrow = if (identical(legend_position, "bottom")) 1 else NULL,
        ncol = if (identical(legend_position, "bottom")) NULL else 1,
        override.aes = list(
          colour = "grey20",
          linewidth = 0.5,
          size = unname(overlay_sizes)
        )
      )
    ) +
    ggplot2::scale_y_discrete() +
    # Three labels per panel, so that the end labels of neighbouring panels
    # do not collide; the unlabelled gridlines keep the finer steps.
    ggplot2::scale_x_continuous(
      breaks = function(lims) if (diff(lims) > 2) c(-1, 0, 1) else c(-0.4, 0, 0.4),
      minor_breaks = function(lims) if (diff(lims) > 2) seq(-1.5, 1.5, 0.5) else seq(-0.6, 0.6, 0.2)
    ) +
    v1_section_facet("slice", pad_section = FALSE) +
    ggplot2::labs(title = title, subtitle = subtitle, x = x_lab, y = NULL) +
    v1_overlay_forest_theme(legend_position = legend_position) +
    if (is.null(subtitle) || !nzchar(subtitle)) {
      ggplot2::theme(plot.subtitle = ggplot2::element_blank())
    } else {
      ggplot2::theme()
    }
}

plot_v1_coefs_by_piece_organ <- function(coefs, title, x_lab) {
  td <- coefs %>%
    filter(slice %in% PIECES, term != "(Intercept)")
  se_type <- forest_se_type(td)
  terms_keep <- unique(td$term)
  laid <- tidyr::crossing(
    slice = factor(PIECES, levels = PIECES),
    organ = factor(c("E", "Q"), levels = c("E", "Q")),
    term = terms_keep
  ) %>%
    left_join(td, by = c("slice", "organ", "term")) %>%
    layout_v1_coefs() %>%
    mutate(
      p_band = p_value_band(p.value),
      organ_lab = organ_display(organ)
    )
  ggplot(laid, aes(estimate, term_lab, colour = p_band)) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_pointrange(aes(xmin = estimate - std.error, xmax = estimate + std.error)) +
    scale_colour_p_value(se_type) +
    scale_y_discrete() +
    facet_grid(organ_lab ~ slice) +
    labs(
      title = title,
      subtitle = v1_coef_subtitle(
        title,
        extra = paste(
          "Same piece-level predictor z-scores in both organs.",
          "Empty row: that level is absent in the piece × organ."
        ),
        se_type = se_type
      ),
      x = x_lab,
      y = NULL
    ) +
    v1_forest_theme(8, 6)
}

cadence_event_counts <- function(d) {
  cad <- d %>% filter(is_cadence == 1)
  tibble(
    n_cadence_notes = nrow(cad),
    n_cadence_events = as.integer(n_distinct(cad$movement, cad$onset_beat)),
    pct_cadence_notes = 100 * nrow(cad) / nrow(d)
  )
}

glance_row <- function(fit_obj, slice, grain, n_extra = tibble()) {
  bind_cols(
    tibble(
      slice = slice,
      grain = grain,
      n = fit_obj$n,
      se_type = fit_obj$se_type[[1]],
      n_clusters = fit_obj$n_clusters
    ),
    n_extra,
    fit_obj$glance %>%
      select(r.squared, adj.r.squared, sigma, statistic, p.value, df, df.residual)
  )
}

predictor_firsts <- function() {
  c(
    "is_on_beat", "metrical_beat_f", "log_duration_beat", "is_in_chord",
    "iso_run_f", "ascending_next", "descending_next", "leap_semitones",
    "leap_missing", "note_after_rest",
    "phrase_l1_position",
    "phrase_l1_is_start", "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
    "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
    "in_diminished_chord", "is_cadence"
  )
}

average_score_notes <- function(fit_notes, dv) {
  fit_notes %>%
    group_by(movement, organ, onset_beat, pitch_score, duration_beat, voice_f) %>%
    summarise(
      "{dv}" := mean(.data[[dv]]),
      n_performances = n(),
      across(all_of(predictor_firsts()), first),
      .groups = "drop"
    )
}

average_score_chords <- function(fit_notes, dv, event_beat_col) {
  extra <- intersect("n_pitches", names(fit_notes))
  fit_notes %>%
    group_by(movement, organ, .data[[event_beat_col]], voice_f) %>%
    summarise(
      "{dv}" := mean(.data[[dv]]),
      n_performances = n(),
      across(all_of(c(predictor_firsts(), extra)), first),
      onset_beat = first(onset_beat),
      .groups = "drop"
    )
}

write_v1_three_tables <- function(
  fit_notes,
  dv,
  file_prefix,
  grain,
  titles,
  x_lab,
  chord_grain = FALSE,
  event_beat_col = "onset_beat",
  n_before_cut,
  n_dropped_cut,
  pct_dropped_cut,
  audit_by_piece
) {
  warn_composer_style_pool(paste(file_prefix, "pooled"))
  fit_a <- fit_v1(
    fit_notes, "pooled_notes", dv,
    include_movement = TRUE,
    chord_grain = chord_grain,
    cluster = TRUE
  )

  if (chord_grain) {
    avg_notes <- average_score_chords(fit_notes, dv, event_beat_col)
    avg_grain <- "score_chord_x_organ"
  } else {
    avg_notes <- average_score_notes(fit_notes, dv)
    avg_grain <- "score_note_x_organ"
  }
  fit_b <- fit_v1(
    avg_notes, "averaged_notes", dv,
    include_movement = TRUE,
    chord_grain = chord_grain,
    cluster = FALSE
  )

  piece_fits <- map(PIECES, function(pc) {
    fit_v1(
      filter(fit_notes, movement == pc),
      pc,
      dv,
      include_movement = FALSE,
      chord_grain = chord_grain,
      cluster = TRUE
    )
  })
  names(piece_fits) <- PIECES

  organ_fits <- list()
  for (pc in PIECES) {
    piece_df <- filter(fit_notes, movement == pc)
    scales <- v1_z_scales(piece_df, dv, chord_grain = chord_grain)
    for (og in c("E", "Q")) {
      d <- filter(piece_df, organ == og)
      key <- paste(pc, og, sep = "_")
      organ_fits[[key]] <- fit_v1(
        d, pc, dv,
        include_movement = FALSE,
        chord_grain = chord_grain,
        cluster = TRUE,
        scales = scales
      )
      organ_fits[[key]]$tidy$organ <- og
    }
  }

  cadence_n <- bind_rows(
    cadence_event_counts(fit_notes) %>% mutate(slice = "pooled_notes"),
    cadence_event_counts(avg_notes) %>% mutate(slice = "averaged_notes"),
    map_dfr(PIECES, function(pc) {
      cadence_event_counts(filter(fit_notes, movement == pc)) %>%
        mutate(slice = pc)
    })
  )
  write_csv(cadence_n, output_model("analyses", paste0(file_prefix, "_cadence_n_events.csv")))

  glances <- bind_rows(
    glance_row(
      fit_a, "pooled_notes", grain,
      tibble(
        n_before_outlier_cut = n_before_cut,
        n_dropped_abs_gt_cut = n_dropped_cut,
        pct_dropped_abs_gt_cut = pct_dropped_cut,
        dropped_one_level_factors = paste(fit_a$drop_terms, collapse = ";")
      )
    ),
    glance_row(
      fit_b, "averaged_notes", avg_grain,
      tibble(
        n_before_outlier_cut = NA_real_,
        n_dropped_abs_gt_cut = NA_real_,
        pct_dropped_abs_gt_cut = NA_real_,
        dropped_one_level_factors = paste(fit_b$drop_terms, collapse = ";")
      )
    ),
    map2_dfr(piece_fits, PIECES, function(ft, pc) {
      dropped <- audit_by_piece %>% filter(movement == pc)
      glance_row(
        ft, pc, grain,
        tibble(
          n_before_outlier_cut = dropped$n_before_cut,
          n_dropped_abs_gt_cut = dropped$n_dropped_cut,
          pct_dropped_abs_gt_cut = dropped$pct_dropped,
          dropped_one_level_factors = paste(ft$drop_terms, collapse = ";")
        )
      )
    })
  ) %>%
    left_join(cadence_n, by = "slice")

  coefs <- bind_rows(
    fit_a$tidy,
    fit_b$tidy,
    map_dfr(piece_fits, "tidy")
  ) %>%
    left_join(cadence_n, by = "slice") %>%
    mutate(
      n_cadence_notes = if_else(term == "is_cadence", n_cadence_notes, NA_integer_),
      n_cadence_events = if_else(term == "is_cadence", n_cadence_events, NA_integer_),
      pct_cadence_notes = if_else(term == "is_cadence", pct_cadence_notes, NA_real_)
    )

  write_csv(glances, output_model("analyses", paste0(file_prefix, "_glance.csv")))
  write_csv(coefs, output_model("analyses", paste0(file_prefix, "_coefs.csv")))
  write_csv(
    coefs %>% filter(noticeable),
    output_model("analyses", paste0(file_prefix, "_coefs_noticeable.csv"))
  )

  cadence_n_organ <- purrr::map_dfr(c("E", "Q"), function(og) {
    purrr::map_dfr(PIECES, function(pc) {
      cadence_event_counts(filter(fit_notes, movement == pc, organ == og)) %>%
        mutate(slice = pc, organ = og)
    })
  })
  organ_glances <- purrr::imap_dfr(organ_fits, function(ft, key) {
    pc <- ft$tidy$slice[[1]]
    og <- ft$tidy$organ[[1]]
    glance_row(
      ft, paste(pc, og, sep = "_"), grain,
      tibble(
        piece = pc,
        organ = og,
        dropped_one_level_factors = paste(ft$drop_terms, collapse = ";")
      )
    )
  }) %>%
    left_join(cadence_n_organ, by = c("piece" = "slice", "organ"))
  organ_coefs <- purrr::map_dfr(organ_fits, "tidy") %>%
    left_join(cadence_n_organ, by = c("slice", "organ")) %>%
    mutate(
      n_cadence_notes = if_else(term == "is_cadence", n_cadence_notes, NA_integer_),
      n_cadence_events = if_else(term == "is_cadence", n_cadence_events, NA_integer_),
      pct_cadence_notes = if_else(term == "is_cadence", pct_cadence_notes, NA_real_)
    )
  write_csv(
    organ_glances,
    output_model("analyses", paste0(file_prefix, "_glance_by_organ.csv"))
  )
  write_csv(
    organ_coefs,
    output_model("analyses", paste0(file_prefix, "_coefs_by_organ.csv"))
  )

  save_v1_forest(
    paste0(file_prefix, "_coefs_pooled_notes.png"),
    plot_v1_coefs(fit_a$tidy, titles$pooled, x_lab),
    width = 11,
    height = 12.5
  )
  save_v1_forest(
    paste0(file_prefix, "_coefs_averaged_notes.png"),
    plot_v1_coefs(fit_b$tidy, titles$averaged, x_lab),
    width = 11,
    height = 12.5
  )
  save_v1_forest(
    paste0(file_prefix, "_coefs_by_piece.png"),
    plot_v1_coefs_by_piece(coefs, titles$by_piece, x_lab),
    width = 15,
    height = 14
  )
  organ_title <- if (!is.null(titles$by_piece_organ)) {
    titles$by_piece_organ
  } else {
    paste(titles$by_piece, "· Emmanuel vs Queens'")
  }
  ggsave(
    output_fig("analyses", paste0(file_prefix, "_coefs_by_piece_organ.png")),
    plot_v1_coefs_by_piece_organ(organ_coefs, organ_title, x_lab),
    width = 15,
    height = 16,
    dpi = 150
  )

  list(
    glances = glances,
    coefs = coefs,
    cadence_n = cadence_n,
    fit_a = fit_a,
    fit_b = fit_b,
    piece_fits = piece_fits,
    organ_coefs = organ_coefs,
    organ_glances = organ_glances
  )
}
