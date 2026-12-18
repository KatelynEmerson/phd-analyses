# Collinearity diagnostics for v1 score-feature models.
# Four complete-case samples × piece + pooled. No outcome regressions.
#
# Families
#   ioi          — notes with log_note_relative_tempo (IOI, not IBI; faster +, slower −)
#   articulation — abutted notes; DV gap_pct_of_ioi (overlegato +, gap −)
#   onset_asynchrony / offset_asynchrony — one highest-pitch row per chord event
#
# Same skeleton as the forests (analyses/_score_feature_v1_helpers.R):
#   on-beat + metrical beat 1–4 (ref 1); log written duration;
#   iso-run factor (ref interior; drop multi); SATB–Pedal (drop voice_f other);
#   Ascending-next + Descending-next + leap_missing + note_after_rest;
#   phrase position, start, four peak/valley flags (no rel_height);
#   diminished; cadence PAC/IAC vs none; in-chord or n_pitches.
# No organ dummy; no is_pedal. Pooled also includes movement.
# Outlier cuts are reported as tails, not applied (see score_feature_vif.R
# for dummy VIF on the fitted samples).
#
# Thresholds to inspect later: |r| ≥ 0.5 / drop twins ≥ 0.8; GVIF ≥ 5 / 10.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/composer_style_pool_caution.R")
source("analyses/_score_feature_v1_helpers.R")

FAMILIES <- c("ioi", "articulation", "onset_asynchrony", "offset_asynchrony")
if (nzchar(Sys.getenv("COLLINEARITY_FAMILIES"))) {
  FAMILIES <- strsplit(Sys.getenv("COLLINEARITY_FAMILIES"), ",", fixed = TRUE)[[1]]
}

FEATURE_COLS <- c(
  "movement", "organ", "performance", "onset_beat", "offset_beat", "pitch_score",
  "score_gap_beat", "gap_pct_of_ioi", "log_note_relative_tempo", "duration_beat",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

recode_collinearity_predictors <- function(
  df,
  beat_on_col = "onset_is_on_beat",
  beat_f_col = "onset_metrical_beat"
) {
  recode_v1_predictors(df, beat_on_col, beat_f_col) %>%
    mutate(
      n_pitches_onset = as.numeric(onset_asynchrony_n_pitches),
      n_pitches_offset = as.numeric(offset_asynchrony_n_pitches),
      onset_spread_pct_crotchet = 100 * onset_asynchrony_spread_sec / performance_sec_per_beat,
      offset_spread_pct_crotchet = 100 * offset_asynchrony_spread_sec / performance_sec_per_beat
    )
}

highest_pitch_per_event <- function(df, beat_col) {
  df %>%
    group_by(performance, .data[[beat_col]]) %>%
    slice_max(order_by = pitch_score, n = 1, with_ties = FALSE) %>%
    ungroup()
}

prepare_family <- function(df, family) {
  n_member_notes <- NA_integer_
  grain <- "note"
  if (identical(family, "articulation")) {
    recoded <- recode_collinearity_predictors(df)
    started <- recoded %>% filter_interpretation_abutted_articulation()
    with_dv <- started %>% filter(is.finite(gap_pct_of_ioi))
    dv_name <- "gap_pct_of_ioi"
    chord_name <- "is_in_chord"
  } else if (identical(family, "ioi")) {
    recoded <- recode_collinearity_predictors(df)
    started <- recoded
    with_dv <- started %>% filter(is.finite(log_note_relative_tempo))
    dv_name <- "log_note_relative_tempo"
    chord_name <- "is_in_chord"
  } else if (identical(family, "onset_asynchrony")) {
    recoded <- recode_collinearity_predictors(df)
    members <- recoded %>% filter(is.finite(onset_asynchrony_spread_sec))
    n_member_notes <- nrow(members)
    started <- highest_pitch_per_event(members, "onset_beat")
    with_dv <- started %>%
      filter(is.finite(onset_spread_pct_crotchet), n_pitches_onset >= 2)
    dv_name <- "onset_spread_pct_crotchet"
    chord_name <- "n_pitches_onset"
    grain <- "chord"
  } else if (identical(family, "offset_asynchrony")) {
    recoded <- recode_collinearity_predictors(
      df, "offset_is_on_beat", "offset_metrical_beat"
    )
    members <- recoded %>% filter(is.finite(offset_asynchrony_spread_sec))
    n_member_notes <- nrow(members)
    started <- highest_pitch_per_event(members, "offset_beat")
    with_dv <- started %>%
      filter(is.finite(offset_spread_pct_crotchet), n_pitches_offset >= 2)
    dv_name <- "offset_spread_pct_crotchet"
    chord_name <- "n_pitches_offset"
    grain <- "chord"
  } else {
    stop("Unknown family: ", family)
  }

  pred_keep <- c(
    "is_on_beat", "metrical_beat_f", "log_duration_beat", chord_name,
    "iso_run_f", "voice_f", "ascending_next", "descending_next",
    "leap_missing", "note_after_rest",
    "phrase_l1_position", "phrase_l1_is_start",
    "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
    "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
    "in_diminished_chord", "is_cadence"
  )
  complete <- with_dv %>%
    filter(if_all(all_of(pred_keep), ~ !is.na(.x))) %>%
    filter(is.finite(.data[[dv_name]])) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role()

  list(
    family = family,
    grain = grain,
    dv_name = dv_name,
    chord_name = chord_name,
    pred_keep = pred_keep,
    n_member_notes = n_member_notes,
    n_started = nrow(started),
    n_with_dv = nrow(with_dv),
    started = started,
    with_dv = with_dv,
    complete = complete
  )
}

# Main effects from ~ . plus the on-beat × beat interactions used in v1.
v1_metre_design <- function(preds) {
  if (all(c("is_on_beat", "metrical_beat_f") %in% names(preds))) {
    ~ . + is_on_beat:metrical_beat_f
  } else {
    ~ .
  }
}

predictor_frame <- function(sample, include_movement = FALSE) {
  df <- sample$complete
  out <- tibble(
    is_on_beat = df$is_on_beat,
    metrical_beat_f = df$metrical_beat_f,
    log_duration_beat = df$log_duration_beat,
    chord = df[[sample$chord_name]],
    iso_run_f = df$iso_run_f,
    voice_f = df$voice_f,
    ascending_next = df$ascending_next,
    descending_next = df$descending_next,
    leap_missing = df$leap_missing,
    note_after_rest = df$note_after_rest,
    phrase_l1_position = df$phrase_l1_position,
    phrase_l1_is_start = df$phrase_l1_is_start,
    phrase_l1_is_primary_peak = df$phrase_l1_is_primary_peak,
    phrase_l1_is_primary_valley = df$phrase_l1_is_primary_valley,
    phrase_l1_is_secondary_peak = df$phrase_l1_is_secondary_peak,
    phrase_l1_is_secondary_valley = df$phrase_l1_is_secondary_valley,
    in_diminished_chord = df$in_diminished_chord,
    is_cadence = df$is_cadence
  )
  if (include_movement) {
    out$movement <- df$movement
  }
  out <- droplevels(as.data.frame(out))
  if ("interior" %in% levels(out$iso_run_f)) {
    out$iso_run_f <- relevel(out$iso_run_f, ref = "interior")
  }
  out
}

drop_zero_var <- function(mm) {
  keep <- apply(mm, 2, function(col) sd(col) > 1e-10)
  keep[1] <- TRUE
  mm[, keep, drop = FALSE]
}

vif_from_model_matrix <- function(mm) {
  mm <- drop_zero_var(mm)
  cols <- colnames(mm)[-1]
  tibble(
    term = cols,
    vif = map_dbl(cols, function(cn) {
      j <- match(cn, colnames(mm))
      y <- mm[, j]
      others <- mm[, -j, drop = FALSE]
      fit <- try(lm(y ~ others - 1), silent = TRUE)
      if (inherits(fit, "try-error")) {
        return(NA_real_)
      }
      r2 <- summary(fit)$r.squared
      if (!is.finite(r2) || r2 >= 1) {
        return(Inf)
      }
      1 / (1 - r2)
    })
  )
}

rank_check <- function(mm) {
  mm <- drop_zero_var(mm)
  qr_fit <- qr(mm)
  tibble(
    n_columns = ncol(mm),
    rank = qr_fit$rank,
    rank_deficit = ncol(mm) - qr_fit$rank,
    condition_number = kappa(mm, exact = TRUE)
  )
}

pairwise_spearman <- function(mm) {
  mm <- drop_zero_var(mm)
  x <- mm[, -1, drop = FALSE]
  cor(x, method = "spearman", use = "pairwise.complete.obs")
}

dv_quantiles <- function(x) {
  probs <- c(0, 0.001, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 0.999, 1)
  tibble(
    quantile = paste0("p", format(probs * 100, trim = TRUE, scientific = FALSE)),
    value = as.numeric(quantile(x, probs = probs, na.rm = TRUE, names = FALSE))
  )
}

tail_rule <- function(family, x) {
  if (identical(family, "articulation")) {
    tibble(
      rule = "abs(gap_pct_of_ioi) > 80",
      n_beyond = sum(abs(x) > 80, na.rm = TRUE),
      pct_beyond = 100 * mean(abs(x) > 80, na.rm = TRUE)
    )
  } else if (identical(family, "ioi")) {
    tibble(
      rule = "abs(log_note_relative_tempo) > 0.8",
      n_beyond = sum(abs(x) > 0.8, na.rm = TRUE),
      pct_beyond = 100 * mean(abs(x) > 0.8, na.rm = TRUE)
    )
  } else {
    tibble(
      rule = "spread_pct_crotchet > 80",
      n_beyond = sum(x > 80, na.rm = TRUE),
      pct_beyond = 100 * mean(x > 80, na.rm = TRUE)
    )
  }
}

plot_heatmap <- function(cor_mat, title) {
  labs <- colnames(cor_mat)
  long <- as_tibble(cor_mat, rownames = "x") %>%
    pivot_longer(-x, names_to = "y", values_to = "r") %>%
    mutate(
      x = factor(x, levels = labs),
      y = factor(y, levels = rev(labs))
    )
  ggplot(long, aes(x, y, fill = r)) +
    geom_tile() +
    scale_fill_gradient2(
      low = "#3B4CC0", mid = "white", high = "#B40426",
      midpoint = 0, limits = c(-1, 1), name = "Spearman r"
    ) +
    coord_fixed() +
    labs(title = title, x = NULL, y = NULL) +
    theme_bw(base_size = 8) +
    theme(
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
      panel.grid = element_blank()
    )
}

na_drop_counts <- function(with_dv, pred_keep) {
  map_dfr(pred_keep, function(col) {
    tibble(
      predictor = col,
      n_na = sum(is.na(with_dv[[col]])),
      pct_na = 100 * mean(is.na(with_dv[[col]]))
    )
  })
}

dv_predictor_r <- function(sample, include_movement = FALSE) {
  preds <- predictor_frame(sample, include_movement = include_movement)
  drop_terms <- one_level_factors(
    preds, c("voice_f", "iso_run_f", "metrical_beat_f", "movement")
  )
  if (length(drop_terms)) {
    preds <- preds[, setdiff(names(preds), drop_terms), drop = FALSE]
  }
  mm <- drop_zero_var(model.matrix(v1_metre_design(preds), data = preds))
  y <- sample$complete[[sample$dv_name]]
  terms <- colnames(mm)[-1]
  tibble(
    term = terms,
    spearman_r_with_dv = map_dbl(terms, function(cn) {
      suppressWarnings(cor(y, mm[, cn], method = "spearman"))
    })
  )
}

HEAVY <- !identical(Sys.getenv("COLLINEARITY_LIGHT"), "1")

message("Reading interpretation note features…")
df <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)

audit_rows <- list()
vif_rows <- list()
rank_rows <- list()
pair_rows <- list()
dv_q_rows <- list()
tail_rows <- list()
na_rows <- list()
dv_r_rows <- list()
level_rows <- list()
rest_pair_rows <- list()

for (family in FAMILIES) {
  message("Family: ", family)
  sample_all <- prepare_family(df, family)
  slices <- c(as.list(PIECES), list("pooled"))

  heat_piece_plots <- list()

  for (slice in slices) {
    if (identical(slice, "pooled")) {
      warn_composer_style_pool(
        "collinearity diagnostics (complete-case design matrix, not a fitted DV model)"
      )
      sample <- sample_all
      include_movement <- TRUE
    } else {
      sample <- prepare_family(filter(df, movement == slice), family)
      include_movement <- FALSE
    }

    preds <- predictor_frame(sample, include_movement = include_movement)
    drop_terms <- one_level_factors(
      preds, c("voice_f", "iso_run_f", "metrical_beat_f", "movement")
    )
    if (length(drop_terms)) {
      preds <- preds[, setdiff(names(preds), drop_terms), drop = FALSE]
    }
    mm <- model.matrix(v1_metre_design(preds), data = preds)
    cor_mat <- pairwise_spearman(mm)
    rank_tbl <- rank_check(mm)
    y <- sample$complete[[sample$dv_name]]

    if (HEAVY) {
      vif_rows[[length(vif_rows) + 1]] <- vif_from_model_matrix(mm) %>%
        mutate(family = family, slice = slice, .before = 1)
    }

    audit_rows[[length(audit_rows) + 1]] <- tibble(
      family = family,
      slice = slice,
      grain = sample$grain,
      n_member_notes = sample$n_member_notes,
      n_started = sample$n_started,
      n_with_dv = sample$n_with_dv,
      n_complete_predictors = nrow(sample$complete),
      pct_kept_of_started = 100 * nrow(sample$complete) / sample$n_started,
      pct_kept_of_with_dv = 100 * nrow(sample$complete) / sample$n_with_dv
    )
    rank_rows[[length(rank_rows) + 1]] <- rank_tbl %>%
      mutate(family = family, slice = slice, .before = 1)
    long_r <- as_tibble(cor_mat, rownames = "x") %>%
      pivot_longer(-x, names_to = "y", values_to = "spearman_r") %>%
      filter(x < y)
    pair_rows[[length(pair_rows) + 1]] <- long_r %>%
      filter(abs(spearman_r) >= 0.5) %>%
      mutate(family = family, slice = slice, .before = 1)
    rest_pair_rows[[length(rest_pair_rows) + 1]] <- long_r %>%
      filter(
        grepl("leap_missing|note_after_rest", x) |
          grepl("leap_missing|note_after_rest", y)
      ) %>%
      mutate(family = family, slice = slice, .before = 1)
    dv_q_rows[[length(dv_q_rows) + 1]] <- dv_quantiles(y) %>%
      mutate(family = family, slice = slice, dv = sample$dv_name, .before = 1)
    tail_rows[[length(tail_rows) + 1]] <- tail_rule(family, y) %>%
      mutate(family = family, slice = slice, .before = 1)
    na_rows[[length(na_rows) + 1]] <- na_drop_counts(sample$with_dv, sample$pred_keep) %>%
      mutate(family = family, slice = slice, .before = 1)
    dv_r_rows[[length(dv_r_rows) + 1]] <- dv_predictor_r(sample, include_movement) %>%
      mutate(family = family, slice = slice, .before = 1)
    level_rows[[length(level_rows) + 1]] <- bind_rows(
      count(sample$complete, level = iso_run_f, name = "n") %>%
        mutate(variable = "iso_run_f"),
      count(sample$complete, level = voice_f, name = "n") %>%
        mutate(variable = "voice_f"),
      count(sample$complete, level = factor(is_cadence), name = "n") %>%
        mutate(variable = "is_cadence"),
      count(sample$complete, level = factor(leap_missing), name = "n") %>%
        mutate(variable = "leap_missing"),
      count(sample$complete, level = factor(note_after_rest), name = "n") %>%
        mutate(variable = "note_after_rest")
    ) %>%
      mutate(family = family, slice = slice, .before = 1)

    ttl <- paste0(family, " · ", slice)
    p_heat <- plot_heatmap(cor_mat, ttl)
    if (!identical(slice, "pooled")) {
      heat_piece_plots[[slice]] <- p_heat
    } else {
      ggsave(
        output_fig("analyses", paste0("collinearity_heatmap_", family, "_pooled.png")),
        p_heat,
        width = 11,
        height = 10,
        dpi = 150
      )
    }
  }

  p_grid <- cowplot::plot_grid(
    plotlist = heat_piece_plots[PIECES],
    ncol = 2
  )
  ggsave(
    output_fig("analyses", paste0("collinearity_heatmap_", family, "_by_piece.png")),
    p_grid,
    width = 14,
    height = 14,
    dpi = 150
  )
}

audit <- bind_rows(audit_rows)
rank <- bind_rows(rank_rows)
pairs <- bind_rows(pair_rows)
dv_q <- bind_rows(dv_q_rows)
tails <- bind_rows(tail_rows)
nas <- bind_rows(na_rows)
dv_r <- bind_rows(dv_r_rows)
levels <- bind_rows(level_rows)

write_csv(audit, output_audit("analyses", "collinearity_sample_audit.csv"))
write_csv(nas, output_audit("analyses", "collinearity_predictor_na.csv"))
write_csv(levels, output_audit("analyses", "collinearity_factor_counts.csv"))
write_csv(rank, output_summary("analyses", "collinearity_rank_check.csv"))
write_csv(pairs, output_summary("analyses", "collinearity_pairs_r50.csv"))
write_csv(dv_q, output_summary("analyses", "collinearity_dv_quantiles.csv"))
write_csv(tails, output_summary("analyses", "collinearity_dv_tail_rules.csv"))
write_csv(dv_r, output_summary("analyses", "collinearity_dv_predictor_r.csv"))

rest_pairs <- bind_rows(rest_pair_rows) %>%
  arrange(family, slice, desc(abs(spearman_r)))
write_csv(rest_pairs, output_summary("analyses", "collinearity_rest_flag_pairs.csv"))

if (HEAVY) {
  vif <- bind_rows(vif_rows)
  write_csv(vif, output_summary("analyses", "collinearity_vif.csv"))
  high_vif <- vif %>%
    filter(is.infinite(vif) | vif >= 5) %>%
    arrange(family, slice, desc(vif))
  write_csv(high_vif, output_summary("analyses", "collinearity_vif_ge5.csv"))
} else {
  high_vif <- tibble()
}

message("Wrote collinearity tables and heatmaps under output/analyses/.")
print(audit, n = Inf)
print(rank, n = Inf)
print(tails, n = Inf)
message("Rest-flag pairs with |r| ≥ 0.5 (note before rest = leap_missing):")
print(
  rest_pairs %>%
    filter(abs(spearman_r) >= 0.5) %>%
    mutate(spearman_r = round(spearman_r, 3)),
  n = Inf
)
message("Strongest rest-flag pair per family × slice:")
print(
  rest_pairs %>%
    group_by(family, slice) %>%
    slice_max(abs(spearman_r), n = 3, with_ties = FALSE) %>%
    ungroup() %>%
    mutate(spearman_r = round(spearman_r, 3)),
  n = Inf
)
if (HEAVY && nrow(high_vif)) {
  print(high_vif, n = 80)
} else if (HEAVY) {
  message("No VIF ≥ 5.")
}
