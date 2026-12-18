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
# Comparison of the constrained unsigned |Δpitch| term with v1
# Ascending-next and Descending-next. Does not replace those predictors.
#
# Same samples and controls as the piece forests (table c): IOI, articulation,
# onset spread, offset spread. By piece, CR1 on performer.
#
# Outgoing step is reconstructed on the score-voice attack stream:
#   signed = next attack pitch − this pitch (+ = ascending, − = descending).
#   Rests stay missing, then filled 0 with leap_missing, as in v1.
#   The collapse keeps score_row_key. A restored note (n9xxx) shares its
#   onset and pitch with an original note, usually Pedal with Tenor, and
#   the two do not share a next interval. Dropping the key mixes those
#   signs and the unique value becomes missing.
# Unsigned size is exactly ascending semitones + descending semitones, so
#   leap_z  <=>  constrain β_up = β_down
#   leap_z + signed_z  <=>  up and down free
# Direction matters beyond size when that constraint fails. Signed and
# unsigned are not the same column; collinearity is the VIF of the pair
# (and of up vs down) inside the v1 controls.
#
# up_z and down_z are semitones in that direction, divided by SD(|interval|)
# in the piece sample (not centered). 0 = no motion that way. A 1-unit
# slope is SD(outcome) per SD of unsigned interval size, so up and down
# match the scale of leap_z.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

IOI_OUTLIER_CUT <- 0.8
GAP_OUTLIER_CUT <- 80

FEATURE_COLS <- c(
  "performer", "movement", "organ", "performance", "take", "onset_beat", "offset_beat",
  "pitch_score", "duration_beat", "score_gap_beat",
  "gap_pct_of_ioi", "log_note_relative_tempo",
  "n_distinct_pitches_at_onset",
  "onset_asynchrony_n_pitches", "onset_asynchrony_spread_sec",
  "offset_asynchrony_n_pitches", "offset_asynchrony_spread_sec",
  "performance_sec_per_beat",
  "onset_is_on_beat", "onset_metrical_beat",
  "offset_is_on_beat", "offset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice",
  "score_row_key",
  "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

# Same attack stream as add_interpretation_score_voice_intervals().
# Sign is next pitch − this pitch on each voice copy, then the unique value
# across copies of one score note (NA if the copies disagree). score_row_key
# stays in that note, as in summarise_interpretation_score_voices(). Shared
# notes whose strands move by the same size in opposite directions keep an
# unsigned interval and lose the sign; those labels contain ";" and v1 drops
# them. A restored partner is not one of those copies: it has its own key.
signed_outgoing_from_annotations <- function(voice_annotations) {
  attacks <- voice_annotations %>%
    group_by(performance, organ, take, score_voice, score_onset_beat) %>%
    summarise(
      attack_pitch = if_else(
        n_distinct(score_pitch) == 1L,
        as.integer(min(score_pitch)),
        NA_integer_
      ),
      attack_offset_beat = max(score_onset_beat + score_duration_beat, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    group_by(performance, organ, take, score_voice) %>%
    arrange(score_onset_beat, .by_group = TRUE) %>%
    mutate(
      next_pitch = lead(attack_pitch),
      rest_after = !is.na(lead(score_onset_beat)) &
        (lead(score_onset_beat) - attack_offset_beat > interpretation_score_voice_rest_gap),
      signed_part = if_else(
        rest_after | is.na(next_pitch) | is.na(attack_pitch),
        NA_real_,
        as.numeric(next_pitch) - as.numeric(attack_pitch)
      )
    ) %>%
    ungroup() %>%
    select(performance, organ, take, score_voice, score_onset_beat, signed_part)

  voice_annotations %>%
    left_join(
      attacks,
      by = c("performance", "organ", "take", "score_voice", "score_onset_beat")
    ) %>%
    group_by(
      performance, organ, take,
      score_onset_beat, score_duration_beat, score_pitch, score_row_key
    ) %>%
    summarise(
      signed_to_next = interpretation_unique_numeric(signed_part),
      .groups = "drop"
    )
}

attach_signed_outgoing <- function(df) {
  message("Reading notes.csv and rebuilding voice streams for the sign…")
  df_notes <- read_csv("input/notes.csv", show_col_types = FALSE)
  voice_annotations <- bind_rows(
    build_interpretation_542a_voice_annotations(df_notes = df_notes),
    build_interpretation_542b_voice_annotations(df_notes = df_notes),
    build_interpretation_mi_voice_annotations(df_notes = df_notes),
    build_interpretation_miv_voice_annotations(df_notes = df_notes)
  )
  signed <- signed_outgoing_from_annotations(voice_annotations)
  df %>%
    mutate(
      score_onset_beat = round(onset_beat, 8),
      score_duration_beat = round(duration_beat, 8),
      score_pitch = as.integer(round(pitch_score))
    ) %>%
    left_join(
      signed,
      by = c(
        "performance", "organ", "take",
        "score_onset_beat", "score_duration_beat", "score_pitch",
        "score_row_key"
      )
    ) %>%
    select(-score_onset_beat, -score_duration_beat, -score_pitch)
}

audit_signed_match <- function(df) {
  leap <- df$score_voice_interval_to_next_semitones
  signed <- df$signed_to_next
  single <- !is.na(df$score_voice) & !grepl(";", df$score_voice, fixed = TRUE)
  connected <- !is.na(leap)
  single_connected <- single & connected
  tibble(
    n_connected = sum(connected),
    n_single_voice_connected = sum(single_connected),
    n_single_voice_match = sum(
      single_connected & !is.na(signed) & abs(abs(signed) - leap) <= 0.01
    ),
    n_single_voice_signed_na = sum(single_connected & is.na(signed)),
    n_single_voice_magnitude_mismatch = sum(
      single_connected & !is.na(signed) & abs(abs(signed) - leap) > 0.01
    ),
    n_shared_sign_disagreement = sum(
      !single & connected & is.na(signed)
    ),
    n_rest_or_end_but_signed = sum(is.na(leap) & !is.na(signed))
  )
}

fill_signed_like_v1 <- function(df) {
  leap <- df$score_voice_interval_to_next_semitones
  signed <- df$signed_to_next
  # leap_missing rows are filled 0 in v1. Do not keep a cross-rest step.
  signed <- if_else(is.na(leap), 0, signed)
  single <- !is.na(df$score_voice) & !grepl(";", df$score_voice, fixed = TRUE)
  bad <- single & !is.na(leap) & (is.na(signed) | abs(abs(signed) - leap) > 0.01)
  if (any(bad, na.rm = TRUE)) {
    stop(
      "Signed outgoing interval does not match unsigned |Δpitch| on ",
      sum(bad, na.rm = TRUE), " single-voice notes."
    )
  }
  # Shared strands that disagree on sign stay missing. v1 drops those labels.
  signed <- if_else(is.na(signed), 0, signed)
  df %>%
    mutate(
      signed_semitones = signed,
      up_semitones = pmax(signed, 0),
      down_semitones = pmax(-signed, 0)
    )
}

message("Reading interpretation note features…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES) %>%
  attach_signed_outgoing()

signed_audit <- audit_signed_match(raw)
write_csv(signed_audit, output_audit("analyses", "signed_interval_reconstruction_audit.csv"))
print(signed_audit)
if (signed_audit$n_single_voice_magnitude_mismatch > 0 ||
    signed_audit$n_single_voice_signed_na > 0) {
  stop("Signed interval reconstruction does not match unsigned magnitude.")
}

raw <- fill_signed_like_v1(raw)

prepare_family_notes <- function(df, family) {
  if (identical(family, "articulation")) {
    recoded <- recode_v1_predictors(df) %>%
      filter_interpretation_abutted_articulation() %>%
      filter(is.finite(gap_pct_of_ioi))
    dv <- "gap_pct_of_ioi"
    chord <- FALSE
    recoded <- recoded %>%
      filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
      filter_labelled_voice() %>%
      filter_iso_run_single_role() %>%
      filter(abs(.data[[dv]]) <= GAP_OUTLIER_CUT)
  } else if (identical(family, "ioi")) {
    recoded <- recode_v1_predictors(df) %>%
      filter(is.finite(log_note_relative_tempo))
    dv <- "log_note_relative_tempo"
    chord <- FALSE
    recoded <- recoded %>%
      filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
      filter_labelled_voice() %>%
      filter_iso_run_single_role() %>%
      filter(abs(.data[[dv]]) <= IOI_OUTLIER_CUT)
  } else if (identical(family, "onset_asynchrony")) {
    members <- df %>%
      filter(is.finite(onset_asynchrony_spread_sec)) %>%
      mutate(
        n_pitches = as.numeric(onset_asynchrony_n_pitches),
        spread_pct_crotchet = 100 * onset_asynchrony_spread_sec / performance_sec_per_beat
      )
    recoded <- recode_v1_predictors(members)
    recoded$n_pitches <- members$n_pitches
    recoded$spread_pct_crotchet <- members$spread_pct_crotchet
    dv <- "spread_pct_crotchet"
    chord <- TRUE
    recoded <- highest_pitch_per_event(recoded, "onset_beat") %>%
      filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
      filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
      filter_labelled_voice() %>%
      filter_iso_run_single_role()
  } else if (identical(family, "offset_asynchrony")) {
    members <- df %>%
      filter(is.finite(offset_asynchrony_spread_sec)) %>%
      mutate(
        n_pitches = as.numeric(offset_asynchrony_n_pitches),
        spread_pct_crotchet = 100 * offset_asynchrony_spread_sec / performance_sec_per_beat
      )
    recoded <- recode_v1_predictors(
      members, "offset_is_on_beat", "offset_metrical_beat"
    )
    recoded$n_pitches <- members$n_pitches
    recoded$spread_pct_crotchet <- members$spread_pct_crotchet
    dv <- "spread_pct_crotchet"
    chord <- TRUE
    recoded <- highest_pitch_per_event(recoded, "offset_beat") %>%
      filter(is.finite(spread_pct_crotchet), n_pitches >= 2) %>%
      filter(if_all(all_of(PRED_KEEP_CHORD), ~ !is.na(.x))) %>%
      filter_labelled_voice() %>%
      filter_iso_run_single_role()
  } else {
    stop("Unknown family: ", family)
  }
  list(family = family, df = recoded, dv = dv, chord = chord)
}

spec_formula <- function(mf, chord_grain, interval_terms) {
  drop_terms <- one_level_factors(
    mf, c("voice_f", "iso_run_f", "metrical_beat_f", "movement")
  )
  base <- v1_formula(
    include_movement = FALSE,
    chord_grain = chord_grain,
    drop_terms = c(
      drop_terms, "leap_z", "ascending_next_z", "descending_next_z"
    )
  )
  update(base, reformulate(c(".", interval_terms)))
}

term_vif <- function(fit, term) {
  mm <- stats::model.matrix(fit)
  if (!term %in% colnames(mm)) {
    return(NA_real_)
  }
  y <- mm[, term]
  others <- mm[, setdiff(colnames(mm), term), drop = FALSE]
  r2 <- summary(stats::lm(y ~ others - 1))$r.squared
  if (!is.finite(r2) || r2 >= 1 - 1e-12) {
    return(Inf)
  }
  1 / (1 - r2)
}

wald_diff <- function(fit, cluster, term_a, term_b) {
  empty <- tibble(
    up_minus_down = NA_real_,
    up_minus_down_se = NA_real_,
    up_minus_down_p = NA_real_
  )
  b <- stats::coef(fit)
  b <- b[is.finite(b)]
  V <- sandwich::vcovCL(fit, cluster = cluster, type = "HC1")
  nm <- colnames(V)
  if (!all(c(term_a, term_b) %in% nm)) {
    return(empty)
  }
  b <- b[nm]
  L <- rep(0, length(nm))
  names(L) <- nm
  L[term_a] <- 1
  L[term_b] <- -1
  est <- sum(L * b)
  se <- sqrt(as.numeric(t(L) %*% V %*% L))
  df <- nlevels(droplevels(factor(cluster))) - 1
  stat <- est / se
  tibble(
    up_minus_down = est,
    up_minus_down_se = se,
    up_minus_down_p = as.numeric(2 * stats::pt(-abs(stat), df = df))
  )
}

pull_term <- function(td, term, prefix) {
  row <- td %>% filter(.data$term == .env$term)
  if (nrow(row) != 1L) {
    return(tibble(
      "{prefix}_beta" := NA_real_,
      "{prefix}_se" := NA_real_,
      "{prefix}_p" := NA_real_,
      "{prefix}_lo" := NA_real_,
      "{prefix}_hi" := NA_real_
    ))
  }
  tibble(
    "{prefix}_beta" := row$estimate,
    "{prefix}_se" := row$std.error,
    "{prefix}_p" := row$p.value,
    "{prefix}_lo" := row$conf.low,
    "{prefix}_hi" := row$conf.high
  )
}

fit_piece_specs <- function(piece_df, dv, chord, slice) {
  if (any(abs(
    piece_df$leap_semitones - (piece_df$up_semitones + piece_df$down_semitones)
  ) > 0.01)) {
    stop("Ascending + descending semitones do not recover |interval| in ", slice)
  }
  sd_leap <- stats::sd(piece_df$leap_semitones)
  if (!is.finite(sd_leap) || sd_leap < 1e-8) {
    stop("Interval SD is zero in ", slice)
  }
  mf <- prepare_v1_model_frame(piece_df, dv, chord_grain = chord)
  mf$signed_z <- scale_vec(piece_df$signed_semitones)
  mf$up_z <- piece_df$up_semitones / sd_leap
  mf$down_z <- piece_df$down_semitones / sd_leap

  formulas <- list(
    unsigned = spec_formula(mf, chord, "leap_z"),
    signed = spec_formula(mf, chord, "signed_z"),
    both = spec_formula(mf, chord, c("leap_z", "signed_z")),
    split = spec_formula(mf, chord, c("up_z", "down_z"))
  )
  fits <- lapply(formulas, function(f) lm(f, data = mf))
  cl <- lapply(fits, cluster_vector_for_fit, mf = mf)
  tidies <- Map(function(fit, cluster) {
    cr <- tidy_cluster_cr1(fit, cluster)
    add_wald_ci(
      tidy(fit) %>%
        select(term, estimate) %>%
        left_join(cr, by = "term")
    )
  }, fits, cl)

  r2 <- function(fit) summary(fit)$adj.r.squared
  bind_cols(
    tibble(
      n = nobs(fits$unsigned),
      n_clusters = nlevels(droplevels(factor(cl$unsigned))),
      adj_r2_unsigned = r2(fits$unsigned),
      adj_r2_signed = r2(fits$signed),
      adj_r2_both = r2(fits$both),
      adj_r2_split = r2(fits$split),
      delta_adj_r2_direction = r2(fits$both) - r2(fits$unsigned),
      cor_signed_unsigned = cor(piece_df$signed_semitones, piece_df$leap_semitones),
      cor_signed_phrase_position = cor(
        piece_df$signed_semitones, piece_df$phrase_l1_position
      ),
      cor_signed_primary_peak = cor(
        piece_df$signed_semitones, piece_df$phrase_l1_is_primary_peak
      ),
      vif_leap_in_both = term_vif(fits$both, "leap_z"),
      vif_signed_in_both = term_vif(fits$both, "signed_z"),
      vif_up_in_split = term_vif(fits$split, "up_z"),
      vif_down_in_split = term_vif(fits$split, "down_z"),
      n_up = sum(piece_df$signed_semitones > 0),
      n_down = sum(piece_df$signed_semitones < 0),
      n_unison = sum(piece_df$signed_semitones == 0 & piece_df$leap_missing == 0),
      n_before_rest = sum(piece_df$leap_missing == 1),
      mean_up_semitones = mean(piece_df$up_semitones[piece_df$signed_semitones > 0]),
      mean_down_semitones = mean(piece_df$down_semitones[piece_df$signed_semitones < 0])
    ),
    wald_diff(fits$split, cl$split, "up_z", "down_z"),
    pull_term(tidies$unsigned, "leap_z", "unsigned"),
    pull_term(tidies$signed, "signed_z", "signed_only"),
    pull_term(tidies$both, "leap_z", "size_given_sign"),
    pull_term(tidies$both, "signed_z", "sign_given_size"),
    pull_term(tidies$split, "up_z", "up"),
    pull_term(tidies$split, "down_z", "down")
  )
}

direction_counts <- function(df, family) {
  df %>%
    mutate(
      direction = case_when(
        leap_missing == 1 ~ "before_rest",
        signed_semitones > 0 ~ "up",
        signed_semitones < 0 ~ "down",
        TRUE ~ "unison"
      )
    ) %>%
    group_by(movement, direction) %>%
    summarise(
      n = n(),
      mean_abs_semitones = mean(abs(signed_semitones)),
      .groups = "drop"
    ) %>%
    mutate(family = family, .before = 1)
}

FAMILIES <- c("ioi", "articulation", "onset_asynchrony", "offset_asynchrony")
FAMILY_LAB <- c(
  ioi = "IOI",
  articulation = "Articulation",
  onset_asynchrony = "Onset asynchrony",
  offset_asynchrony = "Offset asynchrony"
)

message("Building the four fitted samples…")
samples <- lapply(FAMILIES, function(fam) prepare_family_notes(raw, fam))
names(samples) <- FAMILIES

counts <- bind_rows(lapply(samples, function(s) {
  direction_counts(s$df, s$family)
}))
write_csv(counts, output_summary("analyses", "signed_interval_direction_counts.csv"))

message("Fitting unsigned, signed, joint, and up/down models by piece…")
compare <- bind_rows(lapply(samples, function(s) {
  bind_rows(lapply(PIECES, function(pc) {
    message("  ", s$family, " · ", pc)
    piece_df <- s$df %>% filter(movement == pc)
    fit_piece_specs(piece_df, s$dv, s$chord, paste(s$family, pc)) %>%
      mutate(family = s$family, piece = pc, .before = 1)
  }))
}))

write_csv(compare, output_model("analyses", "signed_interval_spec_comparison.csv"))

coef_long <- compare %>%
  select(family, piece, up_beta, up_se, up_p, up_lo, up_hi, down_beta, down_se, down_p, down_lo, down_hi) %>%
  pivot_longer(
    cols = c(up_beta, down_beta),
    names_to = "which",
    values_to = "beta"
  ) %>%
  mutate(
    direction = if_else(which == "up_beta", "Ascending-next", "Descending-next"),
    se = if_else(which == "up_beta", up_se, down_se),
    p = if_else(which == "up_beta", up_p, down_p),
    lo = if_else(which == "up_beta", up_lo, down_lo),
    hi = if_else(which == "up_beta", up_hi, down_hi),
    family_lab = factor(FAMILY_LAB[family], levels = modelled_technique_levels),
    piece = factor(piece, levels = PIECES),
    direction = factor(direction, levels = c("Ascending-next", "Descending-next"))
  )

write_csv(
  coef_long %>%
    select(family, piece, direction, beta, se, lo, hi, p),
  output_model("analyses", "signed_interval_up_down_coefs.csv")
)

family_axis <- c(
  "IOI" = "IOI  ·  + = faster",
  "Articulation" = "Articulation  ·  + = over-legato",
  "Onset asynchrony" = "Onset spread  ·  + = wider",
  "Offset asynchrony" = "Offset spread  ·  + = wider"
)
plot_df <- coef_long %>%
  mutate(
    family_lab = factor(
      unname(family_axis[as.character(family_lab)]),
      levels = unname(family_axis[modelled_technique_levels])
    )
  )
p <- ggplot(plot_df, aes(beta, piece, colour = direction)) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  geom_pointrange(
    aes(xmin = lo, xmax = hi),
    position = position_dodge(width = 0.55),
    linewidth = 0.4
  ) +
  scale_colour_manual(
    values = c("Ascending-next" = "#1E5AA8", "Descending-next" = "#C42B3A"),
    name = NULL
  ) +
  scale_y_discrete(limits = rev(PIECES)) +
  facet_wrap(~ family_lab, nrow = 1) +
  labs(
    title = "Outgoing interval split by direction",
    subtitle = paste(
      "Same v1 controls. One unit is one SD of unsigned |interval|.",
      "Bars are 95% CR1 intervals (performer clusters)."
    ),
    x = "SD of the outcome per SD of |interval|",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey95", colour = NA),
    panel.spacing.x = unit(0.8, "lines")
  )

fig_path <- output_fig("analyses", "signed_interval_up_down_coefs_by_piece.png")
ggsave(fig_path, p, width = 12.2, height = 4.8, dpi = 150, bg = "white")

message("Adjusted R² (unsigned vs adding sign) and Wald p (up slope = down slope):")
print(
  compare %>%
    transmute(
      family, piece, n,
      adj_r2_unsigned = round(adj_r2_unsigned, 4),
      delta_direction = round(delta_adj_r2_direction, 4),
      adj_r2_signed = round(adj_r2_signed, 4),
      cor = round(cor_signed_unsigned, 3),
      vif_size = round(vif_leap_in_both, 2),
      vif_sign = round(vif_signed_in_both, 2),
      up = round(up_beta, 3),
      down = round(down_beta, 3),
      p_equal = signif(up_minus_down_p, 3)
    ),
  n = Inf
)
message("Wrote ", fig_path)
