# Equal-player canonic β: unweighted mean of performer OLS coefficients.
# Does not refit player models. Run from the repo root after
# analyses/performer_ols.R:
#   Rscript analyses/performer_ols_canonic.R
#
# Within each piece × family: mean and median β, between-player SE, and a
# complete-term mask (term estimated for every eligible player). Optional
# canonic ŷ applies those means to one Emmanuel score grid.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("tools/playing_technique_colours.R")
source("../Speech_music/analyses/_performer_ols.R")

PIECES <- c("542a", "542b", "MI", "MIV")
FAMILY_LABS <- c(
  articulation = "Articulation",
  ioi = "IOI",
  onset_asynchrony = "Onset asynchrony",
  offset_asynchrony = "Offset asynchrony"
)
FAMILY_UNITS <- c(
  articulation = "← more gap          more overlap →   (gap, % of IOI)",
  ioi = "← longer IOI          shorter IOI →   (log note IOI)",
  onset_asynchrony = "← less rolled          more rolled →   (% of median crotchet)",
  offset_asynchrony = "← less rolled          more rolled →   (% of median crotchet)"
)
FAMILY_ORDER <- unname(FAMILY_LABS)

family_lab <- function(x) {
  factor(unname(FAMILY_LABS[x]), levels = FAMILY_ORDER)
}

read_globs <- function(dir, pattern) {
  paths <- list.files(dir, pattern = pattern, full.names = TRUE)
  if (length(paths) == 0) {
    stop("No files matching ", pattern, " in ", dir, call. = FALSE)
  }
  bind_rows(lapply(paths, read_csv, show_col_types = FALSE))
}

score_design_grid <- function(sample_df, spec) {
  chord_grain <- isTRUE(spec$chord_grain)
  event_beat_col <- if (chord_grain) spec$beat_col else "onset_beat"
  keys <- if (chord_grain) {
    c(event_beat_col, "voice_f", "duration_beat")
  } else {
    c("onset_beat", "pitch_score", "duration_beat", "voice_f")
  }
  sample_df %>%
    group_by(across(all_of(keys))) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(organ = factor("E", levels = c("E", "Q")))
}

canonic_yhat_one <- function(sample_df, spec, canonic_slice, use_complete) {
  beta_tbl <- canonic_slice
  if (isTRUE(use_complete)) {
    beta_tbl <- filter(beta_tbl, complete_for_all_players)
  }
  if (nrow(beta_tbl) == 0) {
    return(NULL)
  }
  chord_grain <- isTRUE(spec$chord_grain)
  grid <- score_design_grid(sample_df, spec)
  scales <- predictor_scales(sample_df, chord_grain)
  prepared <- prepare_mf(
    grid, spec$dv, scales,
    include_organ = FALSE,
    chord_grain = chord_grain
  )
  form <- v1_formula(
    include_movement = FALSE,
    chord_grain = chord_grain,
    drop_terms = prepared$drop_terms,
    lhs = "y"
  )
  mm <- reported_metre_design(stats::model.matrix(form, data = prepared$mf))
  beta <- stats::setNames(beta_tbl$mean_beta, beta_tbl$term)
  cols <- intersect(colnames(mm), names(beta))
  if (length(cols) == 0) {
    return(NULL)
  }
  yhat <- as.numeric(mm[, cols, drop = FALSE] %*% beta[cols])
  event_beat_col <- if (chord_grain) spec$beat_col else "onset_beat"
  tibble(
    event_beat = prepared$mf[[event_beat_col]],
    pitch_score = prepared$mf$pitch_score,
    voice_f = as.character(prepared$mf$voice_f),
    duration_beat = prepared$mf$duration_beat,
    yhat = yhat,
    n_terms_applied = length(cols)
  )
}

coefs <- read_globs(
  "output/performer_ols/models",
  "^performer_ols_(542a|542b|MI|MIV)_(articulation|ioi|onset_asynchrony|offset_asynchrony)_coefs\\.csv$"
)

n_eligible <- coefs %>%
  distinct(piece, family, performer) %>%
  count(piece, family, name = "n_eligible_players")

canonic <- coefs %>%
  group_by(piece, family, term) %>%
  summarise(
    n_players = sum(is.finite(estimate)),
    mean_beta = mean(estimate, na.rm = TRUE),
    median_beta = median(estimate, na.rm = TRUE),
    sd_beta = stats::sd(estimate, na.rm = TRUE),
    q025_beta = unname(stats::quantile(estimate, 0.025, names = FALSE, na.rm = TRUE)),
    q975_beta = unname(stats::quantile(estimate, 0.975, names = FALSE, na.rm = TRUE)),
    piece_estimate = {
      pe <- unique(piece_estimate[is.finite(piece_estimate)])
      if (length(pe) == 0) NA_real_ else pe[[1]]
    },
    piece_y_sd = {
      ys <- unique(piece_y_sd[is.finite(piece_y_sd)])
      if (length(ys) == 0) NA_real_ else ys[[1]]
    },
    .groups = "drop"
  ) %>%
  left_join(n_eligible, by = c("piece", "family")) %>%
  mutate(
    family_lab = family_lab(family),
    term_lab = label_coef_term(term),
    se_between_player = sd_beta / sqrt(n_players),
    complete_for_all_players = n_players == n_eligible_players,
    mean_over_sd = mean_beta / piece_y_sd,
    median_over_sd = median_beta / piece_y_sd,
    piece_over_sd = piece_estimate / piece_y_sd,
    mean_minus_piece = mean_beta - piece_estimate,
    noticeable_mean = term != "(Intercept)" & abs(mean_over_sd) >= 0.1,
    piece = factor(piece, levels = PIECES)
  )

term_mask <- canonic %>%
  select(
    piece, family, family_lab, term, term_lab, n_players, n_eligible_players,
    complete_for_all_players
  ) %>%
  arrange(piece, family, desc(complete_for_all_players), term)

write_csv(canonic, output_path("performer_ols_canonic", "summaries", "performer_ols_canonic_mean_beta.csv"))
write_csv(
  filter(canonic, complete_for_all_players),
  output_path("performer_ols_canonic", "summaries", "performer_ols_canonic_mean_beta_complete.csv")
)
write_csv(term_mask, output_path("performer_ols_canonic", "summaries", "performer_ols_canonic_term_mask.csv"))

compare <- canonic %>%
  filter(term != "(Intercept)") %>%
  select(
    piece, family, family_lab, term, term_lab,
    n_players, n_eligible_players, complete_for_all_players,
    mean_beta, median_beta, se_between_player, piece_estimate,
    mean_minus_piece, mean_over_sd, piece_over_sd, noticeable_mean
  )
write_csv(compare, output_path("performer_ols_canonic", "summaries", "performer_ols_canonic_vs_piece.csv"))

plot_canonic_forest <- function(family_name) {
  td <- canonic %>%
    filter(family == family_name, term != "(Intercept)", is.finite(mean_beta))
  laid <- tidyr::crossing(
    piece = factor(PIECES, levels = PIECES),
    term = unique(td$term)
  ) %>%
    left_join(td, by = c("piece", "term")) %>%
    layout_v1_coefs() %>%
    mutate(
      complete_lab = if_else(
        complete_for_all_players,
        "Every eligible player",
        "Subset of players"
      ),
      complete_lab = factor(
        complete_lab,
        levels = c("Every eligible player", "Subset of players")
      )
    )
  ggplot(laid, aes(mean_beta, term_lab, colour = complete_lab)) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_pointrange(
      aes(
        xmin = mean_beta - se_between_player,
        xmax = mean_beta + se_between_player,
        shape = complete_lab
      )
    ) +
    scale_colour_manual(
      values = c(
        "Every eligible player" = "#08306B",
        "Subset of players" = "#B0B0B0"
      ),
      name = NULL,
      drop = FALSE
    ) +
    scale_shape_manual(
      values = c("Every eligible player" = 16, "Subset of players" = 1),
      name = NULL,
      drop = FALSE
    ) +
    scale_y_discrete(labels = y_labels_with_sections(laid)) +
    facet_grid(. ~ piece) +
    labs(
      title = paste(FAMILY_LABS[[family_name]], "· equal-player mean β"),
      subtitle = paste(
        "Unweighted mean of performer OLS. Bars: between-player SE (sd / √P).",
        "Open grey: term missing for at least one eligible player.",
        "Not a Bach+Mendelssohn pool."
      ),
      x = FAMILY_UNITS[[family_name]],
      y = NULL
    ) +
    v1_forest_theme(9, 7) +
    guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))
}

for (fam in names(FAMILY_LABS)) {
  save_figure(
    output_path("performer_ols_canonic", "figures", "mean_beta", paste0("performer_ols_canonic_mean_beta_", fam, ".png")),
    plot_canonic_forest(fam),
    width = 14,
    height = 9.4,
    dpi = 150,
    bg = "white"
  )
}

vs_piece_plot <- ggplot(
  filter(compare, complete_for_all_players),
  aes(piece_over_sd, mean_over_sd, colour = piece)
) +
  geom_abline(slope = 1, intercept = 0, colour = "grey80") +
  geom_hline(yintercept = 0, colour = "grey90") +
  geom_vline(xintercept = 0, colour = "grey90") +
  geom_point(size = 1.8, alpha = 0.85) +
  scale_colour_manual(values = piece_id_colours, name = NULL) +
  facet_wrap(~family_lab) +
  labs(
    title = "Equal-player mean β vs stacked piece OLS",
    subtitle = paste(
      "Complete terms only. Both axes: β / piece outcome SD.",
      "Off the line: note-rich players or missing takes pull the stacked OLS."
    ),
    x = "Piece OLS β / SD",
    y = "Mean of player β / SD"
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey95")
  )
save_figure(
  output_path("performer_ols_canonic", "figures", "vs_piece", "performer_ols_canonic_vs_piece.png"),
  vs_piece_plot,
  width = 10,
  height = 8,
  dpi = 150,
  bg = "white"
)

message("Reconstructing canonic ŷ on an Emmanuel score grid…")
assert_pins()
need_async <- TRUE
columns <- unique(c(NOTE_FEATURE_COLS, ASYNC_FEATURE_COLS))
raw_all <- read_score_note_table(columns) %>%
  filter(movement %in% PIECES)

yhat_rows <- list()
k <- 1L
for (piece in PIECES) {
  piece_raw <- filter(raw_all, movement == piece)
  for (family_name in names(FAMILY_LABS)) {
    spec <- performer_ols_families[[family_name]]
    sample_df <- family_sample(piece_raw, spec)
    if (nrow(sample_df) == 0) {
      next
    }
    slice <- filter(canonic, piece == !!piece, family == family_name)
    complete_grid <- canonic_yhat_one(sample_df, spec, slice, TRUE)
    available_grid <- canonic_yhat_one(sample_df, spec, slice, FALSE)
    if (is.null(complete_grid) || is.null(available_grid)) {
      next
    }
    keys <- c("event_beat", "pitch_score", "voice_f", "duration_beat")
    yhat_rows[[k]] <- complete_grid %>%
      rename(yhat_complete_terms = yhat, n_complete_terms = n_terms_applied) %>%
      left_join(
        available_grid %>%
          select(all_of(keys), yhat_available_means = yhat, n_available_terms = n_terms_applied),
        by = keys
      ) %>%
      mutate(
        piece = piece,
        family = family_name,
        family_lab = unname(FAMILY_LABS[[family_name]]),
        organ = "E"
      )
    k <- k + 1L
  }
}

yhat <- bind_rows(yhat_rows) %>%
  mutate(piece = factor(piece, levels = PIECES), family_lab = family_lab(family))
write_csv(yhat, output_path("performer_ols_canonic", "summaries", "performer_ols_canonic_yhat.csv"))

plot_yhat_family <- function(family_name) {
  df <- yhat %>% filter(family == family_name)
  ggplot(df, aes(event_beat, pitch_score, colour = yhat_complete_terms)) +
    geom_point(size = 0.55, alpha = 0.85) +
    scale_colour_gradient2(
      low = "#2166AC", mid = "grey85", high = "#B2182B", midpoint = 0,
      name = "Canonic ŷ"
    ) +
    facet_wrap(~piece, ncol = 2, scales = "free_x") +
    labs(
      title = paste(FAMILY_LABS[[family_name]], "· canonic ŷ (Emmanuel)"),
      subtitle = paste(
        "Mean of complete-term player β applied to one score grid.",
        "Organ dummy omitted (E). Colour midpoint 0 matches the outcome sign."
      ),
      x = "Score time (crotchet beats)",
      y = "Score pitch"
    ) +
    theme_bw(base_size = 10) +
    theme(strip.background = element_rect(fill = "grey95"))
}

for (fam in names(FAMILY_LABS)) {
  save_figure(
    output_path("performer_ols_canonic", "figures", "yhat", paste0("performer_ols_canonic_yhat_", fam, ".png")),
    plot_yhat_family(fam),
    width = 12,
    height = 8,
    dpi = 150,
    bg = "white"
  )
}

message(
  "Canonic mean β: ",
  n_distinct(canonic$piece, canonic$family),
  " piece × family slices; ŷ rows = ",
  nrow(yhat)
)
