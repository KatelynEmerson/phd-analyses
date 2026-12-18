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
# Write Google-Sheets-pasteable TSVs of the SI tables (not figures).
# Run from project root. Output: output/analyses/summaries/si_tables/

suppressPackageStartupMessages({
  library(tidyverse)
})

source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

out_dir <- file.path("output", "analyses", "summaries", "si_tables")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

fmt_p <- function(p) {
  vapply(p, function(x) {
    if (is.na(x)) return(NA_character_)
    if (x < 0.001) "<.001" else sprintf("%.3f", x)
  }, character(1))
}

is_p_col <- function(nm) {
  grepl("(^|_)p$|clustered_p|p_value", nm) && !grepl("pct", nm)
}

round_si <- function(d) {
  for (nm in names(d)) {
    x <- d[[nm]]
    if (!is.numeric(x)) {
      next
    }
    if (is_p_col(nm)) {
      d[[nm]] <- fmt_p(x)
      next
    }
    whole <- !is.na(x) & abs(x - round(x)) < 1e-8
    if (all(is.na(x) | whole)) {
      d[[nm]] <- ifelse(is.na(x), NA_character_, sprintf("%.0f", round(x)))
    } else {
      d[[nm]] <- ifelse(is.na(x), NA_character_, sprintf("%.3f", x))
    }
  }
  d
}

write_si <- function(d, name) {
  path <- file.path(out_dir, paste0(name, ".tsv"))
  readr::write_tsv(round_si(d), path, na = "")
  message(path, "  (", nrow(d), " rows)")
  invisible(path)
}

p_stars <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

fmt_beta_star <- function(est, p) {
  ifelse(
    is.na(est),
    NA_character_,
    paste0(sprintf("%.3f", est), replace_na(p_stars(p), ""))
  )
}

tech_levels <- modelled_technique_levels
piece_levels <- c("542a", "542b", "MI", "MIV")
slice_levels <- c("All", "Bach", "Mendelssohn", piece_levels)

label_tbl <- tibble(
  term = names(coef_term_labels_v1),
  predictor = unname(coef_term_labels_v1),
  family = unname(coef_term_section[names(coef_term_labels_v1)]),
  term_order = seq_along(coef_term_labels_v1)
)

tech_from_file <- function(stem) {
  recode(
    stem,
    ioi = "IOI",
    articulation = "Articulation",
    onset_asynchrony = "Onset asynchrony",
    offset_asynchrony = "Offset asynchrony"
  )
}

# --- S5 / Figures 3–4 coefficients (piece, stacked, CR1) --------------------

read_glance <- function(stem) {
  read_csv(
    output_model("analyses", paste0(stem, "_v1_glance.csv")),
    show_col_types = FALSE
  ) %>%
    mutate(technique = tech_from_file(stem)) %>%
    select(
      technique, slice, n, n_clusters, se_type,
      adj_r2 = adj.r.squared,
      n_before_outlier_cut, n_dropped_abs_gt_cut, pct_dropped_abs_gt_cut,
      n_cadence_notes, n_cadence_events, pct_cadence_notes,
      dropped_one_level_factors
    )
}

read_coefs <- function(stem) {
  read_csv(
    output_model("analyses", paste0(stem, "_v1_coefs.csv")),
    show_col_types = FALSE
  ) %>%
    mutate(technique = tech_from_file(stem))
}

stems <- c("ioi", "articulation", "onset_asynchrony", "offset_asynchrony")
glances <- bind_rows(lapply(stems, read_glance))
coefs <- bind_rows(lapply(stems, read_coefs))

fig34 <- coefs %>%
  filter(slice %in% piece_levels, term != "(Intercept)") %>%
  left_join(label_tbl, by = "term") %>%
  left_join(
    glances %>% select(technique, slice, n),
    by = c("technique", "slice")
  ) %>%
  mutate(
    ci_crit = qt(0.975, cluster_df),
    CI95_low = estimate - ci_crit * std.error,
    CI95_high = estimate + ci_crit * std.error,
    technique = factor(technique, levels = tech_levels),
    piece = factor(slice, levels = piece_levels),
    noticeable = if_else(noticeable, "yes", "no"),
    n_cadence_events = if_else(term == "is_cadence", n_cadence_events, NA_real_)
  ) %>%
  arrange(technique, piece, term_order)

stopifnot(!any(is.na(fig34$predictor)))

write_si(
  fig34 %>%
    transmute(
      technique, piece, family, predictor,
      beta = fmt_beta_star(estimate, p.value),
      clustered_SE = std.error,
      CI95_low, CI95_high
    ),
  "S_fig3_fig4_coefficients"
)

# Wide IOI / articulation overlay (piece only)
lab <- read_csv(
  file.path(
    "output", "analyses", "summaries", "ioi_articulation",
    "ioi_articulation_v1_coefs_labeled.csv"
  ),
  show_col_types = FALSE
) %>%
  filter(slice %in% piece_levels) %>%
  mutate(piece = factor(slice, levels = piece_levels)) %>%
  arrange(section, term, piece) %>%
  transmute(
    family = section, predictor, piece,
    IOI_beta = fmt_beta_star(ioi_estimate, ioi_p.value),
    IOI_clustered_SE = ioi_std.error,
    Articulation_beta = fmt_beta_star(articulation_estimate, articulation_p.value),
    Articulation_clustered_SE = articulation_std.error
  )
write_si(lab, "S_fig3_ioi_articulation_overlay")

# --- Glance / cadence / sample ----------------------------------------------

write_si(
  glances %>%
    filter(slice %in% piece_levels) %>%
    mutate(
      technique = factor(technique, levels = tech_levels),
      piece = factor(slice, levels = piece_levels)
    ) %>%
    arrange(technique, piece) %>%
    transmute(
      Technique = technique,
      Piece = piece,
      `n` = n,
      Performers = n_clusters,
      `n dropped` = n_dropped_abs_gt_cut,
      `% dropped` = pct_dropped_abs_gt_cut
    ),
  "S_model_glance"
)

cadence <- bind_rows(lapply(stems, function(stem) {
  read_csv(
    output_model("analyses", paste0(stem, "_v1_cadence_n_events.csv")),
    show_col_types = FALSE
  ) %>%
    mutate(technique = tech_from_file(stem))
})) %>%
  mutate(
    technique = factor(technique, levels = tech_levels),
    slice = factor(slice, levels = c("pooled_notes", "averaged_notes", piece_levels))
  ) %>%
  arrange(technique, slice) %>%
  transmute(
    technique, slice, n_cadence_notes, n_cadence_events, pct_cadence_notes
  )
write_si(cadence, "S_cadence_n_events")

note_drops <- bind_rows(
  read_csv("output/analyses/audit/score_feature/ioi_v1_unlabelled_voice_drops.csv", show_col_types = FALSE) %>%
    mutate(technique = "IOI"),
  read_csv("output/analyses/audit/score_feature/articulation_v1_unlabelled_voice_drops.csv", show_col_types = FALSE) %>%
    mutate(technique = "Articulation")
) %>%
  mutate(piece = factor(movement, levels = piece_levels)) %>%
  select(technique, piece, n_complete_predictors, n_dropped_unlabelled_voice)

iso_drops <- bind_rows(
  read_csv("output/analyses/audit/score_feature/ioi_v1_iso_run_multi_drops.csv", show_col_types = FALSE) %>%
    mutate(technique = "IOI"),
  read_csv("output/analyses/audit/score_feature/articulation_v1_iso_run_multi_drops.csv", show_col_types = FALSE) %>%
    mutate(technique = "Articulation")
) %>%
  mutate(piece = factor(movement, levels = piece_levels)) %>%
  select(technique, piece, n_labelled_voice, n_dropped_iso_run_multi)

async_drops <- bind_rows(
  read_csv("output/analyses/audit/score_feature/onset_asynchrony_v1_drops_by_piece.csv", show_col_types = FALSE) %>%
    mutate(technique = "Onset asynchrony"),
  read_csv("output/analyses/audit/score_feature/offset_asynchrony_v1_drops_by_piece.csv", show_col_types = FALSE) %>%
    mutate(technique = "Offset asynchrony")
) %>%
  mutate(piece = factor(movement, levels = piece_levels)) %>%
  transmute(
    technique, piece,
    n_complete_predictors,
    n_dropped_unlabelled_voice,
    n_labelled_voice = n_complete_predictors - n_dropped_unlabelled_voice,
    n_dropped_iso_run_multi
  )

s8 <- bind_rows(
  note_drops %>% left_join(iso_drops, by = c("technique", "piece")),
  async_drops
) %>%
  mutate(
    technique = factor(technique, levels = tech_levels),
    piece = factor(piece, levels = piece_levels),
    pct_voice = 100 * n_dropped_unlabelled_voice / n_complete_predictors,
    pct_iso = 100 * n_dropped_iso_run_multi / n_labelled_voice
  ) %>%
  arrange(technique, piece) %>%
  transmute(
    Technique = technique,
    Piece = piece,
    n = n_complete_predictors,
    `Unlabelled voice dropped` = n_dropped_unlabelled_voice,
    `% unlabelled voice` = pct_voice,
    `Dual iso-run dropped` = n_dropped_iso_run_multi,
    `% dual iso-run` = pct_iso
  )
write_si(s8, "S_voice_iso_drops")

write_si(
  read_csv(
    "output/analyses/outliers/score_feature/articulation_v1_gap80_vs_100_by_piece.csv",
    show_col_types = FALSE
  ) %>%
    mutate(piece = factor(movement, levels = piece_levels)) %>%
    arrange(piece) %>%
    select(-movement),
  "S_articulation_gap80_vs_100"
)

# --- Agreement --------------------------------------------------------------

agr <- read_csv(
  "output/analyses/models/performer_agreement/performer_agreement_table2.csv",
  show_col_types = FALSE
) %>%
  mutate(
    technique = factor(family, levels = tech_levels),
    repertoire = factor(piece, levels = slice_levels)
  ) %>%
  arrange(technique, repertoire) %>%
  transmute(
    technique, repertoire, n_score_units, n_performers,
    pairwise_r, icc_shared, cronbach_alpha
  )
write_si(agr, "S_performer_agreement_by_repertoire")

agr_org <- read_csv(
  "output/analyses/models/performer_agreement/performer_agreement_by_organ.csv",
  show_col_types = FALSE
) %>%
  mutate(
    technique = factor(family, levels = tech_levels),
    piece = factor(piece, levels = piece_levels),
    organ = recode(as.character(organ), E = "Emmanuel", Q = "Queens'")
  ) %>%
  arrange(technique, piece, organ) %>%
  transmute(
    technique, piece, organ, n_score_units, n_performers,
    pairwise_r, icc_shared, cronbach_alpha
  )
write_si(agr_org, "S_performer_agreement_by_organ")

# --- Mean-profile SVR / family contribution --------------------------------

svr <- read_csv(
  "output/analyses/models/jones_svr/jones_mean_profile_svr.csv",
  show_col_types = FALSE
) %>%
  mutate(
    technique = factor(family, levels = tech_levels),
    repertoire = factor(slice, levels = slice_levels)
  ) %>%
  arrange(technique, repertoire) %>%
  transmute(
    technique, repertoire, n, n_features,
    OLS_R2 = ols_r2, OLS_CV_R2 = ols_cv_r2, SVR_CV_R2 = svr_cv_r2
  )
write_si(svr, "S_mean_profile_fit")

contrib <- read_csv(
  "output/analyses/models/jones_svr/jones_mean_profile_group_contrib.csv",
  show_col_types = FALSE
) %>%
  mutate(
    technique = factor(family, levels = tech_levels),
    repertoire = factor(slice, levels = slice_levels),
    predictor_family = factor(
      group,
      levels = c("Metre", "Isochronous run", "Phrase", "Voice", "Interval", "Chord", "Note duration")
    )
  ) %>%
  arrange(technique, repertoire, predictor_family) %>%
  transmute(
    technique, repertoire, predictor_family, n_features_in_group,
    SVR_CV_R2_full = svr_cv_r2_full,
    SVR_CV_R2_without_family = svr_cv_r2_without,
    SVR_independent_R2 = svr_independent_r2,
    OLS_R2_full = ols_r2_full,
    OLS_independent_R2 = ols_independent_r2
  )
write_si(contrib, "S_mean_profile_family_contribution")

write_si(
  read_csv(
    "output/analyses/models/jones_svr/jones_mean_profile_term_unique_ols.csv",
    show_col_types = FALSE
  ) %>%
    mutate(technique = factor(family, levels = tech_levels)) %>%
    arrange(technique, desc(unique_ols_r2)) %>%
    transmute(
      technique, family = section, predictor = term_lab, term, unique_OLS_R2 = unique_ols_r2
    ),
  "S_mean_profile_term_unique_ols"
)

write_si(
  read_csv(
    "output/analyses/summaries/onset_offset_asynchrony/onset_offset_asynchrony_spread_pct_quantiles.csv",
    show_col_types = FALSE
  ) %>%
    transmute(
      technique,
      n,
      p10_pct, p25_pct, median_pct, p75_pct, p90_pct, p95_pct, p99_pct,
      pct_events_gt_20pct_crotchet = pct_gt_20,
      n_gt_100pct_crotchet = n_gt_100,
      pct_gt_100pct_crotchet = pct_gt_100
    ),
  "S_asynchrony_spread_quantiles"
)

# --- Diagnostics ------------------------------------------------------------

write_si(
  read_csv("output/analyses/summaries/vif/v1_vif.csv", show_col_types = FALSE) %>%
    mutate(
      technique = recode(
        family,
        ioi = "IOI", IOI = "IOI",
        articulation = "Articulation", Articulation = "Articulation",
        onset_asynchrony = "Onset asynchrony", `Onset asynchrony` = "Onset asynchrony",
        offset_asynchrony = "Offset asynchrony", `Offset asynchrony` = "Offset asynchrony"
      ),
      technique = factor(technique, levels = tech_levels)
    ) %>%
    left_join(label_tbl %>% select(term, predictor, family_lab = family, term_order), by = "term") %>%
    mutate(slice = factor(slice, levels = c("pooled", piece_levels))) %>%
    arrange(technique, slice, term_order) %>%
    transmute(technique, slice, n, predictor, term, VIF = vif, dropped_one_level),
  "S_vif"
)

write_si(
  read_csv("output/analyses/summaries/vif/v1_vif_ge5.csv", show_col_types = FALSE) %>%
    mutate(
      technique = recode(
        family,
        ioi = "IOI", IOI = "IOI",
        articulation = "Articulation", Articulation = "Articulation",
        onset_asynchrony = "Onset asynchrony", `Onset asynchrony` = "Onset asynchrony",
        offset_asynchrony = "Offset asynchrony", `Offset asynchrony` = "Offset asynchrony"
      ),
      technique = factor(technique, levels = tech_levels)
    ) %>%
    left_join(label_tbl %>% select(term, predictor), by = "term") %>%
    transmute(technique, slice, n, predictor, term, VIF = vif, dropped_one_level) %>%
    arrange(technique, slice, desc(VIF)),
  "S_vif_ge5"
)

write_si(
  read_csv(
    "output/analyses/summaries/collinearity/collinearity_pairs_r50.csv",
    show_col_types = FALSE
  ) %>%
    mutate(
      technique = recode(
        family,
        ioi = "IOI", articulation = "Articulation",
        onset_asynchrony = "Onset asynchrony",
        offset_asynchrony = "Offset asynchrony"
      ),
      technique = factor(technique, levels = tech_levels),
      piece = factor(slice, levels = piece_levels)
    ) %>%
    arrange(technique, piece, desc(abs(spearman_r))) %>%
    transmute(technique, piece, predictor_x = x, predictor_y = y, spearman_r),
  "S_collinearity_pairs_r50"
)

write_si(
  read_csv(
    "output/analyses/models/check_model/score_feature_v1_ols_vs_lmer_r2_by_piece.csv",
    show_col_types = FALSE
  ) %>%
    mutate(
      technique = factor(family, levels = tech_levels),
      piece = factor(piece, levels = piece_levels)
    ) %>%
    arrange(technique, piece) %>%
    transmute(
      technique, piece, n, n_performers,
      OLS_R2 = ols_r2,
      mixed_marginal_R2 = mixed_marginal_r2,
      mixed_conditional_R2 = mixed_conditional_r2,
      performer_R2 = performer_r2,
      lmer_dropped_terms
    ),
  "S_ols_vs_lmer_r2"
)

write_si(
  read_csv(
    "output/analyses/summaries/ioi_articulation/ioi_articulation_v1_piece_agreement.csv",
    show_col_types = FALSE
  ) %>%
    mutate(technique = factor(family, levels = tech_levels)) %>%
    arrange(technique) %>%
    select(-family),
  "S_ioi_articulation_cross_piece_sign"
)

write_si(
  read_csv(
    "output/analyses/summaries/ioi_articulation/ioi_articulation_v1_piece_beta_correlations.csv",
    show_col_types = FALSE
  ) %>%
    mutate(technique = factor(family, levels = tech_levels)) %>%
    arrange(technique, piece_a, piece_b) %>%
    transmute(technique, piece_a, piece_b, beta_vector_r),
  "S_ioi_articulation_beta_vector_r"
)

write_si(
  read_csv(
    "output/analyses/summaries/ioi_articulation/ioi_articulation_v1_piece_p_counts.csv",
    show_col_types = FALSE
  ) %>%
    mutate(
      technique = factor(family, levels = tech_levels),
      piece = factor(slice, levels = piece_levels)
    ) %>%
    arrange(technique, piece) %>%
    transmute(
      technique, piece, n_terms,
      n_p_lt_001, n_p_lt_05, n_noticeable_and_p_lt_001
    ),
  "S_ioi_articulation_p_counts"
)

message("Wrote TSVs to ", normalizePath(out_dir))
