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
# Overlay equal-player mean β (from mixed_methods_analyses) on the v1 piece forests.
# Does not refit player models. Run from organ_score_expression project root
# after analyses/performer_ols_canonic.R in the sibling:
#   Rscript analyses/canonic_mean_beta_vs_piece.R
#
# Mean β is in musical units. Piece forests here are in SD of y. Convert with
# piece_y_sd from the sibling table.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

mixed_methods_analyses_root <- function() {
  root <- Sys.getenv("MIXED_METHODS_ANALYSES_ROOT", unset = "")
  if (!nzchar(root)) {
    root <- "../mixed_methods_analyses"
  }
  normalizePath(root, mustWork = TRUE)
}

FAMILY_FILES <- c(
  ioi = "ioi_v1_coefs.csv",
  articulation = "articulation_v1_coefs.csv",
  onset_asynchrony = "onset_asynchrony_v1_coefs.csv",
  offset_asynchrony = "offset_asynchrony_v1_coefs.csv"
)
FAMILY_LABS <- c(
  ioi = "IOI",
  articulation = "Articulation",
  onset_asynchrony = "Onset asynchrony",
  offset_asynchrony = "Offset asynchrony"
)
FAMILY_X <- c(
  ioi = "← longer IOI          shorter IOI →   (SD of log note IOI)",
  articulation = "← more gap          more overlap →   (SD of articulation)",
  onset_asynchrony = "← less rolled          more rolled →   (SD of onset spread)",
  offset_asynchrony = "← less rolled          more rolled →   (SD of offset spread)"
)

sib <- mixed_methods_analyses_root()
canonic_path <- file.path(
  sib, "output", "performer_ols_canonic", "summaries",
  "performer_ols_canonic_mean_beta.csv"
)
if (!file.exists(canonic_path)) {
  stop(
    "Missing ", canonic_path,
    ". Run Rscript analyses/performer_ols_canonic.R in mixed_methods_analyses first.",
    call. = FALSE
  )
}

canonic <- read_csv(canonic_path, show_col_types = FALSE) %>%
  mutate(piece = factor(piece, levels = PIECES))

find_v1_coefs <- function(fname) {
  path <- output_model("analyses", fname)
  if (!file.exists(path)) {
    stop(
      "Missing piece OLS table: ", path,
      ". Refit with analyses/score_feature_*.R. ",
      "Do not read output/analyses/ARCHIVED_superseded_pre_2026-10-05/.",
      call. = FALSE
    )
  }
  path
}

piece_coefs <- map2_dfr(FAMILY_FILES, names(FAMILY_FILES), function(fname, fam) {
  read_csv(find_v1_coefs(fname), show_col_types = FALSE) %>%
    drop_v1_joint_copies() %>%
    filter(slice %in% PIECES) %>%
    mutate(
      family = fam,
      piece = factor(slice, levels = PIECES)
    )
})

joined <- piece_coefs %>%
  inner_join(
    canonic %>%
      select(
        piece, family, term,
        n_players, n_eligible_players, complete_for_all_players,
        mean_beta, median_beta, se_between_player, piece_y_sd,
        mean_over_sd, piece_over_sd_sibling = piece_over_sd
      ),
    by = c("piece", "family", "term")
  ) %>%
  mutate(
    family_lab = unname(FAMILY_LABS[family]),
    term_lab = label_coef_term(term),
    mean_over_sd_se = se_between_player / piece_y_sd,
    source_disagreement = mean_over_sd - estimate
  )

write_csv(
  joined,
  output_summary("analyses", "canonic_mean_beta_vs_piece.csv")
)

plot_overlay <- function(family_name) {
  td <- joined %>%
    filter(family == family_name, term != "(Intercept)", is.finite(estimate))
  long <- bind_rows(
    td %>%
      transmute(
        piece, term, term_lab = label_coef_term(term),
        estimate,
        xmin = estimate - std.error,
        xmax = estimate + std.error,
        source = "Piece OLS (notes stacked)"
      ),
    td %>%
      transmute(
        piece, term, term_lab = label_coef_term(term),
        estimate = mean_over_sd,
        xmin = mean_over_sd - mean_over_sd_se,
        xmax = mean_over_sd + mean_over_sd_se,
        source = "Equal-player mean β"
      )
  ) %>%
    mutate(
      source = factor(
        source,
        levels = c("Equal-player mean β", "Piece OLS (notes stacked)")
      )
    )
  laid <- tidyr::crossing(
    piece = factor(PIECES, levels = PIECES),
    term = unique(long$term),
    source = levels(long$source)
  ) %>%
    left_join(long, by = c("piece", "term", "source")) %>%
    layout_v1_coefs() %>%
    mutate(
      source = factor(
        source,
        levels = c("Equal-player mean β", "Piece OLS (notes stacked)")
      ),
      section = droplevels(section)
    )
  ggplot(laid, aes(estimate, term_lab, colour = source, shape = source)) +
    geom_vline(xintercept = 0, linewidth = 0.3) +
    geom_pointrange(
      aes(xmin = xmin, xmax = xmax, group = source),
      position = position_dodge(width = 0.55)
    ) +
    scale_colour_manual(
      values = c(
        "Equal-player mean β" = "#08306B",
        "Piece OLS (notes stacked)" = "#D4A000"
      ),
      name = NULL
    ) +
    scale_shape_manual(
      values = c("Equal-player mean β" = 16, "Piece OLS (notes stacked)" = 17),
      name = NULL
    ) +
    scale_y_discrete() +
    v1_section_facet("piece") +
    labs(
      title = paste(FAMILY_LABS[[family_name]], "· equal-player mean vs piece OLS"),
      subtitle = paste(
        "Both in SD of the piece outcome. Mean-β bars: between-player SE.",
        "Piece stacked-note bars: CR1 SE clustered on performer.",
        "Incomplete player terms still shown."
      ),
      x = FAMILY_X[[family_name]],
      y = NULL
    ) +
    v1_forest_theme(9, 7)
}

for (fam in names(FAMILY_FILES)) {
  save_v1_forest(
    paste0("canonic_mean_beta_vs_piece_", fam, ".png"),
    plot_overlay(fam),
    width = 14,
    height = 9.4
  )
}

scatter <- ggplot(
  joined %>% filter(term != "(Intercept)", complete_for_all_players),
  aes(estimate, mean_over_sd, colour = piece)
) +
  geom_abline(slope = 1, intercept = 0, colour = "grey80") +
  geom_point(size = 1.8, alpha = 0.85) +
  scale_colour_manual(values = piece_id_colours, name = NULL) +
  facet_wrap(~family_lab) +
  labs(
    title = "Equal-player mean β vs this repo's piece OLS",
    subtitle = "Complete terms only. Axes in SD of y. Gold forests overlay the same numbers.",
    x = "Piece OLS β (SD)",
    y = "Mean of player β / piece SD"
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey95")
  )
ggsave(
  output_fig("analyses", "canonic_mean_beta_vs_piece_scatter.png"),
  scatter,
  width = 10,
  height = 8,
  dpi = 150
)

message("Wrote canonic mean-β overlay against piece OLS forests.")
