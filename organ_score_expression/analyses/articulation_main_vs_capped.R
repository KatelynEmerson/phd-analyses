# Articulation main versus capped coefficients (3 Dec 2026).
#
# Main: the frozen piece fits in articulation_v1_coefs.csv (notes with
# |gap_pct_of_ioi| > 80 dropped). Capped: the Table B11 refit, sample
# gap_capped in sensitivity_v1_coefs_long.csv (those notes kept, gap capped
# at ±80). Both outcomes are standardized inside the fit, so β is in SD of
# that fit's articulation. Standard errors and p are performer-clustered
# (CR1). delta = beta_capped - beta_main.
#
# Piece rows only. The intercept is left out. The Fugue Phrase-start row is
# the display copy of Cadential resolution (is_joint_copy); it is kept so
# every reported term is in the table. The script stops unless gap_main in
# the sensitivity file matches the frozen coefficients.
#
# Run from the organ_score_expression project root:
#   Rscript analyses/articulation_main_vs_capped.R
#
# Writes:
#   output/analyses/summaries/articulation_main_vs_capped.csv

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c(
  "performer", "player", "performers", "dropped_performer",
  "leave_one_out_most_influential", "largest_departure", "largest_mismatch",
  "strongest_negative", "strongest_positive", "source_name"
)
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) {
    return(d)
  }
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) {
      d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
    }
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(tidyverse))

source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

PIECE_LEVELS <- c("542a", "542b", "MI", "MIV")

piece_terms <- function(d) {
  d %>%
    filter(slice %in% PIECE_LEVELS, term != "(Intercept)") %>%
    mutate(
      piece = factor(slice, levels = PIECE_LEVELS),
      is_joint_copy = is_joint_copy %in% TRUE
    )
}

frozen <- read_csv(
  output_model("analyses", "articulation_v1_coefs.csv"),
  show_col_types = FALSE
) %>%
  piece_terms()

sensitivity <- read_csv(
  output_model("analyses", "sensitivity_v1_coefs_long.csv", topic = "sensitivity"),
  show_col_types = FALSE
) %>%
  filter(sample %in% c("gap_main", "gap_capped")) %>%
  piece_terms()

stopifnot(all(frozen$se_type == "CR1_performer"))
stopifnot(all(sensitivity$se_type == "CR1_performer"))

gap_main <- sensitivity %>% filter(sample == "gap_main")
gap_capped <- sensitivity %>% filter(sample == "gap_capped")

matched <- frozen %>%
  inner_join(
    gap_main,
    by = c("piece", "term", "is_joint_copy"),
    suffix = c("_frozen", "_gap_main")
  )
stopifnot(nrow(matched) == nrow(frozen), nrow(matched) == nrow(gap_main))
stopifnot(max(abs(matched$estimate_frozen - matched$estimate_gap_main)) == 0)
stopifnot(max(abs(matched$std.error_frozen - matched$std.error_gap_main)) == 0)
stopifnot(max(abs(matched$p.value_frozen - matched$p.value_gap_main)) == 0)

# Term order within each piece follows the frozen coefficient file.
frozen <- frozen %>%
  group_by(piece) %>%
  mutate(term_order = row_number()) %>%
  ungroup()

comparison <- frozen %>%
  inner_join(
    gap_capped %>% select(piece, term, is_joint_copy, estimate, std.error, p.value),
    by = c("piece", "term", "is_joint_copy"),
    suffix = c("_main", "_capped")
  ) %>%
  transmute(
    piece,
    term,
    predictor = unname(label_coef_term(term)),
    is_joint_copy,
    beta_main = estimate_main,
    se_main = std.error_main,
    p_main = p.value_main,
    beta_capped = estimate_capped,
    se_capped = std.error_capped,
    p_capped = p.value_capped,
    delta = estimate_capped - estimate_main,
    term_order
  ) %>%
  arrange(piece, term_order) %>%
  select(-term_order)

stopifnot(nrow(comparison) == nrow(frozen))
stopifnot(!any(is.na(comparison$predictor)))
stopifnot(!any(is.na(comparison$beta_main)), !any(is.na(comparison$beta_capped)))
stopifnot(sum(comparison$is_joint_copy) == 1L)

out_path <- output_summary("analyses", "articulation_main_vs_capped.csv")
write_csv(comparison, out_path)
message("Wrote ", out_path, " (", nrow(comparison), " terms)")
