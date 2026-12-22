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
# Overlay piece-level onset and offset asynchrony standardized β.
# Reads existing v1 coefficient CSVs; does not refit.
# Shape = technique (legend). Colour, intervals, and signs live in the figure note.
# Run from project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("analyses/_score_feature_v1_helpers.R")

# Read only the nested (current) path. The old flat layout is archived under
# output/analyses/ARCHIVED_superseded_pre_2026-10-05/ and must not be read: its
# n matches the current fits but its estimates predate the 2026-10-04 helpers.
read_v1_coefs <- function(filename) {
  path <- output_model("analyses", filename)
  if (!file.exists(path)) {
    stop("Missing ", path, ". Refit with analyses/score_feature_*.R first.")
  }
  read_csv(path, show_col_types = FALSE)
}

tech_levels <- c("Onset asynchrony", "Offset asynchrony")
td <- bind_rows(
  read_v1_coefs("onset_asynchrony_v1_coefs.csv") %>%
    mutate(technique = "Onset asynchrony"),
  read_v1_coefs("offset_asynchrony_v1_coefs.csv") %>%
    mutate(technique = "Offset asynchrony")
) %>%
  filter(slice %in% PIECES, term != "(Intercept)", is.finite(estimate)) %>%
  mutate(
    technique = factor(technique, levels = tech_levels),
    slice = factor(slice, levels = PIECES)
  )

p <- plot_v1_technique_forest(
  td,
  title = "Standardised Score-Feature Coefficients for Onset and Offset Asynchrony by Piece",
  subtitle = NULL,
  x_lab = "β (SD units of onset or offset spread)"
)

save_v1_forest(
  "onset_offset_asynchrony_v1_coefs_by_piece.png",
  p,
  width = 20,
  height = 17.5,
  on_block_line = TRUE
)

p_bottom <- plot_v1_technique_forest(
  td,
  title = "Standardised Score-Feature Coefficients for Onset and Offset Asynchrony by Piece",
  subtitle = NULL,
  x_lab = "β (SD units of onset or offset spread)",
  legend_position = "bottom"
)

save_v1_forest(
  "onset_offset_asynchrony_v1_coefs_by_piece_legend_bottom.png",
  p_bottom,
  width = 20,
  height = 18.5,
  split_legend = TRUE,
  on_block_line = TRUE
)

message(output_fig("analyses", "onset_offset_asynchrony_v1_coefs_by_piece.png"))
message(output_fig("analyses", "onset_offset_asynchrony_v1_coefs_by_piece_legend_bottom.png"))
