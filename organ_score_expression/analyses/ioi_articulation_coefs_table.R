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
# Readable IOI-then-articulation coefficient table, plus the cross-piece
# agreement statistics the Results section quotes.
#
# Reads the nested v1 coefficient CSVs; does not refit. The old flat layout is
# archived under output/analyses/ARCHIVED_superseded_pre_2026-10-05/ and must
# not be read (same n, older specification: it carried an organ dummy on the
# by-piece fits and lacked note_after_rest).
#
# Writes:
#   summaries/ioi_articulation/ioi_articulation_v1_coefs.md            (readable)
#   summaries/ioi_articulation/ioi_articulation_v1_coefs_by_piece.csv  (wide, stars)
#   summaries/ioi_articulation/ioi_articulation_v1_coefs_labeled.csv   (long, numeric)
#   summaries/ioi_articulation/ioi_articulation_v1_piece_agreement.csv (sign stability)
#
# Run from the project root.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

read_v1_coefs <- function(filename) {
  path <- output_model("analyses", filename)
  if (!file.exists(path)) {
    stop("Missing ", path, ". Refit with analyses/score_feature_*.R first.")
  }
  read_csv(path, show_col_types = FALSE)
}

stars <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ ""
  )
}

fmt_beta <- function(estimate, star) {
  if_else(
    is.na(estimate),
    "—",
    paste0(if_else(estimate >= 0, "+", "-"), sprintf("%.2f", abs(estimate)), star)
  )
}

ioi <- read_v1_coefs("ioi_v1_coefs.csv") %>% mutate(family = "ioi")
art <- read_v1_coefs("articulation_v1_coefs.csv") %>% mutate(family = "articulation")

SLICES <- c(PIECES, "averaged_notes", "pooled_notes")

long <- bind_rows(ioi, art) %>%
  filter(slice %in% SLICES, term != "(Intercept)") %>%
  mutate(
    section = unname(coef_term_section[term]),
    section = if_else(is.na(section), "Other", section),
    predictor = unname(label_coef_term(term)),
    star = stars(p.value)
  )

labeled <- long %>%
  select(section, predictor, term, slice, family, estimate, std.error, p.value, star) %>%
  pivot_wider(
    names_from = family,
    values_from = c(estimate, std.error, p.value, star),
    names_glue = "{family}_{.value}"
  ) %>%
  mutate(
    section = factor(section, levels = SECTION_ORDER),
    predictor = factor(predictor, levels = TERM_ORDER)
  ) %>%
  arrange(section, predictor, match(slice, SLICES))

wide <- labeled %>%
  mutate(
    ioi = fmt_beta(ioi_estimate, ioi_star),
    articulation = fmt_beta(articulation_estimate, articulation_star)
  ) %>%
  select(section, predictor, slice, ioi, articulation) %>%
  pivot_wider(
    names_from = slice,
    values_from = c(ioi, articulation),
    names_glue = "{slice}_{.value}"
  ) %>%
  arrange(section, predictor)

piece_cols <- as.vector(t(outer(PIECES, c("ioi", "articulation"), paste, sep = "_")))
piece_cols <- intersect(piece_cols, names(wide))

out_dir <- function(filename) output_summary("analyses", filename, topic = "ioi_articulation")

write_csv(labeled, out_dir("ioi_articulation_v1_coefs_labeled.csv"), na = "")
write_csv(
  wide %>% select(section, predictor, all_of(piece_cols)),
  out_dir("ioi_articulation_v1_coefs_by_piece.csv"),
  na = ""
)

# --- cross-piece agreement on the forest terms ----------------------------
forest_terms <- setdiff(names(coef_term_section), c("organQ", paste0("movement", c("542b", "MI", "MIV"))))

agreement <- function(df, lab) {
  w <- drop_v1_joint_copies(df) %>%
    filter(slice %in% PIECES, term %in% forest_terms, is.finite(estimate)) %>%
    select(term, slice, estimate) %>%
    pivot_wider(names_from = slice, values_from = estimate)
  m <- as.matrix(w[intersect(PIECES, names(w))])
  pairs <- 0L
  same <- 0L
  for (i in seq_len(ncol(m) - 1L)) {
    for (j in seq(i + 1L, ncol(m))) {
      ok <- is.finite(m[, i]) & is.finite(m[, j])
      pairs <- pairs + sum(ok)
      same <- same + sum(sign(m[ok, i]) == sign(m[ok, j]))
    }
  }
  complete <- m[stats::complete.cases(m), , drop = FALSE]
  all_same <- sum(apply(complete, 1, function(r) length(unique(sign(r))) == 1L))
  tibble(
    family = lab,
    n_pairwise = pairs,
    n_pairwise_same_sign = same,
    pct_pairwise_same_sign = round(100 * same / pairs, 1),
    n_terms_in_all_pieces = nrow(complete),
    n_same_sign_in_all_pieces = all_same
  )
}

beta_cor <- function(df, lab) {
  w <- drop_v1_joint_copies(df) %>%
    filter(slice %in% PIECES, term %in% forest_terms, is.finite(estimate)) %>%
    select(term, slice, estimate) %>%
    pivot_wider(names_from = slice, values_from = estimate)
  pcs <- intersect(PIECES, names(w))
  cm <- cor(w[pcs], use = "pairwise.complete.obs")
  idx <- which(upper.tri(cm), arr.ind = TRUE)
  tibble(
    family = lab,
    piece_a = pcs[idx[, "row"]],
    piece_b = pcs[idx[, "col"]],
    beta_vector_r = round(cm[idx], 3)
  )
}

p_counts <- function(df, lab) {
  df %>%
    filter(slice %in% PIECES, term %in% forest_terms, is.finite(estimate)) %>%
    group_by(slice) %>%
    summarise(
      n_terms = n(),
      n_p_lt_001 = sum(p.value < 0.001, na.rm = TRUE),
      n_p_lt_05 = sum(p.value < 0.05, na.rm = TRUE),
      n_noticeable_and_p_lt_001 = sum(noticeable & p.value < 0.001, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(family = lab, .before = 1)
}

agree <- bind_rows(agreement(ioi, "IOI"), agreement(art, "Articulation"))
cors <- bind_rows(beta_cor(ioi, "IOI"), beta_cor(art, "Articulation"))
counts <- bind_rows(p_counts(ioi, "IOI"), p_counts(art, "Articulation"))

write_csv(agree, out_dir("ioi_articulation_v1_piece_agreement.csv"))
write_csv(cors, out_dir("ioi_articulation_v1_piece_beta_correlations.csv"))
write_csv(counts, out_dir("ioi_articulation_v1_piece_p_counts.csv"))

# --- readable markdown ----------------------------------------------------
md_table <- function(tbl, slices) {
  cols <- as.vector(t(outer(slices, c("ioi", "articulation"), paste, sep = "_")))
  cols <- intersect(cols, names(tbl))
  heads <- sub("_ioi$", " IOI", cols)
  heads <- sub("_articulation$", " art", heads)
  body <- tbl %>%
    select(section, predictor, all_of(cols)) %>%
    mutate(across(all_of(cols), ~ replace_na(.x, "—"))) %>%
    # A term absent from every slice in this table (e.g. movement dummies on the
    # by-piece fits) would be an all-dash row.
    filter(rowSums(across(all_of(cols), ~ .x != "—")) > 0)
  lines <- c(
    paste0("| Section | Predictor | ", paste(heads, collapse = " | "), " |"),
    paste0("|---|---|", strrep("---|", length(cols)))
  )
  last_section <- ""
  for (i in seq_len(nrow(body))) {
    sec <- as.character(body$section[i])
    shown <- if (identical(sec, last_section)) "" else sec
    last_section <- sec
    lines <- c(lines, paste0(
      "| ", shown, " | ", as.character(body$predictor[i]), " | ",
      paste(unlist(body[i, cols]), collapse = " | "), " |"
    ))
  }
  lines
}

md <- c(
  "# IOI and articulation v1 coefficients (readable)",
  "",
  "Generated by `analyses/ioi_articulation_coefs_table.R` from the current nested",
  "coefficient CSVs. Do not hand-edit.",
  "",
  "Piece-level standardized β (SD units of the fitted sample). Stars are the",
  "**CR1 cluster-robust** *p* (performer clusters), matching the forest colours:",
  "`***` *p* < .001, `**` < .01, `*` < .05. The averaged-notes columns are",
  "ordinary OLS (players already averaged out).",
  "",
  "**Signs.** IOI: negative = longer / slower, positive = shorter / faster.",
  "Articulation: negative = more gapped, positive = more overlapped.",
  "`—` = term absent in that piece (or not estimated).",
  "",
  "No organ dummy and no movement term on the by-piece fits. Pooled *p*-values",
  "are anti-conservative (notes nested in takes); do not lead with them.",
  "",
  "## By piece (lead)",
  "",
  md_table(wide, PIECES),
  "",
  "## Averaged notes and pooled notes (companion)",
  "",
  md_table(wide, c("averaged_notes", "pooled_notes")),
  "",
  "## Cross-piece agreement (forest terms only)",
  "",
  paste0(
    "| Family | Pairwise same sign | % | Terms in all four pieces | Same sign in all four |"
  ),
  "|---|---|---:|---:|---:|",
  sprintf(
    "| %s | %d / %d | %.1f | %d | %d |",
    agree$family, agree$n_pairwise_same_sign, agree$n_pairwise,
    agree$pct_pairwise_same_sign, agree$n_terms_in_all_pieces,
    agree$n_same_sign_in_all_pieces
  ),
  "",
  "β-vector correlations between pieces:",
  "",
  "| Family | Piece A | Piece B | r |",
  "|---|---|---|---:|",
  sprintf(
    "| %s | %s | %s | %.2f |",
    cors$family, cors$piece_a, cors$piece_b, cors$beta_vector_r
  ),
  "",
  "Clustered *p* counts (of terms estimated in that piece):",
  "",
  "| Family | Piece | Terms | p < .001 | p < .05 | p < .001 and |β| ≥ 0.1 |",
  "|---|---|---:|---:|---:|---:|",
  sprintf(
    "| %s | %s | %d | %d | %d | %d |",
    counts$family, counts$slice, counts$n_terms, counts$n_p_lt_001,
    counts$n_p_lt_05, counts$n_noticeable_and_p_lt_001
  ),
  ""
)

writeLines(md, out_dir("ioi_articulation_v1_coefs.md"))
message(out_dir("ioi_articulation_v1_coefs.md"))
