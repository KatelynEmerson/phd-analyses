# Benjamini–Hochberg on the frozen piece coefficients (3 Dec 2026).
#
# Table B8 (S_fig3_fig4_coefficients.tsv) is built from the four
# *_v1_coefs.csv files by analyses/si_tables_for_sheets.R. That TSV stores
# starred betas, not the p values, so this check reads the CSVs.
#
# Piece rows only (542a, 542b, MI, MIV). The pooled and averaged slices are
# left out. Drop the Fugue display copy of Phrase-start (is_joint_copy), so
# that estimate is tested once, on Cadential resolution. Leave out rows with
# no clustered p (unestimated asynchrony valley terms). Then BH on the
# remaining performer-clustered p values:
#   (a) one correction across all four techniques
#   (b) one correction within each technique
# Significant means p < .05.
#
# shared_effect marks the terms the 3 Dec check was asked to watch: on-beat
# overlap, Terminator detachment, Penultimate lengthening, Cadential
# resolution lengthening, chord-size asynchrony, and Pedal. The script stops
# if any of those that are significant before correction lose either BH.
#
# Run from the organ_score_expression project root:
#   Rscript analyses/benjamini_hochberg_coefficients.R
#
# Writes:
#   output/analyses/summaries/benjamini_hochberg_counts.csv
#   output/analyses/summaries/benjamini_hochberg_coefficients.csv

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

ALPHA <- 0.05
PIECE_LEVELS <- c("542a", "542b", "MI", "MIV")
TECH_LEVELS <- c("IOI", "Articulation", "Onset asynchrony", "Offset asynchrony")
ON_BEAT_TERMS <- c(
  "is_on_beat", "on_vs_inside_beat_2", "on_vs_inside_beat_3", "on_vs_inside_beat_4"
)

# Counts from the 3 Dec 2026 check. The script stops if a refit moves them.
EXPECT_COUNTS <- tibble::tribble(
  ~scope, ~n_tested, ~n_sig_05, ~n_sig_bh_within_technique, ~n_sig_bh_all_models,
  "All models", 416L, 290L, 277L, 276L,
  "IOI", 110L, 100L, 100L, 97L,
  "Articulation", 110L, 80L, 77L, 77L,
  "Onset asynchrony", 98L, 41L, 35L, 37L,
  "Offset asynchrony", 98L, 69L, 65L, 65L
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

shared_effect_label <- function(technique, term) {
  case_when(
    technique == "Articulation" & term %in% ON_BEAT_TERMS ~ "On-beat overlap",
    technique == "Articulation" & term == "iso_run_fterminator" ~ "Terminator detachment",
    technique == "IOI" & term == "iso_run_fpenultimate" ~ "Penultimate lengthening",
    technique == "IOI" & term == "is_cadence" ~ "Cadential resolution lengthening",
    technique %in% c("Onset asynchrony", "Offset asynchrony") & term == "n_pitches_z" ~
      "Chord size asynchrony",
    term == "voice_fPedal" ~ "Pedal",
    TRUE ~ NA_character_
  )
}

stems <- c("ioi", "articulation", "onset_asynchrony", "offset_asynchrony")
piece_rows <- bind_rows(lapply(stems, function(stem) {
  read_csv(
    output_model("analyses", paste0(stem, "_v1_coefs.csv")),
    show_col_types = FALSE
  ) %>%
    mutate(technique = tech_from_file(stem))
})) %>%
  filter(slice %in% PIECE_LEVELS, term != "(Intercept)")

stopifnot(all(piece_rows$se_type == "CR1_performer"))

joint_copies <- piece_rows %>% filter(is_joint_copy %in% TRUE)
tested_pool <- drop_v1_joint_copies(piece_rows)
unestimated <- tested_pool %>% filter(is.na(p.value))
tested <- tested_pool %>% filter(!is.na(p.value))

stopifnot(nrow(joint_copies) == 4L)
stopifnot(nrow(unestimated) == 16L)
stopifnot(all(unestimated$technique %in% c("Onset asynchrony", "Offset asynchrony")))
stopifnot(all(unestimated$term %in% c(
  "phrase_l1_is_primary_valley", "phrase_l1_is_secondary_valley"
)))

tested <- tested %>%
  mutate(
    technique = factor(technique, levels = TECH_LEVELS),
    piece = factor(slice, levels = PIECE_LEVELS),
    predictor = unname(label_coef_term(term)),
    shared_effect = shared_effect_label(as.character(technique), term),
    p_bh_all_models = p.adjust(p.value, method = "BH")
  ) %>%
  group_by(technique) %>%
  mutate(p_bh_within_technique = p.adjust(p.value, method = "BH")) %>%
  ungroup() %>%
  mutate(
    sig_05 = p.value < ALPHA,
    sig_bh_all_models = p_bh_all_models < ALPHA,
    sig_bh_within_technique = p_bh_within_technique < ALPHA
  )

stopifnot(!any(is.na(tested$predictor)))

named_sig <- tested %>% filter(!is.na(shared_effect), sig_05)
stopifnot(nrow(named_sig) > 0L)
stopifnot(all(named_sig$sig_bh_all_models), all(named_sig$sig_bh_within_technique))

count_scope <- function(d, scope) {
  tibble(
    scope = scope,
    n_tested = nrow(d),
    n_sig_05 = sum(d$sig_05),
    n_sig_bh_within_technique = sum(d$sig_bh_within_technique),
    n_sig_bh_all_models = sum(d$sig_bh_all_models),
    n_lose_bh_all_models = sum(d$sig_05 & !d$sig_bh_all_models),
    n_lose_bh_within_technique = sum(d$sig_05 & !d$sig_bh_within_technique)
  )
}

counts <- bind_rows(
  count_scope(tested, "All models"),
  lapply(TECH_LEVELS, function(tech) count_scope(filter(tested, technique == tech), tech))
) %>%
  mutate(scope = factor(scope, levels = c("All models", TECH_LEVELS))) %>%
  arrange(scope)

check <- counts %>%
  mutate(scope = as.character(scope)) %>%
  inner_join(EXPECT_COUNTS %>% mutate(scope = as.character(scope)), by = "scope", suffix = c("", "_expect"))
stopifnot(nrow(check) == nrow(EXPECT_COUNTS))
stopifnot(
  all(check$n_tested == check$n_tested_expect),
  all(check$n_sig_05 == check$n_sig_05_expect),
  all(check$n_sig_bh_within_technique == check$n_sig_bh_within_technique_expect),
  all(check$n_sig_bh_all_models == check$n_sig_bh_all_models_expect)
)

coefficients <- tested %>%
  transmute(
    technique, piece, term, predictor, shared_effect,
    estimate, std_error = std.error, p_value = p.value,
    p_bh_all_models, p_bh_within_technique,
    sig_05, sig_bh_all_models, sig_bh_within_technique
  ) %>%
  arrange(technique, piece, term)

counts_path <- output_summary("analyses", "benjamini_hochberg_counts.csv")
coef_path <- output_summary("analyses", "benjamini_hochberg_coefficients.csv")
write_csv(counts, counts_path)
write_csv(coefficients, coef_path)

message("Wrote ", counts_path)
message("Wrote ", coef_path)
message(
  "Excluded ", nrow(joint_copies), " Fugue joint-copy rows and ",
  nrow(unestimated), " unestimated valley rows."
)
print(as.data.frame(counts), row.names = FALSE)
