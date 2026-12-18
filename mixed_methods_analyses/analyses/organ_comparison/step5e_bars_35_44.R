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
# Step 5e. Between-player spread of Fantasia offset asynchrony at bars 35 and 44.
#
# Take 1. For each score offset, the interquartile range of players' chord
# spreads (percent of the crotchet). Offsets heard from fewer than 15 players
# are left out. The percentile is that offset's rank among the retained
# offsets at the same organ. Bars 35 and 44 contribute the offsets of notes
# that begin on beat 1 of the bar, at the start of the beat.
#
# Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step5e_bars_35_44.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readr)
})

source("tools/output_paths.R")

se_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", unset = "")
if (!nzchar(se_root)) se_root <- "../organ_score_expression"

notes <- read_parquet(
  file.path(se_root, "input", "df_interpretation_note_features.parquet"),
  col_select = c(
    "performer", "movement", "organ", "take_number", "release_observed",
    "offset_beat", "offset_sec", "performance_sec_per_beat",
    "offset_asynchrony_spread_sec", "onset_bar_number", "onset_beat_number",
    "onset_position_in_beat"
  )
)
fantasia <- notes[notes$take_number == 1 & notes$movement == "542a", , drop = FALSE]

chords <- fantasia[
  fantasia$release_observed %in% TRUE & is.finite(fantasia$offset_sec) &
    is.finite(fantasia$offset_asynchrony_spread_sec),
  ,
  drop = FALSE
]
chords <- chords %>%
  group_by(performer, organ, offset_beat) %>%
  summarise(
    pct = first(offset_asynchrony_spread_sec) / first(performance_sec_per_beat) * 100,
    .groups = "drop"
  )

variability <- chords %>%
  group_by(organ, offset_beat) %>%
  summarise(
    players = n(),
    iqr = quantile(pct, 0.75, type = 7) - quantile(pct, 0.25, type = 7),
    .groups = "drop"
  ) %>%
  filter(players >= 15) %>%
  group_by(organ) %>%
  mutate(pctile = rank(iqr, ties.method = "average") / n() * 100) %>%
  ungroup()

targets <- fantasia[
  fantasia$onset_bar_number %in% c(35, 44) &
    fantasia$onset_beat_number == 1 &
    fantasia$onset_position_in_beat == 0,
  c("organ", "onset_bar_number", "offset_beat")
]
targets <- unique(targets)
names(targets)[names(targets) == "onset_bar_number"] <- "bar"

n_by_organ <- variability %>% count(organ, name = "n_events")
out <- variability %>%
  inner_join(targets, by = c("organ", "offset_beat")) %>%
  left_join(n_by_organ, by = "organ") %>%
  transmute(
    organ,
    bar,
    offset_beat,
    players,
    iqr = round(iqr, 2),
    pctile = round(pctile, 1),
    n_events
  ) %>%
  arrange(organ, bar, offset_beat)

write_csv(
  out,
  output_path("organ_comparison", "summaries", "step5e_bars_35_44.csv")
)
message("Rows ", nrow(out))
