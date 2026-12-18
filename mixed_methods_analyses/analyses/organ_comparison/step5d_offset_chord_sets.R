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
# Step 5d. Offset asynchrony change, all shared chords against identical-pitch
# chords (Appendix D).
#
# Take 1. An offset chord has at least two captured pitches whose release was
# observed. The spread is the stored chord spread (repeated pitches are
# averaged first), as a percent of the crotchet. All shared chords are score
# offsets present at both organs. Identical-pitch chords are those where both
# organs captured the same score pitches, counting a repeated pitch twice.
# Each player contributes the median spread at each organ. The table reports
# the median of those medians, rounded to two decimal places, and how many
# players are less synchronous at Queens' (Queens' spread larger than Emmanuel).
#
# Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step5d_offset_chord_sets.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readr)
})

source("tools/output_paths.R")

se_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", unset = "")
if (!nzchar(se_root)) se_root <- "../organ_score_expression"

mv_name <- c("542a" = "Fantasia", "542b" = "Fugue", "MI" = "MI", "MIV" = "MIV")

same_pitches <- function(a, b) {
  length(a) == length(b) && !anyNA(a) && !anyNA(b) && all(a == b)
}

notes <- read_parquet(
  file.path(se_root, "input", "df_interpretation_note_features.parquet"),
  col_select = c(
    "performer", "movement", "organ", "take_number", "is_matched",
    "release_observed", "pitch_score", "offset_beat", "offset_sec",
    "performance_sec_per_beat", "offset_asynchrony_spread_sec"
  )
)
notes <- notes[
  notes$take_number == 1 & notes$is_matched %in% TRUE &
    notes$release_observed %in% TRUE & is.finite(notes$offset_sec) &
    is.finite(notes$pitch_score),
  ,
  drop = FALSE
]
notes$performer <- as.character(notes$performer)

events <- notes %>%
  group_by(movement, performer, organ, ev = offset_beat) %>%
  summarise(
    n = n(),
    val = first(offset_asynchrony_spread_sec) / first(performance_sec_per_beat) * 100,
    pitches = list(sort(pitch_score)),
    .groups = "drop"
  ) %>%
  filter(n >= 2, is.finite(val))

pair_set <- function(events, identical_pitches) {
  e <- events[events$organ == "E", , drop = FALSE]
  q <- events[events$organ == "Q", , drop = FALSE]
  hit <- match(
    paste(e$movement, e$performer, e$ev),
    paste(q$movement, q$performer, q$ev)
  )
  ok <- !is.na(hit)
  e <- e[ok, , drop = FALSE]
  q <- q[hit[ok], , drop = FALSE]
  if (identical_pitches) {
    keep <- mapply(same_pitches, e$pitches, q$pitches)
    e <- e[keep, , drop = FALSE]
    q <- q[keep, , drop = FALSE]
  }
  data.frame(
    movement = e$movement,
    performer = e$performer,
    E = e$val,
    Q = q$val,
    stringsAsFactors = FALSE
  )
}

summarise_set <- function(pairs, label) {
  player <- pairs %>%
    group_by(movement, performer) %>%
    summarise(
      n_chords = n(),
      E = median(E),
      Q = median(Q),
      .groups = "drop"
    ) %>%
    mutate(chg = Q - E)
  player %>%
    group_by(movement) %>%
    summarise(
      chord_set = label,
      players = n(),
      less_synchronous_at_Q = sum(chg > 0),
      median_E = round(median(E), 2),
      median_Q = round(median(Q), 2),
      median_change_points = round(median(chg), 2),
      chords_per_player_median = as.integer(median(n_chords)),
      .groups = "drop"
    )
}

shared <- pair_set(events, identical_pitches = FALSE)
identical <- pair_set(events, identical_pitches = TRUE)
out <- bind_rows(
  summarise_set(shared, "All chords captured at both organs"),
  summarise_set(identical, "Chords with identical captured pitches")
)
out$movement <- unname(mv_name[out$movement])
write_csv(
  out,
  output_path("organ_comparison", "summaries", "step5d_offset_chord_sets.csv")
)
message("Rows ", nrow(out))
