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
# Written-duration run nPVI for 542a, 542b, MI, and MIV.
# Reads notes.csv from organ_score_expression. Does not copy it.
# Does not use the v1 regression mask. Take 1, Emmanuel and Queens'.
#
# Run from the project root:
#   Rscript analyses/npvi/note_value_npvi.R
#
# Tables: output/npvi/summaries/note_value_*
# Figures: output/npvi/figures/note_values/

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/playing_technique_colours.R")
source("tools/performer_demographics.R")
source("analyses/_pacing.R")
source("analyses/_speech.R")
source("analyses/npvi/_note_value_npvi.R")

# Does not load the v1 contract or the parquet. notes.csv is not TABLE_PIN.
# Do not call update_model_pin.R from here.
stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))

demo <- load_performer_demographics() %>%
  distinct(.data$performer, .data$native_language_group, .data$birth_country)

message("Reading notes.csv…")
notes <- read_csv(
  notes_csv_path(),
  col_select = c(
    "performance", "performer", "organ", "piece", "take",
    "onset_beat", "duration_beat", "onset_sec", "pitch_score"
  ),
  show_col_types = FALSE
) %>%
  filter(
    .data$organ %in% c("E", "Q"),
    .data$take == "take1",
    .data$piece %in% NOTE_VALUE_PIECES
  )

by_performance <- list()
counts <- list()

for (movement in names(NOTE_VALUE_PIECES)) {
  message("Collapsing ", movement, "…")
  onsets <- notes %>%
    filter(.data$piece == NOTE_VALUE_PIECES[[movement]]) %>%
    collapse_highest_pitch()
  for (i in seq_len(nrow(NOTE_VALUES))) {
    target <- NOTE_VALUES$duration_beat[[i]]
    note_value <- NOTE_VALUES$note_value[[i]]
    message("  ", note_value)
    out <- run_npvi_for_duration(onsets, target, note_value, movement)
    by_performance[[paste(movement, note_value)]] <- out$by_performance
    counts[[paste(movement, note_value)]] <- out$counts
  }
}

perf <- bind_rows(by_performance) %>%
  left_join(demo, by = "performer") %>%
  arrange(.data$movement, .data$note_value, .data$organ, .data$performer)

count_tbl <- bind_rows(counts) %>%
  mutate(
    draw_figure = (
      .data$n_notes_entering >= MIN_NOTES_ENTERING |
        (.data$movement == "542b" & .data$note_value %in% c("semiquaver", "quaver", "crotchet"))
    ) & .data$n_performances_finite > 0L
  ) %>%
  arrange(.data$movement, .data$duration_beat)

write_csv(perf, output_path("npvi", "summaries", "note_value_npvi_by_performance.csv"))
write_csv(count_tbl, output_path("npvi", "summaries", "note_value_npvi_counts.csv"))

drawn <- count_tbl %>% filter(.data$draw_figure)
for (i in seq_len(nrow(drawn))) {
  mov <- drawn$movement[[i]]
  val <- drawn$note_value[[i]]
  slice <- perf %>%
    filter(.data$movement == mov, .data$note_value == val, is.finite(.data$nPVI))
  if (nrow(slice) == 0L) {
    next
  }
  file <- paste0(mov, "_", val, "_nPVI.png")
  save_figure(
    output_path("npvi", "figures", "note_values", file),
    plot_note_value_npvi(slice, mov, val),
    width = 16,
    height = 5.5,
    dpi = 150,
    bg = "white"
  )
  message("Wrote ", file)
}

print(count_tbl, n = nrow(count_tbl))
message("Note-value nPVI figures: ", nrow(drawn))
