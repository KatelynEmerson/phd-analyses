# Compare the rebuilt interpretation parquet with the copy saved before the
# 2026-11-16 changes (note-length fixes in notes.csv; release-not-observed flags).
#
# Lists every score note whose score-side coding changed: voice, isochronous-run
# role, phrase or chord annotation, written offset, which notes end or start
# together (asynchrony chord membership), and whether it abuts the next note
# (articulation sample). Changes are expected at and next to the 20 corrected
# notes; anything else needs a look before the models are trusted.
#
# Run from the repo root after source("setup/df_interpretation_note_features.R"):
#   Rscript tools/compare_rebuild_2026-11-16.R
# Writes output/analyses/audit/rebuild_comparison_2026-11-16*.csv and prints a summary.

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
source("tools/output_paths.R")

# Optional argument: the earlier parquet to compare against (default: before the
# 2026-11-16 changes). For the 2026-11-17 batch use
#   Rscript tools/compare_rebuild_2026-11-16.R input/backups_2026-11-16/df_interpretation_note_features_before_2026-11-17.parquet
args <- commandArgs(trailingOnly = TRUE)
old_path <- if (length(args) >= 1) args[[1]] else
  "input/backups_2026-11-16/df_interpretation_note_features_before_2026-11-16.parquet"
tag <- if (length(args) >= 1) "2026-11-17" else "2026-11-16"
new_path <- "input/df_interpretation_note_features.parquet"
stopifnot(file.exists(old_path), file.exists(new_path))
if (file.mtime(new_path) <= file.mtime(old_path)) {
  stop("The parquet has not been rebuilt since the backup was taken.", call. = FALSE)
}

key <- c("performance", "partid", "ppartid")
watch <- c(
  "duration_beat", "offset_beat", "score_voice",
  "iso_run_role", "iso_run_cell_id", "iso_run_n_run_notes", "iso_run_terminator_duration_beat",
  "phrase_l1_is_start", "phrase_l1b_is_start", "phrase_l1_position",
  "cadence_type", "in_diminished_chord",
  "n_notes_at_offset", "offset_asynchrony_n_pitches", "onset_asynchrony_n_pitches",
  "score_gap_beat", "next_onset_beat", "n_beats_spanned", "crosses_barline",
  "score_voice_interval_to_next_semitones", "score_voice_interval_from_prev_semitones"
)
context <- c("piece", "movement", "onset_beat", "pitch_score")

old_cols <- names(open_dataset(old_path)$schema)
new_cols <- names(open_dataset(new_path)$schema)
watch <- intersect(watch, intersect(old_cols, new_cols))
missing <- setdiff(c(key, context), intersect(old_cols, new_cols))
if (length(missing)) stop("Missing in one parquet: ", paste(missing, collapse = ", "))

old <- read_parquet(old_path, col_select = all_of(c(key, context, watch)))
new <- read_parquet(new_path, col_select = all_of(c(key, context, watch)))
message("Rows: before ", nrow(old), ", after ", nrow(new))

dedupe <- function(d) {
  d %>% group_by(across(all_of(key))) %>% mutate(.dup = row_number()) %>% ungroup()
}
both <- full_join(
  dedupe(old), dedupe(new),
  by = c(key, ".dup"), suffix = c(".old", ".new")
)

same_val <- function(a, b) {
  if (is.numeric(a) && is.numeric(b)) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < 1e-8)
  } else {
    a <- as.character(a); b <- as.character(b)
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  }
}

long <- map_dfr(watch, function(col) {
  a <- both[[paste0(col, ".old")]]
  b <- both[[paste0(col, ".new")]]
  changed <- !same_val(a, b)
  tibble(
    column = col,
    performance = both$performance[changed],
    partid = both$partid[changed],
    piece = coalesce(both$piece.new, both$piece.old)[changed],
    onset_beat = coalesce(both$onset_beat.new, both$onset_beat.old)[changed],
    pitch_score = coalesce(both$pitch_score.new, both$pitch_score.old)[changed],
    old = as.character(a[changed]),
    new = as.character(b[changed])
  )
})

row_only <- both %>%
  filter(is.na(piece.old) | is.na(piece.new)) %>%
  transmute(performance, partid, change = if_else(is.na(piece.old), "added", "removed"))

note_names <- c("C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B")
bar_offset <- function(piece) if_else(piece == "542b", 1.5, 0)

by_note <- long %>%
  mutate(
    pos = onset_beat + bar_offset(piece),
    bar = floor(pos / 4) + 1,
    beat = pos %% 4 + 1,
    note = paste0(note_names[pitch_score %% 12 + 1], floor(pitch_score / 12) - 1)
  ) %>%
  count(column, piece, bar, beat, note, old, new, name = "n_performances") %>%
  arrange(column, piece, bar, beat, note)

write_csv(long, output_audit("analyses", paste0("rebuild_comparison_", tag, "_rows.csv")))
write_csv(by_note, output_audit("analyses", paste0("rebuild_comparison_", tag, "_by_note.csv")))
write_csv(row_only, output_audit("analyses", paste0("rebuild_comparison_", tag, "_rows_added_removed.csv")))

message("\nRows added or removed: ", nrow(row_only), " (0 expected for 2026-11-16; the restored notes for 2026-11-17)")
message("\nScore notes changed, by column (count of distinct score positions):")
print(by_note %>% distinct(column, piece, bar, beat, note) %>% count(column, piece), n = Inf)
message("\nVoice-label changes (expect none unless a corrected note changed a voice's path):")
print(filter(by_note, column == "score_voice"), n = Inf)
message("\nIso-run role changes:")
print(filter(by_note, column == "iso_run_role"), n = Inf)
