# Note-IOI nPVI by performance.
# This pairs successive notes in a voice across written durations.
# It is not performed-note variability. Never use it where the question is
# how variable the playing is: that nPVI stays inside one written duration
# (analyses/npvi/note_value_npvi.R).
#
# Run from the project root:
#   Rscript analyses/npvi/performer_npvi.R
#
# Writes under output/npvi/{models,summaries,figures/<viz-type>}/.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("analyses/_speech.R")
source("analyses/_performance_timing.R")

assert_pins()

stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))
stopifnot(isTRUE(all.equal(npvi_from_durations(c(3, 3, 6)), 100 / 3)))
stopifnot(isTRUE(all.equal(npvi_from_durations(c(4, 6, 8)), 240 / 7)))

for (kind in c("models", "summaries", "figures")) {
  dir.create(file.path("output", "npvi", kind), recursive = TRUE, showWarnings = FALSE)
}

message("Reading performed onsets…")
notes <- read_performance_notes() %>%
  filter(movement %in% PIECES)
perf <- performance_timing_by_slice(notes) %>%
  transmute(
    performer, movement, organ, performance,
    n_ioi_notes, nPVI
  ) %>%
  arrange(movement, organ, performer)

write_csv(perf, output_path("npvi", "summaries", "note_ioi_npvi_by_performance.csv"))
message("Wrote ", nrow(perf), " rows to output/npvi/summaries/note_ioi_npvi_by_performance.csv")
