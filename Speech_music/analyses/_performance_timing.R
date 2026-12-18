# Voice-wise note-IOI nPVI from every finite performed onset. This nPVI mixes
# written durations and is not performed-note variability. Within-duration run
# nPVI is analyses/npvi/note_value_npvi.R.
#
# Tempo analyses use the beat grid from notes.csv via analyses/_pacing.R. Do
# not compute mean tempo or tempo SD from within-beat note durations.

PERFORMANCE_TIMING_COLS <- c(
  "performer", "movement", "organ", "performance",
  "onset_beat", "onset_sec", "note_ioi_sec", "score_voice"
)

read_performance_notes <- function(columns = PERFORMANCE_TIMING_COLS) {
  path <- file.path(
    score_expression_root(),
    "input",
    "df_interpretation_note_features.parquet"
  )
  arrow::read_parquet(path, col_select = tidyselect::all_of(columns))
}

performance_timing_by_slice <- function(notes) {
  onsets <- filter_performed_onsets(notes)
  voice_npvi <- onsets %>%
    filter(is.finite(note_ioi_sec), note_ioi_sec > 0) %>%
    mutate(
      voice = if_else(
        is.na(score_voice) | score_voice == "",
        "other",
        as.character(score_voice)
      )
    ) %>%
    group_by(performer, movement, organ, performance, voice) %>%
    arrange(onset_beat, .by_group = TRUE) %>%
    summarize(
      n_ioi = n(),
      nPVI_voice = npvi_from_durations(note_ioi_sec),
      .groups = "drop"
    ) %>%
    mutate(n_pairs = pmax(n_ioi - 1L, 0L))
  voice_npvi %>%
    group_by(performer, movement, organ, performance) %>%
    summarize(
      n_ioi_notes = sum(n_ioi),
      nPVI = {
        ok <- is.finite(nPVI_voice) & n_pairs > 0
        if (!any(ok)) {
          NA_real_
        } else {
          stats::weighted.mean(nPVI_voice[ok], w = n_pairs[ok])
        }
      },
      .groups = "drop"
    )
}
