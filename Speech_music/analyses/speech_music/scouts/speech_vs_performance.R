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
# Speech vs performance: Rainbow / Dickinson syllable rate and nPVI against
# beatwise mean tempo (mean_tempo_beatwise), beat-grid tempo SD, and note-IOI nPVI.
# The chapter mean tempo is mean_tempo in analyses/speech_music/speech_performance_reliability.R.
#
# Reads workbooks from speech_analyses (pinned). Does not copy them. Does not
# use the v1 regression mask. Run from the project root:
#   Rscript analyses/speech_music/scouts/speech_vs_performance.R

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("vendor/organ_score_expression/score_feature_v1_contract.R")
source("tools/performer_demographics.R")
source("tools/playing_technique_colours.R")
source("analyses/_speech.R")
source("analyses/_performance_timing.R")
source("analyses/_tempo_map_helpers.R")
source("analyses/_pacing.R")

assert_pins()
assert_speech_pin()

stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))
stopifnot(isTRUE(all.equal(npvi_from_durations(c(3, 3, 6)), 100 / 3)))
stopifnot(isTRUE(all.equal(npvi_from_durations(c(4, 6, 8)), 240 / 7)))

demo <- load_performer_demographics() %>%
  select(performer, birth_country, native_language_group)

message("Reading speech syllables…")
speech_syllables <- load_speech_syllables()
speech_summary <- summarise_speech_recordings(speech_syllables) %>%
  left_join(demo, by = "performer") %>%
  arrange(corpus, performer, recording_id)
write_csv(speech_summary, output_path("speech_music", "scouts", "summaries", "speech_by_recording.csv"))

message("Reading performed onsets and notes.csv…")
notes <- read_performance_notes() %>%
  filter(movement %in% PIECES)
ioi_npvi <- performance_timing_by_slice(notes)

notes_raw <- read_csv(
  notes_csv_path(),
  col_select = c(
    "performance", "performer", "organ", "piece", "take",
    "onset_beat", "onset_sec"
  ),
  show_col_types = FALSE
)
tempo <- beat_tempo_summary(beat_tempo_from_notes(notes_raw))

perf <- tempo %>%
  left_join(
    ioi_npvi,
    by = c("performer", "movement", "organ", "performance")
  ) %>%
  left_join(demo, by = "performer") %>%
  arrange(movement, organ, performer)
write_csv(perf, output_path("speech_music", "scouts", "summaries", "performance_timing_by_slice.csv"))

speech_for_join <- speech_summary %>%
  filter(corpus %in% SPEECH_COMPARE_CORPORA, !is_redo) %>%
  select(
    performer,
    speech_corpus = corpus,
    speech_nPVI = nPVI,
    n_syllables,
    mean_syllable_rate_per_min,
    sd_instantaneous_rate_per_min,
    native_language_group,
    birth_country
  )

joined <- speech_for_join %>%
  inner_join(
    perf %>% select(
      performer, movement, organ,
      n_tempo_map_points, mean_tempo_beatwise, sd_tempo_bpm,
      n_ioi_notes, nPVI
    ),
    by = "performer",
    relationship = "many-to-many"
  )
write_csv(joined, output_path("speech_music", "scouts", "summaries", "speech_vs_performance.csv"))

corr_row <- function(df, x, y) {
  xx <- df[[x]]
  yy <- df[[y]]
  ok <- is.finite(xx) & is.finite(yy)
  n <- sum(ok)
  tibble(
    n = n,
    r_pearson = if (n < 3L) NA_real_ else stats::cor(xx[ok], yy[ok]),
    rho_spearman = if (n < 3L) {
      NA_real_
    } else {
      suppressWarnings(stats::cor(xx[ok], yy[ok], method = "spearman"))
    }
  )
}

pair_specs <- list(
  list(
    x = "mean_syllable_rate_per_min",
    y = "mean_tempo_beatwise",
    file = "speech_rate_vs_tempo",
    title = "Mean syllable rate vs mean tempo",
    xlab = "Syllables per minute (passage wall time)",
    ylab = "Mean beat-span tempo (BPM)"
  ),
  list(
    x = "sd_instantaneous_rate_per_min",
    y = "sd_tempo_bpm",
    file = "speech_rate_sd_vs_tempo_sd",
    title = "Syllable-rate SD vs tempo SD",
    xlab = "SD of instantaneous syllable rate (syllables / min)",
    ylab = "SD of beat-span tempo (BPM)"
  ),
  list(
    x = "speech_nPVI",
    y = "nPVI",
    file = "speech_npvi_vs_ioi_npvi",
    title = "Syllable nPVI vs note-IOI nPVI",
    xlab = "nPVI of syllable durations",
    ylab = "nPVI of note IOI (pair-weighted across voices)"
  )
)

native_language_colours <- c(
  English = "#2F86F0",
  French = "#E15759",
  German = "#B07AA1",
  Korean = "#4E79A7",
  Swedish = "#59A14F",
  Italian = "#F28E2B",
  Mandarin = "#EDC948"
)

write_pair_plot <- function(spec) {
  d <- joined %>% filter(is.finite(.data[[spec$x]]), is.finite(.data[[spec$y]]))
  stats <- d %>%
    group_by(speech_corpus, movement) %>%
    group_modify(~ corr_row(.x, spec$x, spec$y)) %>%
    ungroup()
  write_csv(
    stats,
    output_path("speech_music", "scouts", "summaries", paste0(spec$file, "_correlations.csv"))
  )
  p <- ggplot(d, aes(.data[[spec$x]], .data[[spec$y]], colour = native_language_group, shape = organ)) +
    geom_point(alpha = 0.85, size = 2.1) +
    geom_smooth(
      aes(group = 1),
      method = "lm",
      se = FALSE,
      linewidth = 0.4,
      colour = "grey35",
      formula = y ~ x
    ) +
    scale_colour_manual(values = native_language_colours, na.value = "grey40") +
    scale_shape_organ() +
    facet_grid(speech_corpus ~ movement) +
    labs(
      title = spec$title,
      subtitle = paste(
        "Speech: Rainbow prose and Dickinson poetry.",
        "Tempo: one-beat IBI spans from notes.csv, take 1, E and Q.",
        "Not the v1 regression sample."
      ),
      x = spec$xlab,
      y = spec$ylab,
      colour = "Native language"
    ) +
    theme_bw(base_size = 10) +
    theme(
      strip.background = element_rect(fill = "grey95"),
      legend.position = "bottom"
    )
  save_figure(
    output_path("speech_music", "scouts", "figures", "scatters", paste0(spec$file, ".png")),
    p,
    width = 11,
    height = 6.5,
    dpi = 150,
    bg = "white"
  )
  invisible(stats)
}

for (spec in pair_specs) {
  message(spec$title, "…")
  write_pair_plot(spec)
}

message(
  "Speech recordings: ", nrow(speech_summary),
  "; performance slices: ", nrow(perf),
  "; joined rows: ", nrow(joined)
)
message("Done.")
