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
# Syllable nPVI against written-duration run nPVI.
# Prose (Rainbow), poetry (Dickinson), and L1 (native-language passage).
# Music nPVI is the pair-weighted run score from note_value_npvi.R:
# take 1, highest pitch per onset, pairs only inside one written value.
# Each panel is one organ, with Pearson r and Spearman rho for that panel.
#
# 542a and 542b: semiquaver and quaver (the Speech_music scatters).
# MI and MIV: written values that already have a note-value figure and a
# finite performance nPVI (at least 200 notes in runs of length 2 or more).
#
# Does not refit run nPVI. Run note_value_npvi.R first. Run from the project root:
#   Rscript analyses/npvi/speech_vs_note_value_npvi.R
#
# Tables: output/speech_music/earlier/summaries/speech_vs_note_value_*
# Figures: output/speech_music/earlier/speech_vs_note_value/

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("tools/playing_technique_colours.R")
source("analyses/_speech.R")
source("analyses/npvi/_note_value_npvi.R")

assert_speech_pin()

stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))

SAMPLE_LEVELS <- c("Prose", "Poetry", "L1")
ORGAN_LEVELS <- c("E", "Q")

# 542a/542b stay on the Speech_music pair. Mendelssohn uses every written
# value that note_value_npvi.R already draws and that has a finite nPVI.
COMPARE <- tibble::tribble(
  ~movement, ~note_value,
  "542a", "semiquaver",
  "542a", "quaver",
  "542b", "semiquaver",
  "542b", "quaver",
  "MI", "quaver",
  "MI", "crotchet",
  "MI", "minim",
  "MIV", "semiquaver",
  "MIV", "quaver",
  "MIV", "crotchet",
  "MIV", "minim"
)

music_path <- file.path("output", "npvi", "summaries", "note_value_npvi_by_performance.csv")
if (!file.exists(music_path)) {
  stop(
    "Missing ", music_path, ". Run analyses/npvi/note_value_npvi.R first.",
    call. = FALSE
  )
}

corr_row <- function(df) {
  xx <- df$speech_nPVI
  yy <- df$music_nPVI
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

fmt_r <- function(x) {
  if (!is.finite(x)) "NA" else sprintf("%.3f", x)
}

demo <- load_performer_demographics() %>%
  distinct(
    .data$performer,
    .data$birth_country,
    .data$native_language_group
  )

message("Reading speech syllables…")
recordings <- summarise_speech_recordings(load_speech_syllables()) %>%
  filter(!.data$is_redo) %>%
  group_by(.data$corpus, .data$performer) %>%
  slice_max(.data$n_syllables, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  left_join(demo, by = "performer") %>%
  mutate(l1_corpus = l1_corpus_for(.data$native_language_group))

speech <- bind_rows(
  recordings %>% filter(.data$corpus == "prose") %>% mutate(sample = "Prose"),
  recordings %>% filter(.data$corpus == "poetry") %>% mutate(sample = "Poetry"),
  recordings %>%
    filter(!is.na(.data$l1_corpus), .data$corpus == .data$l1_corpus) %>%
    mutate(sample = "L1")
) %>%
  transmute(
    performer,
    sample = factor(.data$sample, levels = SAMPLE_LEVELS),
    corpus,
    speech_nPVI = .data$nPVI,
    n_syllables,
    native_language_group,
    birth_country
  )

music <- read_csv(music_path, show_col_types = FALSE) %>%
  inner_join(COMPARE, by = c("movement", "note_value")) %>%
  filter(.data$organ %in% ORGAN_LEVELS, is.finite(.data$nPVI)) %>%
  transmute(
    performer,
    performance,
    movement,
    organ = factor(.data$organ, levels = ORGAN_LEVELS),
    note_value,
    music_nPVI = .data$nPVI,
    n_pairs
  )

joined <- speech %>%
  inner_join(music, by = "performer", relationship = "many-to-many") %>%
  filter(is.finite(.data$speech_nPVI), is.finite(.data$music_nPVI)) %>%
  arrange(.data$movement, .data$note_value, .data$sample, .data$organ, .data$performer)

write_csv(
  joined,
  output_path("speech_music", "earlier", "summaries", "speech_vs_note_value_npvi.csv")
)

stats <- joined %>%
  group_by(.data$movement, .data$note_value, .data$sample, .data$organ) %>%
  group_modify(~ corr_row(.x)) %>%
  ungroup() %>%
  mutate(
    panel = paste(.data$sample, .data$organ),
    panel_lab = paste0(
      .data$sample, " · ", organ_id_labels[as.character(.data$organ)],
      "\nr = ", vapply(.data$r_pearson, fmt_r, character(1)),
      ", rho = ", vapply(.data$rho_spearman, fmt_r, character(1)),
      ", n = ", .data$n
    )
  )

write_csv(
  stats %>% select(-"panel", -"panel_lab"),
  output_path("speech_music", "earlier", "summaries", "speech_vs_note_value_npvi_correlations.csv")
)

panel_levels <- paste(rep(SAMPLE_LEVELS, each = 2L), rep(ORGAN_LEVELS, 3L))

plot_one <- function(movement, note_value) {
  # .env: dplyr would otherwise match these names to columns and keep every row.
  d <- joined %>%
    filter(
      .data$movement == .env$movement,
      .data$note_value == .env$note_value
    ) %>%
    left_join(
      stats %>% select("movement", "note_value", "sample", "organ", "panel", "panel_lab"),
      by = c("movement", "note_value", "sample", "organ")
    ) %>%
    mutate(
      panel = factor(.data$panel, levels = panel_levels),
      native_language_group = factor(
        .data$native_language_group,
        levels = names(NPVI_LANGUAGE_COLOURS)
      )
    )
  if (nrow(d) == 0L) {
    message("No joined rows for ", movement, " ", note_value)
    return(invisible(NULL))
  }
  label <- gsub("_", " ", note_value)
  lab_map <- d %>% distinct(.data$panel, .data$panel_lab)
  if (anyDuplicated(as.character(lab_map$panel)) > 0L) {
    stop("Strip labels are not unique for ", movement, " ", note_value, call. = FALSE)
  }
  p <- ggplot(d, aes(.data$speech_nPVI, .data$music_nPVI, colour = .data$native_language_group)) +
    geom_point(alpha = 0.85, size = 2.1) +
    geom_smooth(
      aes(group = 1),
      method = "lm",
      se = FALSE,
      linewidth = 0.4,
      colour = "grey35",
      formula = y ~ x
    ) +
    scale_colour_manual(values = NPVI_LANGUAGE_COLOURS, na.value = "grey40") +
    facet_wrap(
      vars(.data$panel),
      ncol = 2,
      labeller = as_labeller(setNames(lab_map$panel_lab, lab_map$panel))
    ) +
    labs(
      title = paste0("Syllable nPVI vs ", movement, " ", label, " nPVI"),
      subtitle = paste(
        "One organ per panel. The line, r, and rho are fit in that panel.",
        "L1 is the native-language passage (English L1 is Rainbow prose). Take-1 run nPVI, not note-IOI.",
        sep = "\n"
      ),
      x = "Syllable nPVI",
      y = paste0("nPVI of ", label, " runs"),
      colour = "Native language"
    ) +
    theme_bw(base_size = 10) +
    theme(
      strip.background = element_rect(fill = "grey95"),
      strip.text = element_text(size = 8),
      legend.position = "bottom",
      plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm")
    )
  file <- paste0(movement, "_", note_value, ".png")
  save_figure(
    output_path("speech_music", "earlier", "speech_vs_note_value", file),
    p,
    width = 10,
    height = 11,
    dpi = 150,
    bg = "white"
  )
  message("Wrote ", file)
  invisible(p)
}

for (i in seq_len(nrow(COMPARE))) {
  plot_one(COMPARE$movement[[i]], COMPARE$note_value[[i]])
}

message(
  "Joined rows: ", nrow(joined),
  "; correlation rows: ", nrow(stats)
)
message("Done.")
