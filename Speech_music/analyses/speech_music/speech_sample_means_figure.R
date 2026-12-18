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
# Speech means by sample and speaker group.
# The figure connects group means and draws ±1 SE.
# The top row is all speakers. The bottom row is English-L1 versus non-English
# L1. Prose versus poetry is the line. The non-English line also starts at
# their L1 passage. Points are not dodged. ±1 SD is wider than these shifts,
# so the whiskers are SEs.
# Reads the reliability speech table. Run from the project root after
# analyses/speech_music/speech_performance_reliability.R:
#   Rscript analyses/speech_music/speech_sample_means_figure.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
})
source("analyses/_figure_file.R")
source("tools/output_paths.R")

speech <- read_csv(
  "output/speech_music/summaries/speech_sample_measure_table.csv",
  show_col_types = FALSE
)

person <- speech %>%
  mutate(
    speaker_group = if_else(
      native_language_group == "English",
      "English-L1",
      "Other-L1"
    )
  ) %>%
  filter(!(sample == "L1" & speaker_group == "English-L1")) %>%
  select(
    sample, performer, speaker_group,
    speaking_rate, sd_instantaneous_rate_per_min, cv_syllable_duration_pct, nPVI
  ) %>%
  pivot_longer(
    c(speaking_rate, sd_instantaneous_rate_per_min, cv_syllable_duration_pct, nPVI),
    names_to = "measure",
    values_to = "value"
  )

summarise_cells <- function(df) {
  df %>%
    group_by(measure, sample, speaker_group) %>%
    summarise(
      n = n(),
      mean = mean(value),
      sd = sd(value),
      se = sd(value) / sqrt(n()),
      .groups = "drop"
    )
}

plot_df <- bind_rows(
  person %>%
    filter(sample != "L1") %>%
    mutate(speaker_group = "All speakers") %>%
    summarise_cells(),
  summarise_cells(person)
) %>%
  mutate(
    sample = factor(sample, levels = c("L1", "Prose", "Poetry")),
    speaker_group = factor(
      speaker_group,
      levels = c("All speakers", "English-L1", "Other-L1")
    ),
    measure = factor(
      measure,
      levels = c(
        "speaking_rate", "sd_instantaneous_rate_per_min",
        "cv_syllable_duration_pct", "nPVI"
      ),
      labels = c(
        "Speaking rate (syllables/min)",
        "Speaking-rate SD (syllables/min)",
        "Syllable-duration CV (%)",
        "nPVI"
      )
    )
  )

write_csv(
  plot_df,
  output_path(
    "speech_music", "summaries", "reader_tables",
    "table_speech_means_by_speaker_group.csv"
  )
)

group_colours <- c(
  "All speakers" = "#4D4D4D",
  "English-L1" = "#0072B2",
  "Other-L1" = "#D55E00"
)

means <- plot_df %>%
  mutate(
    panel_row = if_else(speaker_group == "All speakers", "All speakers", "By first language"),
    panel_row = factor(panel_row, levels = c("All speakers", "By first language")),
    sample = factor(sample, levels = c("L1", "Prose", "Poetry")),
    speaker_group = factor(speaker_group, levels = names(group_colours))
  )

measure_column <- function(measure_label, show_y) {
  ggplot(
    filter(means, measure == measure_label),
    aes(sample, mean, colour = speaker_group, group = speaker_group)
  ) +
    geom_line(linewidth = 0.7) +
    geom_errorbar(
      aes(ymin = mean - se, ymax = mean + se),
      width = 0.12,
      linewidth = 0.5
    ) +
    geom_point(size = 2.6) +
    facet_grid(rows = vars(panel_row)) +
    scale_colour_manual(values = group_colours, drop = FALSE) +
    scale_x_discrete(drop = FALSE, labels = c(L1 = "Non-English reading", Prose = "Prose", Poetry = "Poetry")) +
    labs(x = NULL, y = if (show_y) "Mean" else NULL, title = measure_label, colour = NULL) +
    theme_bw(base_size = 12, base_family = "Times New Roman") +
    theme(
      plot.title = element_text(hjust = 0.5, size = 12),
      axis.text = element_text(size = 9.8),
      strip.text = element_text(size = 9.8),
      strip.background = element_rect(fill = "grey95"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      plot.margin = margin(4, 8, 4, 4)
    )
}

measure_labels <- levels(means$measure)
columns <- Map(
  measure_column,
  measure_labels,
  c(TRUE, rep(FALSE, length(measure_labels) - 1L))
)

p <- wrap_plots(columns, nrow = 1) +
  plot_layout(guides = "collect") +
  plot_annotation(
    caption = "Mean \u00b11 SE. All speakers are prose and poetry. The non-English line starts at their native-language passage."
  ) &
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 9.8, family = "Times New Roman"),
    plot.caption = element_text(hjust = 0, size = 10, family = "Times New Roman")
  )

save_figure(
  output_path(
    "speech_music", "figures", "reader",
    "figure_speech_means_by_speaker_group.png"
  ),
  p,
  width = 13.4,
  height = 6.6,
  dpi = 200,
  bg = "white",
  stamp_family = "Times New Roman",
  stamp_size = 9
)

message("Wrote figure_speech_means_by_speaker_group.png")
