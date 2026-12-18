# Speech nPVI by performer and by native-language group.
# Prose and poetry are the passages every reader recorded. L1 is that reader's
# own language: Rainbow prose for English, otherwise the language workbook.
# Redo sheets are dropped. Birth country and native language come from the
# performers spreadsheet.
#
# Group-mean figures use ±1 SE of the performer mean. The summary table also
# stores a 95% Student-t CI. n = 1 has no interval.
#
# Run from the project root:
#   Rscript analyses/npvi/speech_sample_npvi.R
#
# Tables: output/speech_music/earlier/summaries/speech_*
# Figures: output/speech_music/earlier/speech/

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("analyses/_speech.R")
source("analyses/npvi/_note_value_npvi.R")

# Speech workbooks only. This script does not load the v1 contract.
assert_speech_pin()

stopifnot(isTRUE(all.equal(npvi_from_durations(c(1, 2, 3)), 160 / 3)))

BIRTH_COUNTRY_COLOURS <- c(
  USA = "#0505ff",
  Canada = "#0d46c0",
  England = "#050858",
  China = "#baa638",
  `South Korea` = "#28c5f0",
  France = "#e31a1c",
  Germany = "#f314ff",
  Italy = "#ff7700",
  Sweden = "#0aae41",
  Switzerland = "#861c1c",
  Australia = "#6B3FA0"
)

SAMPLE_LEVELS <- c("L1", "Prose", "Poetry")

mean_se_ci <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  m <- if (n == 0L) NA_real_ else mean(x)
  if (n < 2L) {
    return(tibble(
      n = n,
      nPVI = m,
      se = NA_real_,
      ci95_low = NA_real_,
      ci95_high = NA_real_
    ))
  }
  se <- stats::sd(x) / sqrt(n)
  half <- stats::qt(0.975, n - 1L) * se
  tibble(
    n = n,
    nPVI = m,
    se = se,
    ci95_low = m - half,
    ci95_high = m + half
  )
}

demo <- load_performer_demographics() %>%
  distinct(
    .data$performer,
    .data$birth_country,
    .data$native_language_group,
    .data$native_language_full
  )

message("Reading speech syllables…")
recordings <- summarise_speech_recordings(load_speech_syllables()) %>%
  filter(!.data$is_redo) %>%
  group_by(.data$corpus, .data$performer) %>%
  slice_max(.data$n_syllables, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  left_join(demo, by = "performer") %>%
  mutate(
    l1_corpus = l1_corpus_for(.data$native_language_group),
    birth_country = factor(.data$birth_country, levels = names(BIRTH_COUNTRY_COLOURS))
  )

unmatched <- recordings %>% filter(is.na(.data$native_language_group))
if (nrow(unmatched) > 0L) {
  message(
    "No demographics for: ",
    paste(unique(unmatched$performer), collapse = ", ")
  )
}

l1 <- recordings %>%
  filter(!is.na(.data$l1_corpus), .data$corpus == .data$l1_corpus) %>%
  mutate(sample = "L1")
prose <- recordings %>%
  filter(.data$corpus == "prose") %>%
  mutate(sample = "Prose")
poetry <- recordings %>%
  filter(.data$corpus == "poetry") %>%
  mutate(sample = "Poetry")

by_sample <- bind_rows(l1, prose, poetry) %>%
  mutate(sample = factor(.data$sample, levels = SAMPLE_LEVELS)) %>%
  arrange(.data$sample, .data$nPVI, .data$performer)

write_csv(
  recordings %>% select(
    corpus, performer, recording_id, n_syllables, nPVI,
    birth_country, native_language_group, native_language_full, l1_corpus
  ),
  output_path("speech_music", "earlier", "summaries", "speech_npvi_by_recording.csv")
)
write_csv(
  by_sample %>% select(
    sample, corpus, performer, n_syllables, nPVI,
    birth_country, native_language_group
  ),
  output_path("speech_music", "earlier", "summaries", "speech_npvi_by_sample.csv")
)

plot_performers <- function(df, title, subtitle) {
  ordered <- df %>%
    arrange(.data$sample, .data$nPVI, .data$performer) %>%
    mutate(
      axis = factor(
        paste(.data$sample, .data$performer, sep = "|"),
        levels = unique(paste(.data$sample, .data$performer, sep = "|"))
      )
    )
  p <- ggplot(ordered, aes(x = .data$axis, y = .data$nPVI, colour = .data$birth_country)) +
    geom_point(size = 2.2, alpha = 0.9) +
    scale_colour_manual(values = BIRTH_COUNTRY_COLOURS, drop = TRUE) +
    scale_x_discrete(labels = function(x) sub("^[^|]+\\|", "", x)) +
    labs(
      title = title,
      subtitle = subtitle,
      x = "Performer",
      y = "nPVI",
      colour = "Birth country"
    ) +
    theme_bw(base_size = 11) +
    theme(
      axis.text.x = element_text(size = 7, angle = 45, hjust = 1),
      plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
      strip.background = element_rect(fill = "grey95")
    )
  if (n_distinct(ordered$sample) > 1L) {
    p <- p + facet_wrap(vars(.data$sample), scales = "free_x", ncol = 1)
  }
  p
}

one_sample <- function(df, sample_name, title) {
  plot_performers(
    df %>% mutate(sample = sample_name),
    title,
    "Ordered from lowest to highest nPVI. Redo sheets excluded."
  )
}

save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_L1_by_performer.png"),
  one_sample(l1, "L1", "nPVI in each reader's L1 sample"),
  width = 16,
  height = 5.5,
  dpi = 150,
  bg = "white"
)
save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_prose_by_performer.png"),
  one_sample(prose, "Prose", "nPVI in the Rainbow prose reading"),
  width = 16,
  height = 5.5,
  dpi = 150,
  bg = "white"
)
save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_poetry_by_performer.png"),
  one_sample(poetry, "Poetry", "nPVI in the Dickinson poetry reading"),
  width = 16,
  height = 5.5,
  dpi = 150,
  bg = "white"
)
save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_L1_prose_poetry_by_performer.png"),
  plot_performers(
    by_sample,
    "nPVI in L1, prose, and poetry",
    paste(
      "Each panel is ordered by its own nPVI.",
      "English L1 is the Rainbow prose reading, so those two points match.",
      "Other L1 points are the language workbook. Redo sheets excluded."
    )
  ),
  width = 16,
  height = 12,
  dpi = 150,
  bg = "white"
)

plot_group_means <- function(df, title, subtitle) {
  ggplot(df, aes(
    x = .data$group_axis,
    y = .data$nPVI,
    colour = .data$native_language_group
  )) +
    geom_errorbar(
      aes(ymin = .data$nPVI - .data$se, ymax = .data$nPVI + .data$se),
      width = 0.15,
      linewidth = 0.5,
      na.rm = TRUE
    ) +
    geom_point(size = 3.2, alpha = 0.9) +
    facet_wrap(vars(.data$sample), ncol = 3, scales = "free_x") +
    scale_x_discrete(labels = function(x) sub("^[^|]+\\|", "", x)) +
    scale_colour_manual(values = NPVI_LANGUAGE_COLOURS, drop = TRUE) +
    labs(
      title = title,
      subtitle = subtitle,
      x = NULL,
      y = "Mean nPVI",
      colour = "Native language"
    ) +
    theme_bw(base_size = 11) +
    theme(
      axis.text.x = element_text(size = 8, angle = 45, hjust = 1),
      plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
      strip.background = element_rect(fill = "grey95"),
      legend.position = "bottom"
    )
}

axis_within_sample <- function(df) {
  df %>%
    arrange(.data$sample, .data$sort_key) %>%
    mutate(
      group_axis = factor(
        paste(.data$sample, .data$axis_label, sep = "|"),
        levels = unique(paste(.data$sample, .data$axis_label, sep = "|"))
      )
    )
}

language_means <- by_sample %>%
  filter(!is.na(.data$native_language_group)) %>%
  group_by(.data$sample, .data$native_language_group) %>%
  group_modify(~ mean_se_ci(.x$nPVI)) %>%
  ungroup() %>%
  mutate(
    sort_key = match(.data$native_language_group, names(NPVI_LANGUAGE_COLOURS)),
    axis_label = paste0(.data$native_language_group, "\n(n=", .data$n, ")")
  ) %>%
  axis_within_sample()

country_means <- by_sample %>%
  filter(!is.na(.data$native_language_group), !is.na(.data$birth_country)) %>%
  group_by(.data$sample, .data$birth_country, .data$native_language_group) %>%
  group_modify(~ mean_se_ci(.x$nPVI)) %>%
  ungroup() %>%
  mutate(
    speaker_group = paste(.data$birth_country, .data$native_language_group),
    sort_key = match(.data$native_language_group, names(NPVI_LANGUAGE_COLOURS)) * 100 +
      match(as.character(.data$birth_country), names(BIRTH_COUNTRY_COLOURS)),
    axis_label = paste0(.data$speaker_group, "\n(n=", .data$n, ")")
  ) %>%
  axis_within_sample()

write_csv(
  language_means %>% select(-"group_axis", -"sort_key", -"axis_label"),
  output_path("speech_music", "earlier", "summaries", "speech_npvi_by_native_language.csv")
)
write_csv(
  country_means %>% select(-"group_axis", -"sort_key", -"axis_label"),
  output_path("speech_music", "earlier", "summaries", "speech_npvi_by_birth_country.csv")
)

se_caption <- paste(
  "Point: unweighted mean of performer nPVIs.",
  "Bar: ±1 SE. n = 1 has no bar.",
  "Prose and poetry are the same passage for every reader.",
  "L1 passages differ by language. Redo sheets excluded."
)

save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_mean_by_native_language.png"),
  plot_group_means(
    language_means,
    "Mean speech nPVI by native language",
    se_caption
  ),
  width = 12,
  height = 5.5,
  dpi = 150,
  bg = "white"
)
save_figure(
  output_path("speech_music", "earlier", "speech", "npvi_mean_by_birth_country.png"),
  plot_group_means(
    country_means,
    "Mean speech nPVI by birth country and native language",
    se_caption
  ),
  width = 14,
  height = 6.2,
  dpi = 150,
  bg = "white"
)

message("Speech nPVI figures written under output/speech_music/earlier/speech/")
