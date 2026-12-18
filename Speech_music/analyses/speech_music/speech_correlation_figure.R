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
# Pearson r for within-speech pairs. Spearman stays in the CSV.
# Prose–poetry is shown for all speakers, English-L1, and non-English-L1.
# L1–prose and L1–poetry are non-English speakers only: English-L1 is the
# prose recording, so those pairs are not a separate sample.
# Run from the project root:
#   Rscript analyses/speech_music/speech_correlation_figure.R

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_figure_file.R")
source("tools/output_paths.R")

speech <- read_csv(
  "output/speech_music/summaries/speech_sample_measure_table.csv",
  show_col_types = FALSE
) %>%
  filter(!(sample == "L1" & native_language_group == "English")) %>%
  mutate(
    speaker_group = if_else(
      native_language_group == "English",
      "English-L1",
      "Other-L1"
    )
  )

measures <- c(
  speaking_rate = "Speaking rate",
  sd_instantaneous_rate_per_min = "Syllable-rate SD",
  cv_syllable_duration_pct = "Syllable-duration CV (%)",
  nPVI = "Speech nPVI"
)

pair_cor <- function(df, sample_a, sample_b, measure) {
  wide <- df %>%
    filter(sample %in% c(sample_a, sample_b)) %>%
    select(performer, sample, value = all_of(measure)) %>%
    pivot_wider(names_from = sample, values_from = value) %>%
    filter(is.finite(.data[[sample_a]]), is.finite(.data[[sample_b]]))
  tibble(
    n = nrow(wide),
    r_pearson = cor(wide[[sample_a]], wide[[sample_b]], method = "pearson"),
    rho_spearman = cor(wide[[sample_a]], wide[[sample_b]], method = "spearman")
  )
}

pair_specs <- tribble(
  ~pair, ~sample_a, ~sample_b, ~speakers,
  "Prose–Poetry, all", "Prose", "Poetry", "all",
  "Prose–Poetry, English-L1", "Prose", "Poetry", "English-L1",
  "Prose–Poetry, Other-L1", "Prose", "Poetry", "Other-L1",
  "Non-English reading–Poetry, Other-L1", "L1", "Poetry", "Other-L1",
  "Non-English reading–Prose, Other-L1", "L1", "Prose", "Other-L1"
)

correlations <- map_dfr(names(measures), function(measure) {
  map_dfr(seq_len(nrow(pair_specs)), function(i) {
    spec <- pair_specs[i, ]
    df <- speech
    if (spec$speakers != "all") {
      df <- filter(df, speaker_group == spec$speakers)
    }
    pair_cor(df, spec$sample_a, spec$sample_b, measure) %>%
      mutate(
        measure_label = unname(measures[[measure]]),
        pair = spec$pair,
        .before = 1
      )
  })
}) %>%
  mutate(
    pair = factor(pair, levels = rev(pair_specs$pair)),
    measure_label = factor(measure_label, levels = unname(measures))
  )

write_csv(
  correlations,
  output_path(
    "speech_music", "summaries", "reader_tables",
    "table_speech_correlations_by_speaker_group.csv"
  )
)

p <- ggplot(correlations, aes(y = pair, x = r_pearson)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey70") +
  geom_point(size = 3.2, colour = "#009E73") +
  facet_wrap(vars(measure_label), nrow = 1) +
  scale_x_continuous(limits = c(-0.02, 1), breaks = seq(0, 1, 0.25)) +
  labs(
    x = "Pearson r",
    y = NULL,
    caption = "For English-L1 readers the prose is their first-language reading, so they have no non-English reading. Spearman rho is in the table."
  ) +
  theme_bw(base_size = 12, base_family = "Times New Roman") +
  theme(
    strip.background = element_rect(fill = "grey95"),
    axis.text = element_text(size = 9.8),
    strip.text = element_text(size = 9.8),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0, size = 10),
    plot.margin = margin(8, 12, 8, 8)
  )

save_figure(
  output_path(
    "speech_music", "figures", "reader",
    "figure_speech_correlations.png"
  ),
  p,
  width = 12.4,
  height = 5.2,
  dpi = 200,
  bg = "white",
  stamp_family = "Times New Roman",
  stamp_size = 9
)

message("Wrote figure_speech_correlations.png")
