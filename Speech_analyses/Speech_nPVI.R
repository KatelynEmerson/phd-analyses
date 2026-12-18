library(tidyverse)
library(readxl)
library(dplyr)
library(cowplot)
library(zoo)
library(writexl) 

### Prose (Rainbow passage): all performer sheets from workbook
excel_file_prose <- "input/prose.xlsx"

duration_prose <- 
  bind_rows(
    read_excel(excel_file_prose, sheet = "12") %>% mutate(performer = "12") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "14") %>% mutate(performer = "14") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "13") %>% mutate(performer = "13") %>% mutate(nationality = "Korean") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_prose, sheet = "15") %>% mutate(performer = "15") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "02") %>% mutate(performer = "02") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "05") %>% mutate(performer = "05") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "19") %>% mutate(performer = "19") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "27") %>% mutate(performer = "27") %>% mutate(nationality = "French"),
    read_excel(excel_file_prose, sheet = "03") %>% mutate(performer = "03") %>% mutate(nationality = "Korean") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_prose, sheet = "23") %>% mutate(performer = "23") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "22") %>% mutate(performer = "22") %>% mutate(nationality = "Italian") %>% mutate(native_language = "Italian"),
    read_excel(excel_file_prose, sheet = "07") %>% mutate(performer = "07") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "17") %>% mutate(performer = "17") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "29") %>% mutate(performer = "29") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "25") %>% mutate(performer = "25") %>% mutate(nationality = "Swedish") %>% mutate(native_language = "Swedish"),
    read_excel(excel_file_prose, sheet = "24") %>% mutate(performer = "24") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "09") %>% mutate(performer = "09") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "04") %>% mutate(performer = "04") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "06") %>% mutate(performer = "06") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "10") %>% mutate(performer = "10") %>% mutate(nationality = "French") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "20") %>% mutate(performer = "20") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "18") %>% mutate(performer = "18") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "30") %>% mutate(performer = "30") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "26") %>% mutate(performer = "26") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "21") %>% mutate(performer = "21") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "01") %>% mutate(performer = "01") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "08") %>% mutate(performer = "08") %>% mutate(nationality = "French") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "16") %>% mutate(performer = "16") %>% mutate(nationality = "Chinese") %>% mutate(native_language = "Mandarin"),
    read_excel(excel_file_prose, sheet = "11") %>% mutate(performer = "11") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "28") %>% mutate(performer = "28") %>% mutate(nationality = "Swiss") %>% mutate(native_language = "French")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_prose



prose_axis_labels <- duration_prose %>%
  group_by(position) %>%
  summarize(text = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

# nPVI (normalised pairwise variability index) on adjacent syllable durations
# in passage order (Grabe & Low 2002 style).
npvi_from_durations <- function(d) {
  d <- as.numeric(d)
  d <- d[is.finite(d) & d > 0]
  m <- length(d)
  if (m < 2) {
    return(NA_real_)
  }
  numerator <- diff(d)
  denominator <- rollapply(d, width = 2, sum, partial = FALSE, align = "left") / 2
  summand <- abs(numerator / denominator) / (m - 1)
  100 * sum(summand, na.rm = TRUE)
}

# Drop placeholder syllables and zero-duration intervals before nPVI (passage order kept on remaining rows).
exclude_npvi_placeholder_rows <- function(df) {
  df <- ungroup(df)
  lab_chr <- function(x) as.character(x)
  if ("syllable" %in% names(df)) {
    df <- df %>%
      filter(is.na(.data$syllable) | trimws(lab_chr(.data$syllable)) != "-")
  } else if ("text" %in% names(df)) {
    df <- df %>%
      filter(is.na(.data$text) | trimws(lab_chr(.data$text)) != "-")
  }
  df %>%
    filter(is.finite(.data$syllable_duration), .data$syllable_duration > 0)
}

prose_npvi_by_performer <- duration_prose %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  arrange(position, .by_group = TRUE) %>%
  summarize(
    nPVI = npvi_from_durations(syllable_duration),
    n_syllables = n(),
    .groups = "drop"
  ) %>%
  arrange(performer)

prose_npvi_by_performer

prose_npvi_nationality_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

# Nationality colours aligned with Speech_analyses.R birth_country hexes (American=USA, English=England, Swiss=Switzerland, etc.).
npvi_prose_nationality_colors <- c(
  American = "#0505ff",
  Canadian = "#0d46c0",
  Chinese = "#baa638",
  English = "#050858",
  French = "#e31a1c",
  German = "#f314ff",
  Italian = "#ff7700",
  Korean = "#28c5f0",
  Swedish = "#0aae41",
  Swiss = "#861c1c"
)

graph_prose_npvi_by_performer <- prose_npvi_by_performer %>%
  mutate(nationality = factor(nationality, levels = prose_npvi_nationality_order)) %>%
  arrange(nationality, performer) %>%
  mutate(performer = forcats::fct_inorder(performer)) %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality)) +
  geom_point(alpha = 0.85) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(x = "Performer", y = "nPVI", title = "nPVI by performer (prose)")

# Uncomment to draw / save the prose-only PDF:
# print(graph_prose_npvi_by_performer)
# ggsave("output/prose_npvi_by_performer_graph.pdf", graph_prose_npvi_by_performer, width = 10, height = 5.5)

# --- Prose: L1 English vs L1 French readers only, coloured by birth country (nationality field).
npvi_prose_L1_eng_french_nationality_order <- c(
  "American", "Canadian", "English", "French", "Swiss"
)

npvi_eng_french_l1_highlight_colors <- c(
  English = "#0505ff",
  French = "#e31a1c"
)

# L1 English / French nPVI scatter + mean plots are built after `duration_french` is loaded
# (English readers: Rainbow prose; French readers: French workbook reading).

### Poetry (Dickinson): all performer sheets from workbook
excel_file_poetry <- "input/poetry.xlsx"

duration_poetry <- 
  bind_rows(
    read_excel(excel_file_poetry, sheet = "12") %>% mutate(performer = "12") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "14") %>% mutate(performer = "14") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "13") %>% mutate(performer = "13") %>% mutate(nationality = "Korean") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_poetry, sheet = "15") %>% mutate(performer = "15") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "02") %>% mutate(performer = "02") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "05") %>% mutate(performer = "05") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "19") %>% mutate(performer = "19") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "27") %>% mutate(performer = "27") %>% mutate(nationality = "French"),
    read_excel(excel_file_poetry, sheet = "03") %>% mutate(performer = "03") %>% mutate(nationality = "Korean") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_poetry, sheet = "23") %>% mutate(performer = "23") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "22") %>% mutate(performer = "22") %>% mutate(nationality = "Italian") %>% mutate(native_language = "Italian"),
    read_excel(excel_file_poetry, sheet = "07") %>% mutate(performer = "07") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "17") %>% mutate(performer = "17") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "29") %>% mutate(performer = "29") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "25") %>% mutate(performer = "25") %>% mutate(nationality = "Swedish") %>% mutate(native_language = "Swedish"),
    read_excel(excel_file_poetry, sheet = "24") %>% mutate(performer = "24") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "09") %>% mutate(performer = "09") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "04") %>% mutate(performer = "04") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "06") %>% mutate(performer = "06") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "10") %>% mutate(performer = "10") %>% mutate(nationality = "French") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "20") %>% mutate(performer = "20") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "18") %>% mutate(performer = "18") %>% mutate(nationality = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "30") %>% mutate(performer = "30") %>% mutate(nationality = "German") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "26") %>% mutate(performer = "26") %>% mutate(nationality = "American") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "21") %>% mutate(performer = "21") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "01") %>% mutate(performer = "01") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "08") %>% mutate(performer = "08") %>% mutate(nationality = "French") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "16") %>% mutate(performer = "16") %>% mutate(nationality = "Chinese") %>% mutate(native_language = "Mandarin"),
    read_excel(excel_file_poetry, sheet = "11") %>% mutate(performer = "11") %>% mutate(nationality = "English") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "28") %>% mutate(performer = "28") %>% mutate(nationality = "Swiss") %>% mutate(native_language = "French")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )
        
duration_poetry

poetry_axis_labels <- duration_poetry %>%
  group_by(position) %>%
  summarize(syllable = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

poetry_npvi_by_performer <- duration_poetry %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  arrange(position, .by_group = TRUE) %>%
  summarize(
    nPVI = npvi_from_durations(syllable_duration),
    n_syllables = n(),
    .groups = "drop"
  ) %>%
  arrange(performer)

poetry_npvi_by_performer

graph_poetry_npvi_by_performer <- poetry_npvi_by_performer %>%
  mutate(nationality = factor(nationality, levels = prose_npvi_nationality_order)) %>%
  arrange(nationality, performer) %>%
  mutate(performer = forcats::fct_inorder(performer)) %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality)) +
  geom_point(alpha = 0.85) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(x = "Performer", y = "nPVI", title = "nPVI by performer (poetry)")

# Uncomment to draw / save the poetry-only PDF:
# print(graph_poetry_npvi_by_performer)
# ggsave("output/poetry_npvi_by_performer_graph.pdf", graph_poetry_npvi_by_performer, width = 10, height = 5.5)

npvi_prose_poetry_by_performer <- bind_rows(
  prose_npvi_by_performer %>% mutate(text_type = "Prose"),
  poetry_npvi_by_performer %>% mutate(text_type = "Poetry")
) %>%
  mutate(
    nationality = factor(nationality, levels = prose_npvi_nationality_order),
    text_type = factor(text_type, levels = c("Prose", "Poetry"))
  ) %>%
  arrange(nationality, performer, text_type)

performer_order_npvi <- npvi_prose_poetry_by_performer %>%
  distinct(performer, nationality) %>%
  arrange(nationality, performer) %>%
  pull(performer)

npvi_prose_poetry_by_performer <- npvi_prose_poetry_by_performer %>%
  mutate(performer = factor(performer, levels = performer_order_npvi))

npvi_prose_poetry_by_performer

graph_npvi_prose_poetry_combined <- npvi_prose_poetry_by_performer %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality, shape = text_type)) +
  geom_point(alpha = 0.9, size = 2.2) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Performer",
    y = "nPVI",
    color = "Native language",
    shape = "Passage",
    title = "nPVI by performer (prose vs poetry)"
  )

# Use explicit print after save so PDF still writes if the plot pane has no graphics device.
ggsave(
  "output/npvi_prose_poetry_by_performer_graph.pdf",
  graph_npvi_prose_poetry_combined,
  width = 10,
  height = 5.5
)
print(graph_npvi_prose_poetry_combined)

# Same layout as above, but nPVI uses only syllables whose label is not "-" and duration > 0.
prose_npvi_by_performer_clean <- exclude_npvi_placeholder_rows(duration_prose) %>%
  group_by(performer, nationality) %>%
  arrange(position, .by_group = TRUE) %>%
  summarize(
    nPVI = npvi_from_durations(syllable_duration),
    n_syllables = n(),
    .groups = "drop"
  ) %>%
  arrange(performer)

poetry_npvi_by_performer_clean <- exclude_npvi_placeholder_rows(duration_poetry) %>%
  group_by(performer, nationality) %>%
  arrange(position, .by_group = TRUE) %>%
  summarize(
    nPVI = npvi_from_durations(syllable_duration),
    n_syllables = n(),
    .groups = "drop"
  ) %>%
  arrange(performer)

npvi_prose_poetry_by_performer_clean <- bind_rows(
  prose_npvi_by_performer_clean %>% mutate(text_type = "Prose"),
  poetry_npvi_by_performer_clean %>% mutate(text_type = "Poetry")
) %>%
  mutate(
    nationality = factor(nationality, levels = prose_npvi_nationality_order),
    text_type = factor(text_type, levels = c("Prose", "Poetry"))
  ) %>%
  arrange(nationality, performer, text_type) %>%
  mutate(performer = factor(performer, levels = performer_order_npvi))

npvi_prose_poetry_by_performer_clean

graph_npvi_prose_poetry_combined_clean <- npvi_prose_poetry_by_performer_clean %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality, shape = text_type)) +
  geom_point(alpha = 0.9, size = 2.2) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Performer",
    y = "nPVI",
    color = "Native language",
    shape = "Passage",
    title = "nPVI by performer (prose vs poetry)",
    subtitle = "Syllables labeled '-' and duration <= 0 excluded before nPVI"
  )

ggsave(
  "output/npvi_prose_poetry_by_performer_graph_clean.pdf",
  graph_npvi_prose_poetry_combined_clean,
  width = 10,
  height = 5.5
)
print(graph_npvi_prose_poetry_combined_clean)

########################################################

### French: all performer sheets from workbook
excel_file_french <- "input/french.xlsx"

duration_french <-
  bind_rows(
    read_excel(excel_file_french, sheet = "05") %>% mutate(performer = "05") %>% mutate(nationality = "Canadian"),
    read_excel(excel_file_french, sheet = "27") %>% mutate(performer = "27") %>% mutate(nationality = "French"),
    read_excel(excel_file_french, sheet = "10") %>% mutate(performer = "10") %>% mutate(nationality = "French"),
    read_excel(excel_file_french, sheet = "08") %>% mutate(performer = "08") %>% mutate(nationality = "French"),
    read_excel(excel_file_french, sheet = "28") %>% mutate(performer = "28") %>% mutate(nationality = "Swiss"),
    read_excel(excel_file_french, sheet = "28 redo") %>% mutate(performer = "28 take2") %>% mutate(nationality = "Swiss")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_french


french_axis_labels <- duration_french %>%
  group_by(position) %>%
  summarize(syllable = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

# --- L1 English (Rainbow prose) vs L1 French (French workbook): nPVI by performer + pooled means
french_npvi_by_performer <- duration_french %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  arrange(position, .by_group = TRUE) %>%
  summarize(
    nPVI = npvi_from_durations(syllable_duration),
    n_syllables = n(),
    .groups = "drop"
  ) %>%
  mutate(native_language = "French")

english_npvi_L1_prose_subset <- prose_npvi_by_performer %>%
  left_join(
    distinct(ungroup(duration_prose), performer, nationality, native_language),
    by = c("performer", "nationality")
  ) %>%
  filter(native_language == "English")

prose_npvi_L1_english_french <- bind_rows(english_npvi_L1_prose_subset, french_npvi_by_performer)

graph_prose_npvi_L1_eng_french_by_performer <- prose_npvi_L1_english_french %>%
  mutate(
    nationality = factor(nationality, levels = npvi_prose_L1_eng_french_nationality_order),
    native_language = factor(native_language, levels = c("English", "French"))
  ) %>%
  arrange(native_language, nationality, performer) %>%
  group_by(native_language) %>%
  mutate(performer = forcats::fct_inorder(factor(performer))) %>%
  ungroup() %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality)) +
  geom_point(size = 2.4, alpha = 0.9) +
  facet_grid(
    cols = vars(native_language),
    scales = "free_x",
    space = "free_x",
    labeller = ggplot2::as_labeller(c(
      English = "L1 English (Rainbow prose)",
      French = "L1 French (French workbook)"
    ))
  ) +
  scale_color_manual(values = npvi_prose_nationality_colors, drop = FALSE, na.translate = FALSE) +
  theme(
    axis.text.x = element_text(size = 8, angle = 45, hjust = 1),
    strip.text = element_text(size = 10),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Performer",
    y = "nPVI",
    color = "Birth country\n(nationality)",
    title = "Individual nPVI: L1 English on prose vs L1 French on French passage",
    subtitle = "Left: English Rainbow passage. Right: French workbook reading (different text)."
  )

prose_npvi_L1_eng_french_mean <- prose_npvi_L1_english_french %>%
  group_by(native_language) %>%
  summarize(
    mean_nPVI = mean(nPVI, na.rm = TRUE),
    sd_nPVI = sd(nPVI, na.rm = TRUE),
    n_readers = n(),
    .groups = "drop"
  ) %>%
  mutate(
    native_language = factor(native_language, levels = c("English", "French")),
    se_nPVI = if_else(n_readers > 1L, sd_nPVI / sqrt(as.numeric(n_readers)), NA_real_)
  )

prose_npvi_L1_mean_subtitle <- with(
  summarize(
    prose_npvi_L1_english_french,
    n_eng = sum(native_language == "English"),
    n_fr = sum(native_language == "French"),
    .groups = "drop"
  ),
  sprintf(
    "L1 English: Rainbow prose (n=%i). L1 French: French workbook (n=%i). Error bars: ±1 SE.",
    n_eng,
    n_fr
  )
)

graph_prose_npvi_L1_eng_french_means_only <- ggplot(
  prose_npvi_L1_eng_french_mean,
  aes(x = native_language, y = mean_nPVI, color = native_language)
) +
  geom_errorbar(
    aes(ymin = mean_nPVI - se_nPVI, ymax = mean_nPVI + se_nPVI),
    width = 0.12,
    linewidth = 0.45
  ) +
  geom_point(size = 6, alpha = 0.9) +
  scale_x_discrete(labels = c(English = "L1 English", French = "L1 French")) +
  scale_color_manual(values = npvi_eng_french_l1_highlight_colors, guide = "none") +
  theme(
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = NULL,
    y = "Mean nPVI ± 1 SE",
    title = "Mean nPVI: L1 English (English prose) vs L1 French (French prose)",
    subtitle = prose_npvi_L1_mean_subtitle
  )
graph_prose_npvi_L1_eng_french_means_only
dir.create("output", showWarnings = FALSE)
ggsave(
  "output/prose_npvi_L1_english_french_by_performer_graph.pdf",
  graph_prose_npvi_L1_eng_french_by_performer,
  width = 10,
  height = 5.5
)
ggsave(
  "output/prose_npvi_L1_english_french_means_only_graph.pdf",
  graph_prose_npvi_L1_eng_french_means_only,
  width = 5.5,
  height = 5
)

print(graph_prose_npvi_L1_eng_french_by_performer)
print(graph_prose_npvi_L1_eng_french_means_only)

  ########################################################
  ########################################################

  ### German: all performer sheets from workbook
excel_file_german <- "input/german.xlsx"

duration_german <- bind_rows(
  read_excel(excel_file_german, sheet = "12") %>% mutate(performer = "12") %>% mutate(nationality = "German"),
  read_excel(excel_file_german, sheet = "23") %>% mutate(performer = "23") %>% mutate(nationality = "German"),
  read_excel(excel_file_german, sheet = "17") %>% mutate(performer = "17") %>% mutate(nationality = "German"),
  read_excel(excel_file_german, sheet = "24") %>% mutate(performer = "24") %>% mutate(nationality = "German"),
  read_excel(excel_file_german, sheet = "30") %>% mutate(performer = "30") %>% mutate(nationality = "German")
) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_german
duration_german

german_axis_labels <- duration_german %>%
  group_by(position) %>%
  summarize(syllable = first(.data$syllable), .groups = "drop") %>%
  arrange(position)


  ########################################################
  ########################################################

### Italian: all performer sheets from workbook
excel_file_italian <- "input/italian.xlsx"

duration_italian <- 
  bind_rows(
    read_excel(excel_file_italian, sheet = "22") %>% mutate(performer = "22") %>% mutate(nationality = "Italian")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_italian

italian_axis_labels <- duration_italian %>%
  group_by(position) %>%
  summarize(text = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

  ########################################################
  ########################################################

### Korean: all performer sheets from workbook
excel_file_korean <- "input/korean.xlsx"

duration_korean <- 
  bind_rows(
    read_excel(excel_file_korean, sheet = "13") %>% mutate(performer = "13") %>% mutate(nationality = "Korean"),
    read_excel(excel_file_korean, sheet = "03") %>% mutate(performer = "03") %>% mutate(nationality = "Korean")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_korean

korean_axis_labels <- duration_korean %>%
  group_by(position) %>%
  summarize(syllable = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

  ########################################################
  ########################################################

### Swedish: all performer sheets from workbook
excel_file_swedish <- "input/swedish.xlsx"

duration_swedish <- 
  bind_rows(
    read_excel(excel_file_swedish, sheet = "25") %>% mutate(performer = "25") %>% mutate(nationality = "Swedish")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_swedish

swedish_axis_labels <- duration_swedish %>%
  group_by(position) %>%
  summarize(text = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

  ########################################################
  ########################################################

### Chinese: all performer sheets from workbook
excel_file_chinese <- "input/chinese.xlsx"

duration_chinese <- 
  bind_rows(
    read_excel(excel_file_chinese, sheet = "16") %>% mutate(performer = "16") %>% mutate(nationality = "Chinese") %>% mutate(native_language = "Mandarin")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_chinese


chinese_axis_labels <- duration_chinese %>%
  group_by(position) %>%
  summarize(syllable = first(.data$syllable), .groups = "drop") %>%
  arrange(position)

# --- All corpora: one row per recording / sheet (e.g. 25 → prose, poetry, swedish;
# 28 → prose, poetry, french, 28 take2 on french)
npvi_samples_from_duration <- function(df, corpus_key) {
  if (nrow(df) == 0) {
    return(tibble::tibble(
      performer = character(0),
      nationality = character(0),
      native_language = character(0),
      nPVI = double(0),
      n_syllables = integer(0),
      corpus = character(0)
    ))
  }
  out <- df %>%
    ungroup()
  if (!"native_language" %in% names(out)) {
    out <- out %>% mutate(native_language = NA_character_)
  }
  out %>%
    group_by(performer) %>%
    arrange(position, .by_group = TRUE) %>%
    summarize(
      nPVI = npvi_from_durations(syllable_duration),
      n_syllables = n(),
      nationality = first(nationality),
      native_language = first(native_language),
      .groups = "drop"
    ) %>%
    mutate(corpus = corpus_key)
}

dataset_nPVIs <- bind_rows(
  npvi_samples_from_duration(duration_prose, "prose"),
  npvi_samples_from_duration(duration_poetry, "poetry"),
  npvi_samples_from_duration(duration_french, "french"),
  npvi_samples_from_duration(duration_german, "german"),
  npvi_samples_from_duration(duration_italian, "italian"),
  npvi_samples_from_duration(duration_korean, "korean"),
  npvi_samples_from_duration(duration_swedish, "swedish"),
  npvi_samples_from_duration(duration_chinese, "chinese")
)

native_language_lookup <- bind_rows(
  duration_prose %>% ungroup() %>% distinct(performer, native_language),
  duration_poetry %>% ungroup() %>% distinct(performer, native_language)
) %>%
  filter(!is.na(native_language)) %>%
  group_by(performer) %>%
  slice(1) %>%
  ungroup() %>%
  rename(native_language_filled = native_language)

dataset_nPVIs <- dataset_nPVIs %>%
  left_join(native_language_lookup, by = "performer") %>%
  mutate(native_language = coalesce(native_language, native_language_filled)) %>%
  select(-native_language_filled)

corpus_order <- c(
  "prose", "poetry",
  "french", "german", "italian", "korean", "swedish", "chinese"
)

dataset_nPVIs <- dataset_nPVIs %>%
  mutate(corpus = factor(corpus, levels = corpus_order)) %>%
  arrange(performer, corpus) %>%
  mutate(corpus = as.character(corpus)) %>%
  select(performer, corpus, nationality, native_language, nPVI, n_syllables)

dataset_nPVIs

dir.create("output", showWarnings = FALSE)
writexl::write_xlsx(
  list(dataset_nPVIs = dataset_nPVIs),
  path = "output/dataset_nPVIs.xlsx"
)

# --- nPVI scatterplot for L1 samples only (same performer lists / corpora as Speech_analyses.R
# native_L1_syllable_pooled: English L1 = prose; French/German/… = language workbook).
native_L1_english_prose <- c(
  "01", "02", "06", "09", "11", "19", "20", "21",
  "04", "14", "15", "26", "07", "18", "29"
)
native_L1_french <- c("05", "08", "10", "27", "28", "28 take2")
native_L1_german <- c("12", "17", "23", "24", "30")
native_L1_korean <- c("03", "13")
native_L1_italian <- c("22")
native_L1_swedish <- c("25")
native_L1_chinese <- c("16")

native_L1_language_x_order <- c(
  "English (prose)", "French", "German", "Italian", "Korean", "Swedish", "Chinese"
)

native_L1_nationality_fill_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

dataset_nPVIs_L1 <- bind_rows(
  dataset_nPVIs %>%
    filter(corpus == "prose", performer %in% native_L1_english_prose) %>%
    mutate(l1_native_language = "English (prose)"),
  dataset_nPVIs %>%
    filter(corpus == "french", performer %in% native_L1_french) %>%
    mutate(l1_native_language = "French"),
  dataset_nPVIs %>%
    filter(corpus == "german", performer %in% native_L1_german) %>%
    mutate(l1_native_language = "German"),
  dataset_nPVIs %>%
    filter(corpus == "korean", performer %in% native_L1_korean) %>%
    mutate(l1_native_language = "Korean"),
  dataset_nPVIs %>%
    filter(corpus == "italian", performer %in% native_L1_italian) %>%
    mutate(l1_native_language = "Italian"),
  dataset_nPVIs %>%
    filter(corpus == "swedish", performer %in% native_L1_swedish) %>%
    mutate(l1_native_language = "Swedish"),
  dataset_nPVIs %>%
    filter(corpus == "chinese", performer %in% native_L1_chinese) %>%
    mutate(l1_native_language = "Chinese")
) %>%
  mutate(
    nationality = factor(nationality, levels = native_L1_nationality_fill_order),
    l1_native_language = factor(l1_native_language, levels = native_L1_language_x_order)
  ) %>%
  filter(is.finite(nPVI)) %>%
  arrange(nPVI, performer) %>%
  mutate(performer = factor(performer, levels = unique(as.character(performer))))

dataset_nPVIs_L1

graph_npvi_L1_by_performer <- dataset_nPVIs_L1 %>%
  ggplot(aes(x = performer, y = nPVI, color = nationality)) +
  geom_point(size = 2.2, alpha = 0.9) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Performer",
    y = "nPVI",
    color = "Nationality",
    title = "nPVI in each reader's L1 sample",
    subtitle = "Same L1 corpora as mean syllable duration bar plots (Speech_analyses.R). X-axis: increasing nPVI (nationality ignored for ordering; ties broken by performer name)."
  )

# Save before print(): some editors have no graphics device, so print() can error and skip ggsave().
ggsave(
  "output/npvi_L1_by_performer_graph.pdf",
  graph_npvi_L1_by_performer,
  width = 16,
  height = 5.5
)
print(graph_npvi_L1_by_performer)
