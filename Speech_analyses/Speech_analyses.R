library(tidyverse)
library(readxl)
library(dplyr)
library(cowplot)

### Prose (Rainbow passage): all performer sheets from workbook
excel_file_prose <- "input/prose.xlsx"
duration_prose <- 
  bind_rows(
    read_excel(excel_file_prose, sheet = "12") %>% mutate(performer = "12") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "14") %>% mutate(performer = "14") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "13") %>% mutate(performer = "13") %>% mutate(birth_country = "Australia") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_prose, sheet = "15") %>% mutate(performer = "15") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "02") %>% mutate(performer = "02") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "05") %>% mutate(performer = "05") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "19") %>% mutate(performer = "19") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "27") %>% mutate(performer = "27") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "03") %>% mutate(performer = "03") %>% mutate(birth_country = "South Korea") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_prose, sheet = "23") %>% mutate(performer = "23") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "22") %>% mutate(performer = "22") %>% mutate(birth_country = "Italy") %>% mutate(native_language = "Italian"),
    read_excel(excel_file_prose, sheet = "07") %>% mutate(performer = "07") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "17") %>% mutate(performer = "17") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "29") %>% mutate(performer = "29") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "25") %>% mutate(performer = "25") %>% mutate(birth_country = "Sweden") %>% mutate(native_language = "Swedish"),
    read_excel(excel_file_prose, sheet = "24") %>% mutate(performer = "24") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "09") %>% mutate(performer = "09") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "04") %>% mutate(performer = "04") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "06") %>% mutate(performer = "06") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "10") %>% mutate(performer = "10") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "20") %>% mutate(performer = "20") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "18") %>% mutate(performer = "18") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "30") %>% mutate(performer = "30") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_prose, sheet = "26") %>% mutate(performer = "26") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "21") %>% mutate(performer = "21") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "01") %>% mutate(performer = "01") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "08") %>% mutate(performer = "08") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_prose, sheet = "16") %>% mutate(performer = "16") %>% mutate(birth_country = "Mandarin") %>% mutate(native_language = "Mandarin"),
    read_excel(excel_file_prose, sheet = "11") %>% mutate(performer = "11") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_prose, sheet = "28") %>% mutate(performer = "28") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )


duration_prose

birth_country_order_clean <- c(
  "Switzerland", "China","South Korea", "Italy", "France",
  "Canada", "USA", "English", "Germany", "Sweden"
)

# native_language factor order and colors (poetry, passages, L1 plot, prose rate x-axis bundles, etc.).
native_language_order_clean <- c(
  "English", "German", "French", "Korean", "Swedish", "Italian", "Mandarin"
)
birth_country_colors <- c(
  USA = "#0505ff",
  Canada = "#0d46c0",
  England = "#050858",
  Australia = "#5373b9",
  China   = "#baa638",
  `South Korea` = "#28c5f0",
  France = "#e31a1c",
  Germany = "#f314ff",
  Italy = "#ff7700",
  Sweden = "#0aae41",
  Switzerland = "#861c1c"
)

native_language_colors <- c(
  English = "#0505ff",
  Mandarin   = "#baa638",
  Korean = "#28c5f0",
  French = "#e31a1c",
  German = "#f314ff",
  Italian = "#ff7700",
  Swedish = "#0aae41"
)


prose_axis_labels <- duration_prose %>%
  group_by(position) %>%
  summarize(text = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)



### Poetry (Dickinson): all performer sheets from workbook
excel_file_poetry <- "input/poetry.xlsx"

duration_poetry <- 
  bind_rows(
    read_excel(excel_file_poetry, sheet = "12") %>% mutate(performer = "12") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "14") %>% mutate(performer = "14") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "13") %>% mutate(performer = "13") %>% mutate(birth_country = "Australia") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_poetry, sheet = "15") %>% mutate(performer = "15") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "02") %>% mutate(performer = "02") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "05") %>% mutate(performer = "05") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "19") %>% mutate(performer = "19") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "27") %>% mutate(performer = "27") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "03") %>% mutate(performer = "03") %>% mutate(birth_country = "South Korea") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_poetry, sheet = "23") %>% mutate(performer = "23") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "22") %>% mutate(performer = "22") %>% mutate(birth_country = "Italy") %>% mutate(native_language = "Italian"),
    read_excel(excel_file_poetry, sheet = "07") %>% mutate(performer = "07") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "17") %>% mutate(performer = "17") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "29") %>% mutate(performer = "29") %>% mutate(birth_country = "Canadian") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "25") %>% mutate(performer = "25") %>% mutate(birth_country = "Sweden") %>% mutate(native_language = "Swedish"),
    read_excel(excel_file_poetry, sheet = "24") %>% mutate(performer = "24") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "09") %>% mutate(performer = "09") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "04") %>% mutate(performer = "04") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "06") %>% mutate(performer = "06") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "10") %>% mutate(performer = "10") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "20") %>% mutate(performer = "20") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "18") %>% mutate(performer = "18") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "30") %>% mutate(performer = "30") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_poetry, sheet = "26") %>% mutate(performer = "26") %>% mutate(birth_country = "USA") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "21") %>% mutate(performer = "21") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "01") %>% mutate(performer = "01") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "08") %>% mutate(performer = "08") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_poetry, sheet = "16") %>% mutate(performer = "16") %>% mutate(birth_country = "Mandarin") %>% mutate(native_language = "Mandarin"),
    read_excel(excel_file_poetry, sheet = "11") %>% mutate(performer = "11") %>% mutate(birth_country = "England") %>% mutate(native_language = "English"),
    read_excel(excel_file_poetry, sheet = "28") %>% mutate(performer = "28") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_poetry


poetry_axis_labels <- duration_poetry %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)



# to filter by line, if you add that:  %>% filter(line != 0)

### Chinese: all performer sheets from workbook
excel_file_chinese <- "input/chinese.xlsx"

duration_chinese <- 
  bind_rows(
    read_excel(excel_file_poetry, sheet = "16") %>% mutate(performer = "16") %>% mutate(birth_country = "China") %>% mutate(native_language = "Mandarin")) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_chinese


chinese_axis_labels <- duration_chinese %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)


### French: all performer sheets from workbook
excel_file_french <- "input/french.xlsx"

duration_french <-
  bind_rows(
    read_excel(excel_file_french, sheet = "05") %>% mutate(performer = "05") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "27") %>% mutate(performer = "27") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "10") %>% mutate(performer = "10") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "08") %>% mutate(performer = "08") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "28") %>% mutate(performer = "28") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "28 redo") %>% mutate(performer = "28 take2") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_french


french_axis_labels <- duration_french %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)


### German: all performer sheets from workbook
excel_file_german <- "input/german.xlsx"

duration_german <- bind_rows(
    read_excel(excel_file_german, sheet = "12") %>% mutate(performer = "12") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_german, sheet = "23") %>% mutate(performer = "23") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_german, sheet = "17") %>% mutate(performer = "17") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_german, sheet = "24") %>% mutate(performer = "24") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German"),
    read_excel(excel_file_german, sheet = "30") %>% mutate(performer = "30") %>% mutate(birth_country = "Germany") %>% mutate(native_language = "German")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_german


german_axis_labels <- duration_german %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)



### Italian: all performer sheets from workbook
excel_file_italian <- "input/italian.xlsx"

duration_italian <- 
  bind_rows(
    read_excel(excel_file_italian, sheet = "22") %>% mutate(performer = "22") %>% mutate(birth_country = "Italy") %>% mutate(native_language = "Italian")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_italian

italian_axis_labels <- duration_italian %>%
  group_by(position) %>%
  summarize(text = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)



### Korean: all performer sheets from workbook
excel_file_korean <- "input/korean.xlsx"

duration_korean <- 
  bind_rows(
    read_excel(excel_file_korean, sheet = "13") %>% mutate(performer = "13") %>% mutate(birth_country = "Australia") %>% mutate(native_language = "Korean"),
    read_excel(excel_file_korean, sheet = "03") %>% mutate(performer = "03") %>% mutate(birth_country = "South Korea") %>% mutate(native_language = "Korean")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_korean



korean_axis_labels <- duration_korean %>%
  group_by(position) %>%
  summarize(text = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)



### Swedish: all performer sheets from workbook
excel_file_swedish <- "input/swedish.xlsx"

duration_swedish <- 
  bind_rows(
    read_excel(excel_file_swedish, sheet = "25") %>% mutate(performer = "25") %>% mutate(birth_country = "Sweden") %>% mutate(native_language = "Swedish")
  ) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_swedish



swedish_axis_labels <- duration_swedish %>%
  group_by(position) %>%
  summarize(text = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)


# --- L1 recordings for mean syllable duration bars (7 groups)
# English L1: Rainbow prose only. Other L1s: language-specific workbook readings.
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
  "English (prose)", "French", "German", "Italian", "Korean", "Swedish", "Mandarin"
)

native_L1_fill_colors <- c(
  `English (prose)` = native_language_colors[["English"]],
  French = native_language_colors[["French"]],
  German = native_language_colors[["German"]],
  Italian = native_language_colors[["Italian"]],
  Korean = native_language_colors[["Korean"]],
  Swedish = native_language_colors[["Swedish"]],
  Mandarin = native_language_colors[["Mandarin"]]
)

native_L1_performer_x_order <- c(
  native_L1_english_prose, native_L1_french, native_L1_german, native_L1_korean,
  native_L1_italian, native_L1_swedish, native_L1_chinese
)

native_l1_bind <- function(df, performers, l1_label) {
  df %>%
    dplyr::ungroup() %>%
    dplyr::filter(performer %in% performers) %>%
    dplyr::mutate(native_language = l1_label)
}

native_L1_syllable_pooled <- dplyr::bind_rows(
  native_l1_bind(duration_prose, native_L1_english_prose, "English (prose)"),
  native_l1_bind(duration_french, native_L1_french, "French"),
  native_l1_bind(duration_german, native_L1_german, "German"),
  native_l1_bind(duration_korean, native_L1_korean, "Korean"),
  native_l1_bind(duration_italian, native_L1_italian, "Italian"),
  native_l1_bind(duration_swedish, native_L1_swedish, "Swedish"),
  native_l1_bind(duration_chinese, native_L1_chinese, "Mandarin")
)

modal_birth_country <- function(x) {
  x <- stats::na.omit(x)
  if (length(x) == 0) {
    return(NA_character_)
  }
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# One row per L1 group (all syllables pooled across readers in that group).
native_L1_syllable_duration_pooled_by_language <- native_L1_syllable_pooled %>%
  dplyr::group_by(native_language) %>%
  dplyr::summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = stats::sd(syllable_duration, na.rm = TRUE),
    n_syllables = dplyr::n(),
    n_performers = dplyr::n_distinct(performer),
    birth_country = modal_birth_country(birth_country),
    .groups = "drop"
  )

native_L1_syllable_duration_pooled_by_language

# One row per reader (mean ± SD within that L1 recording).
native_L1_syllable_duration_summary <- native_L1_syllable_pooled %>%
  dplyr::group_by(performer, native_language) %>%
  dplyr::summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = stats::sd(syllable_duration, na.rm = TRUE),
    n_syllables = dplyr::n(),
    birth_country = dplyr::first(birth_country),
    .groups = "drop"
  )

native_L1_syllable_duration_summary

native_L1_duration_bar_geom <- list(
  geom_col(alpha = 0.85),
  geom_errorbar(
    aes(ymin = mean_syllable_duration_s - sd_syllable_duration_s, ymax = mean_syllable_duration_s + sd_syllable_duration_s),
    width = 0.28,
    linewidth = 0.45,
    colour = "black"
  )
)

# Pooled by native language: one bar per L1 sample (all syllables combined).
graph_native_L1_syllable_duration_by_language <- native_L1_syllable_duration_pooled_by_language %>%
  dplyr::mutate(
    native_language = factor(native_language, levels = native_L1_language_x_order)
  ) %>%
  ggplot(aes(x = native_language, y = mean_syllable_duration_s, fill = native_language)) +
  native_L1_duration_bar_geom +
  scale_fill_manual(values = native_L1_fill_colors) +
  theme(
    axis.text.x = element_text(size = 9),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Native language (sample)",
    y = "Syllable duration (s)",
    fill = "Native language",
    title = "Mean syllable duration with ±1 SD (pooled syllables per L1 sample)"
  )

graph_native_L1_syllable_duration_by_language
ggsave("output/native_L1_syllable_duration_by_language_graph.pdf", width = 10, height = 5.5)

graph_native_L1_syllable_duration_by_performer <- native_L1_syllable_duration_summary %>%
  dplyr::mutate(
    performer = factor(performer, levels = native_L1_performer_x_order),
    native_language = factor(native_language, levels = native_L1_language_x_order)
  ) %>%
  ggplot(aes(x = performer, y = mean_syllable_duration_s, fill = native_language)) +
  native_L1_duration_bar_geom +
  scale_fill_manual(values = native_L1_fill_colors) +
  theme(
    axis.text.x = element_text(size = 6, angle = 45, hjust = 1),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6))
  ) +
  labs(
    x = "Performer",
    y = "Syllable duration (s)",
    fill = "Native language",
    title = "Mean syllable duration with ±1 SD (each reader, L1 sample)"
  )

graph_native_L1_syllable_duration_by_performer
ggsave("output/native_L1_syllable_duration_by_performer_graph.pdf", width = 16, height = 5.5)


########################################################
########################################################

# Prose: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
prose_syllable_rate_per_performer <- duration_prose %>%
  ungroup() %>%
  group_by(performer, native_language) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

prose_syllable_rate_per_performer

# X-axis: fixed performer order (edit this vector to reorder).
prose_performer_x_order <- c(
  "01", "02", "06", "09", "11", "19", "20", "21",
  "04", "14", "15", "26", "05", "07", "18", "29", "12",
  "17", "23", "24", "30", "03", "13", "08", "10",
  "27", "28", "22", "25", "16"
)

# Legend / colours: nationalities in a fixed order.
prose_nationality_level_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

# Prose: mean and SD of syllable_duration (s) within each performer's reading.
prose_syllable_duration_summary <- duration_prose %>%
  ungroup() %>%
  group_by(performer, native_language) %>%
  summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = sd(syllable_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(performer)

prose_syllable_duration_summary

graph_prose_syllable_duration_mean_sd <- prose_syllable_duration_summary %>%
  mutate(
    performer = factor(performer, levels = prose_performer_x_order),
    native_language = factor(native_language, levels = prose_native_language_order_clean),
    ymin = mean_syllable_duration_s - sd_syllable_duration_s,
    ymax = mean_syllable_duration_s + sd_syllable_duration_s
  ) %>%
  ggplot(aes(x = performer, y = mean_syllable_duration_s, colour = native_language)) +
  geom_col(aes(fill = native_language), alpha = 0.85) +
  geom_errorbar(
    aes(ymin = ymin, ymax = ymax),
    width = 0.35,
    linewidth = 0.45,
    colour = "black"
  ) +
  guides(fill = "none") +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(
    x = "Performer",
    y = "Syllable duration (s)",
    colour = "Native language",
    title = "Mean syllable duration with ±1 SD (prose)"
  )

graph_prose_syllable_duration_mean_sd
ggsave("output/prose_syllable_duration_mean_sd_graph.pdf", width = 15, height = 6.5)

graph_prose_syllable_rate_per_performer <- prose_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = prose_performer_x_order),
    native_language = factor(native_language, levels = prose_native_language_order_clean)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, colour = native_language, group = performer)) +
  geom_bar(aes(fill = performer), stat = "identity") +
  guides(
    fill = guide_legend(ncol = 5, byrow = TRUE),
    colour = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Native language") +
  ggtitle("Performers' average syllable rate (prose)")

graph_prose_syllable_rate_per_performer
ggsave("output/prose_syllable_rate_per_performer_graph.pdf", width = 15, height = 6.5)

########################################################
########################################################

# Poetry: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
poetry_syllable_rate_per_performer <- duration_poetry %>%
  ungroup() %>%
  group_by(performer, native_language) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

poetry_syllable_rate_per_performer

# X-axis: fixed performer order (edit this vector to reorder).
poetry_performer_x_order <- c(
  "01", "02", "06", "09", "11", "19", "20", "21", 
  "04", "14", "15", "26", "05", "07", "18", "29", "12",
  "17", "23", "24", "30", "03", "13", "08", "10",
  "27", "28", "22", "25", "16"
)

# Legend / colours: nationalities in a fixed order.
poetry_nationality_level_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

# Poetry: mean and SD of syllable_duration (s) within each performer's reading.
poetry_syllable_duration_summary <- duration_poetry %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = sd(syllable_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(performer)

poetry_syllable_duration_summary

graph_poetry_syllable_duration_mean_sd <- poetry_syllable_duration_summary %>%
  mutate(
    performer = factor(performer, levels = poetry_performer_x_order),
    nationality = factor(nationality, levels = poetry_nationality_level_order),
    ymin = mean_syllable_duration_s - sd_syllable_duration_s,
    ymax = mean_syllable_duration_s + sd_syllable_duration_s
  ) %>%
  ggplot(aes(x = performer, y = mean_syllable_duration_s, colour = nationality)) +
  geom_col(aes(fill = nationality), alpha = 0.85) +
  geom_errorbar(
    aes(ymin = ymin, ymax = ymax),
    width = 0.35,
    linewidth = 0.45,
    colour = "black"
  ) +
  guides(fill = "none") +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(
    x = "Performer",
    y = "Syllable duration (s)",
    colour = "Nationality",
    title = "Mean syllable duration with ±1 SD (poetry)"
  )

graph_poetry_syllable_duration_mean_sd
ggsave("output/poetry_syllable_duration_mean_sd_graph.pdf", width = 15, height = 6.5)



graph_poetry_syllable_rate_per_performer <- poetry_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = poetry_performer_x_order),
    nationality = factor(nationality, levels = poetry_nationality_level_order)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, colour = nationality, group = performer)) +
  geom_bar(aes(fill = performer), stat = "identity") +
  guides(
    fill = guide_legend(ncol = 5, byrow = TRUE),
    colour = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Nationality", fill = "Performer")+
    ggtitle("Performers' average syllable rate (poetry)")

graph_poetry_syllable_rate_per_performer
ggsave("output/poetry_syllable_rate_per_performer_graph.pdf", width = 15, height = 6.5)


########################################################
########################################################

# French: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
french_syllable_rate_per_performer <- duration_french %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

french_syllable_rate_per_performer

# X-axis: fixed performer order (edit this vector to reorder).
french_performer_x_order <- c(
  "01", "02", "06", "09", "11", "19", "20", "21", 
  "04", "14", "15", "26", "05", "07", "18", "29", "12",
  "17", "23", "24", "30", "03", "13", "08", "10",
  "27", "28", "28 take2", "22", "25", "16"
)

# Legend / colours: nationalities in a fixed order.
french_nationality_level_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

# French: mean and SD of syllable_duration (s) within each performer's reading.
french_syllable_duration_summary <- duration_french %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = sd(syllable_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(performer)

french_syllable_duration_summary

graph_french_syllable_duration_mean_sd <- french_syllable_duration_summary %>%
  mutate(
    performer = factor(performer, levels = french_performer_x_order),
    nationality = factor(nationality, levels = french_nationality_level_order),
    ymin = mean_syllable_duration_s - sd_syllable_duration_s,
    ymax = mean_syllable_duration_s + sd_syllable_duration_s
  ) %>%
  ggplot(aes(x = performer, y = mean_syllable_duration_s, colour = nationality)) +
  geom_col(aes(fill = nationality), alpha = 0.85) +
  geom_errorbar(
    aes(ymin = ymin, ymax = ymax),
    width = 0.35,
    linewidth = 0.45,
    colour = "black"
  ) +
  guides(fill = "none") +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(
    x = "Performer",
    y = "Syllable duration (s)",
    colour = "Nationality",
    title = "Mean syllable duration with ±1 SD (french)"
  )

graph_french_syllable_duration_mean_sd
ggsave("output/french_syllable_duration_mean_sd_graph.pdf", width = 8, height = 6.5)

graph_french_syllable_rate_per_performer <- french_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = french_performer_x_order),
    nationality = factor(nationality, levels = french_nationality_level_order)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, colour = nationality, group = performer)) +
  geom_bar(aes(fill = performer), stat = "identity") +
  guides(
    fill = "none",
    colour = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Nationality") +
  ggtitle("Performers' average syllable rate (french)")

graph_french_syllable_rate_per_performer
ggsave("output/french_syllable_rate_per_performer_graph.pdf", width = 6, height = 4)


########################################################
########################################################

#German: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
german_syllable_rate_per_performer <- duration_german %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

german_syllable_rate_per_performer

# X-axis: fixed performer order (edit this vector to reorder).
german_performer_x_order <- c(
  "01", "02", "06", "09", "11", "19", "20", "21", 
  "04", "14", "15", "26", "05", "07", "18", "29", "12",
  "17", "23", "24", "30", "03", "13", "08", "10",
  "27", "28", "28 take2", "22", "25", "16"
)

# Legend / colours: nationalities in a fixed order.
german_nationality_level_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

# German: mean and SD of syllable_duration (s) within each performer's reading.
german_syllable_duration_summary <- duration_german %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    mean_syllable_duration_s = mean(syllable_duration, na.rm = TRUE),
    sd_syllable_duration_s = sd(syllable_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(performer)

german_syllable_duration_summary

graph_german_syllable_duration_mean_sd <- german_syllable_duration_summary %>%
  mutate(
    performer = factor(performer, levels = german_performer_x_order),
    nationality = factor(nationality, levels = german_nationality_level_order),
    ymin = mean_syllable_duration_s - sd_syllable_duration_s,
    ymax = mean_syllable_duration_s + sd_syllable_duration_s
  ) %>%
  ggplot(aes(x = performer, y = mean_syllable_duration_s, colour = nationality)) +
  geom_col(aes(fill = nationality), alpha = 0.85) +
  geom_errorbar(
    aes(ymin = ymin, ymax = ymax),
    width = 0.35,
    linewidth = 0.45,
    colour = "black"
  ) +
  guides(fill = "none") +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(
    x = "Performer",
    y = "Syllable duration (s)",
    colour = "Nationality",
    title = "Mean syllable duration with ±1 SD (German)"
  )

graph_german_syllable_duration_mean_sd
ggsave("output/german_syllable_duration_mean_sd_graph.pdf", width = 8, height = 6.5)


graph_german_syllable_rate_per_performer <- german_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = german_performer_x_order),
    nationality = factor(nationality, levels = german_nationality_level_order)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, group = performer)) +
  geom_bar(aes(fill = performer), stat = "identity") +
  guides(
    fill = "none",
    colour = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Nationality") +
  ggtitle("Performers' average syllable rate (German)")

graph_german_syllable_rate_per_performer
ggsave("output/german_syllable_rate_per_performer_graph.pdf", width = 6, height = 4)

########################################################
########################################################

#German: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
korean_syllable_rate_per_performer <- duration_korean %>%
  ungroup() %>%
  group_by(performer, nationality) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

korean_syllable_rate_per_performer

# X-axis: fixed performer order (edit this vector to reorder).
korean_performer_x_order <- c(
  "01", "02", "06", "09", "11", "19", "20", "21", 
  "04", "14", "15", "26", "05", "07", "18", "29", "12",
  "17", "23", "24", "30", "03", "13", "08", "10",
  "27", "28", "28 take2", "22", "25", "16"
)

# Legend / colours: nationalities in a fixed order.
korean_nationality_level_order <- c(
  "American", "Canadian", "Chinese", "English", "French",
  "German", "Italian", "Korean", "Swedish", "Swiss"
)

graph_korean_syllable_rate_per_performer <- korean_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = korean_performer_x_order),
    nationality = factor(nationality, levels = korean_nationality_level_order)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, group = performer)) +
  geom_bar(aes(fill = performer), stat = "identity") +
  guides(
    fill = "none",
    colour = guide_legend(nrow = 2, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 6),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Nationality") +
  ggtitle("Performers' average syllable rate (Korean)")

graph_korean_syllable_rate_per_performer
ggsave("output/korean_syllable_rate_per_performer_graph.pdf", width = 3, height = 4)

########################################################

# Native languages