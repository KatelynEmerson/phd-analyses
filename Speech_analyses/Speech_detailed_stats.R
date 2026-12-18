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

duration_prose_graph <- duration_prose %>%
  ggplot(aes(x = position, y = syllable_duration, colour = native_language, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = prose_axis_labels$position, labels = prose_axis_labels$text) +
  scale_colour_manual(values = native_language_colors, breaks = native_language_order_clean, drop = FALSE) +
  theme(axis.text.x = element_text(size = 6))

# 01_duration_prose_graph <- duration_prose %>%
#   ungroup() %>%
#   filter(performer == "01") %>%
#   ggplot(aes(x = position, y = syllable_duration, colour = performer, group = performer)) +
#   geom_line() +
#   scale_x_continuous(breaks = prose_axis_labels$position, labels = prose_axis_labels$text) +
#   theme(axis.text.x = element_text(size = 6))

# 01_duration_prose_graph

duration_prose_graph 
ggsave("output/prose_graph.pdf", width = 40, height = 5)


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

duration_poetry_graph <- duration_poetry %>%
  ggplot(aes(x = position, y = syllable_duration, colour = native_language, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = poetry_axis_labels$position, labels = poetry_axis_labels$syllable) +
  scale_colour_manual(values = native_language_colors, breaks = native_language_order_clean, drop = FALSE) +
  theme(axis.text.x = element_text(size = 7))

duration_poetry_graph 
ggsave("output/poetry_graph.pdf", width = 40, height = 5)

# to filter by line, if you add that:  %>% filter(line != 0)

### Chinese: all performer sheets from workbook
excel_file_chinese <- "input/chinese.xlsx"

duration_chinese <- 
  bind_rows(
    read_excel(excel_file_chinese, sheet = "16") %>% mutate(performer = "16") %>% mutate(birth_country = "China") %>% mutate(native_language = "Mandarin")) %>% 
  group_by(performer) %>% 
  mutate(
    syllable_duration = tmax - tmin
  )

duration_chinese


chinese_axis_labels <- duration_chinese %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)

duration_chinese_graph <- duration_chinese %>%
  ggplot(aes(x = position, y = syllable_duration, colour = native_language, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = chinese_axis_labels$position, labels = chinese_axis_labels$syllable) +
  scale_colour_manual(values = birth_country_colors, breaks = birth_country_order_clean, drop = FALSE) +
  theme(axis.text.x = element_text(size = 7))

duration_chinese_graph 
ggsave("output/chinese_graph.pdf", width = 40, height = 5)

### French: all performer sheets from workbook
excel_file_french <- "input/french.xlsx"

duration_french <- 
  bind_rows(
    read_excel(excel_file_french, sheet = "05") %>% mutate(performer = "05") %>% mutate(birth_country = "Canada") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "27") %>% mutate(performer = "27") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "10") %>% mutate(performer = "10") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "08") %>% mutate(performer = "08") %>% mutate(birth_country = "France") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "28") %>% mutate(performer = "28") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French"),
    read_excel(excel_file_french, sheet = "28 redo") %>% mutate(performer = "28 take2") %>% mutate(birth_country = "Switzerland") %>% mutate(native_language = "French"),
  ) %>% 
  group_by(performer) %>% 
  filter(native_language == "French") %>%
  mutate(
    syllable_duration = tmax - tmin
  )

duration_french


french_axis_labels <- duration_french %>%
  group_by(position) %>%
  summarize(syllable = dplyr::first(.data$syllable), .groups = "drop") %>%
  arrange(position)

duration_french_graph <- duration_french %>%
  ggplot(aes(x = position, y = syllable_duration, colour = birth_country, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = french_axis_labels$position, labels = french_axis_labels$syllable) +
  theme(axis.text.x = element_text(size = 5))

duration_french_graph 
ggsave("output/french_graph.pdf", width = 40, height = 5)

### German: all performer sheets from workbook
excel_file_german <- "input/german.xlsx"

duration_german <- 
  bind_rows(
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

duration_german_graph <- duration_german %>%
  ggplot(aes(x = position, y = syllable_duration, colour = performer, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = german_axis_labels$position, labels = german_axis_labels$syllable) +
  theme(axis.text.x = element_text(size = 8))

duration_german_graph 
ggsave("output/german_graph.pdf", width = 40, height = 5)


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

duration_italian_graph <- duration_italian %>%
  ggplot(aes(x = position, y = syllable_duration, colour = performer, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = italian_axis_labels$position, labels = italian_axis_labels$text) +
  theme(axis.text.x = element_text(size = 5))

duration_italian_graph 
ggsave("output/italian_graph.pdf", width = 40, height = 5)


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

duration_korean_graph <- duration_korean %>%
  ggplot(aes(x = position, y = syllable_duration, colour = performer, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = korean_axis_labels$position, labels = korean_axis_labels$text) +
  theme(axis.text.x = element_text(size = 6))

duration_korean_graph 
ggsave("output/korean_graph.pdf", width = 40, height = 5)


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

duration_swedish_graph <- duration_swedish %>%
  ggplot(aes(x = position, y = syllable_duration, colour = performer, group = performer)) +
  geom_line() +
  scale_x_continuous(breaks = swedish_axis_labels$position, labels = swedish_axis_labels$text) +
  theme(axis.text.x = element_text(size = 6))

duration_swedish_graph 
ggsave("output/swedish_graph.pdf", width = 40, height = 5)


########################################################
########################################################

# Prose: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
prose_syllable_rate_per_performer <- duration_prose %>%
  ungroup() %>%
  group_by(performer, native_language, birth_country) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

prose_syllable_rate_per_performer

prose_native_language_order_clean <- c(
  "English", "French", "Korean", "German", "Swedish", "Italian", "Mandarin"
)
# X-axis: same native_language bundle order as native_language_order_clean; within each
# language, performers by descending syllables per minute (then name for ties).
prose_performer_x_order <- prose_syllable_rate_per_performer %>%
  mutate(
    native_language = factor(native_language, levels = prose_native_language_order_clean)
  ) %>%
  dplyr::arrange(native_language, dplyr::desc(syllables_per_min), performer) %>%
  pull(performer) %>%
  unique()

graph_prose_syllable_rate_per_performer <- prose_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = prose_performer_x_order),
    native_language = factor(native_language, levels = prose_native_language_order_clean)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, colour = native_language, group = performer)) +
  geom_bar(aes(fill = native_language), stat = "identity") +
  guides(
    fill = guide_legend(ncol = 5, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 10),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  scale_colour_manual(values = native_language_colors, breaks = prose_native_language_order_clean, drop = FALSE) +
  scale_fill_manual(values = native_language_colors, breaks = prose_native_language_order_clean, drop = FALSE) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Native Language", fill = "Native Language") +
  ggtitle("Performers' average syllable rate (prose)")

graph_prose_syllable_rate_per_performer
ggsave("output/prose_syllable_rate_graph.pdf", width = 14, height = 7)

########################################################
########################################################

# Poetry: syllables per minute per performer
# (count / passage wall time: max(tmax) − min(tmin) in seconds).
poetry_syllable_rate_per_performer <- duration_poetry %>%
  ungroup() %>%
  group_by(performer, native_language, birth_country) %>%
  summarize(
    syllables_per_min = n() * 60 / (max(tmax, na.rm = TRUE) - min(tmin, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(performer)

poetry_syllable_rate_per_performer


poetry_native_language_order_clean <- c(
  "English", "French", "Korean", "German", "Swedish", "Italian", "Mandarin"
)

poetry_performer_x_order <- poetry_syllable_rate_per_performer %>%
  mutate(
    native_language = factor(native_language, levels = poetry_native_language_order_clean)
  ) %>%
  dplyr::arrange(native_language, dplyr::desc(syllables_per_min), performer) %>%
  pull(performer) %>%
  unique()


graph_poetry_syllable_rate_per_performer <- poetry_syllable_rate_per_performer %>%
  mutate(
    performer = factor(performer, levels = poetry_performer_x_order),
    native_language = factor(native_language, levels = poetry_native_language_order_clean)
  ) %>%
  ggplot(aes(x = performer, y = syllables_per_min, colour = native_language, group = performer)) +
  geom_bar(aes(fill = native_language), stat = "identity") +
  guides(
    fill = guide_legend(ncol = 5, byrow = TRUE)
  ) +
  theme(
    axis.text.x = element_text(size = 10),
    plot.margin = margin(t = 8, r = 8, b = 8, l = 8, unit = "mm"),
    plot.title = element_text(margin = margin(b = 6)),
    legend.title = element_text(vjust = 0.8),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +
  scale_colour_manual(values = native_language_colors, breaks = poetry_native_language_order_clean, drop = FALSE) +
  scale_fill_manual(values = native_language_colors, breaks = poetry_native_language_order_clean, drop = FALSE) +
  labs(x = "Performer", y = "Syllables per minute", colour = "Native Language", fill = "Native Language") +
  ggtitle("Performers' average syllable rate (poetry)")


graph_poetry_syllable_rate_per_performer
ggsave("output/poetry_syllable_rate_graph.pdf", width = 14, height = 7)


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
