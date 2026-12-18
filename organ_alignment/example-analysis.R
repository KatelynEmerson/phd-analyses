library(dplyr)
library(readr)
library(purrr)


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
nationality_lookup <- tibble::tibble(
  performer = c(
    "01","02","03","04","05","06","07","08",
    "09","10","11","12","13","14","15","16",
    "17","18","19","20","21","22","23","24",
    "25","26","27","28","29","30"
  ),
  # 13: born in Wuppertal, Germany; raised in Australia (see performers_spreadsheet.csv "Birth country note").
  birth_country = c(
    "England","England","South Korea","USA","Canada","England","Canada","France",
    "England","France","England","Germany","Germany","USA","USA","China",
    "Germany","Canada","England","England","England","Italy","Germany","Germany",
    "Sweden","USA","France","Switzerland","Canada","Germany"
  )
)


format_alignment <- function(input) {
  omit <- c("voice", "velocity", "channel")
  df_alignment <-
    read_csv(file.path(input, "new_alignment.csv"), col_types = cols()) %>%
    select(-any_of(omit))

  df_score <-
    read_csv(file.path(input, "part.csv"), col_types = cols()) %>%
    select(-any_of(omit)) %>%
    rename(
      partid = id,
      pitch_score = pitch
    )

  df_performance <-
    read_csv(file.path(input, "ppart.csv"), col_types = cols()) %>%
    select(-any_of(omit)) %>%
    rename(
      ppartid = id,
      pitch_performance = pitch
    )
  
  df <- 
    left_join(
      df_score, 
      df_alignment %>% select(-idx),
      by = "partid"
    ) %>% 
    left_join(df_performance, by = "ppartid")
  
  write_csv(df, file.path(input, "formatted_alignment.csv"))
  
  # plot(df_tempi$onset_beat, df_tempi$bpm, type = "l")
}

output_dirs <- list.dirs("output", recursive = FALSE)
for (dir in output_dirs) {
  format_alignment(dir)
}

all_data <- map_dfr(output_dirs, function(output_dir) {
  basename_parts <- strsplit(basename(output_dir), "_")[[1]]
  
  read_csv(file.path(output_dir, "formatted_alignment.csv"), col_types = cols()) |>
    select(-any_of(c("voice", "matchtype", "channel", "velocity"))) |>
    mutate(
      performance = basename(output_dir),
      performer = basename_parts[1],
      organ = basename_parts[2],
      piece = basename_parts[3],
      take = basename_parts[4]
    ) |>
    left_join(nationality_lookup, by = "performer")
}, .progress = FALSE)

# Manual row-number corrections REMOVED 2026-10-26.
# The block here overwrote rows 262187-262193 by row_number(), setting
# onset_sec = 1.2 with Queens'-style ppartids (P00_n0, P01_n0-P01_n5) and the
# pitches of the Mendelssohn I opening chord (41, 53, 77, 56, 72, 60, 80).
# Row numbers shifted as performances were added, so it landed on
# 14_E_MendelssohnI_take1 (score n18-n24, bar 1 beat 3 to bar 2 beat 1)
# instead of its target, most likely the uncaptured opening chord of
# 28_Q_MendelssohnI_take1 (the only MI take with all seven opening notes
# missing). The old code is in archive/example-analysis_before_2026-10-26_rowfix.R;
# the notes.csv repair is logged in
# organ_score_expression/input/notes_csv_changelog.md (2026-10-26).
# Any future correction must be keyed on performance + partid, never row_number().

# Raw stacked build only. The master notes.csv is organ_score_expression/input/notes.csv
# (it carries later logged score edits); never copy this file over it.
write_csv(all_data, "output/notes_stacked_raw.csv")


### KE get rid of excess columns



# Metrical lengthening
df_tempi %>% 
  mutate(metrical_position = 1 + ((onset_beat - 4) %% 4)) %>% 
  filter(abs(bpm - mean(bpm, na.rm = TRUE)) < 50) %>% 
  group_by(metrical_position) %>% 
  summarise(bpm = mean(bpm, na.rm = TRUE))


# Articulation (absolute)
df %>% 
  select(onset_beat, duration_beat, duration_sec) %>% 
  mutate(metrical_position = 1 + ((onset_beat - 4) %% 4)) %>% 
  left_join(df_tempi, by = "onset_beat") %>% 
  mutate(
    minutes_per_beat = 1 / bpm,
    seconds_per_beat = 60 * minutes_per_beat,
    expected_duration_sec = duration_beat * seconds_per_beat,
    duration_modification = duration_sec - expected_duration_sec
  ) %>% 
  filter(metrical_position == round(metrical_position)) %>% 
  group_by(metrical_position) %>% 
  summarise(duration_modification = mean(duration_modification, na.rm = TRUE))
