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
# Shared performer-demographics helpers.
#
# Loads and cleans input/performers_spreadsheet.csv, expands Teachers,
# labels piece regions for pulse attachment, and reports categorical sparsity.
#
# Source from project root:
#   source("tools/performer_demographics.R")

library(tidyverse)

performer_name_to_id <- c(
  "01" = "01",
  "02" = "02",
  "03" = "03",
  "04" = "04",
  "05" = "05",
  "06" = "06",
  "07" = "07",
  "08" = "08",
  "09" = "09",
  "10" = "10",
  "*11" = "11",
  "11" = "11",
  "12" = "12",
  "13" = "13",
  "14" = "14",
  "15" = "15",
  "16" = "16",
  "17" = "17",
  "18" = "18",
  "19" = "19",
  "20" = "20",
  "21" = "21",
  "22" = "22",
  "23" = "23",
  "24" = "24",
  "25" = "25",
  "26" = "26",
  "27" = "27",
  "28" = "28",
  "28" = "28",
  "29" = "29",
  "30" = "30"
)

# Curated gender (not on performers_spreadsheet.csv). Everyone else is man.
performer_gender_woman <- c(
  "03", "04", "05", "13", "14", "16", "18", "22",
  "23", "26"
)

# Pulse conception codes from the performers spreadsheet (categorical).
pulse_code_levels <- c("0", "0.5", "1", "2", "4")
pulse_code_labels <- c(
  "0" = "0: resisted hierarchy",
  "0.5" = "0.5: 1 beat / 2 bars",
  "1" = "1: 1 beat / bar",
  "2" = "2: 2 beats / bar",
  "4" = "4: 4 beats / bar"
)
# Use this wording on plot axes, legends, and titles so pulse codes are not
# mistaken for performed Beat 1–4 profiles.
demo_pulse_plot_label <- "Player's described pulse"

demo_parse_num <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, ",", ".")
  x <- str_replace_all(x, "[^0-9.\\-]+", "")
  x <- na_if(x, "")
  suppressWarnings(as.numeric(x))
}

demo_clean_handedness <- function(x) {
  x <- str_to_lower(as.character(x))
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    str_detect(x, "ambi") ~ "ambidextrous",
    str_detect(x, "^l\\b|majority.*\\bl\\b|certain things l") ~ "left",
    str_detect(x, "^r\\b|right") ~ "right",
    TRUE ~ "other"
  )
}

demo_clean_registrations <- function(x) {
  x <- str_to_upper(str_trim(as.character(x)))
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    str_starts(x, "Y") ~ "own",
    str_starts(x, "N") ~ "adjusted",
    TRUE ~ NA_character_
  )
}

demo_clean_country <- function(x) {
  x <- na_if(str_trim(as.character(x)), "")
  x <- case_when(
    is.na(x) ~ NA_character_,
    x %in% c("UK", "United Kingdom", "Great Britain") ~ "England",
    # Spreadsheet typo.
    x %in% c("Switerland") ~ "Switzerland",
    TRUE ~ x
  )
  x
}

#' Split multi-country cells (e.g. "Germany/USA") into cleaned country vectors.
demo_split_countries <- function(x) {
  x <- as.character(x)
  map(x, function(val) {
    if (is.na(val) || !nzchar(str_trim(val))) {
      return(character())
    }
    parts <- str_split(val, "[,/|;]+")[[1]]
    unique(na.omit(demo_clean_country(parts)))
  })
}

#' Collapse a list-column of countries to a stable semicolon string.
demo_collapse_countries <- function(country_lists) {
  map_chr(country_lists, function(countries) {
    countries <- unique(na.omit(as.character(countries)))
    countries <- countries[nzchar(countries)]
    if (length(countries) == 0) {
      return(NA_character_)
    }
    paste(sort(countries), collapse = ";")
  })
}

#' True if any country in `countries` differs from birth country.
demo_any_abroad <- function(country_lists, birth_country) {
  birth_country <- as.character(birth_country)
  map2_lgl(country_lists, birth_country, function(countries, birth) {
    if (is.na(birth) || length(countries) == 0) {
      return(NA)
    }
    any(countries != birth, na.rm = TRUE)
  })
}

#' Binary exposure: birth / study / current includes a target country.
demo_has_country_exposure <- function(
  birth_country,
  study_lists,
  current_lists,
  target
) {
  birth_country <- as.character(birth_country)
  target <- as.character(target)
  pmap_int(
    list(birth_country, study_lists, current_lists),
    function(birth, study, current) {
      pool <- unique(c(birth, study, current))
      pool <- pool[!is.na(pool) & nzchar(pool)]
      as.integer(target %in% pool)
    }
  )
}

demo_clean_language_full <- function(x) {
  x <- na_if(str_trim(as.character(x)), "")
  x
}

demo_clean_language_group <- function(x) {
  x <- demo_clean_language_full(x)
  case_when(
    is.na(x) ~ NA_character_,
    str_detect(str_to_lower(x), "english") ~ "English",
    str_detect(str_to_lower(x), "french") ~ "French",
    TRUE ~ x
  )
}

demo_clean_english_accent <- function(x) {
  x <- demo_clean_language_full(x)
  case_when(
    is.na(x) ~ NA_character_,
    str_detect(str_to_lower(x), "british english") ~ "British",
    str_detect(str_to_lower(x), "american english") ~ "American",
    str_detect(str_to_lower(x), "canadian english") ~ "Canadian",
    str_detect(str_to_lower(x), "english") ~ "Other English",
    TRUE ~ NA_character_
  )
}

demo_clean_regular_organs <- function(x) {
  x <- str_to_title(str_trim(as.character(x)))
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    x %in% c("Tracker", "Electric", "Both") ~ x,
    TRUE ~ NA_character_
  )
}

demo_clean_first_organ <- function(x) {
  x <- str_to_upper(str_trim(as.character(x)))
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    x %in% c("E", "Q") ~ x,
    TRUE ~ NA_character_
  )
}

demo_clean_flow_collection <- function(x) {
  x <- str_trim(as.character(x))
  x <- na_if(x, "")
  case_when(
    is.na(x) ~ NA_character_,
    str_detect(str_to_lower(x), "more\\s*q") ~ "More Q",
    str_detect(str_to_lower(x), "equal|both") ~ "Equal/Both",
    str_detect(str_to_lower(x), "^yes$") ~ "Yes",
    str_detect(str_to_lower(x), "^no$") ~ "No",
    TRUE ~ x
  )
}

demo_clean_pulse_code <- function(x) {
  num <- demo_parse_num(x)
  code <- case_when(
    is.na(num) ~ NA_character_,
    abs(num - 0.5) < 1e-8 ~ "0.5",
    abs(num - 0) < 1e-8 ~ "0",
    abs(num - 1) < 1e-8 ~ "1",
    abs(num - 2) < 1e-8 ~ "2",
    abs(num - 4) < 1e-8 ~ "4",
    TRUE ~ as.character(num)
  )
  factor(code, levels = pulse_code_levels)
}

demo_pulse_label <- function(pulse_code) {
  unname(pulse_code_labels[as.character(pulse_code)])
}

# 542a contrapuntal regions from the bar-region IBI spaghetti
# (bars 9.25–13 and 25.25–30); everything else is free.
# MI: opening 1–10; chorale windows below; else contrapuntal.
assign_score_region <- function(piece, bar_position) {
  piece <- as.character(piece)
  bp <- as.numeric(bar_position)
  case_when(
    piece == "542a" &
      ((bp >= 9.25 & bp <= 13) | (bp >= 25.25 & bp <= 30)) ~
      "contrapuntal",
    piece == "542a" & is.finite(bp) ~ "free",
    piece == "MI" & bp >= 1 & bp <= 10 ~ "opening",
    piece == "MI" & (
      (bp >= 40.5 & bp <= 44.25) |
        (bp >= 46.5 & bp <= 50.0) |
        (bp >= 52.5 & bp <= 60.0) |
        (bp >= 77.5 & bp <= 81.0) |
        (bp >= 82.5 & bp <= 86.0) |
        (bp >= 87.5 & bp <= 91.0) |
        (bp >= 121.5)
    ) ~ "chorale",
    piece == "MI" & is.finite(bp) ~ "contrapuntal",
    piece %in% c("542b", "MIV") & is.finite(bp) ~ "whole",
    TRUE ~ NA_character_
  )
}

pulse_column_for_region <- function(piece, region) {
  piece <- as.character(piece)
  region <- as.character(region)
  case_when(
    piece == "542a" & region == "free" ~ "pulse_542a_free",
    piece == "542a" & region == "contrapuntal" ~ "pulse_542a_contrapuntal",
    piece == "542b" ~ "pulse_542b",
    piece == "MI" & region == "opening" ~ "pulse_MI_opening",
    piece == "MI" & region == "contrapuntal" ~ "pulse_MI_contrapuntal",
    piece == "MI" & region == "chorale" ~ "pulse_MI_chorale",
    piece == "MIV" ~ "pulse_MIV",
    TRUE ~ NA_character_
  )
}

normalise_teacher_name <- function(x) {
  x <- str_trim(as.character(x))
  x <- str_replace_all(x, "\\s+", " ")
  # Light aliasing for common spelling variants seen in the sheet.
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    str_detect(str_to_lower(x), "margaret\\s+phil+ips") ~ "Margaret Phillips",
    str_detect(str_to_lower(x), "oortmerssen") ~ "Jacques van Oortmerssen",
    TRUE ~ x
  )
}

# Participant ids are the two-digit numbers, never a name. Accented text in
# other cells is kept as UTF-8, so the match does not depend on the locale.
demo_as_utf8 <- function(x) {
  if (!is.character(x)) return(x)
  x <- enc2utf8(x)
  Encoding(x) <- "UTF-8"
  x
}

demo_performer_id <- function(number, name) {
  from_text <- function(x) {
    x <- trimws(demo_as_utf8(as.character(x)))
    x[is.na(x)] <- ""
    x <- sub("^\\*", "", x)
    ok <- grepl("^[0-9]{1,2}$", x)
    out <- rep(NA_character_, length(x))
    out[ok] <- sprintf("%02d", as.integer(x[ok]))
    out
  }
  id <- from_text(name)
  fallback <- from_text(number)
  ifelse(is.na(id), fallback, id)
}

#' Load cleaned performer demographics (one row per performer).
load_performer_demographics <- function(
  path = "input/performers_spreadsheet.csv"
) {
  demo_raw <- read_csv(path, show_col_types = FALSE)
  demo_raw <- demo_raw %>% mutate(across(where(is.character), demo_as_utf8))
  # Handle UTF-8 BOM / odd newlines in header names.
  names(demo_raw) <- demo_as_utf8(names(demo_raw)) %>%
    str_replace("^\ufeff", "") %>%
    str_replace_all("[\\r\\n]+", " ") %>%
    str_squish()

  queens_height_col <- names(demo_raw)[
    str_detect(names(demo_raw), "Queens.*bench height")
  ][1]
  queens_distance_col <- names(demo_raw)[
    str_detect(names(demo_raw), "Queens.*bench distance")
  ][1]
  reg_col <- names(demo_raw)[
    str_detect(names(demo_raw), "Set own registrations")
  ][1]
  native_col <- names(demo_raw)[
    str_detect(names(demo_raw), regex("Native.*language", ignore_case = TRUE))
  ][1]

  demo <- demo_raw %>%
    filter(!is.na(Number), !is.na(Name), Name != "") %>%
    mutate(
      performer = demo_performer_id(Number, Name),
      gender = factor(
        if_else(performer %in% performer_gender_woman, "woman", "man"),
        levels = c("woman", "man")
      ),
      set_own_registrations = demo_clean_registrations(.data[[reg_col]]),
      emmanuel_bench_height = demo_parse_num(`Emmanuel bench height`),
      emmanuel_bench_distance = demo_parse_num(`Emmanuel bench distance`),
      queens_bench_height = demo_parse_num(.data[[queens_height_col]]),
      queens_bench_distance = demo_parse_num(.data[[queens_distance_col]]),
      player_height_cm = demo_parse_num(`Player height`),
      foot_size_cm = demo_parse_num(`Approximate foot size`),
      handspan_l_cm = demo_parse_num(`Handspan (L)`),
      handspan_r_cm = demo_parse_num(`Handspan (R)`),
      handspan_mean_cm = rowMeans(
        cbind(handspan_l_cm, handspan_r_cm),
        na.rm = TRUE
      ),
      handspan_mean_cm = if_else(
        is.nan(handspan_mean_cm),
        NA_real_,
        handspan_mean_cm
      ),
      birth_year = demo_parse_num(`Birth year`),
      age = demo_parse_num(Age),
      handedness = demo_clean_handedness(Handedness),
      birth_country = demo_clean_country(`Birth country`),
      # Keep raw current cell (may be "Germany/USA"); primary = first token.
      current_country_raw = na_if(str_trim(as.character(`Current country`)), ""),
      current_countries_list = demo_split_countries(current_country_raw),
      current_country = map_chr(
        current_countries_list,
        ~ if (length(.x) == 0) NA_character_ else .x[[1]]
      ),
      current_countries = demo_collapse_countries(current_countries_list),
      native_language_full = demo_clean_language_full(.data[[native_col]]),
      native_language_group = demo_clean_language_group(.data[[native_col]]),
      english_accent = demo_clean_english_accent(.data[[native_col]]),
      bachelor_1_country = demo_clean_country(Bachelor_1_country),
      bachelor_2_country = demo_clean_country(Bachelor_2_country),
      masters_1_country = demo_clean_country(Masters_1_country),
      masters_2_country = demo_clean_country(Masters_2_country),
      konzertexamen_1_country = demo_clean_country(Konzertexaminen_1_country),
      konzertexamen_2_country = demo_clean_country(Konzertexamen_2_country),
      doctoral_country = demo_clean_country(Doctoral_country),
      study_countries_list = pmap(
        list(
          bachelor_1_country,
          bachelor_2_country,
          masters_1_country,
          masters_2_country,
          konzertexamen_1_country,
          konzertexamen_2_country,
          doctoral_country
        ),
        function(...) {
          unique(na.omit(c(...)))
        }
      ),
      study_countries = demo_collapse_countries(study_countries_list),
      n_study_countries = map_int(study_countries_list, length),
      studied_abroad = as.integer(
        demo_any_abroad(study_countries_list, birth_country)
      ),
      lives_abroad = as.integer(
        demo_any_abroad(current_countries_list, birth_country)
      ),
      geo_countries_list = pmap(
        list(birth_country, study_countries_list, current_countries_list),
        function(birth, study, current) {
          unique(na.omit(c(birth, study, current)))
        }
      ),
      geo_countries = demo_collapse_countries(geo_countries_list),
      n_geo_countries = map_int(geo_countries_list, length),
      n_abroad_countries = pmap_int(
        list(birth_country, geo_countries_list),
        function(birth, countries) {
          if (is.na(birth)) {
            return(NA_integer_)
          }
          sum(countries != birth, na.rm = TRUE)
        }
      ),
      # Training / residence exposure flags (birth OR study OR current).
      exposure_USA = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "USA"
      ),
      exposure_Germany = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "Germany"
      ),
      exposure_France = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "France"
      ),
      exposure_England = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "England"
      ),
      exposure_Netherlands = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "Netherlands"
      ),
      exposure_Switzerland = demo_has_country_exposure(
        birth_country, study_countries_list, current_countries_list, "Switzerland"
      ),
      studied_in_USA = map_int(
        study_countries_list,
        ~ as.integer("USA" %in% .x)
      ),
      studied_in_Germany = map_int(
        study_countries_list,
        ~ as.integer("Germany" %in% .x)
      ),
      studied_in_France = map_int(
        study_countries_list,
        ~ as.integer("France" %in% .x)
      ),
      studied_in_England = map_int(
        study_countries_list,
        ~ as.integer("England" %in% .x)
      ),
      studied_in_Netherlands = map_int(
        study_countries_list,
        ~ as.integer("Netherlands" %in% .x)
      ),
      studied_in_Switzerland = map_int(
        study_countries_list,
        ~ as.integer("Switzerland" %in% .x)
      ),
      # Highlight cases like 19/09/06/12: trained or now living
      # outside birth country (mobility beyond birth-country peers).
      trained_or_lives_abroad = as.integer(
        coalesce(studied_abroad, 0L) == 1L |
          coalesce(lives_abroad, 0L) == 1L
      ),
      years_playing_music = demo_parse_num(`Years playing music`),
      age_playing_music = demo_parse_num(`Age playing music`),
      age_formal_music = demo_parse_num(`Age formally studying music`),
      age_begin_organ = demo_parse_num(`Age beginning to play organ`),
      age_lessons_organ = demo_parse_num(`Age lessons organ`),
      years_playing_organ = demo_parse_num(`Years playing organ`),
      first_instrument = str_to_lower(str_trim(`First instrument playing`)),
      first_instrument_group = case_when(
        is.na(first_instrument) | first_instrument == "" ~ NA_character_,
        str_detect(first_instrument, "organ") ~ "organ",
        str_detect(first_instrument, "piano|keyboard") ~ "piano/keyboard",
        TRUE ~ "other"
      ),
      first_formal_instrument = str_to_lower(
        str_trim(`First formally studied instrument`)
      ),
      first_formal_instrument_group = case_when(
        is.na(first_formal_instrument) | first_formal_instrument == "" ~
          NA_character_,
        str_detect(first_formal_instrument, "organ") ~ "organ",
        str_detect(first_formal_instrument, "piano|keyboard") ~
          "piano/keyboard",
        TRUE ~ "other"
      ),
      n_l2 = rowSums(
        across(starts_with("L2_"), ~ !is.na(.x) & as.character(.x) != ""),
        na.rm = TRUE
      ),
      has_doctorate = as.integer(!is.na(Doctoral) & Doctoral != ""),
      has_konzertexamen = as.integer(
        (!is.na(Konzertexamen_1) & Konzertexamen_1 != "") |
          (!is.na(Konzertexamen_2) & Konzertexamen_2 != "")
      ),
      has_masters = as.integer(
        (!is.na(Masters_1) & Masters_1 != "") |
          (!is.na(Masters_2) & Masters_2 != "")
      ),
      flow_frequency = demo_parse_num(`Flow state frequency`),
      flow_organ_comparison = na_if(
        str_trim(as.character(`Flow state in organ comparison`)),
        ""
      ),
      flow_this_collection = demo_clean_flow_collection(
        `Flow state in this data collection`
      ),
      regular_organs = demo_clean_regular_organs(Regular_organs),
      first_organ = demo_clean_first_organ(first_organ),
      pulse_542a_free = demo_clean_pulse_code(`542a_free_pulse`),
      pulse_542a_contrapuntal = demo_clean_pulse_code(
        `542a_contrapuntal_pulse`
      ),
      pulse_542b = demo_clean_pulse_code(`542b_pulse`),
      pulse_MI_opening = demo_clean_pulse_code(`MI_opening_pulse`),
      pulse_MI_contrapuntal = demo_clean_pulse_code(`MI_countrapuntal_pulse`),
      pulse_MI_chorale = demo_clean_pulse_code(`MI_chorale_pulse`),
      pulse_MIV = demo_clean_pulse_code(`MIV_pulse`),
      teachers_raw = na_if(str_trim(as.character(Teachers)), ""),
      n_teachers = if_else(
        is.na(teachers_raw),
        0L,
        str_count(teachers_raw, ",") + 1L
      ),
      n_jobs = rowSums(
        across(starts_with("Job_"), ~ !is.na(.x) & as.character(.x) != ""),
        na.rm = TRUE
      )
    ) %>%
    select(
      -current_countries_list,
      -study_countries_list,
      -geo_countries_list
    )
  if (anyNA(demo$performer) || anyDuplicated(demo$performer)) {
    stop(
      "Participant ids in the questionnaire must be the numbers 01-30.",
      call. = FALSE
    )
  }
  demo
}

#' Long table: one row per performer–teacher link.
expand_performer_teachers <- function(demo) {
  demo %>%
    filter(!is.na(teachers_raw), teachers_raw != "") %>%
    transmute(
      performer,
      Name,
      teacher = str_split(teachers_raw, "\\s*,\\s*")
    ) %>%
    unnest(teacher) %>%
    mutate(teacher = normalise_teacher_name(teacher)) %>%
    filter(!is.na(teacher), teacher != "") %>%
    distinct(performer, Name, teacher)
}

#' Attach score region + matching pulse code to event-level rows.
#' Expects columns: piece, performer, and a bar-position column.
attach_region_pulse <- function(
  events,
  demo,
  bar_position_col = "event_bar_position"
) {
  pulse_cols <- c(
    "pulse_542a_free",
    "pulse_542a_contrapuntal",
    "pulse_542b",
    "pulse_MI_opening",
    "pulse_MI_contrapuntal",
    "pulse_MI_chorale",
    "pulse_MIV"
  )

  demo_join <- demo %>%
    select(
      performer,
      all_of(pulse_cols),
      regular_organs,
      first_organ,
      birth_country,
      current_country,
      native_language_full,
      native_language_group,
      gender,
      english_accent,
      doctoral_country,
      set_own_registrations,
      handedness,
      first_instrument_group,
      flow_this_collection,
      flow_organ_comparison,
      has_doctorate,
      has_konzertexamen
    )

  # Prefer cleaned demographics over any overlapping event columns
  # (e.g. birth_country from notes.csv).
  overlap <- setdiff(intersect(names(events), names(demo_join)), "performer")
  events_clean <- events
  if (length(overlap) > 0) {
    events_clean <- events %>% select(-all_of(overlap))
  }

  events_clean %>%
    mutate(
      bar_position_for_region = .data[[bar_position_col]],
      score_region = assign_score_region(piece, bar_position_for_region),
      pulse_col = pulse_column_for_region(piece, score_region)
    ) %>%
    left_join(demo_join, by = "performer") %>%
    mutate(
      pulse_code = case_when(
        pulse_col == "pulse_542a_free" ~ as.character(pulse_542a_free),
        pulse_col == "pulse_542a_contrapuntal" ~
          as.character(pulse_542a_contrapuntal),
        pulse_col == "pulse_542b" ~ as.character(pulse_542b),
        pulse_col == "pulse_MI_opening" ~ as.character(pulse_MI_opening),
        pulse_col == "pulse_MI_contrapuntal" ~
          as.character(pulse_MI_contrapuntal),
        pulse_col == "pulse_MI_chorale" ~ as.character(pulse_MI_chorale),
        pulse_col == "pulse_MIV" ~ as.character(pulse_MIV),
        TRUE ~ NA_character_
      ),
      pulse_code = factor(pulse_code, levels = pulse_code_levels),
      pulse_label = demo_pulse_label(pulse_code)
    )
}

#' Frequency table + sparsity flags for a categorical column.
categorical_sparsity_report <- function(
  data,
  cat_var,
  min_n = 3L,
  drop_blank = TRUE
) {
  d <- data %>%
    mutate(level = as.character(.data[[cat_var]]))
  if (drop_blank) {
    d <- d %>% filter(!is.na(level), level != "")
  }
  d %>%
    count(level, name = "n") %>%
    mutate(
      feature = cat_var,
      pct = n / sum(n),
      sparse = n < min_n,
      .before = 1
    ) %>%
    arrange(desc(n))
}

warn_categorical_sparsity <- function(
  data,
  cat_vars,
  min_n = 3L,
  context = ""
) {
  reports <- map_dfr(cat_vars, function(v) {
    if (!v %in% names(data)) {
      return(tibble())
    }
    categorical_sparsity_report(data, v, min_n = min_n)
  })
  sparse <- reports %>% filter(sparse)
  if (nrow(sparse) > 0) {
    message(
      "Sparsity warning",
      if (nzchar(context)) paste0(" (", context, ")") else "",
      ": levels with n < ",
      min_n,
      ":"
    )
    print(
      sparse %>% select(feature, level, n, pct),
      n = min(50, nrow(sparse))
    )
  } else {
    message(
      "No sparse categorical levels",
      if (nzchar(context)) paste0(" (", context, ")") else "",
      " at n < ",
      min_n,
      "."
    )
  }
  invisible(reports)
}

demo_continuous_vars <- c(
  "age",
  "player_height_cm",
  "foot_size_cm",
  "handspan_mean_cm",
  "handspan_l_cm",
  "handspan_r_cm",
  "emmanuel_bench_height",
  "emmanuel_bench_distance",
  "queens_bench_height",
  "queens_bench_distance",
  "years_playing_music",
  "age_playing_music",
  "age_formal_music",
  "age_begin_organ",
  "age_lessons_organ",
  "years_playing_organ",
  "n_l2",
  "n_teachers",
  "has_doctorate",
  "has_konzertexamen",
  "has_masters",
  "n_jobs",
  "flow_frequency",
  "n_study_countries",
  "n_geo_countries",
  "n_abroad_countries",
  "studied_abroad",
  "lives_abroad",
  "trained_or_lives_abroad",
  "exposure_USA",
  "exposure_Germany",
  "exposure_France",
  "exposure_England",
  "exposure_Netherlands",
  "exposure_Switzerland",
  "studied_in_USA",
  "studied_in_Germany",
  "studied_in_France",
  "studied_in_England",
  "studied_in_Netherlands",
  "studied_in_Switzerland"
)

demo_categorical_vars <- c(
  "set_own_registrations",
  "handedness",
  "birth_country",
  "current_country",
  "native_language_full",
  "native_language_group",
  "gender",
  "english_accent",
  "doctoral_country",
  "bachelor_1_country",
  "bachelor_2_country",
  "masters_1_country",
  "masters_2_country",
  "konzertexamen_1_country",
  "konzertexamen_2_country",
  "first_instrument_group",
  "first_formal_instrument_group",
  "has_doctorate",
  "has_konzertexamen",
  "has_masters",
  "regular_organs",
  "first_organ",
  "flow_this_collection",
  "flow_organ_comparison",
  "pulse_542a_free",
  "pulse_542a_contrapuntal",
  "pulse_542b",
  "pulse_MI_opening",
  "pulse_MI_contrapuntal",
  "pulse_MI_chorale",
  "pulse_MIV"
)
