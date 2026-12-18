# Speech corpus from the sibling speech_analyses workbooks.
# Syllable duration = tmax − tmin. summarise_speech_recording() is the one
# per-recording rule every speech script uses:
#   - A text syllable under 1 ms (or with no time) was not noticeably
#     pronounced: an elision, the second half of a contraction, or an omitted
#     word or sentence. It is not counted, not used for rate SD/CV, and is
#     skipped in nPVI, so the pronounced syllables either side stay a pair.
#   - Speaking rate = pronounced syllables per minute, timed from the first to
#     the last pronounced syllable. Pauses stay in the time, uncounted.
#   - Variability: cv_syllable_duration_pct = 100 * SD / mean of pronounced
#     syllable durations (the main measure). The instantaneous-rate SD and CV
#     (60 / duration) are kept for the appendix only.
#   - nPVI is Grabe & Low 2002, pair-weighted over runs of fluent speech.
#     A real pause (a "-" of at least 1 ms) ends a run. An empty "-" slot
#     (under 1 ms, or no times) means the reader did not pause there and is
#     skipped. Unlabelled time between two pronounced syllables also ends a
#     run (safeguard against a missing pause label). A blank label ends a run.
#
# Birth country and native language come from the performers spreadsheet, not
# from the duplicated mutate lists in the old speech scripts.

library(readxl)

SPEECH_CORPORA <- c(
  prose = "prose.xlsx",
  poetry = "poetry.xlsx",
  french = "french.xlsx",
  german = "german.xlsx",
  italian = "italian.xlsx",
  korean = "korean.xlsx",
  swedish = "swedish.xlsx",
  chinese = "chinese.xlsx"
)

# Rainbow prose and Dickinson poetry: every reader. Language workbooks: L1.
SPEECH_COMPARE_CORPORA <- c("prose", "poetry")

# English L1 is the Rainbow prose reading. Other L1 points are that language workbook.
l1_corpus_for <- function(language) {
  dplyr::case_when(
    language == "English" ~ "prose",
    language == "French" ~ "french",
    language == "German" ~ "german",
    language == "Italian" ~ "italian",
    language == "Korean" ~ "korean",
    language == "Swedish" ~ "swedish",
    language %in% c("Mandarin", "Chinese") ~ "chinese",
    TRUE ~ NA_character_
  )
}

npvi_from_durations <- function(d) {
  d <- as.numeric(d)
  d <- d[is.finite(d) & d > 0]
  m <- length(d)
  if (m < 2L) {
    return(NA_real_)
  }
  num <- abs(diff(d))
  den <- (d[-m] + d[-1L]) / 2
  ok <- is.finite(num) & is.finite(den) & den > 0
  if (!any(ok)) {
    return(NA_real_)
  }
  100 * mean(num[ok] / den[ok])
}

is_dash_label <- function(x) {
  !is.na(x) & trimws(as.character(x)) == "-"
}

is_blank_label <- function(x) {
  is.na(x) | trimws(as.character(x)) == ""
}

is_text_label <- function(x) {
  !is_dash_label(x) & !is_blank_label(x)
}

pair_weighted_npvi <- function(durations, run_id) {
  ok <- is.finite(run_id) & run_id > 0
  if (!any(ok)) {
    return(list(nPVI = NA_real_, n_runs = 0L, n_pairs = 0L, n_runs_with_pairs = 0L))
  }
  split_d <- split(durations[ok], run_id[ok])
  weights <- vapply(split_d, function(d) max(length(d) - 1L, 0L), integer(1))
  scores <- vapply(split_d, npvi_from_durations, numeric(1))
  use <- weights > 0 & is.finite(scores)
  list(
    nPVI = if (any(use)) stats::weighted.mean(scores[use], weights[use]) else NA_real_,
    n_runs = length(split_d),
    n_pairs = sum(weights),
    n_runs_with_pairs = sum(use)
  )
}

# Shorter than this, a marked text syllable counts as not pronounced.
UNPRONOUNCED_MAX_SEC <- 0.001

summarise_speech_recording <- function(df) {
  df <- dplyr::arrange(df, .data$position)
  lab <- df$syllable
  dur <- df$syllable_duration
  text <- is_text_label(lab)
  dash <- is_dash_label(lab)
  blank_ts <- is.na(df$tmin) & is.na(df$tmax)
  pronounced <- text & is.finite(dur) & dur >= UNPRONOUNCED_MAX_SEC
  unpronounced <- text & !pronounced
  has_times <- is.finite(df$tmin) & is.finite(df$tmax)
  # A template "-" slot where the reader did not pause: zero width or no times.
  empty_pause_slot <- dash & (!has_times | dur < UNPRONOUNCED_MAX_SEC)
  real_pause <- dash & !empty_pause_slot
  skip <- unpronounced | empty_pause_slot
  run_id <- integer(nrow(df))
  current <- 0L
  open <- FALSE
  last_end <- NA_real_
  n_gap_breaks <- 0L
  for (i in seq_len(nrow(df))) {
    if (pronounced[i]) {
      # Unlabelled time since the previous pronounced syllable ends the run.
      if (open && is.finite(last_end) && df$tmin[i] - last_end > 1e-6) {
        open <- FALSE
        n_gap_breaks <- n_gap_breaks + 1L
      }
      if (!open) {
        current <- current + 1L
        open <- TRUE
      }
      run_id[i] <- current
      last_end <- df$tmax[i]
    } else if (skip[i]) {
      # Skipped rows keep the run open; their end time still marks where
      # labelled speech reached, so a near-zero syllable is not a "gap".
      if (has_times[i] && (!is.finite(last_end) || df$tmax[i] > last_end)) {
        last_end <- df$tmax[i]
      }
    } else {
      # A real pause or a blank row ends the run.
      open <- FALSE
    }
  }
  npvi <- pair_weighted_npvi(dur, run_id)
  t_start <- df$tmin[pronounced & is.finite(df$tmin)]
  t_end <- df$tmax[pronounced & is.finite(df$tmax)]
  wall_sec <- if (length(t_start) && length(t_end)) {
    max(t_end) - min(t_start)
  } else {
    NA_real_
  }
  rates <- 60 / dur[pronounced]
  rate_mean <- if (length(rates)) mean(rates) else NA_real_
  rate_sd <- if (length(rates) >= 2L) stats::sd(rates) else NA_real_
  # Main variability measure: CV of pronounced syllable durations (a
  # syllable-based Varco; Dellwo, 2006). Rates (60 / duration) blow up very
  # short syllables, so the rate SD/CV stay only as appendix columns.
  pdur <- dur[pronounced]
  dur_mean <- if (length(pdur)) mean(pdur) else NA_real_
  dur_sd <- if (length(pdur) >= 2L) stats::sd(pdur) else NA_real_
  n_pron <- sum(pronounced)
  tibble::tibble(
    n_text_syllables = sum(text),
    n_pronounced = n_pron,
    n_unpronounced = sum(unpronounced),
    n_dash_breaks = sum(dash),
    n_real_pauses = sum(real_pause),
    n_empty_pause_slots = sum(empty_pause_slot),
    n_gap_breaks = n_gap_breaks,
    n_zero_duration_dash = sum(dash & is.finite(dur) & dur == 0),
    n_blank_timestamp_dash = sum(dash & blank_ts),
    n_runs = npvi$n_runs,
    n_pairs = npvi$n_pairs,
    n_runs_with_pairs = npvi$n_runs_with_pairs,
    wall_sec = wall_sec,
    speaking_rate = if (is.finite(wall_sec) && wall_sec > 0) {
      n_pron * 60 / wall_sec
    } else {
      NA_real_
    },
    mean_instantaneous_rate_per_min = rate_mean,
    sd_instantaneous_rate_per_min = rate_sd,
    cv_instantaneous_rate_pct = if (is.finite(rate_sd) && is.finite(rate_mean) && rate_mean > 0) {
      100 * rate_sd / rate_mean
    } else {
      NA_real_
    },
    mean_syllable_duration_ms = 1000 * dur_mean,
    sd_syllable_duration_ms = 1000 * dur_sd,
    cv_syllable_duration_pct = if (is.finite(dur_sd) && is.finite(dur_mean) && dur_mean > 0) {
      100 * dur_sd / dur_mean
    } else {
      NA_real_
    },
    nPVI = npvi$nPVI
  )
}

sheet_recording <- function(sheet) {
  s <- trimws(enc2utf8(as.character(sheet)))
  is_redo <- grepl("redo", s, ignore.case = TRUE)
  base <- trimws(sub("[[:space:]]*redo$", "", s, ignore.case = TRUE))
  base <- sub("^\\*", "", base)
  if (!grepl("^[0-9]{1,2}$", base)) {
    stop("Speech sheet names are participant numbers: ", s, call. = FALSE)
  }
  performer <- sprintf("%02d", as.integer(base))
  recording_id <- if (is_redo) paste0(performer, "_redo") else performer
  list(performer = performer, recording_id = recording_id, is_redo = is_redo)
}

read_speech_workbook <- function(path, corpus) {
  sheets <- readxl::excel_sheets(path)
  rows <- lapply(sheets, function(sheet) {
    rec <- sheet_recording(sheet)
    df <- readxl::read_excel(path, sheet = sheet)
    need <- c("position", "tmin", "tmax")
    missing <- setdiff(need, names(df))
    if (length(missing)) {
      stop(path, " sheet ", sheet, " missing ", paste(missing, collapse = ", "), call. = FALSE)
    }
    lab <- if ("syllable" %in% names(df)) {
      as.character(df$syllable)
    } else if ("text" %in% names(df)) {
      as.character(df$text)
    } else {
      NA_character_
    }
    tibble(
      corpus = corpus,
      performer = rec$performer,
      recording_id = rec$recording_id,
      is_redo = rec$is_redo,
      position = as.numeric(df$position),
      syllable = lab,
      tmin = as.numeric(df$tmin),
      tmax = as.numeric(df$tmax)
    )
  })
  bind_rows(rows) %>%
    mutate(syllable_duration = tmax - tmin)
}

load_speech_syllables <- function(root = speech_analyses_root()) {
  bind_rows(lapply(names(SPEECH_CORPORA), function(corpus) {
    read_speech_workbook(file.path(root, "input", SPEECH_CORPORA[[corpus]]), corpus)
  }))
}

# Older scripts call this. It now applies summarise_speech_recording(), so
# every script uses the same pronounced-syllable, pause, and wall-time rules.
# n_syllables and mean_syllable_rate_per_min keep their old column names.
summarise_speech_recordings <- function(syllables) {
  syllables %>%
    dplyr::group_by(corpus, performer, recording_id, is_redo) %>%
    dplyr::group_modify(~ summarise_speech_recording(.x)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      n_syllables = n_pronounced,
      mean_syllable_rate_per_min = speaking_rate
    )
}
