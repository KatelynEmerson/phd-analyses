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
# Step 5b. Like-for-like onset and offset asynchrony self-similarity.
#
# Table D10 asynchrony columns and Figure 6.7. Take 1, both organs.
# A chord is a score onset (onset) or score offset (offset) with at least
# two captured notes. The value is the spread of performed times, as a
# percent of that performance's crotchet. Like-for-like keeps a chord only
# when the two performances captured the same score pitches.
# Self is the Pearson correlation of a player's Emmanuel and Queens' chords.
# Others is the mean correlation with each other player at the same organ,
# then the mean of the Emmanuel and Queens' means. A correlation is missing
# when fewer than 20 chords remain or either profile does not vary.
#
# Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step5b_asynchrony_self_similarity.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readr)
})

source("tools/output_paths.R")

se_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", unset = "")
if (!nzchar(se_root)) se_root <- "../organ_score_expression"

pearson_r <- function(a, b) {
  if (length(a) < 20) return(NA_real_)
  if (isTRUE(all(a == a[[1]])) || isTRUE(all(b == b[[1]]))) return(NA_real_)
  suppressWarnings(cor(a, b))
}

same_pitches <- function(a, b) {
  length(a) == length(b) && !anyNA(a) && !anyNA(b) && all(a == b)
}

chord_events <- function(df, key, tcol) {
  df <- df[!is.na(df[[key]]) & !is.na(df[[tcol]]), , drop = FALSE]
  df$ev <- df[[key]]
  df %>%
    group_by(movement, performer, organ, ev) %>%
    summarise(
      n = n(),
      val = (max(.data[[tcol]]) - min(.data[[tcol]])) /
        first(performance_sec_per_beat) * 100,
      pitches = list(sort(pitch_score)),
      .groups = "drop"
    ) %>%
    filter(n >= 2) %>%
    select(movement, performer, organ, ev, pitches, val)
}

pair_profiles <- function(a, b) {
  hit <- match(a$ev, b$ev)
  ok <- !is.na(hit)
  if (!any(ok)) return(list(r = NA_real_, n = 0L))
  va <- a$val[ok]
  vb <- b$val[hit[ok]]
  pa <- a$pitches[ok]
  pb <- b$pitches[hit[ok]]
  keep <- mapply(same_pitches, pa, pb)
  va <- va[keep]
  vb <- vb[keep]
  list(r = pearson_r(va, vb), n = length(va))
}

self_similarity <- function(events) {
  rows <- list()
  for (mv in sort(unique(events$movement))) {
    g <- events[events$movement == mv, , drop = FALSE]
    perf <- split(g, paste(g$performer, g$organ, sep = "\r"))
    perf <- lapply(perf, function(x) x[order(x$ev), , drop = FALSE])
    players <- sort(unique(g$performer))
    for (p in players) {
      key_e <- paste(p, "E", sep = "\r")
      key_q <- paste(p, "Q", sep = "\r")
      if (is.null(perf[[key_e]]) || is.null(perf[[key_q]])) next
      self <- pair_profiles(perf[[key_e]], perf[[key_q]])
      organ_means <- c(
        mean(vapply(players[players != p], function(q) {
          key <- paste(q, "E", sep = "\r")
          if (is.null(perf[[key]])) return(NA_real_)
          pair_profiles(perf[[key_e]], perf[[key]])$r
        }, numeric(1)), na.rm = TRUE),
        mean(vapply(players[players != p], function(q) {
          key <- paste(q, "Q", sep = "\r")
          if (is.null(perf[[key]])) return(NA_real_)
          pair_profiles(perf[[key_q]], perf[[key]])$r
        }, numeric(1)), na.rm = TRUE)
      )
      same_r <- mean(organ_means, na.rm = TRUE)
      rows[[length(rows) + 1]] <- data.frame(
        movement = mv,
        performer = p,
        self_r = self$r,
        n_self = self$n,
        same_r = same_r,
        above = !is.na(self$r) && !is.na(same_r) && self$r > same_r,
        stringsAsFactors = FALSE
      )
    }
  }
  bind_rows(rows)
}

notes <- read_parquet(
  file.path(se_root, "input", "df_interpretation_note_features.parquet"),
  col_select = c(
    "performer", "movement", "organ", "take_number", "is_matched",
    "release_observed", "pitch_score", "onset_beat", "offset_beat",
    "onset_sec", "offset_sec", "performance_sec_per_beat"
  )
)
notes <- notes[notes$take_number == 1 & notes$is_matched %in% TRUE, , drop = FALSE]
notes$performer <- as.character(notes$performer)

onset <- chord_events(
  notes[!is.na(notes$onset_sec) & !is.na(notes$onset_beat), , drop = FALSE],
  "onset_beat",
  "onset_sec"
)
offset <- chord_events(
  notes[
    notes$release_observed %in% TRUE &
      !is.na(notes$offset_sec) & !is.na(notes$offset_beat),
    ,
    drop = FALSE
  ],
  "offset_beat",
  "offset_sec"
)

onset_out <- self_similarity(onset)
offset_out <- self_similarity(offset)
write_csv(
  onset_out,
  output_path("organ_comparison", "summaries", "step5b_selfsim_onset_like.csv")
)
write_csv(
  offset_out,
  output_path("organ_comparison", "summaries", "step5b_selfsim_offset_like.csv")
)
message(
  "Onset rows ", nrow(onset_out),
  "; offset rows ", nrow(offset_out)
)
