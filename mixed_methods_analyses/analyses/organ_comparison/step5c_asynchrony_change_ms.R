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
# Step 5c. Like-for-like asynchrony change in milliseconds (section 6.4).
#
# A chord is a score onset or offset with at least two captured notes.
# Like-for-like keeps chords where both organs captured the same score
# pitches. A player needs at least 20 such chords. The change is the
# Queen's median spread minus the Emmanuel median, in milliseconds and as
# a percent of the crotchet. Spread in milliseconds is the captured time
# span: within a performance the beat length is constant, so percent of
# the crotchet times that beat length is the span itself.
#
# Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step5c_asynchrony_change_ms.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readr)
})

source("tools/output_paths.R")

se_root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", unset = "")
if (!nzchar(se_root)) se_root <- "../organ_score_expression"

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
      ms = (max(.data[[tcol]]) - min(.data[[tcol]])) * 1000,
      val = (max(.data[[tcol]]) - min(.data[[tcol]])) /
        first(performance_sec_per_beat) * 100,
      pitches = list(sort(pitch_score)),
      .groups = "drop"
    ) %>%
    filter(n >= 2)
}

player_change <- function(events) {
  rows <- list()
  keys <- unique(events[c("movement", "performer")])
  for (i in seq_len(nrow(keys))) {
    mv <- keys$movement[[i]]
    p <- keys$performer[[i]]
    g <- events[events$movement == mv & events$performer == p, , drop = FALSE]
    e <- g[g$organ == "E", , drop = FALSE]
    q <- g[g$organ == "Q", , drop = FALSE]
    if (!nrow(e) || !nrow(q)) next
    hit <- match(e$ev, q$ev)
    ok <- !is.na(hit)
    if (!any(ok)) next
    keep <- mapply(same_pitches, e$pitches[ok], q$pitches[hit[ok]])
    if (sum(keep) < 20) next
    ee <- e[ok, , drop = FALSE][keep, , drop = FALSE]
    qq <- q[hit[ok], , drop = FALSE][keep, , drop = FALSE]
    rows[[length(rows) + 1]] <- data.frame(
      mv = mv,
      performer = p,
      n_chords = sum(keep),
      E = median(ee$ms),
      Q = median(qq$ms),
      Epct = median(ee$val),
      Qpct = median(qq$val),
      stringsAsFactors = FALSE
    )
  }
  out <- bind_rows(rows)
  out$ch <- out$Q - out$E
  out$chpct <- out$Qpct - out$Epct
  out
}

summarise_change <- function(players) {
  players %>%
    group_by(mv) %>%
    summarise(
      players = n(),
      chords = median(n_chords),
      E_ms = median(E),
      Q_ms = median(Q),
      change_ms = median(ch),
      more_sync_Q = sum(ch < 0),
      less_sync_Q = sum(ch > 0),
      change_pct = median(chpct),
      more_sync_Q_pct = sum(chpct < 0),
      .groups = "drop"
    ) %>%
    arrange(mv)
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

onset <- player_change(chord_events(
  notes[!is.na(notes$onset_sec), , drop = FALSE], "onset_beat", "onset_sec"
))
offset <- player_change(chord_events(
  notes[notes$release_observed %in% TRUE & !is.na(notes$offset_sec), , drop = FALSE],
  "offset_beat", "offset_sec"
))

write_csv(
  summarise_change(onset),
  output_path("organ_comparison", "summaries", "step5c_onset_asynchrony_change_ms.csv")
)
write_csv(
  summarise_change(offset),
  output_path("organ_comparison", "summaries", "step5c_offset_asynchrony_change_ms.csv")
)
message("Onset players ", nrow(onset), "; offset players ", nrow(offset))
