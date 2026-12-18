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
# Step 7e (17 Nov, KE): 'what they did' profiles for the claims KE marked vague, to read their words through their
# playing. For each player and passage, at both organs: each beat's length / the player's basic beat (with the
# group median at that beat), the median join (lift) by bar in the hands and the pedal against the player's usual,
# the silence before each downbeat (with the group median), and the median onset spread by bar against usual.
# Descriptive: nothing here is a test.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
allnotes <- load_notes_7e()
na_all <- read_csv(file.path(root, "input", "notes.csv"), col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q")) %>% mutate(movement = recode(piece, "MendelssohnI" = "MI", "MendelssohnIV" = "MIV"))
fe <- load_features_7e() %>% group_by(performer, organ, movement, onset_beat) %>% summarise(on = first(onset_asynchrony_spread_sec), off = first(offset_asynchrony_spread_sec), .groups = "drop")
JF <- list(`542a` = "step7e_fantasia_joins_by_voice.csv", `542b` = "step7e_fugue_joins_by_voice.csv", MI = "step7e_MI_joins_by_voice.csv")
JV <- map(JF, rd)
BL <- map(set_names(names(JF)), ~ beat_lengths_7e(beat_grid_7e(allnotes %>% filter(movement == .x))))
basic <- map(BL, ~ .x %>% group_by(performer, organ) %>% summarise(mb = median(beat_length_sec), .groups = "drop"))
P <- tribble(~claim, ~player, ~mv, ~b1, ~b2,
  "11-01", "11", "542a", 8, 17, "11-01", "11", "542a", 23, 26, "11-01", "11", "542a", 34, 45,
  "19-03", "19", "542a", 30, 36, "06-08", "06", "MI", 118, 122, "25-01", "25", "542a", 8, 18,
  "01-08", "01", "MI", 118, 122, "11-04", "11", "MI", 31, 35, "11-04", "11", "MI", 110, 114,
  "22-03", "22", "542b", 38, 42, "21-03", "21", "542a", 30, 36, "17-05", "17", "MI", 118, 122,
  "25-04", "25", "542a", 20, 24, "23-06", "23", "MI", 118, 122, "02-03", "02", "542a", 30, 37,
  "09-02", "09", "MI", 31, 35, "02-01", "02", "542a", 8, 26, "21-01", "21", "542a", 13, 16,
  "21-01", "21", "542a", 43, 45, "26-10", "26", "MI", 116, 122, "02-07", "02", "542b", 38, 43)
prof <- pmap_dfr(P, function(claim, player, mv, b1, b2) {
  bl <- BL[[mv]] %>% left_join(basic[[mv]], by = c("performer", "organ")) %>% mutate(r = beat_length_sec / mb) %>% filter(bar >= b1, bar <= b2)
  grp <- bl %>% group_by(organ, bar, beat_in_bar) %>% summarise(grp_r = median(r), .groups = "drop")
  map_dfr(c("E", "Q"), function(o) {
    b <- bl %>% filter(performer == player, organ == o) %>% left_join(grp %>% filter(organ == o) %>% select(-organ), by = c("bar", "beat_in_bar")) %>%
      transmute(bar, beat = beat_in_bar, what = "beat", value = r, group = grp_r)
    j <- JV[[mv]] %>% filter(performer == player, organ == o)
    uh <- median(j$lift_sec[j$score_voice != "Pedal"]); up <- median(j$lift_sec[j$score_voice == "Pedal"])
    j <- j %>% mutate(bar = onset_beat_to_bar_beat(mv, next_onset_beat)$bar) %>% filter(bar >= b1, bar <= b2)
    jl <- bind_rows(j %>% filter(score_voice != "Pedal") %>% group_by(bar) %>% summarise(value = median(lift_sec), n = n(), .groups = "drop") %>% mutate(what = "hands_lift", group = uh),
                    j %>% filter(score_voice == "Pedal") %>% group_by(bar) %>% summarise(value = median(lift_sec), n = n(), .groups = "drop") %>% mutate(what = "pedal_lift", group = up))
    n1 <- allnotes %>% filter(performer == player, organ == o, movement == mv); a1 <- na_all %>% filter(performer == player, organ == o, movement == mv)
    s <- tibble(bar = b1:b2) %>% mutate(
      det = map(bar, ~ local_beat_detail_7e(BL[[mv]], player, o, bar_beat_to_onset_beat(mv, .x, 1))),
      local_beat_n_spans = map_int(det, "local_beat_n_spans"),
      local_beat_window = map_int(det, "local_beat_window"),
      value = map2_dbl(bar, det, ~ silence_before_beyond_written_7e(n1, a1, player, o, mv, .x, 1, .y$local_beat_sec)),
      what = "silence_before_downbeat") %>% select(-det)
    f <- fe %>% filter(performer == player, organ == o, movement == mv); us <- median(f$on, na.rm = TRUE)
    sp <- f %>% mutate(bar = onset_beat_to_bar_beat(mv, onset_beat)$bar) %>% filter(bar >= b1, bar <= b2) %>% group_by(bar) %>% summarise(value = median(on, na.rm = TRUE), .groups = "drop") %>% mutate(what = "onset_spread", group = us)
    bind_rows(b, jl, s, sp) %>% mutate(claim = claim, player = player, movement = mv, organ = o)
  })
})
write_csv(prof, output_path("organ_comparison", "summaries", "step7e_vague_profiles.csv"))
cat("rows", nrow(prof), "\n")
