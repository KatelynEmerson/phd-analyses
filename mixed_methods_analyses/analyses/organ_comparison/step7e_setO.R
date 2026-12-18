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
# Step 7e: Set O (Fantasia 31-35 standard set, Point 3) for every player at
# both organs. From the score: the pedal is a descending quaver scale each
# bar from beat 2, with an upward leap of a seventh at 32/2, 33/2 and 34/2,
# landing on 35/1 and the long 36/1. Outputs:
#   step7e_setO_pedal_joins.csv   every pedal join 31/2-36/1 (leap flagged)
#   step7e_setO_manual_joins.csv  every manual join per voice 31/1-35/1
#   step7e_setO_beats.csv         beat lengths 31/1-35/4, span_beats, ratio to the player's mean one-beat Fantasia beat
#   step7e_setO_summary.csv       one row per player x organ
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/_tempo_map_helpers.R")
source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/organ_comparison/step7e_helpers.R")
source("tools/output_paths.R")

notes <- load_notes_7e()
features <- load_features_7e()
root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", "../organ_score_expression")
notes_all <- read_csv(file.path(root, "input", "notes.csv"),
  col_select = c("performer", "organ", "piece", "take", "onset_beat", "duration_beat", "onset_sec", "duration_sec", "pitch_score"),
  show_col_types = FALSE) %>% filter(take == "take1", organ %in% c("E", "Q"), piece == "542a")
vmap <- voice_map_7e(features, "542a")
players <- notes %>% filter(movement == "542a") %>% distinct(performer, organ)
beats <- beat_lengths_7e(beat_grid_7e(notes %>% filter(movement == "542a")))
# Mean and median of one-beat spans only, for ratios and the shape summary.
# Silences and the 35/1-to-upbeat time use the local beat (one-beat spans,
# window 8 widened to 16), not this movement median. The 35/1 hold is the
# sounding length, not a local-beat ratio.
pstats <- one_beat_spans_7e(beats) %>% group_by(performer, organ) %>% summarise(mean_beat_sec = mean(beat_length_sec), median_beat_sec = median(beat_length_sec), .groups = "drop")

b <- function(bar, beat) bar_beat_to_onset_beat("542a", bar, beat)

joins <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, vmap, p, o, "542a", b(31, 1), b(36, 1)) %>% mutate(performer = p, organ = o))
pedal <- joins %>% filter(score_voice == "Pedal") %>% mutate(is_leap = interval >= 5)
hvmap <- hands_vmap_7e(vmap)
hands <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, hvmap, p, o, "542a", b(31, 1), b(36, 1)) %>% mutate(performer = p, organ = o))
manual <- hands %>% filter(score_voice == "Hands", next_onset_beat <= b(35, 1) + 1e-6)   # the hands as one stream (KE, 16 Nov)

# whole-Fantasia manual articulation per player (their "usual"), same method
usual <- map2_dfr(players$performer, players$organ, function(p, o)
  voice_joins_7e(notes, notes_all, hvmap, p, o, "542a", 0, 1e6) %>% filter(score_voice == "Hands") %>%
    summarise(usual_manual_lift_sec = median(lift_sec), usual_manual_artic_pct = median(artic_pct), n_usual = n()) %>%
    mutate(performer = p, organ = o))

beat_rows <- beats %>% filter(bar >= 31, bar <= 35) %>% left_join(pstats, by = c("performer", "organ")) %>%
  mutate(ratio_to_mean = beat_length_sec / mean_beat_sec, pos = onset_beat - b(31, 1))

shape <- one_beat_spans_7e(beat_rows) %>% filter(onset_beat <= b(35, 1) - 1 + 1e-6) %>%   # one-beat spans starting 31/1 .. 34/4 (each ends by 35/1)
  group_by(performer, organ) %>%
  summarise(n_beats_31_34 = n(),
            # Steadiness over the core 31/2-34/3 (KE, 17 Nov): 31/1 is a long entry beat for many players and
            # 34/4 carries the stop before 35.
            cv_31_34 = { core <- !(bar == 31 & abs(beat_in_bar - 1) < 1e-6) & !(bar == 34 & abs(beat_in_bar - 4) < 1e-6)
                         x <- beat_length_sec[core]; if (length(x) >= 6) 100 * sd(x) / mean(x) else NA_real_ },
            slope_ratio_per_beat = if (n() >= 6) unname(coef(lm(ratio_to_mean ~ pos))[2]) else NA_real_,
            rho_trend = if (n() >= 6) suppressWarnings(cor(pos, beat_length_sec, method = "spearman")) else NA_real_,
            mean_ratio_beat1 = mean(ratio_to_mean[abs(beat_in_bar - 1) < 1e-6]),
            mean_ratio_beat2 = mean(ratio_to_mean[abs(beat_in_bar - 2) < 1e-6]),
            mean_ratio_other = mean(ratio_to_mean[abs(beat_in_bar - 1) > 1e-6]),
            cv_31_32 = { x <- beat_length_sec[bar <= 32 & !(bar == 31 & abs(beat_in_bar - 1) < 1e-6)]; if (length(x) >= 3) 100 * sd(x) / mean(x) else NA_real_ },
            mean_ratio_bar34 = mean(ratio_to_mean[bar == 34]),
            mean_ratio_bar31_33 = mean(ratio_to_mean[bar <= 33]),
            .groups = "drop")
ratio_35_1 <- one_beat_spans_7e(beat_rows) %>% filter(abs(onset_beat - b(35, 1)) < 1e-6) %>% select(performer, organ, ratio_beat_35_1 = ratio_to_mean)

ped_sum <- pedal %>% group_by(performer, organ) %>%
  summarise(n_pedal_joins = n(), n_leaps = sum(is_leap),
            pedal_median_lift_sec = median(lift_sec), pedal_median_artic_pct = median(artic_pct),
            leap_median_lift_sec = if (any(is_leap)) median(lift_sec[is_leap]) else NA_real_,
            nonleap_median_lift_sec = median(lift_sec[!is_leap]),
            leap_median_ioi_before_sec = NA_real_, .groups = "drop")
# time at the leaps: IOI of the pedal note BEFORE each leap vs the other pedal IOIs
ped_ioi <- pedal %>% group_by(performer, organ) %>%
  summarise(leap_median_ioi_sec = if (any(is_leap)) median(ioi_sec[is_leap]) else NA_real_,
            nonleap_median_ioi_sec = median(ioi_sec[!is_leap]), .groups = "drop")
man_sum <- manual %>% group_by(performer, organ) %>%
  summarise(n_manual_joins = n(), manual_median_lift_sec = median(lift_sec), manual_median_artic_pct = median(artic_pct),
            manual_34_median_artic_pct = median(artic_pct[onset_beat >= b(34, 1) - 1e-6]), .groups = "drop")

bar_lines <- expand_grid(players, bar = 32:37) %>%
  mutate(det = pmap(list(performer, organ, bar), function(p, o, br) local_beat_detail_7e(beats, p, o, b(br, 1))),
         local_beat_sec = map_dbl(det, "local_beat_sec"),
         local_beat_n_spans = map_int(det, "local_beat_n_spans"),
         local_beat_window = map_int(det, "local_beat_window"),
         silence_before = pmap_dbl(list(performer, organ, bar, local_beat_sec), function(p, o, br, lb)
           silence_before_beyond_written_7e(notes, notes_all, p, o, "542a", br, 1, lb))) %>%
  select(performer, organ, bar, silence_before, local_beat_n_spans, local_beat_window) %>%
  pivot_wider(names_from = bar, values_from = c(silence_before, local_beat_n_spans, local_beat_window), names_glue = "{.value}_{bar}")
after35 <- players %>%
  mutate(det = map2(performer, organ, ~ local_beat_detail_7e(beats, .x, .y, b(35, 1))),
         local_beat_35 = map_dbl(det, "local_beat_sec"),
         local_beat_35_n_spans = map_int(det, "local_beat_n_spans"),
         local_beat_35_window = map_int(det, "local_beat_window"),
         silence_after_35_1 = pmap_dbl(list(performer, organ, local_beat_35), function(p, o, lb)
           silence_after_beyond_written_7e(notes, notes_all, p, o, "542a", 35, 1, lb)),
         hold_35_1 = map2_dbl(performer, organ, ~ hold_of_7e_checked(notes, .x, .y, "542a", 35, 1)$hold_sec),
         hold_35_1_status = map2_chr(performer, organ, ~ hold_of_7e_checked(notes, .x, .y, "542a", 35, 1)$status)) %>%
  select(-det) %>%
  mutate(
         time_35_to_upbeat_ratio = pmap_dbl(list(performer, organ, local_beat_35), function(p, o, lb) {
           a <- onset_at_7e(notes, p, o, "542a", b(35, 1)); u <- onset_at_7e(notes, p, o, "542a", b(35, 2.5))
           if (is.na(a) || is.na(u) || is.na(lb)) NA_real_ else (u - a) / (1.5 * lb) })) %>%
  select(performer, organ, silence_after_35_1, hold_35_1, hold_35_1_status, local_beat_35, local_beat_35_n_spans, local_beat_35_window, time_35_to_upbeat_ratio)

summary <- players %>% left_join(pstats, by = c("performer", "organ")) %>%
  left_join(shape, by = c("performer", "organ")) %>% left_join(ratio_35_1, by = c("performer", "organ")) %>%
  left_join(ped_sum %>% select(-leap_median_ioi_before_sec), by = c("performer", "organ")) %>%
  left_join(ped_ioi, by = c("performer", "organ")) %>%
  left_join(man_sum, by = c("performer", "organ")) %>% left_join(usual, by = c("performer", "organ")) %>%
  left_join(bar_lines, by = c("performer", "organ")) %>% left_join(after35, by = c("performer", "organ"))

write_csv(pedal, output_path("organ_comparison", "summaries", "step7e_setO_pedal_joins.csv"))
write_csv(manual, output_path("organ_comparison", "summaries", "step7e_setO_manual_joins.csv"))
write_csv(beat_rows, output_path("organ_comparison", "summaries", "step7e_setO_beats.csv"))
write_csv(summary, output_path("organ_comparison", "summaries", "step7e_setO_summary.csv"))

cat("Coverage and group medians by organ:\n")
print(summary %>% group_by(organ) %>% summarise(
  players = n(), n_pedal_ok = sum(n_pedal_joins >= 10, na.rm = TRUE), n_leaps_ok = sum(n_leaps >= 2, na.rm = TRUE),
  pedal_lift_ms = 1000 * median(pedal_median_lift_sec, na.rm = TRUE), leap_lift_ms = 1000 * median(leap_median_lift_sec, na.rm = TRUE),
  nonleap_lift_ms = 1000 * median(nonleap_median_lift_sec, na.rm = TRUE), manual_artic = median(manual_median_artic_pct, na.rm = TRUE),
  cv_31_34 = median(cv_31_34, na.rm = TRUE), slope = median(slope_ratio_per_beat, na.rm = TRUE),
  sil_32 = median(silence_before_32, na.rm = TRUE), sil_35 = median(silence_before_35, na.rm = TRUE),
  sil_36 = median(silence_before_36, na.rm = TRUE), sil_37 = median(silence_before_37, na.rm = TRUE),
  n_sil36 = sum(!is.na(silence_before_36)), hold35 = median(hold_35_1, na.rm = TRUE)), width = 200)
