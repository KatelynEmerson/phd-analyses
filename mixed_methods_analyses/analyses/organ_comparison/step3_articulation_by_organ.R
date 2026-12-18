# Step 3 (Chapter 6 outline v3, section 6): articulation, Emmanuel (E) vs Queens' (Q).
#
# Written 14 Nov 2026. Run from the mixed_methods_analyses project root:
#   Rscript analyses/organ_comparison/step3_articulation_by_organ.R
#
# Decisions (KE, 14 Nov 2026; outline v3 step 3):
#   3a  Ch3 note-level measure: gap_pct_of_ioi from the score-feature parquet,
#       = 100 x (offset - next onset in the same MIDI track group) / IOI.
#       Positive = overlap (legato or over-legato), 0 = join, negative = gap
#       (detached). Only notes abutted in the score (|score_gap_beat| <= 1e-6),
#       and |gap| <= 80 (Ch3 cut).
#   3b  Only notes kept at BOTH organs for that player (same movement, score
#       onset and pitch), so Emmanuel's capture gaps can't make a difference.
#   3c  MAIN: pedal included. CHECK: pedal left out (score_voice == "Pedal").
#       At E, pedal exists only through the Great-to-Pedal coupler, so matched
#       pedal notes are those coupled at E; and E puts manual and coupled
#       pedal notes in one MIDI track, so "next onset" can be a pedal note at
#       E but not at Q (separate pedal and manual tracks).
#   3d  MAIN: median per performance (the typical note: the player's everyday
#       touch). ALSO REPORTED: mean (every note, so pulled by a few large
#       lifts, e.g. at phrase ends).
#
# Hardware note (KE, 15 Dec 2026). The MIDI release is the moment the contact
# stops firing. That is concurrent with the pallet closing and the pipe
# stopping. The room continues after that, and is in the audio. The timing
# difference is minimal. The step 3 analyses were not re-run. Coupled manuals
# at Emmanuel spoke at different key depths (very variable): a limitation.
#
# Previous wording (KE, 14 Nov 2026), kept so it can be restored:
# at Q, MIDI is the electrical signal that drives the electro-pneumatic
# action, so it starts and stops with the signal to the pipes. At E, a
# contact under each Great key's tracker square closes BELOW the pallet's
# opening point, so the MIDI note starts after the pipe speaks and ends
# before it stops: E notes are shorter in MIDI than in sound, which makes
# E look MORE detached. A Q-more-detached result is therefore, if anything,
# understated. Neither organ's release delay was measured.
#
# Outputs (output/organ_comparison/):
#   summaries/step3_articulation_per_performance.csv   n, median, mean, per version
#   summaries/step3_articulation_paired.csv             Q - E per player x movement x version
#   summaries/step3_articulation_by_movement.csv        counts and spread per movement x version
#   figures/organ_differences/step3_articulation_median_MAIN_with_pedal.png (.pdf)
#   figures/organ_differences/step3_articulation_median_CHECK_no_pedal.png (.pdf)

suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
})
source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/pins.R")
source("tools/output_paths.R")

MOVEMENT_LEVELS <- c("542a", "542b", "MI", "MIV")
GAP_CUT <- 80
key_cols <- c("performer", "movement", "onset_beat", "pitch_score")

pq <- file.path(score_expression_root(), "input", "df_interpretation_note_features.parquet")
d <- open_dataset(pq) %>%
  select(performer, movement, organ, take_number, onset_beat, pitch_score,
         is_matched, score_gap_beat, gap_pct_of_ioi, score_voice) %>%
  filter(take_number == 1, organ %in% c("E", "Q")) %>%
  collect() %>%
  filter(coalesce(is_matched, FALSE),
         abs(score_gap_beat) <= 1e-6, is.finite(gap_pct_of_ioi),
         abs(gap_pct_of_ioi) <= GAP_CUT) %>%
  mutate(movement = factor(movement, levels = MOVEMENT_LEVELS),
         is_pedal_voice = coalesce(score_voice == "Pedal", FALSE))

matched_notes <- function(df) {
  both <- df %>%
    distinct(across(all_of(key_cols)), organ) %>%
    count(across(all_of(key_cols)), name = "n_organs") %>%
    filter(n_organs == 2) %>%
    select(-n_organs)
  semi_join(df, both, by = key_cols)
}

versions <- list(
  "MAIN: pedal included" = matched_notes(d),
  "CHECK: pedal left out" = matched_notes(filter(d, !is_pedal_voice))
)

per_perf <- imap_dfr(versions, function(df, v) {
  df %>%
    group_by(movement, performer, organ) %>%
    summarise(n_notes = n(),
              n_pedal_notes = sum(is_pedal_voice),
              median_gap = median(gap_pct_of_ioi),
              mean_gap = mean(gap_pct_of_ioi),
              .groups = "drop") %>%
    mutate(version = v, .before = 1)
})

paired <- per_perf %>%
  select(version, movement, performer, organ, n_notes, median_gap, mean_gap) %>%
  pivot_wider(names_from = organ, values_from = c(n_notes, median_gap, mean_gap)) %>%
  filter(!is.na(median_gap_E), !is.na(median_gap_Q)) %>%
  mutate(
    diff_median = median_gap_Q - median_gap_E,
    diff_mean = mean_gap_Q - mean_gap_E,
    direction_median = if_else(diff_median > 0, "More legato at Queens'", "More detached at Queens'"),
    same_direction_mean_median = sign(diff_mean) == sign(diff_median)
  )

by_movement <- paired %>%
  group_by(version, movement) %>%
  summarise(
    players = n(),
    median_notes_per_performance = median(n_notes_E),
    more_legato_at_Q_median = sum(diff_median > 0),
    more_detached_at_Q_median = sum(diff_median < 0),
    median_of_diff_median = median(diff_median),
    q1_diff_median = unname(quantile(diff_median, .25)),
    q3_diff_median = unname(quantile(diff_median, .75)),
    more_legato_at_Q_mean = sum(diff_mean > 0),
    median_of_diff_mean = median(diff_mean),
    mean_minus_median_diff = median(diff_mean - diff_median),
    same_direction_mean_median = sum(same_direction_mean_median),
    .groups = "drop"
  )

write_piece_csv(per_perf, output_path("organ_comparison", "summaries", "step3_articulation_per_performance.csv"))
write_piece_csv(paired, output_path("organ_comparison", "summaries", "step3_articulation_paired.csv"))
write_piece_csv(by_movement, output_path("organ_comparison", "summaries", "step3_articulation_by_movement.csv"))

plot_version <- function(v, file_stub) {
  pl <- paired %>%
    filter(version == v) %>%
    group_by(movement) %>%
    mutate(strip = sprintf("%s: more legato at Queens' %d of %d",
                           piece_display_label(as.character(movement)),
                           sum(diff_median > 0), n())) %>%
    ungroup() %>%
    mutate(strip = factor(strip, levels = unique(strip[order(movement)]))) %>%
    pivot_longer(c(median_gap_E, median_gap_Q), names_to = "organ", values_to = "median_gap") %>%
    mutate(organ = factor(recode(organ, median_gap_E = "Emmanuel", median_gap_Q = "Queens'"),
                          levels = c("Emmanuel", "Queens'")),
           direction_median = factor(direction_median,
                                     levels = c("More detached at Queens'", "More legato at Queens'")))
  p <- ggplot(pl, aes(organ, median_gap, group = performer, colour = direction_median)) +
    geom_hline(yintercept = 0, colour = "grey40", linetype = "dashed", linewidth = 0.4) +
    geom_line(linewidth = 0.6, alpha = 0.85) +
    geom_point(size = 1.8) +
    facet_wrap(~ strip, nrow = 1) +
    scale_colour_manual(values = c("More detached at Queens'" = "grey65",
                                   "More legato at Queens'" = "#D4A000"), name = NULL) +
    labs(
      title = sprintf("Articulation at each organ, per player (%s)", v),
      subtitle = paste0("Median overlap per performance, notes kept at both organs (take 1). ",
                        "Above 0 = notes overlap (legato); below 0 = gaps (detached).\n",
                        "Gold = more legato at Queens'. Same y scale in every panel."),
      x = NULL, y = "Median overlap (% of IOI)"
    ) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          legend.position = "bottom", plot.title.position = "plot",
          strip.text = element_text(size = 9))
  f <- output_path("organ_comparison", "figures", "organ_differences", paste0(file_stub, ".png"))
  save_figure(f, p, width = 11, height = 5, dpi = 300, bg = "white")
  save_figure(sub("\\.png$", ".pdf", f), p, width = 11, height = 5)
}
plot_version("MAIN: pedal included", "step3_articulation_median_MAIN_with_pedal")
plot_version("CHECK: pedal left out", "step3_articulation_median_CHECK_no_pedal")

options(width = 200)
print(by_movement, width = Inf)
