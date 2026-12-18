# Phrase L1 extrema vs Bisesi CS: overlap + v1 adj-R² if extrema are replaced.
# Same v1 sample filters. Phrase start and position stay in both models.

suppressPackageStartupMessages({
  library(tidyverse)
  library(broom)
})

source("setup/_interpretation_note_features.R")
source("tools/output_paths.R")
source("analyses/_score_feature_v1_helpers.R")

GAP_CUT <- 80
IOI_CUT <- 0.8

FEATURE_COLS <- c(
  "movement", "organ", "performance", "onset_beat", "pitch_score",
  "duration_beat", "score_gap_beat", "gap_pct_of_ioi", "log_note_relative_tempo",
  "n_distinct_pitches_at_onset", "onset_is_on_beat", "onset_metrical_beat",
  "iso_run_role", "iso_run_n_run_notes", "iso_run_terminator_duration_beat", "score_voice", "score_voice_interval_to_next_semitones",
  "score_voice_interval_to_next_signed_semitones",
  "score_voice_interval_from_prev_semitones",
  "score_voice_melodic_accent_cs",
  "phrase_l1_position", "phrase_l1_is_start", "phrase_l1b_is_start",
  "phrase_l1_is_primary_peak", "phrase_l1_is_primary_valley",
  "phrase_l1_is_secondary_peak", "phrase_l1_is_secondary_valley",
  "in_diminished_chord", "cadence_type"
)

phrase_role <- function(df) {
  df %>%
    mutate(
      phrase_role = case_when(
        phrase_l1_is_primary_peak == 1L ~ "Primary peak",
        phrase_l1_is_secondary_peak == 1L ~ "Secondary peak",
        phrase_l1_is_primary_valley == 1L ~ "Primary valley",
        phrase_l1_is_secondary_valley == 1L ~ "Secondary valley",
        TRUE ~ "Not an extremum"
      ),
      phrase_role = factor(
        phrase_role,
        levels = c(
          "Primary peak", "Secondary peak", "Not an extremum",
          "Secondary valley", "Primary valley"
        )
      )
    )
}

v1_sample <- function(recoded, dv, cut, abutted = FALSE) {
  d <- recoded
  if (abutted) {
    d <- d %>% filter_interpretation_abutted_articulation()
  }
  d %>%
    filter(is.finite(.data[[dv]])) %>%
    filter(if_all(all_of(PRED_KEEP_NOTE), ~ !is.na(.x))) %>%
    filter_labelled_voice() %>%
    filter_iso_run_single_role() %>%
    filter(abs(.data[[dv]]) <= cut) %>%
    mutate(
      bisesi_cs = score_voice_melodic_accent_cs,
      bisesi_missing = as.integer(is.na(bisesi_cs)),
      bisesi_filled = dplyr::if_else(is.na(bisesi_cs), 0, bisesi_cs)
    ) %>%
    phrase_role()
}

rhs_shared <- paste(
  "is_on_beat * metrical_beat_f + iso_run_f +",
  "phrase_l1_position_z + phrase_l1_is_start + note_after_rest + leap_missing +",
  "voice_f + ascending_next_z + descending_next_z + is_in_chord + in_diminished_chord + is_cadence +",
  "log_duration_z"
)
rhs_phrase <- paste(
  rhs_shared,
  "+ phrase_l1_is_primary_peak + phrase_l1_is_primary_valley +",
  "phrase_l1_is_secondary_peak + phrase_l1_is_secondary_valley"
)
rhs_bisesi <- paste(rhs_shared, "+ bisesi_z + bisesi_missing")

fit_slice <- function(d, dv, include_movement, rhs) {
  mf <- d %>%
    mutate(
      y_z = scale_vec(.data[[dv]]),
      log_duration_z = scale_vec(log_duration_beat),
      ascending_next_z = ascending_next / stats::sd(leap_semitones),
      descending_next_z = descending_next / stats::sd(leap_semitones),
      phrase_l1_position_z = scale_vec(phrase_l1_position),
      bisesi_z = scale_vec(bisesi_filled)
    )
  mf$iso_run_f <- relevel(droplevels(mf$iso_run_f), ref = "interior")
  mf$voice_f <- droplevels(mf$voice_f)
  mf$organ <- droplevels(mf$organ)
  mf$metrical_beat_f <- droplevels(mf$metrical_beat_f)
  extra <- ""
  if (include_movement) {
    mf$movement <- droplevels(mf$movement)
    extra <- "+ movement"
  }
  drop <- one_level_factors(mf, c("voice_f", "iso_run_f", "organ", "metrical_beat_f", "movement"))
  form <- as.formula(paste("y_z ~", rhs, extra))
  # Drop unused factor terms if needed by rebuilding after lm fails — skip; droplevels enough
  lm(form, data = mf)
}

adj_r2 <- function(fit) unname(summary(fit)$adj.r.squared)

message("Reading features for phrase vs Bisesi…")
raw <- read_interpretation_note_features(columns = FEATURE_COLS) %>%
  filter(movement %in% PIECES)
recoded <- recode_v1_predictors(raw)

art <- v1_sample(recoded, "gap_pct_of_ioi", GAP_CUT, abutted = TRUE)
ioi <- v1_sample(recoded, "log_note_relative_tempo", IOI_CUT, abutted = FALSE)

# Overlap on the articulation v1 sample (same notes as the frozen articulation fits)
overlap <- art %>%
  group_by(movement, phrase_role) %>%
  summarise(
    n = n(),
    pct_of_piece = 100 * n() / nrow(art),
    pct_bisesi_na = 100 * mean(bisesi_missing == 1),
    median_cs = median(bisesi_cs, na.rm = TRUE),
    mean_cs = mean(bisesi_cs, na.rm = TRUE),
    pct_cs_positive = 100 * mean(bisesi_cs > 0, na.rm = TRUE),
    pct_cs_negative = 100 * mean(bisesi_cs < 0, na.rm = TRUE),
    .groups = "drop"
  )

overlap_by_piece_role <- art %>%
  group_by(movement, phrase_role) %>%
  summarise(
    n = n(),
    median_cs = median(bisesi_cs, na.rm = TRUE),
    pct_cs_positive = 100 * mean(bisesi_cs > 0, na.rm = TRUE),
    pct_cs_negative = 100 * mean(bisesi_cs < 0, na.rm = TRUE),
    .groups = "drop"
  )

# Among strong Bisesi peaks (CS above piece 90th percentile of positive CS), share that are phrase peaks
strong <- art %>%
  filter(is.finite(bisesi_cs)) %>%
  group_by(movement) %>%
  mutate(p90 = quantile(bisesi_cs, 0.9, na.rm = TRUE)) %>%
  ungroup() %>%
  filter(bisesi_cs >= p90) %>%
  summarise(
    n_strong_bisesi = n(),
    pct_primary_peak = 100 * mean(phrase_l1_is_primary_peak == 1),
    pct_any_peak = 100 * mean(phrase_l1_is_primary_peak == 1 | phrase_l1_is_secondary_peak == 1),
    pct_any_valley = 100 * mean(phrase_l1_is_primary_valley == 1 | phrase_l1_is_secondary_valley == 1),
    pct_neither = 100 * mean(
      phrase_l1_is_primary_peak == 0 & phrase_l1_is_secondary_peak == 0 &
        phrase_l1_is_primary_valley == 0 & phrase_l1_is_secondary_valley == 0
    )
  )

write_csv(overlap_by_piece_role, output_summary("analyses", "phrase_vs_bisesi_cs_by_role.csv"))
write_csv(strong, output_summary("analyses", "phrase_vs_bisesi_strong_peak_overlap.csv"))

p_box <- ggplot(
  art %>% filter(is.finite(bisesi_cs)),
  aes(phrase_role, bisesi_cs, fill = phrase_role)
) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_boxplot(outlier.size = 0.3, outlier.alpha = 0.15, width = 0.65) +
  facet_wrap(~movement, nrow = 2) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Primary peak" = "#C65314",
      "Secondary peak" = "#E08A4C",
      "Not an extremum" = "grey80",
      "Secondary valley" = "#7AA2D4",
      "Primary valley" = "#1E5AA8"
    ),
    guide = "none"
  ) +
  labs(
    title = "Bisesi CS by phrase L1 extremum (articulation v1 sample)",
    subtitle = "Positive CS = local peak (high vs recent mean × incoming leap). Negative = local valley.",
    x = NULL,
    y = "Bisesi CS (I1 × |I2| / 2.5)"
  ) +
  theme_bw(base_size = 10)
ggsave(
  output_fig("analyses", "phrase_vs_bisesi_cs_by_role.png"),
  p_box,
  width = 11,
  height = 8,
  dpi = 140
)

# R² comparison
r2_one <- function(d, dv, slice, include_movement) {
  fp <- fit_slice(d, dv, include_movement, rhs_phrase)
  fb <- fit_slice(d, dv, include_movement, rhs_bisesi)
  tibble(
    family = if_else(identical(dv, "gap_pct_of_ioi"), "articulation", "ioi"),
    slice = slice,
    n = nrow(d),
    adj_r2_phrase_extrema = adj_r2(fp),
    adj_r2_bisesi = adj_r2(fb),
    delta_bisesi_minus_phrase = adj_r2(fb) - adj_r2(fp),
    bisesi_beta = unname(coef(fb)["bisesi_z"]),
    bisesi_missing_beta = unname(coef(fb)["bisesi_missing"])
  )
}

slices_for <- function(d, dv) {
  bind_rows(
    r2_one(d, dv, "pooled_notes", TRUE),
    map_dfr(PIECES, function(pc) {
      r2_one(filter(d, movement == pc), dv, pc, FALSE)
    })
  )
}

r2_tab <- bind_rows(
  slices_for(ioi, "log_note_relative_tempo"),
  slices_for(art, "gap_pct_of_ioi")
)
write_csv(r2_tab, output_model("analyses", "phrase_vs_bisesi_adj_r2.csv"))

p_r2 <- r2_tab %>%
  pivot_longer(
    c(adj_r2_phrase_extrema, adj_r2_bisesi),
    names_to = "spec",
    values_to = "adj_r2"
  ) %>%
  mutate(
    family = factor(family, levels = c("ioi", "articulation")),
    spec = recode(
      spec,
      adj_r2_phrase_extrema = "Phrase extrema (v1)",
      adj_r2_bisesi = "Bisesi CS + missing"
    ),
    slice = factor(slice, levels = c("pooled_notes", PIECES))
  ) %>%
  ggplot(aes(slice, adj_r2, fill = spec)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  facet_wrap(~family, ncol = 1) +
  scale_fill_manual(values = c("Phrase extrema (v1)" = "#C65314", "Bisesi CS + missing" = "#1E5AA8")) +
  labs(
    title = "Adj R²: four phrase peak/valley flags vs Bisesi CS",
    subtitle = "Same remaining v1 predictors (incl. phrase start + position). Bisesi NA → missing flag, CS filled 0.",
    x = NULL,
    y = "Adjusted R²",
    fill = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom")
ggsave(
  output_fig("analyses", "phrase_vs_bisesi_adj_r2.png"),
  p_r2,
  width = 9,
  height = 7,
  dpi = 140
)

message("Overlap (articulation sample, all pieces):")
print(overlap_by_piece_role, n = Inf)
message("Strong Bisesi (top 10% CS) vs phrase flags:")
print(strong)
message("Adj R²:")
print(r2_tab, n = Inf)
