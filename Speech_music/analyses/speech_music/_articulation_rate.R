# Articulation rate check (Section 3.1), added 2026-10-26. Sourced by
# analyses/speech_music/speech_performance_reliability.R after analyses/speech_music/_variability_scales.R
# (uses speech_samples, perf_averaged, timing_group_specs,
# average_group_targets(), cor_pair(), boot_r_ci(), loo_range()).
#
# Speaking rate (the chapter's speed measure) is gross: pronounced syllables
# over the wall time from the first to the last pronounced syllable, so pause
# time is included. Articulation rate is net (Trouvain & Möbius, 2014):
# pronounced syllables per minute of syllable time, i.e. 60 / mean pronounced
# syllable duration in seconds. It asks whether the speed results come from
# how fast readers say syllables or from how much they pause.
#
# Output: output/speech_music/summaries/
#   speech_articulation_rate_checks.csv

message("Articulation rate checks…")
artic <- speech_samples %>%
  mutate(
    sample = as.character(sample),
    articulation_rate = 60000 / mean_syllable_duration_ms,
    group = if_else(native_language_group == "English", "English-L1", "other-L1")
  ) %>%
  select(performer, sample, group, native_language_group, speaking_rate, articulation_rate)

# Relative tempo targets: within-movement z, averaged over each group of
# movements (all four, Mendelssohn, Fugue + MIV, Bach) or one movement.
tempo_z_movement <- perf_averaged %>%
  group_by(movement) %>%
  mutate(z = (mean_tempo - mean(mean_tempo, na.rm = TRUE)) / stats::sd(mean_tempo, na.rm = TRUE)) %>%
  ungroup()
artic_targets <- bind_rows(
  tempo_z_movement %>% transmute(performer, target = movement, z),
  average_group_targets(tempo_z_movement, timing_group_specs, "z") %>%
    transmute(performer, target = movement_group, z = value)
)

artic_long <- artic %>%
  pivot_longer(c(speaking_rate, articulation_rate), names_to = "speech_measure", values_to = "speech_value")

subsets <- list(
  all = function(d) d %>% filter(sample != "L1" | group == "other-L1"),
  `English-L1` = function(d) d %>% filter(group == "English-L1", sample != "L1"),
  `other-L1` = function(d) d %>% filter(group == "other-L1")
)

set.seed(20261026)
artic_tempo <- imap_dfr(subsets, function(pick, subset_name) {
  pick(artic_long) %>%
    inner_join(artic_targets, by = "performer", relationship = "many-to-many") %>%
    filter(is.finite(speech_value), is.finite(z)) %>%
    group_by(sample, speech_measure, target) %>%
    summarise(
      cor_pair(speech_value, z),
      boot_r_ci(speech_value, z),
      loo_range(speech_value, z),
      .groups = "drop"
    ) %>%
    mutate(check = "speech vs relative tempo", subset = subset_name, .before = 1)
})

# Within the French and German readers, each value relative to its language
# mean (first-language reading vs relative tempo, all four movements).
fg_centred <- artic_long %>%
  filter(sample == "L1", native_language_group %in% c("French", "German")) %>%
  inner_join(artic_targets %>% filter(target == "all4"), by = "performer") %>%
  group_by(speech_measure, native_language_group) %>%
  mutate(speech_value = speech_value - mean(speech_value), z = z - mean(z)) %>%
  group_by(speech_measure) %>%
  summarise(cor_pair(speech_value, z), .groups = "drop") %>%
  mutate(
    check = "first-language reading vs relative tempo, within French and German",
    subset = "other-L1 (French, German)", sample = "L1", target = "all4", .before = 1
  )

# Within speech: agreement between readings.
artic_wide <- artic %>%
  select(performer, group, sample, articulation_rate) %>%
  pivot_wider(names_from = sample, values_from = articulation_rate)
artic_within <- bind_rows(
  artic_wide %>% summarise(cor_pair(Prose, Poetry)) %>% mutate(subset = "all", pair = "Prose–Poetry"),
  artic_wide %>% group_by(subset = group) %>% summarise(cor_pair(Prose, Poetry), .groups = "drop") %>% mutate(pair = "Prose–Poetry"),
  artic_wide %>% filter(group == "other-L1") %>% summarise(cor_pair(L1, Prose)) %>% mutate(subset = "other-L1", pair = "L1–Prose"),
  artic_wide %>% filter(group == "other-L1") %>% summarise(cor_pair(L1, Poetry)) %>% mutate(subset = "other-L1", pair = "L1–Poetry")
) %>%
  mutate(check = "articulation rate between readings", .before = 1)

write_piece_csv(
  bind_rows(artic_within, artic_tempo, fg_centred),
  output_path("speech_music", "summaries", "speech_articulation_rate_checks.csv")
)
