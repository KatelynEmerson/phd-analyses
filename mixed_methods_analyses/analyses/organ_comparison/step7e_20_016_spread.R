# Post-freeze addition (25 Nov 2026, KE decision on matrix column Z): 20-016, 20's statement about the Fantasia,
# bar 37: "That diminished chord [beat 2] The, well, the ninth chord on beat two, which, if I'm on the right kind of
# organ, I often spread as if I'm on the harpsichord" (20_interview1). Not among the frozen statements; reported
# as exploratory, after the freeze, in the appendix (E).
# Expectation, fixed before any result was looked at (written 25 Nov, before the first run):
#   - measure: onset spread of the chord at 37/2 (first to last onset of its notes; onset_asynchrony_spread_sec, as for
#     the other 7e asynchrony points), against 20's usual onset spread in the Fantasia at the same organ (median over
#     all its chord onsets);
#   - "spread" HOLDS at an organ if 20's 37/2 spread exceeds his usual by at least 20 ms (the 7e asynchrony minimum);
#   - "on the right kind of organ" (conditional) HOLDS if it is spread at one organ and not the other, i.e. his 37/2
#     spread differs between the organs by at least 20 ms; which organ is 'right' is not stated, so either direction;
#   - reported beside the group: each player's 37/2 spread and usual spread at each organ, 20's rank.
#   - capture: at Emmanuel only the Great (and coupled pedal) is captured; the number of chord notes captured at each
#     organ is reported, and a spread from fewer than 3 notes is not read.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R"); source("analyses/_tempo_map_helpers.R")
features <- load_features_7e()
fe <- features %>% filter(movement == "542a")
pos <- bar_beat_to_onset_beat("542a", 37, 2)
res <- fe %>% group_by(performer, organ) %>% group_modify(function(d, k) {
  po <- d %>% group_by(onset_beat) %>% summarise(on = first(onset_asynchrony_spread_sec), n = n(), .groups = "drop")
  at <- po %>% filter(abs(onset_beat - pos) < 1e-6)
  tibble(notes_at_37_2 = if (nrow(at)) at$n[1] else 0L, spread_37_2_ms = if (nrow(at)) 1000 * at$on[1] else NA_real_,
         usual_spread_ms = 1000 * median(po$on[po$n >= 2], na.rm = TRUE))
}) %>% ungroup() %>% mutate(above_usual_ms = spread_37_2_ms - usual_spread_ms,
  readable = notes_at_37_2 >= 3 & is.finite(spread_37_2_ms))
res <- res %>% group_by(organ) %>% mutate(rank_above_usual = if_else(readable, rank(-replace(above_usual_ms, !readable, NA), na.last = "keep", ties.method = "min"), NA_real_),
  n_readable = sum(readable)) %>% ungroup()
write_csv(res, output_path("organ_comparison", "summaries", "step7e_20_016_spread_37_2.csv"))
cat("Position of 37/2 (onset_beat):", pos, "\n\nPott:\n"); print(as.data.frame(res %>% filter(performer == "20")))
cat("\nGroup (readable performances), medians:\n")
print(as.data.frame(res %>% filter(readable) %>% group_by(organ) %>% summarise(n = n(), median_spread = median(spread_37_2_ms), median_usual = median(usual_spread_ms),
  median_above = median(above_usual_ms), above_20 = sum(above_usual_ms > 0 & above_usual_ms >= MIN_SEC_7E * 1000), .groups = "drop")))
p <- res %>% filter(performer == "20")
v <- function(o) { r <- p %>% filter(organ == o); if (!nrow(r) || !r$readable) NA else r$above_usual_ms > 0 && r$above_usual_ms >= MIN_SEC_7E * 1000 }
cat("\nVerdicts: spread at E:", v("E"), "| spread at Q:", v("Q"))
if (all(p$readable) && nrow(p) == 2) cat(" | differs between organs by >= 20 ms:", (d20 <- abs(diff(p$spread_37_2_ms[order(p$organ)]))) > 0 && d20 >= MIN_SEC_7E * 1000, "\n") else cat(" | organ comparison: not readable\n")
