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
# Step 4b (Chapter 6): do the changes between the organs go together?
#
# Written 15 Nov 2026 (KE's question). Run from the mixed_methods_analyses root,
# after steps 1, 1b, 2 and 3:
#   Rscript analyses/organ_comparison/step4b_changes_together.R
#
# QUESTION. Players were mostly slower, more variable in tempo and more detached
# at Queens'. Are these one change or three? If a player slowed more at Queens',
# did their tempo variation also rise more, and did they detach more?
#
# METHOD. One value per player and movement for each measure, always Queens'
# minus Emmanuel:
#   tempo change      % (negative = slower at Queens')                  [step 1]
#   IBI CV change     percentage points (positive = more variable at Q) [step 2]
#   articulation change  points of % of IOI, median (negative = more detached
#                     at Q); mean beside it                             [step 3]
# Then, within each movement (about 29 players), the correlation between each
# pair of changes: Pearson r (MAIN) and Spearman rho beside it, as in Chapter 5.
# Movements are never pooled raw, because the movements differ in level and that
# alone would create a correlation. A pooled value is given after centring each
# change within its movement.
# CHECK: IBI CV without the final 2 bars; articulation without pedal and by the
# mean; median tempo in place of mean tempo (see below).
#
# READING. With 29 players, an r smaller than about 0.37 in size cannot be told
# from zero (95% interval), so only the direction and rough size are reported.
# These are correlations between changes across players: they say whether
# players who changed more on one measure changed more on another, not why.
#
# Outputs (output/organ_comparison/):
#   summaries/step4b_changes_wide.csv           one row per player x movement
#   summaries/step4b_change_correlations.csv    r, rho, n, 95% CI per pair x movement x version
#   figures/organ_differences/step4b_{A,B,C}_..._MAIN.png (.pdf), one per pair of changes

suppressPackageStartupMessages(library(tidyverse))
source("analyses/_figure_file.R")
source("analyses/_piece_labels.R")
source("tools/output_paths.R")
sum_path <- function(f) file.path("output", "organ_comparison", "summaries", f)
MOVS <- c("Fantasia", "Fugue", "MI", "MIV")

tempo <- read_csv(sum_path("step1_mean_tempo_paired.csv"), show_col_types = FALSE) %>%
  select(performer, movement, first_organ, tempo_pct = diff_pct)
cv <- read_csv(sum_path("step2_ibi_cv_paired.csv"), show_col_types = FALSE) %>%
  mutate(v = if_else(str_detect(version, "^MAIN"), "cv_points", "cv_points_no_final_bars")) %>%
  select(performer, movement, v, diff_points) %>% pivot_wider(names_from = v, values_from = diff_points)
art <- read_csv(sum_path("step3_articulation_paired.csv"), show_col_types = FALSE) %>%
  mutate(v = if_else(str_detect(version, "^MAIN"), "", "_no_pedal")) %>%
  select(performer, movement, v, diff_median, diff_mean) %>%
  pivot_wider(names_from = v, values_from = c(diff_median, diff_mean), names_glue = "art_{.value}{v}") %>%
  rename_with(~ str_replace(.x, "art_diff_", "art_"))
# CHECK measure of basic pace: median beat tempo (step 1b; run it first). Mean tempo and IBI CV are linked by construction: a few very long
# beats (pauses, fermatas, final ritardandos) lower the mean tempo AND raise the
# CV. The median is hardly moved by a few long beats, so it separates "slower
# basic pace" from "more time taken at a few places".
med <- read_csv(sum_path("step1b_median_tempo_paired.csv"), show_col_types = FALSE) %>%
  select(performer, movement, median_tempo_pct = median_change_pct)
wide <- tempo %>% inner_join(cv, by = c("performer", "movement")) %>% inner_join(art, by = c("performer", "movement")) %>%
  left_join(med, by = c("performer", "movement")) %>%
  mutate(movement = factor(movement, levels = MOVS))
write_csv(wide, output_path("organ_comparison", "summaries", "step4b_changes_wide.csv"))

pairs <- tribble(
  ~version, ~pair, ~x, ~y,
  "MAIN", "Tempo change vs tempo-variation change", "tempo_pct", "cv_points",
  "MAIN", "Tempo change vs articulation change", "tempo_pct", "art_median",
  "MAIN", "Tempo-variation change vs articulation change", "cv_points", "art_median",
  "CHECK: IBI CV without final 2 bars", "Tempo change vs tempo-variation change", "tempo_pct", "cv_points_no_final_bars",
  "CHECK: IBI CV without final 2 bars", "Tempo-variation change vs articulation change", "cv_points_no_final_bars", "art_median",
  "CHECK: median tempo (basic pace)", "Tempo change vs tempo-variation change", "median_tempo_pct", "cv_points",
  "CHECK: median tempo (basic pace)", "Tempo change vs articulation change", "median_tempo_pct", "art_median",
  "CHECK: articulation mean", "Tempo change vs articulation change", "tempo_pct", "art_mean",
  "CHECK: articulation mean", "Tempo-variation change vs articulation change", "cv_points", "art_mean",
  "CHECK: articulation without pedal", "Tempo change vs articulation change", "tempo_pct", "art_median_no_pedal",
  "CHECK: articulation without pedal", "Tempo-variation change vs articulation change", "cv_points", "art_median_no_pedal")
one <- function(x, y) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]; n <- length(x)
  ct <- cor.test(x, y)
  tibble(n = n, r = unname(ct$estimate), r_lo = ct$conf.int[1], r_hi = ct$conf.int[2],
         rho = suppressWarnings(cor(x, y, method = "spearman")))
}
cors <- pmap_dfr(pairs, function(version, pair, x, y) {
  by <- wide %>% group_by(movement) %>% group_modify(~ one(.x[[x]], .x[[y]])) %>% ungroup() %>% mutate(movement = as.character(movement))
  cen <- wide %>% group_by(movement) %>% mutate(cx = .data[[x]] - mean(.data[[x]], na.rm = TRUE), cy = .data[[y]] - mean(.data[[y]], na.rm = TRUE)) %>% ungroup()
  bind_rows(by, one(cen$cx, cen$cy) %>% mutate(movement = "All four, centred within movement")) %>%
    mutate(version = version, pair = pair, x = x, y = y, .before = 1)
})
write_csv(cors, output_path("organ_comparison", "summaries", "step4b_change_correlations.csv"))

labs_xy <- c(tempo_pct = "Tempo change (%; left = slower at Queens')",
             cv_points = "Tempo-variation change (IBI CV points; up/right = more variable at Queens')",
             art_median = "Articulation change (points; down = more detached at Queens')")
panel <- function(xv, yv, title) {
  lab <- cors %>% filter(version == "MAIN", x == xv, y == yv, movement %in% MOVS) %>%
    mutate(movement = factor(movement, levels = MOVS), txt = sprintf("r = %.2f (rho = %.2f), n = %d", r, rho, n))
  ggplot(wide, aes(.data[[xv]], .data[[yv]])) +
    geom_hline(yintercept = 0, colour = "grey75") + geom_vline(xintercept = 0, colour = "grey75") +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey45", linewidth = 0.5) +
    geom_point(aes(colour = movement), size = 1.8, alpha = 0.85) +
    geom_text(data = lab, aes(x = -Inf, y = Inf, label = txt), hjust = -0.05, vjust = 1.5, size = 3) +
    facet_wrap(~ movement, nrow = 1, scales = "free") +
    scale_colour_manual(values = c(Fantasia = "#FF3A2F", Fugue = "#C65314", MI = "#C13AFF", MIV = "#5F56D6"), guide = "none") +
    labs(title = title, x = labs_xy[[xv]], y = str_wrap(labs_xy[[yv]], 34)) +
    theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 10.5, face = "bold"),
                                          plot.title.position = "plot", axis.title.y = element_text(size = 8.5))
}
SUB <- "One point per player; every value is Queens' minus Emmanuel. Line = least-squares fit.\nWith about 29 players, r within about 0.37 of zero is not distinguishable from none."
figs <- list(
  A_tempo_vs_variation = panel("tempo_pct", "cv_points", "Players who slowed more at Queens': did their tempo variation rise more? (MAIN)"),
  B_tempo_vs_articulation = panel("tempo_pct", "art_median", "Players who slowed more at Queens': did they detach more? (MAIN)"),
  C_variation_vs_articulation = panel("cv_points", "art_median", "Players whose tempo variation rose more at Queens': did they detach more? (MAIN)"))
for (nm in names(figs)) {
  f <- output_path("organ_comparison", "figures", "organ_differences", paste0("step4b_", nm, "_MAIN.png"))
  save_figure(f, figs[[nm]] + labs(subtitle = SUB), width = 12, height = 4.2, dpi = 300, bg = "white")
  save_figure(sub("\\.png$", ".pdf", f), figs[[nm]] + labs(subtitle = SUB), width = 12, height = 4.2)
}
options(width = 200)
print(cors %>% mutate(across(where(is.numeric), ~ round(.x, 2))) %>% select(version, pair, movement, n, r, r_lo, r_hi, rho), n = Inf)
