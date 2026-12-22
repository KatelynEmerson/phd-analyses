# Chapter 6 figures 6.2, 6.5, and 6.7.
# 6.2 is the mean-tempo figure (formerly 6.1), 6.5 the articulation figure
# (formerly 6.4), and 6.7 is the thesis self-similarity figure (formerly 6.6):
# timing, articulation, and onset and offset asynchrony, each player against
# other players at the same organ. The asynchrony panels use the like-for-like
# chords from step 5b.
# step8_self_similarity_figure.R draws a different display (one panel per
# movement) and is not Figure 6.7.
# The characteristics figure belongs with the stances paper.
#
# Run from the mixed_methods_analyses root:
#   Rscript analyses/organ_comparison/step6_chapter_figures.R

source("tools/output_paths.R")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
})

# Pseudonymised IDs (added 1 Dec 2026)
read_players <- function(path) {
  read_csv(path, show_col_types = FALSE, col_types = cols(performer = col_character()))
}

fig_dir <- output_path("organ_comparison", "figures", "chapter")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

fams <- tryCatch(
  c(unique(systemfonts::system_fonts()$family), systemfonts::registry_fonts()$family),
  error = function(e) character()
)
fam <- if ("Times New Roman" %in% fams) "Times New Roman" else "Liberation Serif"

blue <- "#0072B2"
light_blue <- "#3A9BDC"  # lighter blue for Figures 6.2 and 6.5 (21 Dec 2026), clearer against the dark grey
orange <- "#D55E00"
dark <- "grey30"
pale <- "grey80"
ref <- "grey45"
th <- theme_classic(base_family = fam, base_size = 9) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(hjust = 0, size = 9),
    axis.text = element_text(colour = "black", size = 7.5),
    legend.position = "bottom",
    legend.text = element_text(size = 8),
    panel.spacing = unit(8, "pt")
  )
movements <- c("Fantasia", "Fugue", "MI", "MIV")
organs <- c("Emmanuel", "Queens'")
art_threshold <- 2

save_fig <- function(plot, file, width, height) {
  path <- file.path(fig_dir, file)
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(path, plot, width = width, height = height, dpi = 400, device = ragg::agg_png)
  } else {
    ggsave(path, plot, width = width, height = height, dpi = 400)
  }
}

# Figure 6.2: mean tempi
tempo <- read_players(output_path("organ_comparison", "summaries", "step1_mean_tempo_paired.csv")) %>%
  transmute(performer, movement, first_organ, tempo_E, tempo_Q, diff_pct)
write_csv(tempo, output_path("organ_comparison", "summaries", "step6_fig6_2_mean_tempo.csv"))

tempo$grp <- factor(
  ifelse(tempo$diff_pct < -2, "More than 2% slower at Queens'",
    ifelse(tempo$diff_pct > 2, "More than 2% faster at Queens'", "Within 2%")),
  levels = c(
    "More than 2% slower at Queens'",
    "More than 2% faster at Queens'",
    "Within 2%"
  )
)
tempo_long <- rbind(
  data.frame(tempo[, c("performer", "movement", "grp")], organ = "Emmanuel", v = tempo$tempo_E),
  data.frame(tempo[, c("performer", "movement", "grp")], organ = "Queens'", v = tempo$tempo_Q)
)
tempo_long$organ <- factor(tempo_long$organ, levels = organs)
tempo_long$movement <- factor(tempo_long$movement, levels = movements)
tempo_long <- tempo_long[order(tempo_long$grp, decreasing = TRUE), ]
tempo_long$lw <- ifelse(as.character(tempo_long$grp) == "More than 2% faster at Queens'", 0.7, 0.45)
tempo_long$pt <- ifelse(as.character(tempo_long$grp) == "More than 2% faster at Queens'", 1.05, 0.8)
tempo_median <- aggregate(v ~ movement + organ, tempo_long, median)
fig_6_2 <- ggplot(tempo_long, aes(organ, v, group = performer)) +
  geom_line(aes(colour = grp, linewidth = lw), lineend = "round") +
  geom_point(aes(colour = grp, size = pt)) +
  scale_linewidth(range = c(0.45, 0.7), guide = "none") +
  scale_size(range = c(0.8, 1.05), guide = "none") +
  geom_line(data = tempo_median, aes(group = 1), colour = orange, linewidth = 1.1) +
  geom_point(data = tempo_median, aes(group = 1), colour = orange, size = 1.6) +
  scale_colour_manual(values = c(dark, light_blue, pale), name = NULL) +
  facet_wrap(~movement, nrow = 1, scales = "free_y") +
  scale_x_discrete(expand = expansion(add = .25)) +
  labs(x = NULL, y = "Mean tempo (beats per minute)") + th
save_fig(fig_6_2, "fig6_2_mean_tempi.png", 5.9, 3.2)

# Figure 6.5: articulation (MAIN, pedal included)
artic <- read_players(output_path("organ_comparison", "summaries", "step3_articulation_paired.csv")) %>%
  filter(version == "MAIN: pedal included") %>%
  transmute(performer, movement, median_gap_E, median_gap_Q, diff_median)
write_csv(artic, output_path("organ_comparison", "summaries", "step6_fig6_5_articulation.csv"))

artic$grp <- factor(
  ifelse(artic$diff_median < -art_threshold, "More than 2 points more detached at Queens'",
    ifelse(artic$diff_median > art_threshold, "More than 2 points more legato at Queens'", "Within 2 points")),
  levels = c(
    "More than 2 points more detached at Queens'",
    "More than 2 points more legato at Queens'",
    "Within 2 points"
  )
)
artic_long <- rbind(
  data.frame(artic[, c("performer", "movement", "grp")], organ = "Emmanuel", v = artic$median_gap_E),
  data.frame(artic[, c("performer", "movement", "grp")], organ = "Queens'", v = artic$median_gap_Q)
)
artic_long$organ <- factor(artic_long$organ, levels = organs)
artic_long$movement <- factor(artic_long$movement, levels = movements)
artic_long <- artic_long[order(artic_long$grp, decreasing = TRUE), ]
highlight <- "More than 2 points more legato at Queens'"
artic_long$lw <- ifelse(as.character(artic_long$grp) == highlight, 0.7, 0.45)
artic_long$pt <- ifelse(as.character(artic_long$grp) == highlight, 1.05, 0.8)
artic_median <- aggregate(v ~ movement + organ, artic_long, median)
fig_6_5 <- ggplot(artic_long, aes(organ, v, group = performer)) +
  geom_hline(yintercept = 0, linetype = "22", colour = ref, linewidth = .35) +
  geom_line(aes(colour = grp, linewidth = lw), lineend = "round") +
  geom_point(aes(colour = grp, size = pt)) +
  scale_linewidth(range = c(0.45, 0.7), guide = "none") +
  scale_size(range = c(0.8, 1.05), guide = "none") +
  geom_line(data = artic_median, aes(group = 1), colour = orange, linewidth = 1.1) +
  geom_point(data = artic_median, aes(group = 1), colour = orange, size = 1.6) +
  scale_colour_manual(values = c(dark, light_blue, pale), name = NULL) +
  facet_wrap(~movement, nrow = 1) +
  scale_x_discrete(expand = expansion(add = .25)) +
  labs(x = NULL, y = "Median articulation (% of the IOI)") + th +
  theme(legend.key.spacing.x = unit(4, "pt"), legend.key.width = unit(14, "pt"),
        legend.margin = margin(0, 0, 0, 0))  # one-row legend, as in Figure 6.2
save_fig(fig_6_5, "fig6_5_articulation.png", 5.9, 3.2)

# Figure 6.7: self-similarity (timing and articulation from step 5; asynchrony from step 5b)
movement_name <- c("542a" = "Fantasia", "542b" = "Fugue", "MI" = "MI", "MIV" = "MIV")
timing <- read_players(output_path("organ_comparison", "summaries", "step5_self_similarity_players.csv")) %>%
  filter(version == "MAIN", family %in% c("IOI", "Articulation")) %>%
  transmute(
    family = recode(family, IOI = "Timing", Articulation = "Articulation"),
    movement, performer, self_r, others_r = same_organ_r
  )
async_files <- c(
  "Offset asynchrony" = "step5b_selfsim_offset_like.csv",
  "Onset asynchrony" = "step5b_selfsim_onset_like.csv"
)
asynchrony <- bind_rows(lapply(names(async_files), function(family_name) {
  read_players(output_path("organ_comparison", "summaries", async_files[[family_name]])) %>%
    transmute(
      family = family_name,
      movement = unname(movement_name[movement]),
      performer, self_r, others_r = same_r
    )
}))
selfsim <- bind_rows(timing, asynchrony)
write_csv(selfsim, output_path("organ_comparison", "summaries", "step6_fig6_7_self_similarity.csv"))

selfsim$family <- factor(
  selfsim$family,
  levels = c("Timing", "Articulation", "Offset asynchrony", "Onset asynchrony")
)
self_long <- rbind(
  data.frame(selfsim[, c("family", "movement", "performer")], x = "Other players,\nsame organ", v = selfsim$others_r),
  data.frame(selfsim[, c("family", "movement", "performer")], x = "Same player,\nother organ", v = selfsim$self_r)
)
self_long$id <- paste(self_long$performer, self_long$movement)
self_median <- aggregate(v ~ family + x, self_long, median)
self_long$less <- rep(selfsim$self_r < selfsim$others_r, 2)
self_long$grp <- factor(
  ifelse(self_long$less, "Less like themselves than like others", "More like themselves than like others"),
  levels = c("More like themselves than like others", "Less like themselves than like others")
)
self_long <- self_long[order(self_long$less), ]
fig_6_7 <- ggplot(self_long, aes(x, v, group = id)) +
  geom_line(aes(colour = grp), linewidth = .3, alpha = .8) +
  geom_point(aes(colour = grp), size = .6, alpha = .9) +
  scale_colour_manual(values = c(pale, blue), name = NULL, drop = FALSE) +
  geom_line(data = self_median, aes(group = 1), colour = orange, linewidth = 1.1) +
  geom_point(data = self_median, aes(group = 1), colour = orange, size = 1.6) +
  facet_wrap(~family, nrow = 1) +
  scale_x_discrete(expand = expansion(add = .3)) +
  labs(x = NULL, y = "Correlation (r)") + th +
  theme(axis.text.x = element_text(size = 7))
save_fig(fig_6_7, "fig6_7_self_similarity.png", 5.9, 3.2)

message("Wrote figures 6.2, 6.5, and 6.7, and the three data tables.")
