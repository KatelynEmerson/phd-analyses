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
# Not Figure 6.7. That figure is fig6_7_self_similarity.png from
# step6_chapter_figures.R (timing, articulation, and both asynchronies,
# pooled across movements, like-for-like chords).
# This script draws the movement-by-measure self-versus-others display:
# a simplified version of step8_alt2_self_vs_others.png (KE, 29 Nov 2026:
# simplify the text; Times New Roman).
# Same drawing as Option 2 in step8_alt_figures.R; no in-figure title, subtitle, or caption (APA: title
# and note go in the document); shorter axis labels; serif font (Times New Roman where installed, else the
# metric-identical Liberation Serif).
# 9 Dec 2026: onset and offset asynchrony added from step5_self_similarity_async_players.csv (MAIN).
# Timing and articulation remain note-to-note profiles; asynchrony profiles are chord-event spreads.
# Reads saved tables only. No recomputation.
# Run from the project root: Rscript analyses/organ_comparison/step8_self_similarity_figure.R
suppressPackageStartupMessages({ library(tidyverse) })
source("tools/output_paths.R")
fams <- systemfonts::system_fonts()$family
FONT <- if ("Times New Roman" %in% fams) "Times New Roman" else "Liberation Serif"
prep_sim <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    filter(version == "MAIN") %>%
    transmute(performer,
              measure = recode(family, IOI = "Timing",
                               `Onset asynchrony` = "Onset\nasynchrony",
                               `Offset asynchrony` = "Offset\nasynchrony"),
              movement = recode(movement, MI = "Mendelssohn I", MIV = "Mendelssohn IV", .default = movement),
              `Other\nplayers` = same_organ_r, `Same\nplayer` = self_r)
}
s5 <- bind_rows(
  prep_sim(output_path("organ_comparison", "summaries", "step5_self_similarity_players.csv")),
  prep_sim(output_path("organ_comparison", "summaries", "step5_self_similarity_async_players.csv"))) %>%
  mutate(measure = factor(measure, levels = c("Timing", "Articulation", "Onset\nasynchrony", "Offset\nasynchrony")),
         movement = factor(movement, levels = c("Fantasia", "Fugue", "Mendelssohn I", "Mendelssohn IV"))) %>%
  pivot_longer(c(`Other\nplayers`, `Same\nplayer`), names_to = "comp", values_to = "r") %>%
  mutate(comp = factor(comp, levels = c("Other\nplayers", "Same\nplayer")))
med <- s5 %>% group_by(measure, movement, comp) %>% summarise(r = median(r), .groups = "drop")
p <- ggplot(s5, aes(comp, r, group = performer)) +
  geom_line(colour = "grey70", linewidth = 0.3) +
  geom_point(colour = "grey55", size = 0.9) +
  geom_line(data = med, aes(group = 1), colour = "#eb6834", linewidth = 1.1) +
  geom_point(data = med, aes(group = 1), colour = "#eb6834", size = 2.4) +
  facet_grid(measure ~ movement, switch = "y") +
  scale_y_continuous(limits = c(-0.1, 1), breaks = c(-0.1, seq(0, 1, 0.2)),
                     labels = function(b) ifelse(b == 0, "0", paste0(ifelse(b < 0, "\u2212", ""), sub("^0\\.", ".", sprintf("%.1f", abs(b)))))) +
  scale_x_discrete(expand = expansion(add = 0.45)) +
  labs(x = NULL, y = "Correlation of profiles (r)") +
  theme_classic(base_size = 11, base_family = FONT) +
  theme(strip.background = element_blank(), strip.placement = "outside",
        strip.text = element_text(size = 11, lineheight = 1.35),
        axis.text = element_text(colour = "black"), axis.text.x = element_text(lineheight = 1.35),
        panel.spacing = unit(12, "pt"))
f <- output_path("organ_comparison", "figures", "organ_differences", "step8_self_similarity_figure")
ggsave(paste0(f, ".png"), p, width = 6.5, height = 6.4, dpi = 300, bg = "white", device = ragg::agg_png)
ggsave(paste0(f, ".pdf"), p, width = 6.5, height = 6.4, device = cairo_pdf)
chk <- s5 %>% pivot_wider(names_from = comp, values_from = r) %>% mutate(up = `Same\nplayer` > `Other\nplayers`)
cat("font:", FONT, "| lines rising:", sum(chk$up, na.rm = TRUE), "of", sum(!is.na(chk$up)), "| players:", n_distinct(s5$performer), "\n")
print(med %>% pivot_wider(names_from = comp, values_from = r))
