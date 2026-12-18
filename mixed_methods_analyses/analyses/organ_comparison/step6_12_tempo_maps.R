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
# 12: beat-level tempo maps at both organs, one panel per movement (20 Nov 2026, KE).
# For the listening check (step 6): does his large articulation change but small tempo change
# actually look, as well as sound, like two very similar performances?
# Same beat-tempo construction as step 1-2 and step 6 (analyses/_pacing.R; take 1 only).
# Run from the mixed_methods_analyses root:
#   TZ=UTC ORGAN_SCORE_EXPRESSION_ROOT=../organ_score_expression Rscript analyses/organ_comparison/step6_12_tempo_maps.R
suppressPackageStartupMessages(library(tidyverse))
source("tools/pins.R"); source("tools/output_paths.R"); source("analyses/_tempo_map_helpers.R"); source("analyses/organ_comparison/_organ_pacing.R")
source("analyses/_figure_file.R")

MV <- c("542a" = "Bach: Fantasia", "542b" = "Bach: Fugue", "MI" = "Mendelssohn: I", "MIV" = "Mendelssohn: IV")
ORG <- c(E = "Emmanuel", Q = "Queens'")
COL <- c("Emmanuel" = "#4a4a48", "Queens'" = "#2a78d6")

n <- read_csv(notes_csv_path(),
  col_select = c("performance", "performer", "organ", "piece", "take", "onset_beat", "onset_sec"),
  show_col_types = FALSE) %>% filter(performer == "12")

# Multi-beat spans are left out, as in step 1. Their BPM is already
# duration_beats / seconds x 60, so dividing by span_beats again would draw
# them at a fraction of that tempo. Dropping the point breaks the line.
d <- ibi_from_beat_tempo(beat_tempo_from_notes(n)) %>%
  filter(is_one_beat_span(duration_beats)) %>%
  mutate(movement = factor(MV[movement], levels = MV), organ = factor(ORG[organ], levels = ORG)) %>%
  arrange(movement, organ, bar_position) %>%
  group_by(movement, organ) %>%
  # one retained beat is ~0.25 of a bar; a gap bigger than that is a dropped beat, not real
  # tempo, so break the line there rather than let geom_line bridge it with a straight spike.
  mutate(seg = cumsum(coalesce(bar_position - lag(bar_position) > 0.26, FALSE))) %>%
  ungroup()

p <- ggplot(d, aes(bar_position, y, colour = organ, group = interaction(organ, seg))) +
  geom_line(linewidth = 0.45, alpha = 0.85) +
  geom_point(size = 0.8, alpha = 0.85) +
  facet_wrap(~ movement, scales = "free", nrow = 4) +
  scale_colour_manual(values = COL) +
  labs(title = "12: beat-level tempo at both organs",
       subtitle = "Take 1. Bar position on the x-axis; beats per minute on the y-axis. Each panel is its own movement.",
       x = "Bar", y = "Tempo (beats per minute)", colour = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        plot.title = element_text(face = "bold"), plot.subtitle = element_text(colour = "grey30", lineheight = 1.1),
        legend.position = "bottom", strip.text = element_text(face = "bold", size = 9.5),
        panel.spacing = unit(14, "pt"))

f <- output_path("organ_comparison", "figures", "listening", "step6_12_tempo_maps.png")
save_figure(f, p, width = 11, height = 14, dpi = 300, bg = "white")
save_figure(sub("\\.png$", ".pdf", f), p, width = 11, height = 14)
cat("rows:", nrow(d), "movements:", n_distinct(d$movement), "\n")
