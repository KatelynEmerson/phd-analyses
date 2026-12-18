# Piano-roll schematics of performed-accent measures used in this paper.
# Same drawing as rhythmic_accents/figures/schematics/, without IBI.
# Beat-boundary articulation is kept as the same signed overlap/gap as
# note articulation, not as a percentage of that beat's IBI.
#
# Run from project root:
#   source("figures/schematics/figure_performance_accents_schematic.R")

library(ggplot2)
library(patchwork)

source("tools/playing_technique_colours.R")
source("tools/output_paths.R")

# Text is 4 pt larger throughout. Theme sizes are in pt; annotate() text size is in mm.
pt4 <- 4 / .pt
roll_family <- "Times New Roman"
draw_scale <- 4 / 5
shrink_range <- function(lim) {
  mid <- mean(lim)
  half <- diff(lim) / 2 / draw_scale
  c(mid - half, mid + half)
}
# Drawings stay four-fifths wide. Less air under each subtitle, and the gap
# below a panel is one third smaller than the symmetric pad.
panel_ylim <- function(lim) {
  extra <- diff(lim) * (1 / draw_scale - 1) / 2
  c(lim[1] - extra * 2/3, lim[2] + extra * 1/3)
}
update_geom_defaults("text", list(family = roll_family))
update_geom_defaults("label", list(family = roll_family))

col_ioi <- unname(playing_technique_colours[["IOI"]])
col_art <- unname(playing_technique_colours[["Articulation"]])
col_on <- unname(playing_technique_colours[["Onset asynchrony"]])
col_off <- unname(playing_technique_colours[["Offset asynchrony"]])
col_note <- "#2b2b2b"

lane_step <- 0.46
lane_half <- 0.18
note_half <- 0.07

y_of <- function(pitch) {
  1 + (pitch - 1) * lane_step
}

roll_extent <- function(n_lanes, bottom_pad = 0.34, score_pad = 1.18,
                        bracket_pad = 0.16, y_lift = 0) {
  y0 <- y_of(seq_len(n_lanes))
  y <- y0 + y_lift
  y_hi0 <- max(y0) + lane_half
  list(
    y = y,
    y_lo = min(y) - lane_half,
    y_hi = max(y) + lane_half,
    y_time = min(y) - lane_half - 0.28,
    y_lab = min(y) - lane_half - 0.07,
    y_bracket = y_hi0 + bracket_pad,
    y_staff = y_hi0 + score_pad - 0.26,
    ylim = c(min(y) - lane_half - bottom_pad, y_hi0 + score_pad)
  )
}

theme_roll <- function() {
  theme_void(base_family = roll_family) +
    theme(
      text = element_text(family = roll_family),
      plot.title = element_text(face = "bold", size = 16, hjust = 0, margin = margin(b = 3)),
      plot.subtitle = element_text(
        size = 12,
        colour = "grey30",
        hjust = 0,
        lineheight = 1.05,
        margin = margin(b = 0)
      ),
      plot.margin = margin(5, 8, 3, 8)
    )
}

roll_base <- function(t_max, n_lanes, lane_labels, t_ticks,
                      bottom_pad = 0.34, show_time = TRUE, score_pad = 1.18,
                      t_min = 0, bracket_pad = 0.16, y_lift = 0) {
  e <- roll_extent(
    n_lanes,
    bottom_pad = bottom_pad,
    score_pad = score_pad,
    bracket_pad = bracket_pad,
    y_lift = y_lift
  )
  lanes <- data.frame(
    ymin = e$y - lane_half,
    ymax = e$y + lane_half,
    fill = rep(c("#f3f3f3", "#e9e9e9"), length.out = n_lanes)
  )
  p <- ggplot() +
    geom_rect(
      data = lanes,
      aes(xmin = t_min, xmax = t_max, ymin = ymin, ymax = ymax, fill = fill),
      colour = NA
    ) +
    scale_fill_identity() +
    annotate(
      "segment",
      x = t_ticks,
      xend = t_ticks,
      y = e$y_lo,
      yend = e$y_hi,
      colour = "grey78",
      linewidth = draw_scale * 0.25
    ) +
    scale_y_continuous(
      breaks = e$y,
      labels = parse(text = lane_labels),
      limits = panel_ylim(e$ylim),
      expand = c(0, 0)
    ) +
    scale_x_continuous(limits = shrink_range(c(t_min - 0.05, t_max + 0.12)), expand = c(0, 0)) +
    theme_roll() +
    theme(
      axis.text.y = element_text(size = 11.5, colour = "grey20", hjust = 1, margin = margin(r = 4)),
      axis.title = element_blank()
    )
  if (isTRUE(show_time)) {
    p <- p +
      annotate(
        "segment",
        x = t_min,
        xend = t_max,
        y = e$y_lo,
        yend = e$y_lo,
        colour = "grey40",
        linewidth = draw_scale * 0.4,
        arrow = arrow(length = unit(draw_scale * 0.1, "cm"))
      ) +
      annotate(
        "text",
        x = t_max,
        y = e$y_time,
        label = "time",
        size = 2.4 + pt4,
        colour = "grey35",
        hjust = 1,
        vjust = 0
      )
  }
  p
}

midi_notes <- function(df, y_lift = 0) {
  df$y <- y_of(df$pitch) + y_lift
  geom_rect(
    data = df,
    aes(xmin = start, xmax = end, ymin = y - note_half, ymax = y + note_half),
    fill = col_note,
    colour = "grey10",
    linewidth = draw_scale * 0.3
  )
}

h_bracket <- function(x0, x1, y, colour, label,
                      label_pos = "above", label_colour = colour, label_size = 3.1 + pt4,
                      parse = FALSE, label_dy = 0.28) {
  if (identical(label_pos, "right")) {
    tx <- x1 + 0.12
    ty <- y
    hj <- 0
    vj <- 0.5
  } else {
    tx <- (x0 + x1) / 2
    ty <- y + label_dy
    hj <- 0.5
    vj <- 0.5
  }
  list(
    annotate(
      "segment",
      x = x0,
      xend = x1,
      y = y,
      yend = y,
      colour = colour,
      linewidth = draw_scale * 0.85,
      arrow = arrow(ends = "both", length = unit(draw_scale * 0.11, "cm"))
    ),
    annotate(
      "label",
      x = tx,
      y = ty,
      label = label,
      colour = label_colour,
      size = label_size,
      fontface = "bold",
      hjust = hj,
      vjust = vj,
      fill = "white",
      label.size = 0.25,
      label.padding = unit(0.12, "lines"),
      parse = parse
    )
  )
}

v_tick <- function(x, y0, y1, colour) {
  annotate("segment", x = x, xend = x, y = y0, yend = y1, colour = colour, linewidth = draw_scale * 0.45)
}

notation_strip <- function(xs, y_c,
                         time_sig = FALSE,
                         bar_after = NULL,
                         staccato = integer(0),
                         slur_pair = NULL) {
  stem_h <- 0.22
  stem_dx <- 0.04
  layers <- list(
    annotate(
      "point",
      x = xs,
      y = y_c,
      size = 3.6 * draw_scale,
      shape = 16,
      colour = "grey8"
    )
  )
  for (i in seq_along(xs)) {
    x <- xs[[i]]
    layers <- c(
      layers,
      list(
        annotate(
          "segment",
          x = x + stem_dx,
          xend = x + stem_dx,
          y = y_c,
          yend = y_c + stem_h,
          colour = "grey8",
          linewidth = draw_scale * 0.7,
          lineend = "round"
        )
      )
    )
    if (i %in% staccato) {
      layers <- c(
        layers,
        list(
          annotate(
            "point",
            x = x,
            y = y_c - 0.10,
            size = 0.7 * draw_scale,
            shape = 16,
            colour = "grey8"
          )
        )
      )
    }
  }
  if (isTRUE(time_sig)) {
    x_ts <- min(xs) - 0.42
    layers <- c(
      layers,
      list(
        annotate(
          "text",
          x = x_ts,
          y = y_c + 0.07,
          label = "4",
          size = 3.8 + pt4,
          fontface = "bold",
          colour = "grey10"
        ),
        annotate(
          "text",
          x = x_ts,
          y = y_c - 0.07,
          label = "4",
          size = 3.8 + pt4,
          fontface = "bold",
          colour = "grey10"
        )
      )
    )
  }
  if (!is.null(bar_after)) {
    x_bar <- (xs[bar_after] + xs[bar_after + 1]) / 2
    layers <- c(
      layers,
      list(
        annotate(
          "segment",
          x = x_bar,
          xend = x_bar,
          y = y_c - 0.08,
          yend = y_c + 0.22,
          colour = "grey10",
          linewidth = draw_scale * 0.7,
          lineend = "round"
        )
      )
    )
  }
  if (!is.null(slur_pair)) {
    layers <- c(
      layers,
      list(
        annotate(
          "curve",
          x = xs[[slur_pair[[1]]]] + 0.11,
          xend = xs[[slur_pair[[2]]]] - 0.08,
          y = y_c - 0.04,
          yend = y_c - 0.04,
          curvature = 0.28,
          colour = "grey10",
          linewidth = draw_scale * 0.5,
          lineend = "round"
        )
      )
    )
  }
  layers
}

art_signed_axis <- function(e, x_start_k, x_zero, x_end_next, gap_labels = TRUE) {
  x0 <- x_start_k
  x1 <- x_end_next
  y <- e$y_lo - 0.22
  layers <- list(
    annotate(
      "segment",
      x = x_zero,
      xend = x_zero,
      y = e$y_lo,
      yend = y + 0.04,
      colour = col_art,
      linewidth = draw_scale * 0.35,
      linetype = "22"
    ),
    annotate(
      "segment",
      x = x0,
      xend = x1,
      y = y,
      yend = y,
      colour = "grey35",
      linewidth = draw_scale * 0.45,
      arrow = arrow(ends = "both", length = unit(draw_scale * 0.08, "cm"))
    ),
    annotate(
      "segment",
      x = c(x0, x_zero, x1),
      xend = c(x0, x_zero, x1),
      y = y - 0.04,
      yend = y + 0.04,
      colour = "grey35",
      linewidth = draw_scale * 0.4
    ),
    annotate(
      "text",
      x = x_zero,
      y = y - 0.12,
      label = "0",
      size = 2.2 + pt4,
      colour = "grey25"
    ),
    annotate(
      "text",
      x = x0,
      y = y - 0.12,
      label = "-",
      size = 2.4 + pt4,
      colour = "grey25"
    ),
    annotate(
      "text",
      x = x1,
      y = y - 0.12,
      label = "+",
      size = 2.4 + pt4,
      colour = "grey25"
    )
  )
  if (gap_labels) {
    layers <- c(
      layers,
      list(
        annotate(
          "text",
          x = x0,
          y = y + 0.11,
          label = "gap",
          size = 2.15 + pt4,
          colour = "grey30",
          hjust = 0.5,
          fontface = "italic"
        ),
        annotate(
          "text",
          x = x1,
          y = y + 0.11,
          label = "overlegato",
          size = 2.15 + pt4,
          colour = "grey30",
          hjust = 0.5,
          fontface = "italic"
        )
      )
    )
  }
  layers
}

async_arrow_gap <- 0.16
art_bracket_pad <- 0.38
art_lift <- art_bracket_pad - async_arrow_gap

e2 <- roll_extent(2, bottom_pad = 0.48, score_pad = 0.84)
e2_beat <- roll_extent(2, bottom_pad = 0.58, score_pad = 0.84)
e2_art <- roll_extent(
  2,
  bottom_pad = 0.58,
  score_pad = 1.02,
  bracket_pad = art_bracket_pad,
  y_lift = art_lift
)

sub_ioi <- expression(
  "Computed as the time between the onset of note "*italic(k)*" to the onset of note "*italic(k)+1
)
sub_art_gap <- paste(
  "Computed as offset of note k minus onset of note k + 1",
  "(negative when note k ends before note k + 1 begins)",
  sep = "\n"
)
sub_art_perfect <- paste(
  "Computed as offset of note k minus onset of note k + 1",
  "(0 when note k ends as note k + 1 begins)",
  sep = "\n"
)
sub_art_ovl <- paste(
  "Computed as offset of note k minus onset of note k + 1",
  "(positive when note k ends after note k + 1 begins)",
  sep = "\n"
)
sub_beat_art <- paste(
  "Computed as last-released offset at the close of beat b minus first-played onset of beat b + 1*",
  "(same sign as note articulation: negative = gap, positive = overlap)",
  sep = "\n"
)

# --- IOI ---------------------------------------------------------------------

p_ioi <- roll_base(4.2, 2, c("italic(k)+1", "italic(k)"), seq(0, 4, 0.5), bottom_pad = 0.48, score_pad = 0.84) +
  midi_notes(data.frame(start = 0.6, end = 1.85, pitch = 2)) +
  midi_notes(data.frame(start = 2.4, end = 3.7, pitch = 1)) +
  v_tick(0.6, y_of(2), e2$y_bracket - 0.02, col_ioi) +
  v_tick(2.4, y_of(1), e2$y_bracket - 0.02, col_ioi) +
  annotate(
    "text",
    x = 0.6,
    y = e2$y_lab,
    label = "note~italic(k)",
    size = 2.5 + pt4,
    colour = col_ioi,
    fontface = "bold",
    parse = TRUE
  ) +
  annotate(
    "text",
    x = 2.4,
    y = e2$y_lab,
    label = "note~italic(k)+1",
    size = 2.5 + pt4,
    colour = col_ioi,
    fontface = "bold",
    parse = TRUE
  ) +
  h_bracket(
    0.6, 2.4, e2$y_bracket, col_ioi,
    "bold(IOI)~(bold(onset)~italic(k)~bold(to)~bold(onset)~italic(k)+1)",
    parse = TRUE,
    label_dy = 0.15
  ) +
  notation_strip(c(0.6, 2.4), e2$y_staff) +
  labs(
    title = "Note inter-onset interval (IOI)",
    subtitle = sub_ioi
  ) +
  theme(
    plot.margin = margin(12, 8, 4, 8),
    plot.subtitle = element_text(hjust = 0, margin = margin(b = 0))
  )

# --- Beat-boundary articulation (signed overlap/gap, not % of IBI) -----------

beat_b <- 0.5
beat_b1 <- 2.5
beat_last_off <- 2.22
col_beat <- "grey25"

p_beat_art <- roll_base(
  4.2, 2, c("inner~notes", "beat~attacks"), seq(0, 4, 0.5),
  bottom_pad = 0.58, show_time = FALSE, score_pad = 0.84
) +
  annotate(
    "segment",
    x = c(beat_b, beat_b1),
    xend = c(beat_b, beat_b1),
    y = e2_beat$y_lo,
    yend = e2_beat$y_hi,
    colour = col_beat,
    linewidth = draw_scale * 0.7
  ) +
  midi_notes(data.frame(start = beat_b, end = 0.95, pitch = 2)) +
  midi_notes(data.frame(
    start = c(1.0, 1.5, 2.0),
    end = c(1.45, 1.95, beat_last_off),
    pitch = 1
  )) +
  midi_notes(data.frame(start = beat_b1, end = 2.95, pitch = 2)) +
  annotate(
    "rect",
    xmin = beat_last_off,
    xmax = beat_b1,
    ymin = e2_beat$y_lo,
    ymax = e2_beat$y_hi,
    fill = col_art,
    alpha = 0.28,
    colour = col_art,
    linewidth = draw_scale * 0.45,
    linetype = "22"
  ) +
  v_tick(beat_last_off, y_of(1), e2_beat$y_lo, col_art) +
  v_tick(beat_b1, y_of(2), e2_beat$y_lo, col_art) +
  h_bracket(
    beat_last_off, beat_b1, e2_beat$y_bracket, col_art,
    "-",
    label_dy = 0.15
  ) +
  annotate(
    "text",
    x = beat_b,
    y = e2_beat$y_lab,
    label = "beat~italic(b)",
    size = 2.5 + pt4,
    colour = col_beat,
    fontface = "bold",
    parse = TRUE
  ) +
  annotate(
    "text",
    x = beat_last_off,
    y = e2_beat$y_lab,
    label = "last~offset~of~beat~italic(b)",
    size = 2.15 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 1
  ) +
  annotate(
    "text",
    x = beat_b1,
    y = e2_beat$y_lab,
    label = "onset~of~beat~italic(b)+1",
    size = 2.15 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 0
  ) +
  art_signed_axis(e2_beat, beat_b, beat_b1, 2.95, gap_labels = FALSE) +
  notation_strip(
    c(0.5, 1.0, 1.5, 2.0, 2.5),
    e2_beat$y_staff,
    time_sig = TRUE,
    bar_after = 4
  ) +
  labs(
    title = "Beat-boundary articulation",
    subtitle = sub_beat_art
  ) +
  theme(
    plot.margin = margin(8, 8, 6, 8),
    plot.subtitle = element_text(hjust = 0, margin = margin(b = 0))
  )

# --- Articulation ------------------------------------------------------------

art_end_k <- 1.55
art_on_next_gap <- 2.05
art_on_next_ovl <- 1.55
art_off_k_ovl <- 2.05
art_touch <- 1.80
art_k1_end <- 3.50

art_gap <- roll_base(
  4.2, 2, c("italic(k)+1", "italic(k)"), seq(0, 4, 0.5),
  bottom_pad = 0.58, show_time = FALSE, score_pad = 1.02,
  bracket_pad = art_bracket_pad, y_lift = art_lift
) +
  midi_notes(data.frame(start = 0.40, end = art_end_k, pitch = 2), y_lift = art_lift) +
  midi_notes(data.frame(start = art_on_next_gap, end = art_k1_end, pitch = 1), y_lift = art_lift) +
  annotate(
    "rect",
    xmin = art_end_k,
    xmax = art_on_next_gap,
    ymin = e2_art$y_lo,
    ymax = e2_art$y_hi,
    fill = col_art,
    alpha = 0.28,
    colour = col_art,
    linewidth = draw_scale * 0.45,
    linetype = "22"
  ) +
  v_tick(art_end_k, y_of(2) + art_lift, e2_art$y_lo, col_art) +
  v_tick(art_on_next_gap, y_of(1) + art_lift, e2_art$y_lo, col_art) +
  h_bracket(art_end_k, art_on_next_gap, e2_art$y_bracket, col_art, "-", label_dy = 0.16) +
  annotate(
    "text",
    x = art_end_k,
    y = e2_art$y_lab,
    label = "offset~italic(k)",
    size = 2.4 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 1
  ) +
  annotate(
    "text",
    x = art_on_next_gap,
    y = e2_art$y_lab,
    label = "onset~italic(k)+1",
    size = 2.4 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 0
  ) +
  art_signed_axis(e2_art, 0.40, art_on_next_gap, art_k1_end) +
  notation_strip(c(0.40, art_on_next_gap), e2_art$y_staff, staccato = 1) +
  labs(
    title = "Articulation: gap",
    subtitle = sub_art_gap
  ) +
  theme(
    plot.title = element_text(hjust = 0, margin = margin(t = 0, b = 2)),
    plot.subtitle = element_text(hjust = 0, lineheight = 1.05, margin = margin(b = 0))
  )

art_perfect <- roll_base(
  4.2, 2, c("italic(k)+1", "italic(k)"), seq(0, 4, 0.5),
  bottom_pad = 0.58, show_time = FALSE, score_pad = 1.02,
  bracket_pad = art_bracket_pad, y_lift = art_lift
) +
  midi_notes(data.frame(start = 0.40, end = art_touch, pitch = 2), y_lift = art_lift) +
  midi_notes(data.frame(start = art_touch, end = art_k1_end, pitch = 1), y_lift = art_lift) +
  annotate(
    "segment",
    x = art_touch,
    xend = art_touch,
    y = y_of(1) + art_lift - note_half,
    yend = e2_art$y_hi,
    colour = col_art,
    linewidth = draw_scale * 0.85
  ) +
  annotate(
    "label",
    x = art_touch,
    y = e2_art$y_bracket + 0.16,
    label = "0",
    colour = col_art,
    size = 3.1 + pt4,
    fontface = "bold",
    fill = "white",
    label.size = 0.25,
    label.padding = unit(0.12, "lines")
  ) +
  annotate(
    "segment",
    x = art_touch,
    xend = art_touch,
    y = e2_art$y_bracket + 0.04,
    yend = e2_art$y_hi + 0.02,
    colour = col_art,
    linewidth = draw_scale * 0.85,
    arrow = arrow(length = unit(draw_scale * 0.11, "cm"))
  ) +
  annotate(
    "text",
    x = art_touch,
    y = e2_art$y_lab,
    label = "offset~italic(k) == onset~italic(k)+1",
    size = 2.3 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 0.5
  ) +
  art_signed_axis(e2_art, 0.40, art_touch, art_k1_end) +
  notation_strip(c(0.40, art_touch), e2_art$y_staff) +
  labs(
    title = "Articulation: perfectly legato",
    subtitle = sub_art_perfect
  ) +
  theme(
    plot.title = element_text(hjust = 0),
    plot.subtitle = element_text(hjust = 0, lineheight = 1.05, margin = margin(b = 0))
  )

art_ovl <- roll_base(
  4.2, 2, c("italic(k)+1", "italic(k)"), seq(0, 4, 0.5),
  bottom_pad = 0.58, show_time = FALSE, score_pad = 1.02,
  bracket_pad = art_bracket_pad, y_lift = art_lift
) +
  midi_notes(data.frame(start = 0.40, end = art_off_k_ovl, pitch = 2), y_lift = art_lift) +
  midi_notes(data.frame(start = art_on_next_ovl, end = art_k1_end, pitch = 1), y_lift = art_lift) +
  annotate(
    "rect",
    xmin = art_on_next_ovl,
    xmax = art_off_k_ovl,
    ymin = e2_art$y_lo,
    ymax = e2_art$y_hi,
    fill = col_art,
    alpha = 0.4,
    colour = col_art,
    linewidth = draw_scale * 0.55
  ) +
  v_tick(art_on_next_ovl, y_of(1) + art_lift, e2_art$y_hi, col_art) +
  v_tick(art_off_k_ovl, y_of(2) + art_lift, e2_art$y_hi, col_art) +
  h_bracket(art_on_next_ovl, art_off_k_ovl, e2_art$y_bracket, col_art, "+", label_dy = 0.16) +
  annotate(
    "text",
    x = art_on_next_ovl,
    y = e2_art$y_lab,
    label = "onset~italic(k)+1",
    size = 2.4 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 1
  ) +
  annotate(
    "text",
    x = art_off_k_ovl,
    y = e2_art$y_lab,
    label = "offset~italic(k)",
    size = 2.4 + pt4,
    colour = col_art,
    fontface = "bold",
    parse = TRUE,
    hjust = 0
  ) +
  art_signed_axis(e2_art, 0.40, art_on_next_ovl, art_k1_end) +
  notation_strip(c(0.40, art_on_next_ovl), e2_art$y_staff, slur_pair = c(1, 2)) +
  labs(
    title = "Articulation: overlegato",
    subtitle = sub_art_ovl
  ) +
  theme(
    plot.title = element_text(hjust = 0),
    plot.subtitle = element_text(hjust = 0, lineheight = 1.05, margin = margin(b = 0))
  )

# --- Onset and offset asynchrony --------------------------------------------

e3_async <- roll_extent(3, bottom_pad = 0.52, score_pad = 0.50)

async_on <- 0.92
async_off <- 2.05
async_on_lo <- 0.78
async_on_hi <- 1.22
async_off_lo <- 1.72
async_off_hi <- 2.38

p_async <- roll_base(
  2.50, 3, c("voice~C", "voice~B", "voice~A"), seq(0.75, 2.25, 0.5),
  bottom_pad = 0.52,
  score_pad = 0.50,
  t_min = 0.55
) +
  annotate(
    "segment",
    x = async_on,
    xend = async_on,
    y = e3_async$y_lo,
    yend = e3_async$y_hi,
    colour = "grey35",
    linewidth = draw_scale * 0.55,
    linetype = "22"
  ) +
  annotate(
    "segment",
    x = async_off,
    xend = async_off,
    y = e3_async$y_lo,
    yend = e3_async$y_hi,
    colour = "grey35",
    linewidth = draw_scale * 0.55,
    linetype = "22"
  ) +
  midi_notes(data.frame(
    start = c(1.08, async_on_lo, async_on_hi),
    end = c(async_off, async_off_hi, async_off_lo),
    pitch = c(3, 2, 1)
  )) +
  annotate(
    "text",
    x = async_on,
    y = e3_async$y_lab,
    label = "score onset",
    size = 2.5 + pt4,
    colour = "grey25",
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = async_off,
    y = e3_async$y_lab,
    label = "score offset",
    size = 2.5 + pt4,
    colour = "grey25",
    fontface = "bold"
  ) +
  h_bracket(
    async_on_lo, async_on_hi, e3_async$y_bracket, col_on, "onset spread",
    label_size = 3.2 + pt4, label_dy = 0.15
  ) +
  h_bracket(
    async_off_lo, async_off_hi, e3_async$y_bracket, col_off, "offset spread",
    label_size = 3.2 + pt4, label_dy = 0.15
  ) +
  labs(
    title = "Onset and offset asynchrony",
    subtitle = paste(
      "Staggered performed onset and/or offset times",
      "for notes composed to begin and/or end simultaneously",
      sep = "\n"
    )
  ) +
  theme(
    plot.margin = margin(8, 14, 14, 8),
    plot.subtitle = element_text(hjust = 0, margin = margin(b = 0))
  )

p_title <- ggplot() +
  annotate(
    "text",
    x = 0,
    y = 0.5,
    label = "Timing-related performance techniques on piano rolls",
    hjust = 0,
    vjust = 0.5,
    size = 5.0 + pt4 + 1 / .pt,
    fontface = "bold",
    colour = "grey10"
  ) +
  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE, clip = "off") +
  theme_void(base_family = roll_family) +
  theme(plot.margin = margin(4, 8, 2, 8))

ioi_row <- (plot_spacer() | p_ioi | plot_spacer()) +
  plot_layout(widths = c(1, 2, 1))

p <- p_title /
  ioi_row /
  (art_gap | art_perfect | art_ovl) /
  (p_beat_art | p_async) +
  plot_layout(heights = c(0.12, 1.18, 1.22, 1.18))

out_png <- output_fig("analyses", "figure_performance_accents_schematic.png")
out_pdf <- output_fig("analyses", "figure_performance_accents_schematic.pdf")

ggsave(out_png, p, width = 14.2, height = 11.0, dpi = 300, bg = "white")
ggsave(
  out_pdf,
  p,
  device = cairo_pdf,
  width = 14.2,
  height = 11.0,
  bg = "white"
)

message("Wrote ", out_png, " and ", out_pdf)
invisible(p)
