# Draw the output file name in the top-right margin, one line above the
# title, so it can be cropped off and the file can still be found.
# save_figure() replaces ggsave() for every analysis figure.

stamp_filename <- function(plot, path, family = "sans", fontsize = 8) {
  name <- basename(as.character(path))
  g <- if (inherits(plot, "patchwork")) {
    patchwork::patchworkGrob(plot)
  } else {
    ggplot2::ggplotGrob(plot)
  }
  label <- grid::textGrob(
    name,
    x = grid::unit(1, "npc") - grid::unit(5, "pt"),
    y = grid::unit(0.5, "npc"),
    hjust = 1,
    vjust = 0.5,
    gp = grid::gpar(fontsize = fontsize, col = "grey35", fontfamily = family)
  )
  g <- gtable::gtable_add_rows(g, grid::unit(14, "pt"), pos = 0)
  gtable::gtable_add_grob(
    g, label, t = 1, l = 1, r = ncol(g), clip = "off", name = "figure_filename"
  )
}

save_figure <- function(filename, plot, ..., stamp_family = "sans", stamp_size = 8) {
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(
    filename = filename,
    plot = stamp_filename(plot, filename, stamp_family, stamp_size),
    ...
  )
}
