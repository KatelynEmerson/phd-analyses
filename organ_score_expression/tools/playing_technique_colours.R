# Playing-technique and piece colours.
#
# Techniques and pieces use separate families. Dark and mid hexes stay
# saturated for white backgrounds. The lightest p-bands are paler on
# purpose so the four-step ramp is readable.
#
# Source from project root: source("tools/playing_technique_colours.R")

playing_technique_levels <- c(
  "IBI",
  "IOI",
  "Articulation",
  "Onset asynchrony",
  "Offset asynchrony"
)

# Tables, captions, and overlays list modelled techniques in this order
# (IOI before articulation). IBI is colour-only / sibling papers.
modelled_technique_levels <- playing_technique_levels[
  playing_technique_levels != "IBI"
]

# Overlay forests: shape = technique, colour = p-value (not a joint ramp).
# Filled shapes so the p-value colour reads on the point.
playing_technique_shapes <- c(
  "IBI" = 16,
  "IOI" = 16,
  "Articulation" = 17,
  "Onset asynchrony" = 15,
  "Offset asynchrony" = 18
)

playing_technique_colours <- c(
  # Dark blue: navy family, not near-black.
  "IBI" = "#1E5AA8",
  # Light pure blue: hue ~214, distinct from onset green (~150).
  "IOI" = "#2F86F0",
  # Gold-yellow: readable on white (not pale canary).
  "Articulation" = "#D4A000",
  # Dark green, distinct from IOI blue.
  "Onset asynchrony" = "#186B32",
  # Crimson, complementary to onset green; not the 542a vermillion.
  "Offset asynchrony" = "#C42B3A"
)

# Same hue as playing_technique_colours; darker = smaller p. Canonical
# technique hex sits at p < 0.01. ns stays in-family (not shared grey).
technique_p_value_colours <- c(
  "IOI · p < 0.001" = "#1557C7",
  "IOI · p < 0.01" = "#2F86F0",
  "IOI · p < 0.05" = "#7EB4F6",
  "IOI · p ≥ 0.05" = "#B9D4F8",
  "Articulation · p < 0.001" = "#A37C00",
  "Articulation · p < 0.01" = "#D4A000",
  "Articulation · p < 0.05" = "#F5DC70",
  "Articulation · p ≥ 0.05" = "#F3E9B0",
  "Onset asynchrony · p < 0.001" = "#0F4A22",
  "Onset asynchrony · p < 0.01" = "#186B32",
  "Onset asynchrony · p < 0.05" = "#4A9A5C",
  "Onset asynchrony · p ≥ 0.05" = "#96C4A0",
  "Offset asynchrony · p < 0.001" = "#8B1A2B",
  "Offset asynchrony · p < 0.01" = "#C42B3A",
  "Offset asynchrony · p < 0.05" = "#E07A86",
  "Offset asynchrony · p ≥ 0.05" = "#F0C4C8"
)

technique_p_value_scale <- function(techniques) {
  bands <- c("p < 0.001", "p < 0.01", "p < 0.05", "p ≥ 0.05")
  keys <- unlist(lapply(techniques, function(tech) paste(tech, bands, sep = " · ")))
  technique_p_value_colours[keys]
}

overlay_p_legend_labels <- function(keys) {
  out <- keys
  out <- gsub("Onset asynchrony", "Onset", out, fixed = TRUE)
  out <- gsub("Offset asynchrony", "Offset", out, fixed = TRUE)
  out
}

# Bach = warm (bright red / burnt orange-red);
# Mendelssohn = cool (bright purple / blue-violet). Saturated for white backgrounds.
piece_id_colours <- c(
  "542a" = "#FF3A2F",
  "542b" = "#C65314",
  "MI" = "#C13AFF",
  "MIV" = "#5F56D6"
)

# Organs: named scales so factor level order cannot swap colour/shape.
# E = Emmanuel; Q = Queens'. Do not expand these codes any other way.
# Q = ggplot default red circle; E = ggplot default teal triangle.
organ_id_colours <- c(
  "E" = "#00BFC4",
  "Q" = "#F8766D"
)
organ_id_shapes <- c(
  "E" = 17,
  "Q" = 16
)
organ_id_labels <- c(
  "E" = "Emmanuel",
  "Q" = "Queens'"
)

scale_colour_organ <- function(...) {
  ggplot2::scale_colour_manual(
    values = organ_id_colours, labels = organ_id_labels, drop = FALSE, ...
  )
}

scale_fill_organ <- function(...) {
  ggplot2::scale_fill_manual(
    values = organ_id_colours, labels = organ_id_labels, drop = FALSE, ...
  )
}

scale_shape_organ <- function(...) {
  ggplot2::scale_shape_manual(
    values = organ_id_shapes, labels = organ_id_labels, drop = FALSE, ...
  )
}

playing_technique_from_outcome <- function(outcome) {
  key <- as.character(outcome[[1]])
  if (grepl("asynchron", key, ignore.case = TRUE) && grepl("offset", key, ignore.case = TRUE)) {
    return("Offset asynchrony")
  }
  if (grepl("asynchron", key, ignore.case = TRUE) && grepl("onset", key, ignore.case = TRUE)) {
    return("Onset asynchrony")
  }
  if (grepl("articulat", key, ignore.case = TRUE)) {
    return("Articulation")
  }
  if (grepl("ibi", key, ignore.case = TRUE)) {
    return("IBI")
  }
  if (grepl("ioi", key, ignore.case = TRUE)) {
    return("IOI")
  }
  if (grepl("timing", key, ignore.case = TRUE)) {
    return("IOI")
  }
  NA_character_
}

playing_technique_colour <- function(outcome) {
  tech <- playing_technique_from_outcome(outcome)
  if (is.na(tech)) {
    return("grey15")
  }
  unname(playing_technique_colours[[tech]])
}
