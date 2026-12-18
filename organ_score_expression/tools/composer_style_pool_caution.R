# Caution when pooling Bach (542a, 542b) with Mendelssohn (MI, MIV).
# Source from project root. Call warn_composer_style_pool() whenever a
# figure or table reports a single corpus mean across those pieces.

composer_style_pool_caution_caption <- function() {
  paste(
    "Caution: the pooled corpus trace averages Bach (542a, 542b) with",
    "Mendelssohn (MI, MIV). That confounds composer/style, especially",
    "articulation (Bach more detached / articulate; Mendelssohn more legato).",
    "Read the piece lines, or summarise Bach vs Mendelssohn separately;",
    "do not treat the corpus mean as a style-free hierarchy."
  )
}

warn_composer_style_pool <- function(what = "pooled corpus estimate") {
  message("CAUTION (", what, "): ", composer_style_pool_caution_caption())
}
