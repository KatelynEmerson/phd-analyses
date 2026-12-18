# Local outputs. Gitignored under output/.
#
# Layout is analysis, then artefact kind, then visualisation type for figures:
#
#   output/<analysis>/{models,summaries,figures/<viz-type>}/<file>
#
# Analyses: performer_ols, performer_ols_maps, performer_ols_organs,
# performer_ols_canonic, performer_pacing, qualitative,
# npvi (note-IOI and note_values),
# speech_music (the speech chapter, including scouts/ and earlier/).

output_path <- function(...) {
  path <- file.path("output", ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}
