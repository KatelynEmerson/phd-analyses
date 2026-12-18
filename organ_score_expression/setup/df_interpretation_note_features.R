source("setup/_interpretation_note_features.R")

# Builds the single interpretation table:
# - input/df_interpretation_note_features.parquet
#   One row per score note in one take-1 E/Q performance. Default pieces:
#   542a, 542b, MendelssohnI, MendelssohnIV. Filter with performer, movement
#   (542a / 542b / MI / MIV), organ, and take_number.
#   Unmatched notes stay as rows with NA performed values.
#   Read with read_interpretation_note_features(columns = ...) so a script
#   loads only the columns it needs.
# - input/df_interpretation_note_annotations.csv
#   Narrow provenance table for derived annotations joined into the wide table.
#
# The previous-bar IBI shape threshold is fit once on all four pieces, then
# each piece is built on its own. Stages are cached in input/cache/ and
# reused when the files that stage reads are unchanged.
#   Rscript setup/df_interpretation_note_features.R --force
#   Rscript setup/df_interpretation_note_features.R --force-stages=ibi_shape_fit,base_542a
# From R, after this file has been sourced and the build has already run:
#   build_interpretation_note_features(force = TRUE)

interpretation_script_options <- function() {
  cmd <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", grep("^--file=", cmd, value = TRUE))
  is_this <- any(grepl("df_interpretation_note_features\\.R$", file_arg))
  if (!is_this) {
    return(list(force = FALSE, force_stages = character()))
  }
  trailing <- commandArgs(trailingOnly = TRUE)
  stage_arg <- grep("^--force-stages=", trailing, value = TRUE)
  force_stages <- character()
  if (length(stage_arg) > 0) {
    force_stages <- strsplit(
      sub("^--force-stages=", "", stage_arg[[1]]),
      ",",
      fixed = TRUE
    )[[1]]
    force_stages <- force_stages[nzchar(force_stages)]
  }
  list(
    force = "--force" %in% trailing,
    force_stages = force_stages
  )
}

interpretation_script_opts <- interpretation_script_options()
interpretation_note_features <- build_interpretation_note_features(
  force = interpretation_script_opts$force,
  force_stages = interpretation_script_opts$force_stages
)

write_interpretation_note_features(
  interpretation_note_features$features,
  interpretation_note_features$annotations
)

invisible(interpretation_note_features)
