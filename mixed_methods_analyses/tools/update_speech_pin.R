# Record hashes of the speech workbooks in the sibling speech_analyses repo.
# Run from the mixed_methods_analyses root when you mean to take a new speech table:
#   Rscript tools/update_speech_pin.R
#
# Does not copy the xlsx files. Analyses read them via SPEECH_ANALYSES_ROOT
# (default ../speech_analyses).

source("tools/pins.R")

root <- speech_analyses_root()
lines <- write_speech_pin(root)
message(paste(lines, collapse = "\n"))
message("Wrote ", SPEECH_PIN_PATH)
