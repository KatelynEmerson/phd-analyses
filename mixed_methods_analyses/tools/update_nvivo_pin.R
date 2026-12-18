# Record the hash of the NVivo REFI-QDA export. Run from the project root
# when you mean to take a new coding export:
#   Rscript tools/update_nvivo_pin.R
#
# Does not copy the .qdpx or its transcripts.

source("tools/pins.R")

path <- nvivo_qdpx_path()
lines <- write_nvivo_pin(path)
message(paste(lines, collapse = "\n"))
message("Wrote ", NVIVO_PIN_PATH)
