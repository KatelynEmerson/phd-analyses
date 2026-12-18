# Copy the v1 contract from organ_score_expression and record the pin.
# Run from the mixed_methods_analyses root only when you mean to take a new formula,
# cut, or sign:
#   Rscript tools/update_model_pin.R

source("tools/pins.R")

root <- score_expression_root()
for (name in names(model_pin_files)) {
  dest <- model_pin_files[[name]]
  src <- file.path(root, model_pin_sources[[name]])
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(src, dest, overwrite = TRUE)) {
    stop("Could not copy ", src, call. = FALSE)
  }
}

lines <- write_model_pin(root)
message(paste(lines, collapse = "\n"))
message("Wrote ", MODEL_PIN_PATH)
