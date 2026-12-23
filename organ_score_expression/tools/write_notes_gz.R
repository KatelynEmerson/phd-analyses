# Write input/notes.csv.gz, the copy of the note table kept in this repository.
#
# It is input/notes.csv without birth_country, its last column. Country of birth
# is a personal detail and stays in the ORgAN dataset. No script reads it from
# notes.csv: scripts that need it take it from the questionnaire. Every other
# byte is unchanged.
#
# Rerun after any change to input/notes.csv, so that the two stay in step.
# Run from organ_score_expression:
#   Rscript tools/write_notes_gz.R

notes_path <- "input/notes.csv"
gz_path <- "input/notes.csv.gz"

lines <- readLines(notes_path, encoding = "UTF-8", warn = FALSE)
if (!endsWith(lines[[1]], ',"birth_country"')) {
  stop("birth_country is not the last column of ", notes_path, call. = FALSE)
}

last_field <- ',("[^"]*"|NA)$'
if (!all(grepl(last_field, lines, useBytes = TRUE))) {
  stop("Some rows of ", notes_path, " do not end in a birth_country field.", call. = FALSE)
}
kept <- sub(last_field, "", lines, useBytes = TRUE)

con <- gzfile(gz_path, open = "wb", compression = 9)
writeLines(kept, con, sep = "\n", useBytes = TRUE)
close(con)

# Read it back: same rows, and nothing gained or lost but the last field.
back <- readLines(gz_path, encoding = "UTF-8", warn = FALSE)
stopifnot(identical(length(back), length(lines)), all(back == kept))
message(
  "Wrote ", gz_path, ": ", format(length(back) - 1L, big.mark = ","), " notes, ",
  round(file.size(gz_path) / 1e6, 1), " MB"
)
