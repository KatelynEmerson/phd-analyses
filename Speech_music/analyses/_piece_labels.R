# Reader-facing piece names. Joins and stored codes stay 542a and 542b.

piece_display_label <- function(x) {
  x <- as.character(x)
  x <- gsub("542a", "Fantasia", x, fixed = TRUE)
  x <- gsub("542b", "Fugue", x, fixed = TRUE)
  x
}

label_piece_frame <- function(df) {
  cols <- intersect(
    names(df),
    c("movement", "movement_a", "movement_b", "movement_group", "pair")
  )
  for (col in cols) {
    df[[col]] <- piece_display_label(df[[col]])
  }
  df
}

write_piece_csv <- function(df, path, ...) {
  readr::write_csv(label_piece_frame(df), path, ...)
}
