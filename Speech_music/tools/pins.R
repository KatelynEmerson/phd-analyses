# Explicit pins against organ_score_expression and the speech workbooks.
# Analyses call assert_pins() for the score table. Speech comparisons also
# call assert_speech_pin(). They never copy files.
# Refresh only by running tools/update_model_pin.R, tools/update_table_pin.R,
# tools/update_speech_pin.R, or tools/update_nvivo_pin.R.

MODEL_PIN_PATH <- "vendor/MODEL_PIN"
TABLE_PIN_PATH <- "vendor/TABLE_PIN"
SPEECH_PIN_PATH <- "vendor/SPEECH_PIN"
NVIVO_PIN_PATH <- "vendor/NVIVO_PIN"

speech_pin_workbooks <- c(
  "prose.xlsx",
  "poetry.xlsx",
  "french.xlsx",
  "german.xlsx",
  "italian.xlsx",
  "korean.xlsx",
  "swedish.xlsx",
  "chinese.xlsx"
)

model_pin_files <- c(
  "_score_feature_v1_helpers.R" = "vendor/organ_score_expression/_score_feature_v1_helpers.R",
  "score_feature_v1_contract.R" = "vendor/organ_score_expression/score_feature_v1_contract.R",
  "playing_technique_colours.R" = "tools/playing_technique_colours.R",
  "performer_demographics.R" = "tools/performer_demographics.R",
  "performers_spreadsheet.csv" = "input/performers_spreadsheet.csv"
)

model_pin_sources <- c(
  "_score_feature_v1_helpers.R" = "analyses/_score_feature_v1_helpers.R",
  "score_feature_v1_contract.R" = "analyses/score_feature_v1_contract.R",
  "playing_technique_colours.R" = "tools/playing_technique_colours.R",
  "performer_demographics.R" = "tools/performer_demographics.R",
  "performers_spreadsheet.csv" = "input/performers_spreadsheet.csv"
)

file_sha256 <- function(path) {
  if (!file.exists(path)) {
    stop("Missing file: ", path, call. = FALSE)
  }
  line <- system(paste("shasum -a 256", shQuote(path)), intern = TRUE)
  if (!is.null(attr(line, "status")) && attr(line, "status") != 0) {
    stop("shasum failed for ", path, call. = FALSE)
  }
  strsplit(line, " ", fixed = TRUE)[[1]][1]
}

# Hash the cell values as UTF-8 CSV, not the parquet bytes and not serialize().
# serialize() changes with the R and arrow versions. A rewrite can change
# compression metadata and dictionary encoding while leaving every cell the
# same, and this hash still matches. The CSV is a plain data.frame: no
# attributes, factors as their labels, numbers from sprintf("%.17g") with
# missing values written as NA, columns and rows sorted, no row names.
.parquet_cell_text_7pin <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (inherits(x, "integer64")) {
    y <- as.character(x)
    y[is.na(y)] <- "NA"
    return(enc2utf8(y))
  }
  attributes(x) <- NULL
  if (is.list(x)) {
    stop("The note table has a list column, which this pin cannot hash.", call. = FALSE)
  }
  if (is.numeric(x)) {
    out <- rep("NA", length(x))
    finite <- is.finite(x)
    out[finite] <- sprintf("%.17g", x[finite])
    inf <- !is.na(x) & is.infinite(x)
    out[inf] <- ifelse(x[inf] > 0, "Inf", "-Inf")
    out[is.nan(x)] <- "NaN"
    return(out)
  }
  if (is.logical(x)) {
    return(ifelse(is.na(x), "NA", ifelse(x, "TRUE", "FALSE")))
  }
  y <- as.character(x)
  y[is.na(y)] <- "NA"
  enc2utf8(y)
}

parquet_contents_sha256 <- function(path) {
  if (!file.exists(path)) {
    stop("Missing file: ", path, call. = FALSE)
  }
  raw <- as.data.frame(arrow::read_parquet(path), stringsAsFactors = FALSE)
  nms <- sort(names(raw), method = "radix")
  cols <- lapply(nms, function(nm) .parquet_cell_text_7pin(raw[[nm]]))
  names(cols) <- nms
  df <- as.data.frame(cols, stringsAsFactors = FALSE, optional = TRUE, check.names = FALSE)
  ord <- do.call(order, c(df, list(na.last = TRUE, method = "radix")))
  df <- df[ord, , drop = FALSE]
  row.names(df) <- NULL
  raw_path <- tempfile(fileext = ".csv")
  on.exit(unlink(raw_path), add = TRUE)
  quoted <- lapply(df, function(col) paste0('"', gsub('"', '""', col, fixed = TRUE), '"'))
  lines <- c(
    paste0('"', gsub('"', '""', names(df), fixed = TRUE), '"', collapse = ","),
    do.call(paste, c(unname(quoted), list(sep = ",")))
  )
  con <- file(raw_path, open = "wb")
  writeLines(lines, con, useBytes = TRUE)
  close(con)
  file_sha256(raw_path)
}

score_expression_root <- function() {
  root <- Sys.getenv("ORGAN_SCORE_EXPRESSION_ROOT", unset = "")
  if (!nzchar(root)) {
    root <- "../organ_score_expression"
  }
  normalizePath(root, mustWork = TRUE)
}

speech_analyses_root <- function() {
  root <- Sys.getenv("SPEECH_ANALYSES_ROOT", unset = "")
  if (!nzchar(root)) {
    root <- "../speech_analyses"
  }
  normalizePath(root, mustWork = TRUE)
}

nvivo_qdpx_path <- function() {
  path <- Sys.getenv("NVIVO_QDPX_PATH", unset = "")
  if (!nzchar(path)) stop("Not pseudonymised: this source holds participant names, so it has no default in phd_pseudonymised (see ../AGENTS.md). KE can set NVIVO_QDPX_PATH on her own machine to run this step.", call. = FALSE)
  normalizePath(path, mustWork = TRUE)
}

read_pin_lines <- function(path) {
  if (!file.exists(path)) {
    stop("Missing pin: ", path, ". Run the matching tools/update_*_pin.R.", call. = FALSE)
  }
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  parts <- strsplit(lines, ": ", fixed = TRUE)
  keys <- vapply(parts, function(x) x[[1]], character(1))
  vals <- vapply(parts, function(x) paste(x[-1], collapse = ": "), character(1))
  stats::setNames(vals, keys)
}

write_model_pin <- function(root) {
  # root is the source folder passed by tools/update_model_pin.R.
  # The pin records file hashes, not a git commit.
  hashes <- vapply(model_pin_files, file_sha256, character(1))
  lines <- paste(names(hashes), hashes, sep = ": ")
  dir.create(dirname(MODEL_PIN_PATH), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, MODEL_PIN_PATH)
  invisible(lines)
}

write_table_pin <- function(root) {
  parquet <- file.path(root, "input", "df_interpretation_note_features.parquet")
  digest <- parquet_contents_sha256(parquet)
  dir.create(dirname(TABLE_PIN_PATH), recursive = TRUE, showWarnings = FALSE)
  writeLines(paste("parquet_sha256:", digest), TABLE_PIN_PATH)
  invisible(digest)
}

write_nvivo_pin <- function(path = nvivo_qdpx_path()) {
  digest <- file_sha256(path)
  lines <- c(
    paste("qdpx_sha256:", digest),
    paste("qdpx_name:", basename(path))
  )
  dir.create(dirname(NVIVO_PIN_PATH), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, NVIVO_PIN_PATH)
  invisible(lines)
}

write_speech_pin <- function(root) {
  hashes <- stats::setNames(
    vapply(
      speech_pin_workbooks,
      function(name) file_sha256(file.path(root, "input", name)),
      character(1),
      USE.NAMES = FALSE
    ),
    speech_pin_workbooks
  )
  lines <- paste(names(hashes), hashes, sep = ": ")
  dir.create(dirname(SPEECH_PIN_PATH), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, SPEECH_PIN_PATH)
  invisible(lines)
}

assert_model_pin <- function(root = NULL) {
  pin <- read_pin_lines(MODEL_PIN_PATH)
  for (name in names(model_pin_files)) {
    got <- file_sha256(model_pin_files[[name]])
    if (is.na(pin[name]) || got != unname(pin[name])) {
      stop(
        "Vendored ", name, " does not match vendor/MODEL_PIN. ",
        "Do not hand-edit vendored files. Run tools/update_model_pin.R ",
        "only when you mean to take a new contract.",
        call. = FALSE
      )
    }
  }
  if (is.null(root)) {
    root <- tryCatch(score_expression_root(), error = function(e) NULL)
  }
  if (is.null(root)) {
    return(invisible(pin))
  }
  for (name in names(model_pin_sources)) {
    src <- file_sha256(file.path(root, model_pin_sources[[name]]))
    if (src != unname(pin[name])) {
      stop(
        "Sibling ", model_pin_sources[[name]],
        " differs from vendor/MODEL_PIN. ",
        "Run tools/update_model_pin.R when you mean to take that change.",
        call. = FALSE
      )
    }
  }
  invisible(pin)
}

assert_table_pin <- function(root = score_expression_root()) {
  pin <- read_pin_lines(TABLE_PIN_PATH)
  parquet <- file.path(root, "input", "df_interpretation_note_features.parquet")
  got <- parquet_contents_sha256(parquet)
  if (is.na(pin["parquet_sha256"]) || got != unname(pin["parquet_sha256"])) {
    stop(
      "The note table's sorted contents do not match vendor/TABLE_PIN. ",
      "A rebuild in organ_score_expression does not flow through until you run ",
      "tools/update_table_pin.R.",
      call. = FALSE
    )
  }
  invisible(got)
}

assert_nvivo_pin <- function(path = nvivo_qdpx_path()) {
  pin <- read_pin_lines(NVIVO_PIN_PATH)
  got <- file_sha256(path)
  if (is.na(pin["qdpx_sha256"]) || got != unname(pin["qdpx_sha256"])) {
    stop(
      "The NVivo QDPX does not match vendor/NVIVO_PIN. ",
      "A new coding export does not flow through until you run ",
      "tools/update_nvivo_pin.R.",
      call. = FALSE
    )
  }
  invisible(got)
}

assert_speech_pin <- function(root = speech_analyses_root()) {
  pin <- read_pin_lines(SPEECH_PIN_PATH)
  for (name in speech_pin_workbooks) {
    got <- file_sha256(file.path(root, "input", name))
    if (is.na(pin[name]) || got != unname(pin[name])) {
      stop(
        "Speech workbook ", name, " does not match vendor/SPEECH_PIN. ",
        "A change in speech_analyses does not flow through until you run ",
        "tools/update_speech_pin.R.",
        call. = FALSE
      )
    }
  }
  invisible(pin)
}

assert_pins <- function() {
  root <- score_expression_root()
  assert_model_pin(root)
  assert_table_pin(root)
  invisible(root)
}
