# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"). CSV readers would otherwise
# parse them as numbers (1-30), which breaks joins, filters, and file names.
.pseudo_id_cols <- c("performer", "player", "performers", "dropped_performer", "leave_one_out_most_influential", "largest_departure", "largest_mismatch", "strongest_negative", "strongest_positive", "source_name")
.pseudo_fix_ids <- function(d) {
  if (!is.data.frame(d)) return(d)
  for (col in intersect(names(d), .pseudo_id_cols)) {
    x <- d[[col]]
    if (is.numeric(x)) d[[col]] <- ifelse(is.na(x), NA_character_, sprintf("%02d", as.integer(round(x))))
  }
  d
}
read_csv <- function(...) .pseudo_fix_ids(readr::read_csv(...))
read_tsv <- function(...) .pseudo_fix_ids(readr::read_tsv(...))
read.csv <- function(...) .pseudo_fix_ids(utils::read.csv(...))
read.delim <- function(...) .pseudo_fix_ids(utils::read.delim(...))
fread <- function(...) .pseudo_fix_ids(data.table::fread(...))
# -----------------------------------------------------------------------------
# NVivo REFI-QDA export (QDPX). Do not copy the package or its source
# transcripts into this repo. Read via NVIVO_QDPX_PATH.
#
# Character offsets are 0-based, end exclusive (REFI-QDA / Python slice).

NVIVO_EXCERPT_MAX <- 400L

read_zip_bytes <- function(zip_path, inner) {
  con <- unz(zip_path, inner, open = "rb")
  on.exit(close(con), add = TRUE)
  readBin(con, what = "raw", n = 30e6)
}

read_zip_utf8 <- function(zip_path, inner) {
  raw <- read_zip_bytes(zip_path, inner)
  if (length(raw) >= 3L && raw[1] == as.raw(0xef) && raw[2] == as.raw(0xbb) &&
      raw[3] == as.raw(0xbf)) {
    raw <- raw[-(1:3)]
  }
  iconv(rawToChar(raw), from = "UTF-8", to = "UTF-8")
}

nvivo_infer_performer <- function(name) {
  bits <- strsplit(as.character(name), "[_ ]", perl = TRUE)[[1]]
  bits[[1]]
}

nvivo_infer_interview_type <- function(name) {
  n <- tolower(as.character(name))
  if (grepl("post[-_ ]?play|between", n)) {
    "post_play"
  } else {
    "main"
  }
}

nvivo_infer_organ <- function(name) {
  n <- as.character(name)
  if (grepl("(^|[_ -])E([_ -]|$)", n)) {
    "E"
  } else if (grepl("(^|[_ -])Q([_ -]|$)", n)) {
    "Q"
  } else {
    NA_character_
  }
}

nvivo_infer_piece <- function(name) {
  n <- tolower(as.character(name))
  if (grepl("bach", n)) {
    "Bach"
  } else if (grepl("mendelssohn|mendel", n)) {
    "Mendelssohn"
  } else {
    NA_character_
  }
}

nvivo_excerpt <- function(text, start0, end0, max_chars = NVIVO_EXCERPT_MAX) {
  if (!nzchar(text) || is.na(start0) || is.na(end0)) {
    return(NA_character_)
  }
  start1 <- as.integer(start0) + 1L
  end1 <- as.integer(end0)
  n <- nchar(text, type = "chars")
  start1 <- max(1L, min(start1, n + 1L))
  end1 <- max(0L, min(end1, n))
  if (end1 < start1) {
    return(NA_character_)
  }
  out <- substr(text, start1, end1)
  out <- stringr::str_squish(out)
  if (nchar(out) > max_chars) {
    out <- paste0(substr(out, 1L, max_chars - 1L), "…")
  }
  out
}

read_nvivo_code_map <- function() {
  path <- file.path("input", "qualitative", "nvivo_code_map.csv")
  if (!file.exists(path)) {
    return(tibble(nvivo_code = character(), qual_code = character()))
  }
  read_csv(path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
}

load_nvivo_project <- function(path = nvivo_qdpx_path()) {
  raw_qde <- read_zip_bytes(path, "project.qde")
  doc <- xml2::read_xml(raw_qde)
  project <- xml2::xml_find_first(doc, "/*[local-name()='Project']")
  list(
    path = path,
    name = xml2::xml_attr(project, "name"),
    origin = xml2::xml_attr(project, "origin"),
    created = xml2::xml_attr(project, "creationDateTime"),
    modified = xml2::xml_attr(project, "modifiedDateTime"),
    doc = doc
  )
}

nvivo_codes <- function(doc) {
  nodes <- xml2::xml_find_all(doc, "//*[local-name()='CodeBook']/*[local-name()='Codes']/*[local-name()='Code']")
  tibble(
    code_guid = xml2::xml_attr(nodes, "guid"),
    nvivo_code = xml2::xml_attr(nodes, "name"),
    color = xml2::xml_attr(nodes, "color"),
    description = vapply(
      nodes,
      function(n) {
        d <- xml2::xml_find_first(n, "*[local-name()='Description']")
        if (length(d) == 0) {
          NA_character_
        } else {
          xml2::xml_text(d)
        }
      },
      character(1)
    )
  )
}

nvivo_codings <- function(doc, zip_path, codes) {
  sources <- xml2::xml_find_all(doc, "//*[local-name()='TextSource']")
  code_lookup <- stats::setNames(codes$nvivo_code, codes$code_guid)
  rows <- lapply(sources, function(src) {
    src_name <- xml2::xml_attr(src, "name")
    src_guid <- xml2::xml_attr(src, "guid")
    plain <- xml2::xml_attr(src, "plainTextPath")
    inner <- sub("^internal://", "sources/", plain)
    text <- tryCatch(read_zip_utf8(zip_path, inner), error = function(e) "")
    sels <- xml2::xml_find_all(src, "*[local-name()='PlainTextSelection']")
    if (length(sels) == 0) {
      return(NULL)
    }
    lapply(sels, function(sel) {
      start0 <- as.integer(xml2::xml_attr(sel, "startPosition"))
      end0 <- as.integer(xml2::xml_attr(sel, "endPosition"))
      coded <- xml2::xml_find_all(sel, ".//*[local-name()='CodeRef']")
      if (length(coded) == 0) {
        return(NULL)
      }
      tibble(
        source_guid = src_guid,
        source_name = src_name,
        performer = nvivo_infer_performer(src_name),
        interview_type = nvivo_infer_interview_type(src_name),
        organ = nvivo_infer_organ(src_name),
        piece = nvivo_infer_piece(src_name),
        selection_guid = xml2::xml_attr(sel, "guid"),
        coded_at = xml2::xml_attr(sel, "creationDateTime"),
        start_pos = start0,
        end_pos = end0,
        code_guid = xml2::xml_attr(coded, "targetGUID"),
        nvivo_code = unname(code_lookup[xml2::xml_attr(coded, "targetGUID")]),
        excerpt = nvivo_excerpt(text, start0, end0)
      )
    })
  })
  bind_rows(rows)
}

load_nvivo_coding <- function(path = nvivo_qdpx_path()) {
  proj <- load_nvivo_project(path)
  codes <- nvivo_codes(proj$doc)
  map <- read_nvivo_code_map()
  codes <- codes %>%
    left_join(map, by = "nvivo_code")
  codings <- nvivo_codings(proj$doc, path, codes) %>%
    left_join(
      map %>% select(nvivo_code, any_of(c("qual_code", "related_family", "related_term"))),
      by = "nvivo_code"
    )
  sources <- codings %>%
    group_by(source_guid, source_name, performer, interview_type, organ, piece) %>%
    summarise(
      n_codings = n(),
      n_codes = n_distinct(nvivo_code),
      last_coded_at = max(coded_at, na.rm = TRUE),
      .groups = "drop"
    )
  list(
    project = tibble(
      qdpx_path = path,
      project_name = proj$name,
      origin = proj$origin,
      created = proj$created,
      modified = proj$modified,
      n_codes = nrow(codes),
      n_sources = n_distinct(codings$source_guid),
      n_codings = nrow(codings)
    ),
    codes = codes,
    sources = sources,
    codings = codings
  )
}
