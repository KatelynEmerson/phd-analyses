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
# Qualitative evidence scaffolding for case-study work.
#
# Run from the project root:
#   Rscript analyses/qualitative_evidence.R
#
# Raw interview and reflection files stay outside this repo. This script records
# source metadata, reads the pinned NVivo QDPX, and joins coded excerpts to OLS
# summaries. It does not copy transcripts.

suppressPackageStartupMessages({
  library(tidyverse)
  library(xml2)
})

source("tools/pins.R")
source("tools/output_paths.R")
source("tools/performer_demographics.R")
source("analyses/_nvivo.R")

qualitative_root <- function() {
  # Pseudonymised copy beside this repo (1 Dec 2026). The original iCloud
  # folder holds names; agents must not read it (see ../AGENTS.md).
  root <- Sys.getenv("PHD_DATA_COLLECTION_ROOT", file.path("..", "interviews"))
  normalizePath(root, mustWork = TRUE)
}

reflection_path <- function() {
  path <- Sys.getenv("QUAL_REFLECTIONS_PATH", unset = "")
  if (!nzchar(path)) stop("Not pseudonymised: this source holds participant names, so it has no default in phd_pseudonymised (see ../AGENTS.md). KE can set QUAL_REFLECTIONS_PATH on her own machine to run this step.", call. = FALSE)
  path
}

qual_input_path <- function(file) {
  file.path("input", "qualitative", file)
}

source_hash <- function(path) {
  if (!file.exists(path)) {
    return(NA_character_)
  }
  unname(tools::md5sum(path))
}

path_ext <- function(path) {
  tolower(tools::file_ext(path))
}

path_slug <- function(x) {
  x %>%
    str_replace_all("[^A-Za-z0-9]+", "_") %>%
    str_replace_all("^_|_$", "")
}

infer_organ <- function(path) {
  name <- basename(path)
  case_when(
    str_detect(name, "(^|[_ -])E([_ -]|$)") ~ "E",
    str_detect(name, "(^|[_ -])Q([_ -]|$)") ~ "Q",
    TRUE ~ NA_character_
  )
}

infer_piece <- function(path) {
  name <- tolower(basename(path))
  case_when(
    str_detect(name, "bach") ~ "Bach",
    str_detect(name, "mendelssohn|mendel") ~ "Mendelssohn",
    TRUE ~ NA_character_
  )
}

infer_interview_type <- function(path) {
  bits <- tolower(path)
  name <- tolower(basename(path))
  case_when(
    str_detect(bits, "post[-_ ]?play|between pieces|post-playing") ~ "post_play",
    str_detect(bits, "main interview|interview main|interview/.*interview main") ~ "main",
    str_detect(name, "reflection") ~ "researcher_reflection",
    TRUE ~ "interview"
  )
}

infer_performer <- function(path, root) {
  rel <- if (startsWith(path, root)) {
    str_remove(substring(path, nchar(root) + 1L), "^/")
  } else {
    path
  }
  top <- str_split(rel, "/", simplify = TRUE)[, 1]
  if (top == "Interviews") {
    stem <- tools::file_path_sans_ext(basename(path))
    return(str_remove(stem, "_.*$"))
  }
  top
}

inventory_interview_sources <- function(root = qualitative_root()) {
  if (!dir.exists(root)) {
    warning("Qualitative root does not exist: ", root, call. = FALSE)
    return(tibble())
  }

  paths <- list.files(root, recursive = TRUE, full.names = TRUE, all.files = FALSE)
  paths <- paths[!file.info(paths)$isdir]
  keep_ext <- c("txt", "docx", "rtf", "pdf")
  paths <- paths[path_ext(paths) %in% keep_ext]
  paths <- paths[!str_detect(paths, "/Paperwork/")]
  paths <- paths[!str_detect(basename(paths), regex("consent|survey|marked", ignore_case = TRUE))]

  tibble(source_path = paths) %>%
    mutate(
      flat_main = dirname(source_path) == file.path(root, "Interviews"),
      performer = map_chr(source_path, infer_performer, root = root),
      source_type = "performer_interview",
      interview_type = if_else(flat_main, "main", map_chr(source_path, infer_interview_type)),
      piece = map_chr(source_path, infer_piece),
      organ = map_chr(source_path, infer_organ),
      file_type = path_ext(source_path),
      hash = map_chr(source_path, source_hash),
      notes = case_when(
        flat_main ~ "flat main-interview bundle",
        str_detect(source_path, "/Interview(s)?/") ~ "per-player interview folder",
        TRUE ~ "candidate qualitative source"
      ),
      source_id = paste0(
        "src_",
        str_to_lower(path_slug(paste(
          performer,
          interview_type,
          replace_na(organ, "all"),
          replace_na(piece, "all"),
          basename(source_path)
        )))
      )
    ) %>%
    select(
      source_id, performer, source_type, interview_type, piece, organ,
      source_path, file_type, hash, notes
    ) %>%
    arrange(performer, interview_type, organ, piece, source_path)
}

inventory_reflection_source <- function(path = reflection_path()) {
  if (!file.exists(path)) {
    return(tibble())
  }
  tibble(
    source_id = "src_researcher_reflections",
    performer = NA_character_,
    source_type = "researcher_reflection",
    interview_type = "researcher_reflection",
    piece = NA_character_,
    organ = NA_character_,
    source_path = path,
    file_type = path_ext(path),
    hash = source_hash(path),
    notes = "researcher memo; not participant evidence"
  )
}

read_qual_csv <- function(file, col_types = cols(.default = col_character())) {
  path <- qual_input_path(file)
  if (!file.exists(path)) {
    stop("Missing qualitative input: ", path, call. = FALSE)
  }
  read_csv(path, col_types = col_types, show_col_types = FALSE)
}

collapse_nonempty <- function(x, sep = "; ") {
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x) == 0) {
    return(NA_character_)
  }
  paste(x, collapse = sep)
}

xml_unescape <- function(x) {
  x %>%
    str_replace_all("&amp;", "&") %>%
    str_replace_all("&lt;", "<") %>%
    str_replace_all("&gt;", ">") %>%
    str_replace_all("&quot;", "\"") %>%
    str_replace_all("&apos;", "'")
}

read_text_units <- function(path, file_type) {
  if (!file.exists(path)) {
    return(tibble(line_number = integer(), text = character()))
  }

  units <- switch(
    file_type,
    txt = readLines(path, warn = FALSE, encoding = "UTF-8"),
    rtf = readLines(path, warn = FALSE, encoding = "UTF-8"),
    docx = {
      tmp <- tempfile("docx_text_")
      dir.create(tmp)
      on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
      ok <- tryCatch({
        utils::unzip(path, files = "word/document.xml", exdir = tmp, junkpaths = FALSE)
        TRUE
      }, error = function(e) FALSE)
      if (!ok) {
        character()
      } else {
        xml <- paste(
          readLines(file.path(tmp, "word", "document.xml"), warn = FALSE),
          collapse = "\n"
        )
        str_split(xml, "</w:p>", simplify = FALSE)[[1]] %>%
          str_replace_all("<w:tab\\s*/>", " ") %>%
          str_replace_all("<[^>]+>", "") %>%
          xml_unescape()
      }
    },
    character()
  )

  tibble(text = units) %>%
    mutate(text = str_squish(text)) %>%
    filter(nzchar(text)) %>%
    mutate(line_number = row_number()) %>%
    select(line_number, text)
}

keyword_candidates <- function(inventory, codebook) {
  searchable_sources <- inventory %>%
    filter(source_type == "performer_interview", file_type %in% c("txt", "docx", "rtf"))

  keywords <- codebook %>%
    select(code, label, axis, related_family, related_term, search_keywords) %>%
    separate_rows(search_keywords, sep = ";") %>%
    mutate(keyword = str_squish(search_keywords)) %>%
    filter(nzchar(keyword)) %>%
    select(-search_keywords)

  if (nrow(searchable_sources) == 0 || nrow(keywords) == 0) {
    return(tibble())
  }

  rows <- pmap(searchable_sources, function(...) {
    source <- tibble(...)
    units <- read_text_units(source$source_path, source$file_type)
    if (nrow(units) == 0) {
      return(tibble())
    }
    matches <- crossing(units, keywords) %>%
      filter(str_detect(text, fixed(keyword, ignore_case = TRUE))) %>%
      mutate(
        source_id = source$source_id,
        performer = source$performer,
        source_type = source$source_type,
        interview_type = source$interview_type,
        piece = source$piece,
        organ = source$organ,
        source_path = source$source_path,
        excerpt = str_trunc(text, 500)
      ) %>%
      select(
        source_id, performer, source_type, interview_type, piece, organ,
        code, label, axis, related_family, related_term, keyword,
        line_number, excerpt, source_path
      )
    matches
  })

  bind_rows(rows) %>%
    mutate(
      candidate_id = paste0(
        "cand_",
        str_to_lower(path_slug(paste(source_id, code, keyword, line_number)))
      )
    ) %>%
    select(candidate_id, everything()) %>%
    arrange(performer, source_id, axis, code, line_number, keyword)
}

qual_source_inventory <- bind_rows(
  inventory_interview_sources(),
  inventory_reflection_source()
)

write_csv(
  qual_source_inventory,
  output_path("qualitative", "summaries", "qual_transcript_inventory.csv")
)

assert_nvivo_pin()
nvivo <- load_nvivo_coding()
write_csv(
  nvivo$project,
  output_path("qualitative", "summaries", "nvivo_project.csv")
)
write_csv(
  nvivo$codes %>% arrange(nvivo_code),
  output_path("qualitative", "summaries", "nvivo_codes.csv")
)
write_csv(
  nvivo$sources %>% arrange(performer, interview_type, organ, piece, source_name),
  output_path("qualitative", "summaries", "nvivo_sources.csv")
)
write_csv(
  nvivo$codings %>% arrange(performer, interview_type, nvivo_code, start_pos),
  output_path("qualitative", "summaries", "nvivo_codings.csv")
)
write_csv(
  nvivo$codings %>%
    count(performer, nvivo_code, qual_code, related_family, related_term, sort = TRUE),
  output_path("qualitative", "summaries", "nvivo_code_counts.csv")
)

codebook <- read_qual_csv("qual_codebook.csv")
references <- read_qual_csv("qual_references.csv")
reflections <- read_qual_csv("qual_researcher_reflections.csv")
keyword_hits <- keyword_candidates(qual_source_inventory, codebook)

write_csv(
  codebook %>% arrange(axis, code),
  output_path("qualitative", "summaries", "qual_codebook.csv")
)
write_csv(
  reflections %>% arrange(code, reflection_id),
  output_path("qualitative", "summaries", "qual_researcher_reflections.csv")
)
write_csv(
  keyword_hits,
  output_path("qualitative", "summaries", "qual_keyword_candidates.csv")
)
write_csv(
  keyword_hits %>%
    filter(axis == "regression") %>%
    count(performer, code, label, related_family, related_term, sort = TRUE),
  output_path("qualitative", "summaries", "qual_predictor_keyword_counts.csv")
)

levels <- read_csv(
  output_path("performer_ols_maps", "summaries", "performer_ols_level_consistency.csv"),
  show_col_types = FALSE
)
key_terms <- read_csv(
  output_path("performer_ols_maps", "summaries", "performer_ols_key_term_means.csv"),
  show_col_types = FALSE
)
beta_stability <- read_csv(
  output_path("performer_ols_maps", "summaries", "performer_ols_beta_stability.csv"),
  show_col_types = FALSE
)

qual_counts <- references %>%
  filter(!is.na(performer), nzchar(performer)) %>%
  group_by(performer) %>%
  summarise(
    n_qual_references = n(),
    qual_codes = collapse_nonempty(code),
    evidence_roles = collapse_nonempty(evidence_role),
    .groups = "drop"
  )

nvivo_counts <- nvivo$codings %>%
  group_by(performer) %>%
  summarise(
    n_nvivo_codings = n(),
    n_nvivo_sources = n_distinct(source_guid),
    nvivo_codes = collapse_nonempty(nvivo_code),
    last_nvivo_coded_at = max(coded_at, na.rm = TRUE),
    .groups = "drop"
  )

reflection_counts <- reflections %>%
  filter(status == "performer_note", !is.na(performer), nzchar(performer)) %>%
  group_by(performer) %>%
  summarise(
    n_researcher_notes = n(),
    researcher_note_codes = collapse_nonempty(code),
    .groups = "drop"
  )

level_summary <- levels %>%
  group_by(performer) %>%
  summarise(
    level_patterns = collapse_nonempty(paste(family, category, sep = ": ")),
    .groups = "drop"
  )

key_summary <- key_terms %>%
  group_by(performer) %>%
  summarise(
    key_term_profile = collapse_nonempty(sprintf(
      "%s %s %.2f (%s/%s +)",
      family_lab, term_lab, mean_over_sd, n_pos, n_pieces
    )),
    .groups = "drop"
  )

stability_summary <- beta_stability %>%
  group_by(performer) %>%
  summarise(
    beta_stability = collapse_nonempty(sprintf(
      "%s mean r %.2f, min r %.2f",
      family_lab, mean_cor, min_cor
    )),
    .groups = "drop"
  )

performers <- load_performer_demographics() %>%
  distinct(performer, Name) %>%
  arrange(performer)

briefing <- performers %>%
  left_join(level_summary, by = "performer") %>%
  left_join(key_summary, by = "performer") %>%
  left_join(stability_summary, by = "performer") %>%
  left_join(qual_counts, by = "performer") %>%
  left_join(nvivo_counts, by = "performer") %>%
  left_join(reflection_counts, by = "performer") %>%
  mutate(
    n_qual_references = replace_na(n_qual_references, 0L),
    n_nvivo_codings = replace_na(n_nvivo_codings, 0L),
    n_researcher_notes = replace_na(n_researcher_notes, 0L),
    case_study_prompt = case_when(
      n_researcher_notes > 0 & n_nvivo_codings > 0 ~
        "Read researcher notes and NVivo-coded excerpts against the OLS profile.",
      n_nvivo_codings > 0 ~ "Read NVivo-coded excerpts against the OLS profile.",
      n_qual_references > 0 ~ "Review curated qualitative references against OLS profile.",
      TRUE ~ "Add curated interview excerpts for predictor-linked and reflection-led themes."
    )
  )

write_csv(
  briefing,
  output_path("qualitative", "summaries", "qual_case_study_briefing.csv")
)

message(
  "Wrote qualitative source inventory, NVivo coding (",
  nvivo$project$n_codings, " applications, ",
  nvivo$project$n_sources, " sources), codebook, keyword candidates, ",
  "predictor keyword counts, reflections, and case-study briefing."
)
