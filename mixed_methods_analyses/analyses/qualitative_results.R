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
# Jones & Friberg–style qualitative results from pinned NVivo coding.
#
# Run from the project root after qualitative_evidence.R:
#   Rscript analyses/qualitative_results.R
#
# There are no Likert ratings. Prevalence is n performers (of 30) with at least
# one application of a code, plus median applications among those coded.
# Same-span co-occurrence is multiple NVivo codes on the same source character
# offsets. Quotes are short performer excerpts; full transcripts stay outside.

suppressPackageStartupMessages({
  library(tidyverse)
})

source("analyses/_figure_file.R")
source("tools/output_paths.R")
source("tools/pins.R")

N_PERFORMERS <- 30L
QUOTE_MIN <- 70L
QUOTE_MAX <- 260L

INTERVIEWER_RE <- regex(
  paste0(
    "(Interviewer|[interviewer] \\u2026|[interviewer])",
    "(\\s+\\d{1,2}:\\d{2}(:\\d{2})?)?"
  ),
  ignore_case = TRUE
)
SPEAKER_LABEL_RE <- regex(
  "[A-Z][A-Za-z'\\-]+(?:\\s+[A-Z][A-Za-z'\\-]+){0,3}\\s+\\d{1,2}:\\d{2}(:\\d{2})?",
  ignore_case = FALSE
)

code_order <- c(
  "Timing", "Accent", "Articulation", "Instrument", "Metre", "Phrasing",
  "Performer agency", "Transitions", "Context (acoustic or room)", "Intuition"
)

assert_nvivo_pin()

codings_path <- output_path("qualitative", "summaries", "nvivo_codings.csv")
if (!file.exists(codings_path)) {
  stop(
    "Missing ", codings_path, ". Run Rscript analyses/qualitative_evidence.R first.",
    call. = FALSE
  )
}

codings <- read_csv(codings_path, show_col_types = FALSE) %>%
  mutate(
    nvivo_code = factor(nvivo_code, levels = code_order),
    interview_type = factor(interview_type, levels = c("main", "post_play"))
  )

performers <- sort(unique(codings$performer))
stopifnot(length(performers) == N_PERFORMERS)

fmt_names <- function(x, max_n = 40L) {
  x <- sort(unique(x))
  if (length(x) == 0L) {
    return("")
  }
  if (length(x) > max_n) {
    return(paste0(paste(x[seq_len(max_n)], collapse = ", "), ", \u2026"))
  }
  paste(x, collapse = ", ")
}

code_keywords <- c(
  Timing = "rubato|tempo|timing|slow|faster|pulse|wait",
  Accent = "accent|emphas|agogic|bring out",
  Articulation = "legato|staccato|detach|gap|overlap|touch|articulate",
  Instrument = "organ|instrument|stop|tracker|speech|temperament|Emmanuel|Queens",
  Metre = "beat|metre|meter|downbeat|bar |one and three|upbeat",
  Phrasing = "phrase|shape|peak|breath",
  `Performer agency` = "I (choose|chose|decide|decided|want|wanted)|my (own|way)|decision",
  Transitions = "transition|arrival|section|cadence|bridge",
  `Context (acoustic or room)` = "acoustic|room|chapel|echo|space|reverb",
  Intuition = "instinct|intuit|feel|gut|natural|spontaneous"
)

strip_speaker_chrome <- function(text) {
  text %>%
    str_replace_all(INTERVIEWER_RE, " ") %>%
    str_replace_all(SPEAKER_LABEL_RE, " ") %>%
    str_replace_all("\\[[^\\]]*\\]", " ") %>%
    str_replace_all("\\s+([.,;:])", "\\1") %>%
    str_replace_all("\\s+", " ") %>%
    str_squish()
}

is_prompt_sentence <- function(s) {
  str_detect(
    s,
    regex(
      paste0(
        "^(Did |Could you|Can you|What |How |And how |So to this|Starting at|",
        "there anything else|for example, beat|Do you think|Oh, have we asked|",
        "I'd love to see|How about |And when you )"
      ),
      ignore_case = TRUE
    )
  )
}

sentence_score <- function(s, nvivo_code = NA_character_) {
  kw <- unname(code_keywords[as.character(nvivo_code)[[1]]])
  n <- nchar(s)
  sc <- 0
  sc <- sc + if_else(str_detect(s, "\\b(I|I'm|I've|I'd|my)\\b"), 6, 0)
  sc <- sc + if_else(n >= QUOTE_MIN & n <= QUOTE_MAX, 4, 0)
  sc <- sc + if_else(!is.na(kw) & str_detect(s, regex(kw, ignore_case = TRUE)), 10, 0)
  sc <- sc - if_else(is_prompt_sentence(s), 12, 0)
  sc <- sc - if_else(str_detect(s, "\\?$") & !str_detect(s, "\\bI\\b"), 8, 0)
  sc <- sc - if_else(n < 40, 5, 0)
  sc <- sc - if_else(str_detect(s, "\u2026$"), 2, 0)
  unname(sc)
}

quote_candidate <- function(excerpt, nvivo_code = NA_character_) {
  cleaned <- strip_speaker_chrome(excerpt) %>%
    str_replace_all("^[[:punct:]\\s]+", "") %>%
    str_squish()
  sentences <- str_split(cleaned, "(?<=[.!?])\\s+")[[1]]
  sentences <- str_squish(sentences)
  sentences <- sentences[nzchar(sentences)]
  sentences <- sentences[!is_prompt_sentence(sentences)]
  if (length(sentences) == 0L) {
    return(cleaned)
  }
  scores <- map_dbl(sentences, sentence_score, nvivo_code = nvivo_code)
  start <- which.max(scores)
  acc <- sentences[[start]]
  if (start < length(sentences) && nchar(acc) < QUOTE_MIN) {
    acc <- paste(sentences[start], sentences[start + 1L])
  }
  if (nchar(acc) > QUOTE_MAX) {
    return(paste0(substr(acc, 1L, QUOTE_MAX - 1L), "\u2026"))
  }
  acc
}

score_quote <- function(text, interview_type, excerpt, nvivo_code) {
  n <- nchar(text)
  kw <- unname(code_keywords[as.character(nvivo_code)])
  score <- 0
  score <- score + if_else(interview_type == "main", 8, 0)
  score <- score + if_else(str_detect(text, "\\b(I|I'm|I've|I'd|my)\\b"), 6, 0)
  score <- score + if_else(n >= QUOTE_MIN & n <= QUOTE_MAX, 5, 0)
  score <- score + if_else(!is.na(kw) & str_detect(text, regex(kw, ignore_case = TRUE)), 8, 0)
  score <- score - if_else(str_detect(excerpt, "^([interviewer]|So |And so)"), 4, 0)
  score <- score - if_else(str_detect(text, "\u2026$"), 3, 0)
  score <- score - if_else(n < 50, 6, 0)
  score <- score - if_else(is_prompt_sentence(text), 8, 0)
  score <- score - if_else(str_detect(text, "\\?$") & !str_detect(text, "\\bI\\b"), 3, 0)
  score
}

prevalence <- codings %>%
  count(nvivo_code, performer, name = "n_apps") %>%
  group_by(nvivo_code) %>%
  summarise(
    n_applications = sum(n_apps),
    n_performers = n(),
    median_apps = median(n_apps),
    mean_apps = mean(n_apps),
    sd_apps = sd(n_apps),
    performers = fmt_names(performer, 30L),
    .groups = "drop"
  ) %>%
  mutate(
    n_eligible = N_PERFORMERS,
    pct_performers = round(100 * n_performers / n_eligible, 1),
    nvivo_code = factor(nvivo_code, levels = code_order)
  ) %>%
  arrange(nvivo_code)

interview_split <- tidyr::expand_grid(
  nvivo_code = factor(code_order, levels = code_order),
  interview_type = factor(c("main", "post_play"), levels = c("main", "post_play"))
) %>%
  left_join(
    codings %>%
      group_by(nvivo_code, interview_type) %>%
      summarise(
        n_applications = n(),
        n_performers = n_distinct(performer),
        .groups = "drop"
      ),
    by = c("nvivo_code", "interview_type")
  ) %>%
  mutate(
    n_applications = replace_na(n_applications, 0L),
    n_performers = replace_na(n_performers, 0L),
    n_eligible = N_PERFORMERS
  )

wide_split <- interview_split %>%
  pivot_wider(
    id_cols = nvivo_code,
    names_from = interview_type,
    values_from = c(n_applications, n_performers)
  )

span_codes <- codings %>%
  group_by(source_guid, start_pos, end_pos, performer, interview_type) %>%
  summarise(
    codes = list(sort(unique(as.character(nvivo_code)))),
    n_codes = n_distinct(nvivo_code),
    .groups = "drop"
  )

pair_rows <- span_codes %>%
  filter(n_codes >= 2L) %>%
  mutate(pairs = map(codes, ~ {
    comb <- combn(.x, 2, simplify = FALSE)
    map_dfr(comb, function(p) tibble(code_a = p[[1]], code_b = p[[2]]))
  })) %>%
  select(performer, interview_type, pairs) %>%
  unnest(pairs)

cooccurrence <- pair_rows %>%
  count(code_a, code_b, name = "n_spans") %>%
  left_join(
    pair_rows %>% distinct(performer, code_a, code_b) %>% count(code_a, code_b, name = "n_performers"),
    by = c("code_a", "code_b")
  ) %>%
  mutate(n_eligible = N_PERFORMERS) %>%
  arrange(desc(n_performers), desc(n_spans))

intuition_performers <- sort(unique(codings$performer[codings$nvivo_code == "Intuition"]))
no_intuition <- setdiff(performers, intuition_performers)
context_performers <- sort(unique(codings$performer[codings$nvivo_code == "Context (acoustic or room)"]))
no_context <- setdiff(performers, context_performers)

quote_bank <- codings %>%
  mutate(
    quote = map2_chr(excerpt, nvivo_code, quote_candidate),
    quote_n = nchar(quote),
    quote_score = score_quote(quote, interview_type, excerpt, nvivo_code)
  ) %>%
  arrange(nvivo_code, desc(quote_score), interview_type, performer) %>%
  group_by(nvivo_code, performer) %>%
  slice_max(quote_score, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(
    nvivo_code, performer, interview_type, organ, piece, quote_score, quote_n,
    quote, excerpt, selection_guid, source_name
  )

curated_ids <- read_csv(
  file.path("input", "qualitative", "nvivo_illustrative_quote_ids.csv"),
  show_col_types = FALSE
)
missing_ids <- setdiff(curated_ids$selection_guid, codings$selection_guid)
if (length(missing_ids) > 0L) {
  stop("Curated quote selection_guid not in NVivo coding: ", paste(missing_ids, collapse = ", "))
}

illustrative <- curated_ids %>%
  inner_join(
    codings %>%
      mutate(
        quote = map2_chr(excerpt, nvivo_code, quote_candidate),
        quote_n = nchar(quote)
      ) %>%
      select(selection_guid, interview_type, organ, piece, quote, quote_n, excerpt, source_name),
    by = "selection_guid"
  ) %>%
  mutate(nvivo_code = factor(nvivo_code, levels = code_order)) %>%
  arrange(nvivo_code, performer)

write_csv(prevalence, output_path("qualitative", "summaries", "nvivo_code_prevalence.csv"))
write_csv(interview_split, output_path("qualitative", "summaries", "nvivo_code_by_interview_type.csv"))
write_csv(cooccurrence, output_path("qualitative", "summaries", "nvivo_code_cooccurrence.csv"))
write_csv(quote_bank, output_path("qualitative", "summaries", "nvivo_quote_bank.csv"))
write_csv(illustrative, output_path("qualitative", "summaries", "nvivo_illustrative_quotes.csv"))

prevalence_plot <- ggplot(prevalence, aes(x = n_performers, y = fct_rev(nvivo_code))) +
  geom_col(fill = "grey35", width = 0.7) +
  geom_vline(xintercept = N_PERFORMERS, colour = "grey70", linetype = "dashed") +
  scale_x_continuous(limits = c(0, N_PERFORMERS), breaks = seq(0, 30, 5)) +
  labs(
    title = "NVivo codes: performers with at least one application",
    subtitle = paste0(
      N_PERFORMERS, " coded players. Dashed line = all performers. ",
      "Source: pinned PhD Interview analyses.qdpx."
    ),
    x = "Performers (n of 30)",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.y = element_blank())

save_figure(
  output_path("qualitative", "figures", "prevalence", "nvivo_code_prevalence.png"),
  prevalence_plot,
  width = 8,
  height = 4.8,
  dpi = 150,
  bg = "white"
)

intensity_plot <- ggplot(prevalence, aes(x = median_apps, y = fct_rev(nvivo_code))) +
  geom_col(fill = "grey35", width = 0.7) +
  labs(
    title = "NVivo codes: median applications among coded performers",
    subtitle = "Intensity among players who received the code at least once. Not a Likert rating.",
    x = "Median applications per coded performer",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.y = element_blank())

save_figure(
  output_path("qualitative", "figures", "prevalence", "nvivo_code_median_apps.png"),
  intensity_plot,
  width = 8,
  height = 4.8,
  dpi = 150,
  bg = "white"
)

split_plot <- ggplot(
  interview_split,
  aes(x = n_performers, y = fct_rev(nvivo_code), fill = interview_type)
) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  scale_fill_manual(
    values = c(main = "grey25", post_play = "grey65"),
    labels = c(main = "Main interview", post_play = "Post-play")
  ) +
  scale_x_continuous(limits = c(0, N_PERFORMERS), breaks = seq(0, 30, 5)) +
  labs(
    title = "NVivo codes by interview type",
    subtitle = "Performers with at least one application in that interview type. Metre is almost only main; Instrument is also post-play.",
    x = "Performers (n of 30)",
    y = NULL,
    fill = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    legend.position = "bottom"
  )

save_figure(
  output_path("qualitative", "figures", "prevalence", "nvivo_code_by_interview_type.png"),
  split_plot,
  width = 8.5,
  height = 5.2,
  dpi = 150,
  bg = "white"
)

co_top <- cooccurrence %>%
  slice_head(n = 12) %>%
  mutate(pair = paste(code_a, "+", code_b))

co_plot <- ggplot(co_top, aes(x = n_performers, y = fct_reorder(pair, n_performers))) +
  geom_col(fill = "grey35", width = 0.7) +
  scale_x_continuous(limits = c(0, N_PERFORMERS), breaks = seq(0, 30, 5)) +
  labs(
    title = "Same-span NVivo code pairs",
    subtitle = "Distinct character offsets that received two or more codes. n = performers with at least one such span.",
    x = "Performers (n of 30)",
    y = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(panel.grid.major.y = element_blank())

save_figure(
  output_path("qualitative", "figures", "cooccurrence", "nvivo_code_cooccurrence.png"),
  co_plot,
  width = 8.5,
  height = 5.2,
  dpi = 150,
  bg = "white"
)

quote_line <- function(row) {
  paste0(row$performer, " (", row$interview_type, "): \u201c", row$quote, "\u201d")
}

pick_quotes <- function(code, n = 4L) {
  rows <- illustrative %>% filter(nvivo_code == code)
  if (nrow(rows) == 0L) {
    return("")
  }
  paste(map_chr(seq_len(min(n, nrow(rows))), function(i) quote_line(rows[i, ])), collapse = "\n")
}

n_of <- function(code) {
  prevalence$n_performers[prevalence$nvivo_code == code]
}

med_of <- function(code) {
  prevalence$median_apps[prevalence$nvivo_code == code]
}

n_type <- function(code, type) {
  interview_split$n_performers[
    interview_split$nvivo_code == code & interview_split$interview_type == type
  ]
}

pair_n <- function(a, b) {
  hit <- cooccurrence %>%
    filter((code_a == a & code_b == b) | (code_a == b & code_b == a))
  if (nrow(hit) == 0L) {
    return(0L)
  }
  hit$n_performers[[1]]
}

pair_spans <- function(a, b) {
  hit <- cooccurrence %>%
    filter((code_a == a & code_b == b) | (code_a == b & code_b == a))
  if (nrow(hit) == 0L) {
    return(0L)
  }
  hit$n_spans[[1]]
}

prose <- paste(
  c(
    "Questionnaire / interview results (NVivo)",
    "",
    paste0(
      "Coded material is the pinned NVivo export (PhD Interview analyses.qdpx): ",
      nrow(codings), " code applications, 10 codes, 92 sources, ",
      N_PERFORMERS, " performers. There was no difficulty or familiarity Likert item. ",
      "The analogue of Jones & Friberg’s n-of-N theme counts is the number of performers ",
      "who received each code at least once, with median applications among those coded ",
      "as a measure of how densely the theme was applied."
    ),
    "",
    paste0(
      "Eight of the ten codes appear for every performer (30 of 30): Timing, Accent, ",
      "Articulation, Instrument, Metre, Phrasing, Performer agency, and Transitions. ",
      "That ubiquity is expected: the codebook was built around those axes of the ",
      "performance interviews. Context (acoustic or room) was coded for ",
      n_of("Context (acoustic or room)"), " of ", N_PERFORMERS, " (",
      fmt_names(no_context), " without an application). Intuition was the distinctive ",
      "split: ", n_of("Intuition"), " of ", N_PERFORMERS, " performers, median ",
      med_of("Intuition"), " applications among those coded (",
      fmt_names(intuition_performers), "). The ", length(no_intuition),
      " performers without an Intuition code were ", fmt_names(no_intuition), "."
    ),
    "",
    paste0(
      "Median applications among coded performers are highest for Accent (",
      med_of("Accent"), "), Timing (", med_of("Timing"), "), and Articulation (",
      med_of("Articulation"), "), and lowest for Context (",
      med_of("Context (acoustic or room)"), "), Transitions (", med_of("Transitions"),
      "), and Intuition (", med_of("Intuition"),
      "). Intensity, not presence, is what separates the shared codebook from a ",
      "player’s emphasis."
    ),
    "",
    paste0(
      "Interview type splits the same codebook. Metre was coded for ",
      n_type("Metre", "main"), " of 30 performers in the main interview and only ",
      n_type("Metre", "post_play"), " in post-play. Transitions followed the same ",
      "pattern (", n_type("Transitions", "main"), " main vs ",
      n_type("Transitions", "post_play"), " post-play), as did Accent (",
      n_type("Accent", "main"), " vs ", n_type("Accent", "post_play"),
      "). Instrument was coded for ", n_type("Instrument", "post_play"),
      " of 30 in post-play as well as ", n_type("Instrument", "main"),
      " in the main interview: players returned to the organ after playing. ",
      "Articulation remained common after playing (",
      n_type("Articulation", "post_play"), " of 30 post-play). Context appeared for ",
      n_type("Context (acoustic or room)", "main"), " of 30 in the main interview and ",
      n_type("Context (acoustic or room)", "post_play"), " in post-play."
    ),
    "",
    paste0(
      "Where two codes share the same character span, the pairing is a Jones-style ",
      "link between themes rather than a performer-level Venn diagram (those pairs ",
      "are nearly complete because eight codes are universal). Timing + Phrasing ",
      "co-occur on the same span for ", pair_n("Timing", "Phrasing"),
      " performers (", pair_spans("Timing", "Phrasing"), " spans); Timing + Metre ",
      "for ", pair_n("Timing", "Metre"), "; Articulation + Instrument for ",
      pair_n("Articulation", "Instrument"), "; Instrument + Context for ",
      pair_n("Instrument", "Context (acoustic or room)"), "."
    ),
    "",
    "Illustrative excerpts (cleaned of interviewer labels; full transcripts not in this repo):",
    "",
    "Intuition",
    pick_quotes("Intuition"),
    "",
    "Performer agency",
    pick_quotes("Performer agency"),
    "",
    "Instrument",
    pick_quotes("Instrument"),
    "",
    "Context (acoustic or room)",
    pick_quotes("Context (acoustic or room)"),
    "",
    "Articulation",
    pick_quotes("Articulation"),
    "",
    "Timing",
    pick_quotes("Timing"),
    "",
    "Metre",
    pick_quotes("Metre"),
    "",
    "Phrasing",
    pick_quotes("Phrasing"),
    "",
    "Accent",
    pick_quotes("Accent"),
    "",
    "Transitions",
    pick_quotes("Transitions"),
    ""
  ),
  collapse = "\n"
)

writeLines(prose, output_path("qualitative", "summaries", "nvivo_questionnaire_results.txt"))

message(
  "Wrote NVivo prevalence, interview-type split, same-span co-occurrence, ",
  "quote bank, illustrative quotes, figures, and Jones-style results prose."
)
