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
# Values quoted in Chapter 5, Section 3 (Results), that are not written by
# the other speech_music scripts: single-movement group splits (Tables 3-4),
# the note-nPVI and note-CV composites (mean z across the 12 combinations),
# Table 5 by movement and group, the specificity partial correlations
# (Table 6), CV-nPVI overlap, rank-order and group-SD appendix values, and
# the proficiency checks (incl. 27 left out), and the exploratory
# metre and phrasing measures (keys EX|...; Appendix G).
#
# Run from the project root AFTER speech_performance_reliability.R (it only
# reads that script's CSV outputs):
#   Rscript analyses/speech_music/results_section3_values.R
#
# Writes:
#   output/speech_music/summaries/results_section3_values.csv   (key, value)
#   output/speech_music/summaries/results_section3_check.csv    (vs expected)
# The expected values in docs/speech_music/checks/ were computed
# independently (Python, 30 Oct 2026). Any key differing by more than 0.0005
# is printed; a mismatch means the text's quoted value needs checking.
#
# Conventions (match the chapter):
#   - organ-averaged = mean of a player's performances (both organs);
#   - the 12 combinations = movement x composed duration with a median of at
#     least 12 note pairs per performance (Methods 2.6);
#   - composite = z-score each combination across players, then each
#     player's mean over all 12 (players missing any combination dropped);
#   - relative tempo = mean tempo z-scored within movement across players;
#     "all4" requires all four movements;
#   - partial correlations residualise both variables on the controls (OLS
#     with intercept) and correlate the residuals.

suppressPackageStartupMessages(library(tidyverse))
source("tools/output_paths.R")

MOVEMENTS <- c("Fantasia", "Fugue", "MI", "MIV")
MOVEMENT_CODES <- c("542a" = "Fantasia", "542b" = "Fugue", "MI" = "MI", "MIV" = "MIV")
TOLERANCE <- 0.0005

vals <- list()
put <- function(key, value) vals[[key]] <<- as.numeric(value)
r_p <- function(x, y) cor(x, y, method = "pearson")
r_s <- function(x, y) cor(x, y, method = "spearman")
# Mean that skips missing values and returns NA (not NaN) when none remain,
# as pandas does when organ-averaging.
mean_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
# Control columns must not be named "outcome".
partial_r <- function(x, y, controls) {
  z <- as.data.frame(controls)
  rx <- resid(lm(outcome ~ ., data = data.frame(z, outcome = x)))
  ry <- resid(lm(outcome ~ ., data = data.frame(z, outcome = y)))
  cor(rx, ry)
}

# ---------------------------------------------------------------------------
# Inputs
# ---------------------------------------------------------------------------
speech <- read_csv(output_path("speech_music", "summaries", "speech_sample_measure_table.csv"),
                   show_col_types = FALSE)
groups <- speech %>% distinct(performer, native_language_group) %>%
  mutate(english = native_language_group == "English")
speech_wide <- function(col) {
  speech %>% select(performer, sample, value = all_of(col)) %>%
    pivot_wider(names_from = sample, values_from = value)
}
syl_npvi <- speech_wide("nPVI")
syl_rate <- speech_wide("speaking_rate")
syl_cv   <- speech_wide("cv_syllable_duration_pct")

nv <- read_csv(output_path("npvi", "summaries", "note_value_npvi_by_performance.csv"),
               show_col_types = FALSE) %>%
  filter(is.finite(nPVI), n_pairs > 0) %>%
  mutate(movement = unname(MOVEMENT_CODES[movement]))
cells <- nv %>% group_by(movement, note_value) %>%
  summarise(median_pairs = median(n_pairs), .groups = "drop") %>%
  filter(median_pairs >= 12) %>%
  arrange(match(movement, MOVEMENTS), note_value)
stopifnot(nrow(cells) == 12)
note_npvi <- nv %>% group_by(performer, movement, note_value) %>%
  summarise(x = mean(nPVI), .groups = "drop")

ncv_raw <- read_csv(output_path("speech_music", "summaries", "note_ioi_cv_by_performance.csv"),
                    show_col_types = FALSE)
note_cv  <- ncv_raw %>% group_by(performer, movement, note_value) %>%
  summarise(x = mean_na(cv_pct), .groups = "drop") %>% filter(!is.na(x))
note_ioi <- ncv_raw %>% group_by(performer, movement, note_value) %>%
  summarise(x = mean_na(mean_ioi_ms), .groups = "drop") %>% filter(!is.na(x))

pm <- read_csv(output_path("speech_music", "summaries", "performance_movement_measure_table.csv"),
               show_col_types = FALSE) %>%
  group_by(performer, movement) %>%
  summarise(mean_tempo = mean_na(mean_tempo), beat_cv = mean_na(cv_ibi_pct),
            beat_npvi = mean_na(ibi_nPVI), .groups = "drop")
by_movement <- function(col, z = FALSE) {
  w <- pm %>% select(performer, movement, value = all_of(col)) %>%
    pivot_wider(names_from = movement, values_from = value)
  if (z) w <- w %>% mutate(across(all_of(MOVEMENTS), ~ (.x - mean(.x, na.rm = TRUE)) / sd(.x, na.rm = TRUE)))
  w %>% mutate(all4 = rowMeans(pick(all_of(MOVEMENTS))))   # NA unless all four present
}
tempo_raw <- by_movement("mean_tempo")
tempo_z   <- by_movement("mean_tempo", z = TRUE)
beat_cv   <- by_movement("beat_cv")
beat_npvi <- by_movement("beat_npvi")

cell_values <- function(df, m, v) df %>% filter(movement == m, note_value == v) %>% select(performer, x)
movement_values <- function(w, m) w %>% select(performer, x = all_of(m)) %>% filter(!is.na(x))
composite <- function(df) {
  df %>% semi_join(cells, by = c("movement", "note_value")) %>%
    group_by(movement, note_value) %>% mutate(z = (x - mean(x)) / sd(x)) %>% ungroup() %>%
    group_by(performer) %>% summarise(n = n(), x = mean(z), .groups = "drop") %>%
    filter(n == 12) %>% select(performer, x)
}
note_npvi_comp <- composite(note_npvi)
note_cv_comp   <- composite(note_cv)

# Correlations of one speech measure with one performance measure, by group.
group_block <- function(prefix, speech_w, perf) {
  d <- speech_w %>% inner_join(perf, by = "performer") %>% inner_join(groups, by = "performer") %>%
    filter(!is.na(x))
  e <- d %>% filter(english); o <- d %>% filter(!english)
  put(paste0(prefix, "|all|poetry"), r_p(d$Poetry, d$x))
  put(paste0(prefix, "|all|prose"),  r_p(d$Prose,  d$x))
  put(paste0(prefix, "|eng|poetry"), r_p(e$Poetry, e$x))
  put(paste0(prefix, "|eng|prose"),  r_p(e$Prose,  e$x))
  put(paste0(prefix, "|oth|poetry"), r_p(o$Poetry, o$x))
  put(paste0(prefix, "|oth|prose"),  r_p(o$Prose,  o$x))
  put(paste0(prefix, "|oth|native"), r_p(o$L1,     o$x))
}
cell_keys <- paste(cells$movement, cells$note_value, sep = "|")

# ---------------------------------------------------------------------------
# Table 3 (note nPVI) and Table 4 (beat nPVI)
# ---------------------------------------------------------------------------
for (i in seq_len(nrow(cells))) {
  m <- cells$movement[i]; v <- cells$note_value[i]
  put(paste("T3", m, v, "median_pairs", sep = "|"), cells$median_pairs[i])
  group_block(paste("T3", m, v, sep = "|"), syl_npvi, cell_values(note_npvi, m, v))
}
group_block("T3|composite", syl_npvi, note_npvi_comp)
for (m in c(MOVEMENTS, "all4")) group_block(paste0("T4|", m), syl_npvi, movement_values(beat_npvi, m))

for (g in c("all", "eng", "oth")) for (t in c("poetry", "prose")) {
  x <- unlist(vals[paste("T3", cell_keys, g, t, sep = "|")])
  put(paste("T3|median12", g, t, sep = "|"), median(x)); put(paste("T3|npos12", g, t, sep = "|"), sum(x > 0))
}
x <- unlist(vals[paste("T3", cell_keys, "oth", "native", sep = "|")])
put("T3|median12|oth|native", median(x)); put("T3|npos12|oth|native", sum(x > 0))

# ---------------------------------------------------------------------------
# Composite (Figure 5 paragraph)
# ---------------------------------------------------------------------------
d <- syl_npvi %>% select(performer, Poetry) %>% inner_join(note_npvi_comp, by = "performer") %>%
  inner_join(groups, by = "performer")
put("comp|rho", r_s(d$Poetry, d$x))
loo <- map_dbl(seq_len(nrow(d)), ~ r_p(d$Poetry[-.x], d$x[-.x]))
put("comp|loo_min", min(loo)); put("comp|loo_max", max(loo))
put("comp|rho_eng", r_s(d$Poetry[d$english], d$x[d$english]))
put("comp|rho_oth", r_s(d$Poetry[!d$english], d$x[!d$english]))
above_p <- d$Poetry > mean(d$Poetry); above_c <- d$x > mean(d$x)
put("comp|n_above_poetry", sum(above_p)); put("comp|n_above_both", sum(above_p & above_c))
put("comp|n_below_poetry", sum(!above_p)); put("comp|n_below_both", sum(!above_p & !above_c))
d$resid <- resid(lm(x ~ Poetry, data = d))
for (L in c("English", "French", "German")) put(paste0("comp|mean_resid|", L), mean(d$resid[d$native_language_group == L]))

# Leave-one-out ranges within each language group (§3.1.3)
for (g in c("eng", "oth")) {
  s <- if (g == "eng") d %>% filter(english) else d %>% filter(!english)
  loo_g <- map_dbl(seq_len(nrow(s)), ~ r_p(s$Poetry[-.x], s$x[-.x]))
  put(paste0("comp|loo_min|", g), min(loo_g)); put(paste0("comp|loo_max|", g), max(loo_g))
}
no_22 <- d %>% filter(!english, performer != "22")
put("comp|oth|no22", r_p(no_22$Poetry, no_22$x))

# Language-centred check (§2.6, §3.1.3): each player's poetry nPVI and composite
# note nPVI centred on their own language's mean.
lang_centred <- function(langs) {
  d %>% filter(native_language_group %in% langs) %>% group_by(native_language_group) %>%
    mutate(Poetry = Poetry - mean(Poetry), x = x - mean(x)) %>% ungroup()
}
for (set in list(list(key = "EFG", langs = c("English", "French", "German")),
                 list(key = "FG",  langs = c("French", "German")))) {
  s <- lang_centred(set$langs)
  put(paste0("comp|lang_centred|", set$key, "|r"),   r_p(s$Poetry, s$x))
  put(paste0("comp|lang_centred|", set$key, "|rho"), r_s(s$Poetry, s$x))
  put(paste0("comp|lang_centred|", set$key, "|n"),   nrow(s))
  loo_s <- map_dbl(seq_len(nrow(s)), ~ r_p(s$Poetry[-.x], s$x[-.x]))
  put(paste0("comp|lang_centred|", set$key, "|loo_min"), min(loo_s))
  put(paste0("comp|lang_centred|", set$key, "|loo_max"), max(loo_s))
}

# ---------------------------------------------------------------------------
# Appendix: rank-order group correlations and group SDs
# ---------------------------------------------------------------------------
for (i in seq_len(nrow(cells))) {
  m <- cells$movement[i]; v <- cells$note_value[i]
  dd <- syl_npvi %>% select(performer, Poetry) %>% inner_join(cell_values(note_npvi, m, v), by = "performer") %>%
    inner_join(groups, by = "performer")
  put(paste("rank", m, v, "eng", sep = "|"), r_s(dd$Poetry[dd$english], dd$x[dd$english]))
  put(paste("rank", m, v, "oth", sep = "|"), r_s(dd$Poetry[!dd$english], dd$x[!dd$english]))
  put(paste("sd", m, v, "eng", sep = "|"), sd(dd$x[dd$english]))
  put(paste("sd", m, v, "oth", sep = "|"), sd(dd$x[!dd$english]))
}
for (m in MOVEMENTS) {
  dd <- movement_values(beat_npvi, m) %>% inner_join(groups, by = "performer")
  put(paste("sd", m, "beat", "eng", sep = "|"), sd(dd$x[dd$english]))
  put(paste("sd", m, "beat", "oth", sep = "|"), sd(dd$x[!dd$english]))
}

# ---------------------------------------------------------------------------
# Table 5 and note CV by combination
# ---------------------------------------------------------------------------
for (m in c(MOVEMENTS, "all4")) {
  group_block(paste0("T5|rate|", m),   syl_rate, movement_values(tempo_z, m))
  group_block(paste0("T5|beatcv|", m), syl_cv,   movement_values(beat_cv, m))
}
group_block("T5|notecv|composite", syl_cv, note_cv_comp)
for (i in seq_len(nrow(cells))) {
  m <- cells$movement[i]; v <- cells$note_value[i]
  group_block(paste("notecv", m, v, sep = "|"), syl_cv, cell_values(note_cv, m, v))
}
for (t in c("poetry", "prose")) {
  x <- unlist(vals[paste("notecv", cell_keys, "all", t, sep = "|")])
  put(paste0("notecv|median12|", t), median(x)); put(paste0("notecv|npos12|", t), sum(x > 0))
}
pair_r <- c()
for (v in sort(unique(cells$note_value))) {
  ms <- cells$movement[cells$note_value == v]
  if (length(ms) < 2) next
  for (pr in combn(ms, 2, simplify = FALSE)) {
    dd <- inner_join(cell_values(note_cv, pr[1], v), cell_values(note_cv, pr[2], v), by = "performer")
    rr <- r_p(dd$x.x, dd$x.y); pair_r <- c(pair_r, rr)
    put(paste0("within_notecv|", v, "|", pr[1], "-", pr[2]), rr)
  }
}
put("within_notecv|min", min(pair_r)); put("within_notecv|max", max(pair_r)); put("within_notecv|median", median(pair_r))
pair_median <- function(w) median(map_dbl(combn(MOVEMENTS, 2, simplify = FALSE), function(pr) {
  dd <- w %>% select(all_of(pr)) %>% drop_na(); r_p(dd[[1]], dd[[2]])
}))
put("within_tempo|median", pair_median(tempo_raw)); put("within_beatcv|median", pair_median(beat_cv))
x <- unlist(vals[paste0("T5|rate|", MOVEMENTS, "|eng|prose")])
put("rate|eng_prose_min", min(x)); put("rate|eng_prose_max", max(x))

# ---------------------------------------------------------------------------
# Table 6: syllable nPVI x note nPVI with comparison measures held constant
# ---------------------------------------------------------------------------
# rate alone added 20 Dec 2026 (Results 5.3.3.2: poetry median r = .457).
specs <- list(raw = character(), ioi = "ioi", rate = "r", rate_cv = c("r", "c"),
              rate_cv_ioi = c("r", "c", "ioi"), all = c("r", "c", "ioi", "ncv"))
sample_col <- c(poetry = "Poetry", prose = "Prose", native = "L1")
for (t in names(sample_col)) {
  col <- sample_col[[t]]
  readers <- if (t == "native") groups$performer[!groups$english] else groups$performer
  store <- setNames(vector("list", length(specs)), names(specs))
  for (i in seq_len(nrow(cells))) {
    m <- cells$movement[i]; v <- cells$note_value[i]
    dd <- tibble(performer = readers) %>%
      inner_join(syl_npvi %>% select(performer, n = all_of(col)), by = "performer") %>%
      inner_join(syl_rate %>% select(performer, r = all_of(col)), by = "performer") %>%
      inner_join(syl_cv %>% select(performer, c = all_of(col)), by = "performer") %>%
      inner_join(cell_values(note_npvi, m, v) %>% rename(y = x), by = "performer") %>%
      inner_join(cell_values(note_ioi, m, v) %>% rename(ioi = x), by = "performer") %>%
      inner_join(cell_values(note_cv, m, v) %>% rename(ncv = x), by = "performer") %>%
      drop_na()
    for (k in names(specs)) {
      val <- if (length(specs[[k]]) == 0) r_p(dd$n, dd$y) else partial_r(dd$n, dd$y, dd[specs[[k]]])
      store[[k]] <- c(store[[k]], val)
      put(paste("T6", t, m, v, k, sep = "|"), val)
    }
  }
  for (k in names(specs)) {
    put(paste("T6", t, "median", k, sep = "|"), median(store[[k]]))
    put(paste("T6", t, "npos", k, sep = "|"), sum(store[[k]] > 0))
  }
}
dd <- syl_npvi %>% select(performer, n = Poetry) %>%
  inner_join(syl_rate %>% select(performer, r = Poetry), by = "performer") %>%
  inner_join(syl_cv %>% select(performer, c = Poetry), by = "performer") %>%
  inner_join(movement_values(beat_npvi, "all4") %>% rename(y = x), by = "performer") %>% drop_na()
put("T6|beat_all4|poetry|rate_cv", partial_r(dd$n, dd$y, dd[c("r", "c")]))
dd <- syl_npvi %>% select(performer, n = L1) %>%
  semi_join(groups %>% filter(!english), by = "performer") %>%
  inner_join(syl_rate %>% select(performer, r = L1), by = "performer") %>%
  inner_join(syl_cv %>% select(performer, c = L1), by = "performer") %>%
  inner_join(movement_values(beat_npvi, "all4") %>% rename(y = x), by = "performer") %>% drop_na()
put("T6|beat_all4|native|raw", r_p(dd$n, dd$y))
put("T6|beat_all4|native|rate_cv", partial_r(dd$n, dd$y, dd[c("r", "c")]))
dd <- syl_cv %>% select(performer, c = Prose) %>%
  inner_join(syl_npvi %>% select(performer, n = Prose), by = "performer") %>%
  inner_join(syl_rate %>% select(performer, r = Prose), by = "performer") %>%
  inner_join(movement_values(beat_cv, "all4") %>% rename(y = x), by = "performer") %>%
  inner_join(movement_values(tempo_z, "all4") %>% rename(t = x), by = "performer") %>% drop_na()
put("cv_prose|hold_prose_npvi", partial_r(dd$c, dd$y, dd["n"]))
put("cv_prose|hold_rate_tempo", partial_r(dd$c, dd$y, dd[c("r", "t")]))

# ---------------------------------------------------------------------------
# Overlap between measures within each domain
# ---------------------------------------------------------------------------
for (t in c("poetry", "prose")) {
  col <- sample_col[[t]]
  dd <- syl_npvi %>% select(performer, n = all_of(col)) %>%
    inner_join(syl_cv %>% select(performer, c = all_of(col)), by = "performer") %>%
    inner_join(syl_rate %>% select(performer, r = all_of(col)), by = "performer")
  put(paste0("overlap|syll_npvi_cv|", t), r_p(dd$n, dd$c))
  put(paste0("overlap|syll_npvi_rate|", t), r_p(dd$n, dd$r))
}
ov <- c()
for (i in seq_len(nrow(cells))) {
  m <- cells$movement[i]; v <- cells$note_value[i]
  dd <- cell_values(note_npvi, m, v) %>% rename(y = x) %>%
    inner_join(cell_values(note_cv, m, v) %>% rename(c = x), by = "performer") %>%
    inner_join(cell_values(note_ioi, m, v) %>% rename(i = x), by = "performer") %>% drop_na()
  a <- r_p(dd$y, dd$c); ov <- c(ov, a)
  put(paste("overlap|note_npvi_cv", m, v, sep = "|"), a)
  put(paste("overlap|note_npvi_ioi", m, v, sep = "|"), r_p(dd$y, dd$i))
}
put("overlap|note_npvi_cv|min", min(ov)); put("overlap|note_npvi_cv|max", max(ov))
put("overlap|note_npvi_cv|median", median(ov))
nat <- syl_npvi %>% select(performer, n = L1) %>%
  inner_join(syl_cv %>% select(performer, c = L1), by = "performer") %>%
  inner_join(syl_rate %>% select(performer, r = L1), by = "performer") %>%
  semi_join(groups %>% filter(!english), by = "performer")
put("overlap|syll_npvi_cv|native", r_p(nat$n, nat$c))
put("overlap|syll_npvi_rate|native", r_p(nat$n, nat$r))
nat <- nat %>% inner_join(groups, by = "performer")
nk <- nat %>% filter(!native_language_group %in% c("Korean", "Mandarin"))
put("overlap|syll_npvi_cv|native_noKM", r_p(nk$n, nk$c))
put("overlap|syll_npvi_rate|native_noKM", r_p(nk$n, nk$r))
fg <- nat %>% filter(native_language_group %in% c("French", "German")) %>%
  group_by(native_language_group) %>% mutate(across(c(n, c, r), ~ .x - mean(.x))) %>% ungroup()
put("overlap|syll_npvi_cv|native_FG_centred", r_p(fg$n, fg$c))
put("overlap|syll_npvi_rate|native_FG_centred", r_p(fg$n, fg$r))

# ---------------------------------------------------------------------------
# Self-rated English proficiency (other-L1 group)
# ---------------------------------------------------------------------------
prof <- read_csv(output_path("speech_music", "summaries", "speech_english_proficiency_rate.csv"),
                 show_col_types = FALSE)
q <- prof %>% inner_join(syl_npvi %>% select(performer, Prose_npvi = Prose, Poetry_npvi = Poetry), by = "performer")
put("prof|npvi|prose",  r_s(q$english_code, q$Prose_npvi))
put("prof|npvi|poetry", r_s(q$english_code, q$Poetry_npvi))
put("prof|rate|prose",  r_s(prof$english_code, prof$Prose))
put("prof|rate|poetry", r_s(prof$english_code, prof$Poetry))
nt <- prof %>% filter(performer != "27")
put("prof|rate_no27|prose",  r_s(nt$english_code, nt$Prose))
put("prof|rate_no27|poetry", r_s(nt$english_code, nt$Poetry))

# ---------------------------------------------------------------------------
# Exploratory metre and phrasing measures (Methods 2.6; Results 3.4;
# Appendix G). Added 1 Nov 2026. Post hoc; reported without correction.
#   Speech: syllable durations from the speech_analyses workbooks, using the
#   pipeline's 1 ms rule (shorter text syllables are unpronounced; shorter
#   "-" slots are not pauses).
#   - strong-weak ratio (poem): mean log duration of metrically strong minus
#     weak syllables, excluding line-final syllables and syllables directly
#     before a real pause. Scansion: [interviewer]'s (initial inversions), with
#     strict iambic as a robustness check.
#   - inverted unstressed (poem): in the five inverted lines (2, 3, 6, 7, 8),
#     mean log duration of the position-2 syllable (and, and, one, and, in)
#     minus the mean log duration of every primary-scansion weak syllable
#     outside positions 1–2 of those lines. Same exclusions as strong-weak.
#   - phrase-final lengthening (prose): mean log duration of syllables at the
#     13 punctuated phrase ends minus all other pronounced syllables.
#   Performance: per-player IOI score-feature models, read from the sibling
#   mixed_methods_analyses repo (MIXED_METHODS_ANALYSES_ROOT, default
#   ../mixed_methods_analyses): output/performer_ols/models/performer_ols_<piece>_ioi_coefs.csv,
#   written there by Rscript analyses/performer_ols.R.
#   - on-beat lengthening = -is_on_beat; phrase slowing = -phrase_l1_position_z
#     (the IOI outcome is positive = faster). z-scored within movement across
#     players, then averaged over all four movements (NA unless all four).
# ---------------------------------------------------------------------------
source("tools/pins.R")
source("analyses/_speech.R")
EX_MIN_SEC <- 0.001
LINE_LENS <- c(8, 6, 8, 6, 8, 6, 8, 6)
SCAN <- list(c(2, 4, 6, 8), c(1, 4, 6), c(1, 4, 6, 8), c(2, 4, 6),
             c(2, 4, 6, 8), c(1, 4, 6), c(1, 4, 6, 8), c(1, 4, 6))
SCAN_STRICT <- lapply(LINE_LENS, function(n) seq(2, n, by = 2))
PROSE_ENDS <- c(`10` = "comma", `25` = "sentence", `50` = "sentence", `62` = "comma",
                `71` = "comma", `86` = "sentence", `89` = "comma", `96` = "comma",
                `109` = "sentence", `113` = "comma", `122` = "sentence",
                `134` = "comma", `156` = "sentence")
end_pos <- as.numeric(names(PROSE_ENDS))

ex_syl <- load_speech_syllables() %>%
  filter(corpus %in% c("poetry", "prose"), !is_redo) %>%
  group_by(corpus, performer) %>%
  mutate(dur = tmax - tmin,
         dash = !is.na(syllable) & trimws(syllable) == "-",
         real_pause = dash & !is.na(dur) & dur >= EX_MIN_SEC,
         pron = !dash & !is.na(dur) & dur >= EX_MIN_SEC,
         next_pause = coalesce(lead(real_pause), FALSE)) %>%
  ungroup()

strong_weak <- function(d, scan, drop_inverted_openings = FALSE) {
  s <- d %>% filter(!dash)
  stopifnot(nrow(s) == 56)
  s <- s %>% mutate(line = rep(seq_along(LINE_LENS), LINE_LENS),
                    pos = unlist(lapply(LINE_LENS, seq_len)),
                    final = pos == LINE_LENS[line],
                    strong = map2_lgl(line, pos, ~ .y %in% scan[[.x]])) %>%
    filter(pron, !final, !next_pause)
  # Dropping positions 1 and 2 of the inverted lines leaves the two scansions
  # identical (Results 5.3.4: r = .352). Added 20 Dec 2026.
  if (drop_inverted_openings) s <- s %>% filter(!(line %in% INVERTED_LINES & pos <= 2))
  mean(log(s$dur[s$strong])) - mean(log(s$dur[!s$strong]))
}
# Lines 2, 3, 6, 7 and 8 open on a strong syllable. Position 2 of those lines
# is "and", "and", "one", "and", "in".
INVERTED_LINES <- c(2, 3, 6, 7, 8)
inverted_unstressed <- function(d) {
  s <- d %>% filter(!dash)
  stopifnot(nrow(s) == 56)
  s <- s %>% mutate(line = rep(seq_along(LINE_LENS), LINE_LENS),
                    pos = unlist(lapply(LINE_LENS, seq_len)),
                    final = pos == LINE_LENS[line],
                    strong = map2_lgl(line, pos, ~ .y %in% SCAN[[.x]]))
  pos2_words <- tolower(trimws(s$syllable[s$line %in% INVERTED_LINES & s$pos == 2]))
  stopifnot(identical(pos2_words, c("and", "and", "one", "and", "in")))
  s <- s %>% filter(pron, !final, !next_pause)
  pos2 <- s$line %in% INVERTED_LINES & s$pos == 2
  weak_else <- !s$strong & !(s$line %in% INVERTED_LINES & s$pos <= 2)
  mean(log(s$dur[pos2])) - mean(log(s$dur[weak_else]))
}
phrase_final <- function(d, kind = NULL, drop_last = FALSE) {
  p <- d %>% filter(pron)
  ends <- end_pos[if (is.null(kind)) TRUE else PROSE_ENDS == kind]
  if (drop_last) ends <- setdiff(ends, 156)
  mean(log(p$dur[p$position %in% ends])) - mean(log(p$dur[!p$position %in% end_pos]))
}
pre_pause <- function(d) {
  p <- d %>% filter(pron)
  mean(log(p$dur[p$next_pause])) - mean(log(p$dur[!p$next_pause]))
}
phrase_slope <- function(d) {
  p <- d %>% filter(pron) %>%
    mutate(pid = findInterval(position, sort(end_pos), left.open = TRUE)) %>%
    group_by(pid) %>% filter(n() >= 3) %>%
    mutate(x = (rank(position) - 1) / (n() - 1), y = log(dur) - mean(log(dur))) %>% ungroup()
  unname(coef(lm(y ~ x, data = p))[2])
}
by_reader <- function(corpus_name, f, ...) {
  ex_syl %>% filter(corpus == corpus_name) %>% group_by(performer) %>%
    # function(d, key), not ~ f(.x, ...): in a formula lambda, ... also holds the group's
    # data and key, which were passed on to f as extra arguments (fixed 8 Nov 2026).
    group_modify(function(d, key) tibble(x = f(d, ...))) %>% ungroup()
}
sw        <- by_reader("poetry", strong_weak, scan = SCAN)
sw_strict <- by_reader("poetry", strong_weak, scan = SCAN_STRICT)
sw_no_inverted <- by_reader("poetry", strong_weak, scan = SCAN, drop_inverted_openings = TRUE)
inv_unstressed <- by_reader("poetry", inverted_unstressed)
pf        <- by_reader("prose", phrase_final)
pf_var <- list(pf_sentence = by_reader("prose", phrase_final, kind = "sentence"),
               pf_comma    = by_reader("prose", phrase_final, kind = "comma"),
               pf_no_last  = by_reader("prose", phrase_final, drop_last = TRUE),
               prepause    = by_reader("prose", pre_pause),
               slope       = by_reader("prose", phrase_slope))

performer_ols_file <- function(code) {
  root <- Sys.getenv("MIXED_METHODS_ANALYSES_ROOT", unset = "../mixed_methods_analyses")
  path <- file.path(root, "output", "performer_ols", "models",
                    paste0("performer_ols_", code, "_ioi_coefs.csv"))
  if (!file.exists(path)) {
    stop(path, " not found. Run Rscript analyses/performer_ols.R in mixed_methods_analyses, ",
         "or set MIXED_METHODS_ANALYSES_ROOT to that repo's folder.", call. = FALSE)
  }
  path
}
player_coefs <- map_dfr(names(MOVEMENT_CODES), function(code) {
  read_csv(performer_ols_file(code), show_col_types = FALSE) %>%
    filter(term %in% c("is_on_beat", "phrase_l1_position_z")) %>%
    transmute(performer, movement = unname(MOVEMENT_CODES[code]), term, estimate)
})
player_z <- function(trm) {
  player_coefs %>% filter(term == trm) %>% transmute(performer, movement, value = -estimate) %>%
    group_by(movement) %>% mutate(value = (value - mean(value)) / sd(value)) %>% ungroup() %>%
    pivot_wider(names_from = movement, values_from = value) %>%
    mutate(all4 = rowMeans(pick(all_of(MOVEMENTS))))
}
onbeat <- player_z("is_on_beat")
phrase_slow <- player_z("phrase_l1_position_z")

ex_r <- function(key, a, b) {
  d <- inner_join(a %>% select(performer, a = x), b %>% select(performer, b = x), by = "performer") %>%
    filter(!is.na(a), !is.na(b))
  put(paste0("EX|", key, "|r"), r_p(d$a, d$b)); put(paste0("EX|", key, "|rho"), r_s(d$a, d$b))
  put(paste0("EX|", key, "|n"), nrow(d))
}
col_x <- function(w, col) w %>% select(performer, x = all_of(col)) %>% filter(!is.na(x))
poetry_npvi <- col_x(syl_npvi, "Poetry"); prose_cv <- col_x(syl_cv, "Prose")
for (nm in c("sw", "pf")) {
  v <- get(nm)$x
  put(paste0("EX|desc|", nm, "|mean"), mean(v)); put(paste0("EX|desc|", nm, "|n_positive"), sum(v > 0))
}
ex_r("1a", sw, note_npvi_comp); ex_r("1b", col_x(onbeat, "all4"), poetry_npvi)
ex_r("1c", sw, col_x(onbeat, "all4"))
ex_r("1_within_speech", sw, poetry_npvi); ex_r("1_within_perf", col_x(onbeat, "all4"), note_npvi_comp)
ex_r("1a_strict", sw_strict, note_npvi_comp); ex_r("1c_strict", sw_strict, col_x(onbeat, "all4"))
ex_r("1_within_speech_strict", sw_strict, poetry_npvi); ex_r("scansion_agreement", sw, sw_strict)
ex_r("1c_no_inverted", sw_no_inverted, col_x(onbeat, "all4"))
ex_r("inv_unstressed", inv_unstressed, col_x(onbeat, "all4"))
put("EX|desc|inv_unstressed|n_positive", sum(inv_unstressed$x > 0))
put("EX|desc|inv_unstressed|n_readers", nrow(inv_unstressed))
for (m in MOVEMENTS) ex_r(paste0("1b|", m), col_x(onbeat, m), poetry_npvi)
ex_r("2a", pf, prose_cv); ex_r("2b", col_x(phrase_slow, "all4"), col_x(beat_cv, "all4"))
ex_r("2c", pf, col_x(phrase_slow, "all4")); ex_r("2d", pf, col_x(beat_cv, "all4"))
for (v in names(pf_var)) {
  ex_r(paste0("2a|", v), pf_var[[v]], prose_cv)
  ex_r(paste0("2c|", v), pf_var[[v]], col_x(phrase_slow, "all4"))
  ex_r(paste0("2d|", v), pf_var[[v]], col_x(beat_cv, "all4"))
}
for (m in MOVEMENTS) ex_r(paste0("2b|", m), col_x(phrase_slow, m), col_x(beat_cv, m))

# Bootstrap 95% CIs for the primary exploratory correlations (Exploratory Metre and Phrasing, Appendix C, Tables C17–C23),
# and for poetry nPVI x composite note nPVI (comp_poetry, last);
# written separately because resampling is not reproduced by the Python check.
set.seed(20261101)
boot_ci <- function(a, b, B = 2000) {
  d <- inner_join(a %>% select(performer, a = x), b %>% select(performer, b = x), by = "performer") %>%
    filter(!is.na(a), !is.na(b))
  rs <- replicate(B, { i <- sample(nrow(d), replace = TRUE); suppressWarnings(cor(d$a[i], d$b[i])) })
  quantile(rs, c(.025, .975), na.rm = TRUE)
}
ex_ci <- list(`1a` = boot_ci(sw, note_npvi_comp), `1b` = boot_ci(col_x(onbeat, "all4"), poetry_npvi),
              `1c` = boot_ci(sw, col_x(onbeat, "all4")), `1_within_speech` = boot_ci(sw, poetry_npvi),
              `1_within_perf` = boot_ci(col_x(onbeat, "all4"), note_npvi_comp),
              `2a` = boot_ci(pf, prose_cv), `2b` = boot_ci(col_x(phrase_slow, "all4"), col_x(beat_cv, "all4")),
              `2c` = boot_ci(pf, col_x(phrase_slow, "all4")), `2d` = boot_ci(pf, col_x(beat_cv, "all4")),
              # Strict-scansion 1c (Results 3.4; Table C22), added 8 Nov 2026. Kept last so
              # the resamples drawn for the CIs above are unchanged.
              `1c_strict` = boot_ci(sw_strict, col_x(onbeat, "all4")),
              # Poetry nPVI x composite note nPVI (r = .721; Results 5.3.1.2), added
              # 19 Dec 2026. A main result, not an exploratory one: it is drawn here
              # only so that it follows the CIs above.
              comp_poetry = boot_ci(poetry_npvi, note_npvi_comp),
              # Strong-weak ratio without the inverted openings, vs on-beat
              # lengthening (r = .352; Results 5.3.4), added 20 Dec 2026.
              # Kept last so the resamples drawn for the CIs above are unchanged.
              `1c_no_inverted` = boot_ci(sw_no_inverted, col_x(onbeat, "all4")))
write_csv(tibble(test = names(ex_ci), ci_low = map_dbl(ex_ci, 1), ci_high = map_dbl(ex_ci, 2)),
          output_path("speech_music", "summaries", "exploratory_metre_phrasing_ci.csv"))
write_csv(reduce(list(rename(sw, strong_weak = x), rename(sw_strict, strong_weak_strict = x),
                      rename(inv_unstressed, inv_unstressed = x),
                      rename(pf, phrase_final = x),
                      rename(select(onbeat, performer, all4), onbeat_lengthening = all4),
                      rename(select(phrase_slow, performer, all4), phrase_slowing = all4)),
                 full_join, by = "performer"),
          output_path("speech_music", "summaries", "exploratory_metre_phrasing_measures.csv"))

# Phrase-end checks (Results 3.4; Appendix G), added 1 Nov 2026.
#   Speech: prose syllable CV recomputed without the 13 phrase-final syllables.
#   Performance: beat CV recomputed per performance without the IBIs that
#   start within the last k beats up to each level-1 phrase end, i.e. with
#   event_beat in (end - k, end], for k = 1, 2, 4. Phrase ends are the
#   end_onset_beat values in organ_score_expression's
#   grouping_accents/<piece>/phrases/_<piece>_phrase_spans.R. IBIs follow
#   _pacing.R exactly: whole-beat grid, one-beat spans, the tempo ceiling, and
#   the 100 ms floor. They reproduce cv_ibi_pct for all 234 performances.
#   Then organ-averaged, with all four movements averaged (NA unless all four).
source("analyses/_tempo_map_helpers.R")
source("analyses/_pacing.R")
cv_pct <- function(x) 100 * sd(x) / mean(x)
prose_cv_noends <- ex_syl %>% filter(corpus == "prose", pron, !position %in% end_pos) %>%
  group_by(performer) %>% summarise(x = cv_pct(dur), .groups = "drop")

phrase_span_file <- function(dir, file) file.path(score_expression_root(), "grouping_accents", dir, "phrases", file)
source(phrase_span_file("542a", "_542a_phrase_spans.R"))
source(phrase_span_file("542b", "_542b_phrase_spans.R"))
source(phrase_span_file("MI", "_MI_phrase_spans.R"))
source(phrase_span_file("MIV", "_MIV_phrase_spans.R"))
phrase_ends_l1 <- list(Fantasia = interpretation_542a_phrase_spans$end_onset_beat,
                       Fugue    = interpretation_542b_phrase_spans$end_onset_beat,
                       MI       = interpretation_mi_phrase_spans$end_onset_beat,
                       MIV      = interpretation_miv_phrase_spans$end_onset_beat)

notes_ibi <- read_csv(notes_csv_path(),
                             col_select = c("performance", "performer", "organ", "piece", "take",
                                            "onset_beat", "onset_sec"),
                             show_col_types = FALSE)
ibi_ret <- ibi_for_summaries(ibi_from_beat_tempo(beat_tempo_from_notes(notes_ibi))) %>%
  mutate(movement = unname(MOVEMENT_CODES[movement]))
near_end <- function(beat, mov, k) {
  map2_lgl(beat, mov, function(b, m) any(b > phrase_ends_l1[[m]] - k & b <= phrase_ends_l1[[m]]))
}
ibi_ret <- ibi_ret %>% mutate(end1 = near_end(event_beat, movement, 1),
                              end2 = near_end(event_beat, movement, 2),
                              end4 = near_end(event_beat, movement, 4))
put("EX|desc|share_ibis_at_phrase_end2", mean(ibi_ret$end2))
beat_cv_perf <- ibi_ret %>% group_by(performance, performer, organ, movement) %>%
  summarise(all = cv_pct(duration_seconds), no1 = cv_pct(duration_seconds[!end1]),
            no2 = cv_pct(duration_seconds[!end2]), no4 = cv_pct(duration_seconds[!end4]),
            .groups = "drop")
stopifnot(isTRUE(all.equal(
  beat_cv_perf %>% group_by(performer, movement) %>% summarise(v = mean(all), .groups = "drop") %>%
    pivot_wider(names_from = movement, values_from = v) %>% arrange(performer) %>% pull(Fugue),
  beat_cv %>% arrange(performer) %>% pull(Fugue), tolerance = 1e-8)))
beat_cv_ends <- map(set_names(c("no1", "no2", "no4")), function(col) {
  beat_cv_perf %>% group_by(performer, movement) %>% summarise(v = mean_na(.data[[col]]), .groups = "drop") %>%
    pivot_wider(names_from = movement, values_from = v) %>%
    mutate(all4 = rowMeans(pick(all_of(MOVEMENTS))))
})
ex_r("2a|prose_cv_without_ends", pf, prose_cv_noends)
ex_r("cv_link|prose_without_ends_x_beat_all", prose_cv_noends, col_x(beat_cv, "all4"))
for (k in c("no1", "no2", "no4")) ex_r(paste0("2b|beat_cv_", k), col_x(phrase_slow, "all4"), col_x(beat_cv_ends[[k]], "all4"))
for (k in c("no2", "no4")) {
  ex_r(paste0("cv_link|prose_all_x_beat_", k), prose_cv, col_x(beat_cv_ends[[k]], "all4"))
  ex_r(paste0("cv_link|prose_without_ends_x_beat_", k), prose_cv_noends, col_x(beat_cv_ends[[k]], "all4"))
}
ex_r("beat_cv_all_x_beat_cv_no2", col_x(beat_cv, "all4"), col_x(beat_cv_ends$no2, "all4"))
for (m in MOVEMENTS) ex_r(paste0("2b|beat_cv_no2|", m), col_x(phrase_slow, m), col_x(beat_cv_ends$no2, m))

# ---------------------------------------------------------------------------
# Write, then compare with the independently computed expected values
# ---------------------------------------------------------------------------
values <- tibble(key = names(vals), value = unlist(vals))
write_csv(values, output_path("speech_music", "summaries", "results_section3_values.csv"))

expected_path <- "docs/speech_music/checks/results_section3_expected_values.csv"
if (file.exists(expected_path)) {
  check <- read_csv(expected_path, show_col_types = FALSE) %>%
    full_join(values, by = "key") %>%
    mutate(diff = value - expected,
           status = case_when(is.na(value) ~ "missing in R",
                              is.na(expected) ~ "not expected",
                              abs(diff) > TOLERANCE ~ "MISMATCH",
                              TRUE ~ "ok"))
  write_csv(check, output_path("speech_music", "summaries", "results_section3_check.csv"))
  message(sprintf("Section 3 values: %d keys; %d ok, %d mismatched, %d missing, %d unexpected.",
                  nrow(check), sum(check$status == "ok"), sum(check$status == "MISMATCH"),
                  sum(check$status == "missing in R"), sum(check$status == "not expected")))
  bad <- check %>% filter(status != "ok")
  if (nrow(bad) > 0) print(bad, n = Inf)
} else {
  message("No expected-values file found; wrote values only.")
}
