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
# Step 7e: 25-04, 'the bass leads from beat 3 of 22' (Fantasia), point list set by KE (18 Nov) before
# the new points were run. KE's reading of his words: the pedal onsets become tighter with the manuals,
# or even slightly ahead; or the pedal is joined more tightly.
#   B1  From 22/3 to 24/1 the pedal sounds earlier against the hands than his usual elsewhere in the
#       Fantasia (pedal onset minus the first manual onset at shared onsets, median), by at least 20 ms.
#   B2  ... or tighter: the size of that asynchrony (|pedal - manual|) smaller than his usual by at least 20 ms.
#   B3  The pedal joined more tightly in 22/3-24/1 (joins ending before 24/1) than his usual pedal join
#       in the Fantasia: median lift smaller by at least 20 ms.
#   B4  'From 22/3': the same three measures in 20/1-22/2.75 (descriptive), to see whether the change
#       starts at 22/3.
# Queens' first; Emmanuel only where pedal and manual onsets were both captured (pedal at Emmanuel
# exists only through the Great-to-Pedal coupler). The same measures for every player give the context.
suppressPackageStartupMessages({ library(tidyverse) })
source("analyses/organ_comparison/step7e_helpers.R"); source("tools/output_paths.R")
rd <- function(f) read_csv(output_path("organ_comparison", "summaries", f), show_col_types = FALSE)
LD <- rd("step7e_fantasia_pedal_leads.csv"); J <- rd("step7e_fantasia_joins_by_voice.csv") %>% filter(score_voice == "Pedal")
bb <- function(x) { s <- as.numeric(strsplit(x, "/")[[1]]); bar_beat_to_onset_beat("542a", s[1], s[2]) }
A <- bb("22/3"); Z <- bb("24/1"); A0 <- bb("20/1")
md <- function(x) if (length(x) == 0 || all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
ms <- function(x) ifelse(is.na(x), "NA", paste0(round(1000 * x), " ms"))

measures <- function(p, o) {
  l <- LD %>% filter(performer == p, organ == o); j <- J %>% filter(performer == p, organ == o)
  inw <- l$onset_beat >= A - 1e-6 & l$onset_beat <= Z + 1e-6; pre <- l$onset_beat >= A0 - 1e-6 & l$onset_beat < A - 1e-6
  jin <- j$onset_beat >= A - 1e-6 & j$next_onset_beat < Z - 1e-6; jpre <- j$onset_beat >= A0 - 1e-6 & j$next_onset_beat <= A + 1e-6
  tibble(performer = p, organ = o,
    n_async = sum(inw), async = md(l$lead_sec[inw]), async_usual = if (sum(!inw) >= 5) md(l$lead_sec[!inw]) else NA_real_,
    abs_async = md(abs(l$lead_sec[inw])), abs_usual = if (sum(!inw) >= 5) md(abs(l$lead_sec[!inw])) else NA_real_,
    n_async_pre = sum(pre), async_pre = md(l$lead_sec[pre]),
    n_join = sum(jin), lift = md(j$lift_sec[jin]), lift_usual = if (nrow(j) >= 5) md(j$lift_sec) else NA_real_,
    n_join_pre = sum(jpre), lift_pre = md(j$lift_sec[jpre]))
}
pl <- bind_rows(LD %>% distinct(performer, organ), J %>% distinct(performer, organ)) %>% distinct()
all <- map2_dfr(pl$performer, pl$organ, measures) %>%
  mutate(ok_B1 = map2_lgl(async, async_usual, ~ if (is.na(.x) || is.na(.y)) NA else lt_s(.x, .y)),
         ok_B2 = map2_lgl(abs_async, abs_usual, ~ if (is.na(.x) || is.na(.y)) NA else lt_s(.x, .y)),
         ok_B3 = map2_lgl(lift, lift_usual, ~ if (is.na(.x) || is.na(.y)) NA else lt_s(.x, .y)))
# measurable only with at least 2 shared onsets / 2 joins in the window
all <- all %>% mutate(ok_B1 = if_else(n_async < 2, NA, ok_B1), ok_B2 = if_else(n_async < 2, NA, ok_B2), ok_B3 = if_else(n_join < 2, NA, ok_B3))
.near_7e$n <- 0L
write_csv(all, output_path("organ_comparison", "summaries", "step7e_25_04_bass_all_players.csv"))

g <- function(o, col) { d <- all %>% filter(organ == o, !is.na(.data[[col]])); sprintf("%d of %d players", sum(d[[col]]), nrow(d)) }
s <- function(o) all %>% filter(performer == "25", organ == o)
one <- function(x) if (length(x) == 0 || is.na(x)) NA else x
res <- function(e, q) verdict_7e(one(e), one(q))
sk <- list(E = s("E"), Q = s("Q"))
rows <- tibble(claim_id = "25-04", point = c("B1", "B2", "B3", "B4"),
  sub_prediction = c("The bass leads from 22/3: pedal earlier against the hands than his usual (by at least 20 ms)",
                     "... or tighter: the pedal-hands asynchrony smaller than his usual (by at least 20 ms)",
                     "... or the pedal joined more tightly in 22/3-24/1 than his usual pedal (by at least 20 ms)",
                     "'From 22/3': the same measures in 20/1-22/2 (does the change start at 22/3?)"),
  organ = "both", measure = c("Q (pedal minus first manual onset)", "Q (|pedal minus manual|)", "K (pedal lifts)", "Q / K"),
  claimant_value = c(
    paste(sapply(c("E","Q"), function(o) with(sk[[o]], sprintf("%s: %s (n %d) vs usual %s", o, ms(async), n_async, ms(async_usual)))), collapse = " | "),
    paste(sapply(c("E","Q"), function(o) with(sk[[o]], sprintf("%s: %s vs usual %s", o, ms(abs_async), ms(abs_usual)))), collapse = " | "),
    paste(sapply(c("E","Q"), function(o) with(sk[[o]], sprintf("%s: %s (n %d) vs usual %s", o, ms(lift), n_join, ms(lift_usual)))), collapse = " | "),
    paste(sapply(c("E","Q"), function(o) with(sk[[o]], sprintf("%s: 20/1-22/2 pedal-hands %s (n %d), lift %s (n %d); 22/3-24/1 %s, lift %s", o, ms(async_pre), n_async_pre, ms(lift_pre), n_join_pre, ms(async), ms(lift)))), collapse = " | ")),
  comparison = c("< usual - 20 ms", "< usual - 20 ms", "< usual - 20 ms", "descriptive"),
  result = c(res(sk$E$ok_B1, sk$Q$ok_B1), res(sk$E$ok_B2, sk$Q$ok_B2), res(sk$E$ok_B3, sk$Q$ok_B3), "descriptive: before and from 22/3"),
  notes = c(sprintf("Group, same test: E %s; Q %s. Positive = pedal after the hands.", g("E","ok_B1"), g("Q","ok_B1")),
            sprintf("Group: E %s; Q %s.", g("E","ok_B2"), g("Q","ok_B2")),
            sprintf("Group: E %s; Q %s. Emmanuel pedal only through the coupler.", g("E","ok_B3"), g("Q","ok_B3")), ""))
write_csv(rows, output_path("organ_comparison", "summaries", "step7e_25_04_bass.csv"))
print(as.data.frame(rows %>% select(point, claimant_value, result, notes)), right = FALSE)
cat("\nAll players, Queens':\n"); print(as.data.frame(all %>% filter(organ == "Q") %>% transmute(performer, n_async, async = round(1000*async), usual = round(1000*async_usual), lift = round(1000*lift), lift_usual = round(1000*lift_usual), ok_B1, ok_B2, ok_B3)))
