# Score-based voice labels for Mendelssohn IV.
#
# Pedal = Q track 0. Soprano = the dominant moving line (may share a
# pedal note). Other manuals stay unvoiced for now.
# Do not run this file directly.

source("grouping_accents/MIV/_MIV_manual_grouping_data.R")
source("grouping_accents/MIV/voices/_MIV_voice_claims.R")

manual_miv_voice_excerpt <- "voices"
manual_miv_claim_beat_tol <- 0.22

manual_miv_parse_pitch_token <- function(pitch) {
  pitch <- str_replace_all(pitch, "\\s+", "")
  pitch <- str_replace(pitch, "♭", "b")
  m <- str_match(pitch, "^([A-Ga-g](?:#|b|is|es)?)(-?\\d+)?$")
  if (is.na(m[[1, 1]])) {
    return(list(pc = NA_integer_, oct = NA_integer_, midi = NA_integer_, raw = pitch))
  }
  tok <- str_to_title(m[[1, 2]])
  tok <- str_replace(tok, "is$", "#")
  tok <- str_replace(tok, "es$", "b")
  pc <- unname(manual_miv_pitch_classes[[tok]])
  oct <- if (is.na(m[[1, 3]])) NA_integer_ else as.integer(m[[1, 3]])
  midi <- if (!is.na(pc) && !is.na(oct)) (oct + 1L) * 12L + as.integer(pc) else NA_integer_
  list(pc = pc, oct = oct, midi = midi, raw = pitch)
}

manual_miv_find_claim_hits <- function(score, bar, beat, pitch, already) {
  parsed <- manual_miv_parse_pitch_token(pitch)
  idx <- which(
    score$bar_number == bar &
      abs(score$beat_number - beat) <= manual_miv_claim_beat_tol
  )
  if (!is.na(parsed$midi)) {
    hit <- idx[score$pitch_midi[idx] == parsed$midi]
  } else if (!is.na(parsed$pc)) {
    hit <- idx[(score$pitch_midi[idx] %% 12L) == parsed$pc]
  } else {
    hit <- integer()
  }
  setdiff(hit, already)
}

manual_miv_pick_hit <- function(score, hits, beat) {
  if (length(hits) == 0) {
    return(integer())
  }
  hits[order(abs(score$beat_number[hits] - beat), -score$pitch_midi[hits])][[1]]
}

manual_miv_assign_hit <- function(score, extra, hit, score_voice, method, note) {
  if (length(hit) != 1L) {
    return(list(score = score, extra = extra))
  }
  if (is.na(score$score_voice[hit])) {
    score$score_voice[hit] <- score_voice
    score$assignment_method[hit] <- method
    if (!is.na(note) && nzchar(note)) {
      score$annotation_note[hit] <- note
    }
  } else if (identical(score$score_voice[hit], score_voice)) {
    if (!is.na(note) && nzchar(note) && is.na(score$annotation_note[hit])) {
      score$annotation_note[hit] <- note
    }
  } else {
    copy <- score[hit, ]
    copy$score_voice <- score_voice
    copy$assignment_method <- "shared_duplicate"
    copy$is_shared_copy <- TRUE
    copy$annotation_note <- note
    extra[[length(extra) + 1]] <- copy
  }
  list(score = score, extra = extra)
}

assign_miv_score_voices <- function(score_template) {
  score <- score_template %>%
    mutate(
      pitch_midi = as.integer(round(pitch_score)),
      score_voice = NA_character_,
      assignment_method = NA_character_,
      annotation_note = NA_character_,
      is_shared_copy = FALSE,
      is_pedal = !is.na(track) & track == 0
    )
  score$score_voice[score$is_pedal] <- "Pedal"
  score$assignment_method[score$is_pedal] <- "queens_track0"

  extra <- list()
  unmatched <- list()
  used_by_voice <- list()
  claims <- manual_miv_voice_claims()

  for (i in seq_len(nrow(claims))) {
    row <- claims[i, ]
    voice <- row$score_voice[[1]]
    already <- used_by_voice[[voice]]
    if (is.null(already)) {
      already <- integer()
    }
    note <- row$annotation_note[[1]]
    if (is.na(note)) {
      note <- NA_character_
    }

    if (identical(row$op[[1]], "pitch")) {
      hits <- manual_miv_find_claim_hits(
        score, row$bar[[1]], row$beat[[1]], row$pitch[[1]], already
      )
      hit <- manual_miv_pick_hit(score, hits, row$beat[[1]])
      if (length(hit) == 0) {
        unmatched[[length(unmatched) + 1]] <- row
        next
      }
      used_by_voice[[voice]] <- c(already, hit)
      out <- manual_miv_assign_hit(score, extra, hit, voice, "explicit_inner", note)
      score <- out$score
      extra <- out$extra
    }
  }

  if (length(extra) > 0) {
    score <- bind_rows(score, bind_rows(extra))
  }
  score <- score %>%
    arrange(onset_beat, desc(pitch_score), score_voice, partid)

  list(
    score = score,
    unmatched_explicit = if (length(unmatched) == 0) {
      tibble()
    } else {
      bind_rows(unmatched)
    }
  )
}

score_miv_voices <- function(score_template = load_miv_score_template()) {
  assigned <- assign_miv_score_voices(score_template)
  list(
    score_notes = assigned$score,
    unmatched_explicit = assigned$unmatched_explicit
  )
}

manual_miv_unvoiced_notes <- function(score_notes) {
  score_notes %>%
    filter(!is_shared_copy, is.na(score_voice)) %>%
    transmute(
      partid,
      bar_number,
      beat_number,
      pitch_name,
      pitch_score,
      duration_beat,
      track,
      onset_beat
    ) %>%
    arrange(onset_beat, desc(pitch_score))
}

manual_miv_soprano_gaps <- function(score_notes) {
  sop <- score_notes %>%
    filter(score_voice == "Soprano" | (is_shared_copy & score_voice == "Soprano"))
  sop
}

manual_miv_voice_output <- function(category, filename) {
  grouping_accents_output("MIV", manual_miv_voice_excerpt, category, filename)
}
