# Score-based voice labels for Mendelssohn I.
#
# Pedal = Q track 0. Bass is a chorale inner/bass line, not pedal.
# Splits may share a score note (duplicate rows). Do not run this file directly.

source("grouping_accents/MI/_MI_manual_grouping_data.R")
source("grouping_accents/MI/voices/_MI_voice_claims.R")

manual_mi_voice_excerpt <- "voices"
manual_mi_claim_beat_tol <- 0.14

manual_mi_parse_pitch_token <- function(pitch) {
  pitch <- str_replace_all(pitch, "\\s+", "")
  pitch <- str_replace(pitch, "♭", "b")
  m <- str_match(pitch, "^([A-Ga-g](?:#|b|is|es)?)(-?\\d+)?$")
  if (is.na(m[[1, 1]])) {
    return(list(pc = NA_integer_, oct = NA_integer_, midi = NA_integer_, raw = pitch))
  }
  tok <- str_to_title(m[[1, 2]])
  tok <- str_replace(tok, "is$", "#")
  tok <- str_replace(tok, "es$", "b")
  pc <- unname(manual_mi_pitch_classes[[tok]])
  oct <- if (is.na(m[[1, 3]])) NA_integer_ else as.integer(m[[1, 3]])
  midi <- if (!is.na(pc) && !is.na(oct)) (oct + 1L) * 12L + as.integer(pc) else NA_integer_
  list(pc = pc, oct = oct, midi = midi, raw = pitch)
}

manual_mi_find_claim_hits <- function(score, bar, beat, pitch, already, manuals_only = TRUE) {
  parsed <- manual_mi_parse_pitch_token(pitch)
  idx <- which(
    score$bar_number == bar &
      abs(score$beat_number - beat) <= manual_mi_claim_beat_tol
  )
  if (manuals_only) {
    idx <- idx[!score$is_pedal[idx]]
  }
  if (!is.na(parsed$midi)) {
    hit <- idx[score$pitch_midi[idx] == parsed$midi]
  } else if (!is.na(parsed$pc)) {
    hit <- idx[(score$pitch_midi[idx] %% 12L) == parsed$pc]
  } else {
    hit <- integer()
  }
  setdiff(hit, already)
}

manual_mi_pick_hit <- function(score, hits, beat) {
  if (length(hits) == 0) {
    return(integer())
  }
  hits[order(abs(score$beat_number[hits] - beat), -score$pitch_midi[hits])][[1]]
}

manual_mi_assign_hit <- function(score, extra, hit, score_voice, method, note) {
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

manual_mi_onsets_in_window <- function(score, start_bar, start_beat, end_bar, end_beat) {
  s <- manual_mi_score_beat(start_bar, start_beat)
  e <- manual_mi_score_beat(end_bar, end_beat)
  ons <- sort(unique(score$onset_beat[score$onset_beat >= s - 1e-9 & score$onset_beat <= e + 1e-9]))
  ons
}

assign_mi_score_voices <- function(score_template) {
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
  claims <- manual_mi_voice_claims()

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
      hits <- manual_mi_find_claim_hits(
        score, row$bar[[1]], row$beat[[1]], row$pitch[[1]], already,
        manuals_only = !isTRUE(row$include_pedal[[1]])
      )
      hit <- manual_mi_pick_hit(score, hits, row$beat[[1]])
      if (length(hit) == 0) {
        unmatched[[length(unmatched) + 1]] <- row
        next
      }
      used_by_voice[[voice]] <- c(already, hit)
      out <- manual_mi_assign_hit(score, extra, hit, voice, "explicit_inner", note)
      score <- out$score
      extra <- out$extra
    } else if (identical(row$op[[1]], "top_k")) {
      idx <- which(
        score$bar_number == row$bar[[1]] &
          abs(score$beat_number - row$beat[[1]]) <= manual_mi_claim_beat_tol &
          !score$is_pedal
      )
      idx <- idx[is.na(score$score_voice[idx]) | score$assignment_method[idx] == "explicit_inner"]
      idx <- idx[is.na(score$score_voice[idx])]
      idx <- idx[order(-score$pitch_midi[idx])]
      k <- as.integer(row$k[[1]])
      if (length(idx) < k) {
        unmatched[[length(unmatched) + 1]] <- row
      }
      take <- idx[seq_len(min(k, length(idx)))]
      for (hit in take) {
        used_by_voice[[voice]] <- c(used_by_voice[[voice]], hit)
        out <- manual_mi_assign_hit(score, extra, hit, voice, "top_k", note)
        score <- out$score
        extra <- out$extra
      }
    } else if (identical(row$op[[1]], "remaining")) {
      idx <- which(
        score$bar_number == row$bar[[1]] &
          abs(score$beat_number - row$beat[[1]]) <= manual_mi_claim_beat_tol &
          !score$is_pedal &
          is.na(score$score_voice)
      )
      if (length(idx) == 0) {
        unmatched[[length(unmatched) + 1]] <- row
        next
      }
      for (hit in idx) {
        used_by_voice[[voice]] <- c(used_by_voice[[voice]], hit)
        out <- manual_mi_assign_hit(score, extra, hit, voice, "remaining_manual", note)
        score <- out$score
        extra <- out$extra
      }
    } else if (row$op[[1]] %in% c("follow_high", "follow_low")) {
      ons <- manual_mi_onsets_in_window(
        score, row$bar[[1]], row$beat[[1]], row$end_bar[[1]], row$end_beat[[1]]
      )
      path <- if (is.na(row$pitches[[1]]) || !nzchar(row$pitches[[1]])) {
        character()
      } else {
        str_split(row$pitches[[1]], "\\s*-\\s*")[[1]]
      }
      path <- path[nzchar(path) & !path %in% c("rest", "quaver_rest")]
      path_i <- 1L
      prev_off <- -Inf
      for (on in ons) {
        idx <- which(near(score$onset_beat, on, tol = 1e-8) & !score$is_pedal)
        open <- idx[is.na(score$score_voice[idx])]
        if (length(open) == 0) {
          next
        }
        if (identical(row$op[[1]], "follow_high") && prev_off > on + 1e-9) {
          next
        }
        if (path_i <= length(path)) {
          parsed <- manual_mi_parse_pitch_token(path[[path_i]])
          match_open <- open
          if (!is.na(parsed$midi)) {
            match_open <- open[score$pitch_midi[open] == parsed$midi]
          } else if (!is.na(parsed$pc)) {
            match_open <- open[(score$pitch_midi[open] %% 12L) == parsed$pc]
          }
          if (length(match_open) == 0) {
            next
          }
          open <- match_open
          path_i <- path_i + 1L
        }
        hit <- if (identical(row$op[[1]], "follow_high")) {
          open[which.max(score$pitch_midi[open])]
        } else {
          open[which.min(score$pitch_midi[open])]
        }
        used_by_voice[[voice]] <- c(used_by_voice[[voice]], hit)
        out <- manual_mi_assign_hit(score, extra, hit, voice, row$op[[1]], note)
        score <- out$score
        extra <- out$extra
        prev_off <- score$onset_beat[hit] + score$duration_beat[hit]
      }
      if (length(path) > 0 && path_i <= length(path)) {
        unmatched[[length(unmatched) + 1]] <- row %>%
          mutate(pitch = paste(path[path_i:length(path)], collapse = "-"))
      }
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

score_mi_voices <- function(score_template = load_mi_score_template()) {
  assigned <- assign_mi_score_voices(score_template)
  list(
    score_notes = assigned$score,
    unmatched_explicit = assigned$unmatched_explicit
  )
}

manual_mi_unvoiced_notes <- function(score_notes) {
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

manual_mi_voice_output <- function(category, filename) {
  grouping_accents_output("MI", manual_mi_voice_excerpt, category, filename)
}
