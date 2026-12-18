# Pedal + soprano (dominant moving line) for Mendelssohn IV.

miv_claim <- function(
  op,
  voice,
  bar,
  beat,
  end_bar = bar,
  end_beat = beat,
  pitch = NA_character_,
  pitches = NA_character_,
  k = NA_real_,
  annotation_note = NA_character_
) {
  tibble(
    op = op,
    score_voice = voice,
    bar = bar,
    beat = beat,
    end_bar = end_bar,
    end_beat = end_beat,
    pitch = pitch,
    pitches = pitches,
    k = k,
    annotation_note = annotation_note
  )
}

miv_seq <- function(voice, start_bar, start_beat, pitches, step = 0.5, annotation_note = NA_character_) {
  toks <- str_split(str_replace_all(pitches, "\\s+", ""), "-")[[1]]
  toks <- toks[nzchar(toks)]
  bar <- start_bar
  beat <- start_beat
  out <- list()
  for (tok in toks) {
    if (tok %in% c("rest", "R", "quaver_rest")) {
      beat <- beat + step
    } else {
      out[[length(out) + 1]] <- miv_claim(
        "pitch", voice, bar, beat,
        pitch = tok, annotation_note = annotation_note
      )
      beat <- beat + step
    }
    while (beat >= 5 - 1e-9) {
      bar <- bar + 1
      beat <- beat - 4
    }
  }
  bind_rows(out)
}

manual_miv_voice_claims <- function() {
  bind_rows(
    miv_seq(
      "Soprano", 1, 1,
      "C3-F3-A3-C4-F4-A4-C5-F5-G4-F5-E5-D5-C5-Bb4-G4-E4-F3-A3-C4-F4-A4-C5-F5-A5-Bb4-A5-G5-F5-E5-C5-Bb4-G4-A3-C4-Eb4-F#4-C5-Eb5-A5-C6-D5-C6-Bb5-A5-G5-F5-D5-Bb4-G4-F5-D5-Bb4-G4-D4-E4-F4"
    ),
    miv_claim("pitch", "Soprano", 8, 1, pitch = "E4"),
    miv_seq("Soprano", 8, 1.5, "E2-G2-B2-C3-E3-G3-C4"),
    miv_seq(
      "Soprano", 9, 1,
      "F5-D5-G4-F4-D4-B3-G3-F4-E4-G3-C4-E4-G4-C5-E5-G5-F4-G5-F5-A5-D5-F5-B4-D5"
    ),
    miv_seq("Soprano", 12, 1, "G4-A4-Bb4-C#5"),
    miv_claim("pitch", "Soprano", 12, 3, pitch = "E5"),
    miv_seq("Soprano", 13, 1.5, "C#5-D5-E5-D5-A4-G4-A4"),
    miv_seq("Soprano", 14, 1, "F4-A4-C#4-E4-D4-F4-D4-B3"),
    miv_claim("pitch", "Soprano", 15, 1, pitch = "Ab4"),
    miv_seq("Soprano", 15, 1.5, "E3-G#3-B3-E4-G#4-B4-E5"),
    miv_claim("pitch", "Soprano", 16, 1, pitch = "Ab4"),
    miv_seq("Soprano", 16, 1.5, "F5-E5-D5-C5-B4-Ab4-E4"),
    miv_seq("Soprano", 17, 1, "C3-E3-A3-C4-A4-C5-E5-A5"),
    miv_seq("Soprano", 18, 1, "D5-A5-G#5-F5-E5-D5-B4-G#4"),
    miv_seq("Soprano", 19, 1, "C#3-E3-A3-C#4-E4-A4-C#5"),
    miv_seq("Soprano", 20, 1, "C#5-Bb5-A5-G5-F5-E5-C#5-A4"),
    miv_claim("pitch", "Soprano", 21, 1, pitch = "D4"),
    miv_seq("Soprano", 21, 1.5, "A5-G5-F5-E5-D5-A4-F4"),
    miv_claim("pitch", "Soprano", 22, 1, pitch = "C#4"),
    miv_seq("Soprano", 22, 1.5, "G5-E5-C#5-A4-G4-E4-C#4"),
    miv_seq(
      "Soprano", 23, 1,
      paste(
        "A2-D3-F#3-A3-D4-F#4-A4-D5-E4-D5-C#5-B4-A4-G4-E4-C#4",
        "rest-F#3-A3-D4-F#4-A4-D5-F#5-G4-F#5-E5-D5-C#5-A4-G4-E4",
        "A4-F#4-D4-A3-A4-F#4-D4-A3-Bb4-G4-C#4-Bb3-C5-A4-F#4-C4",
        "D5-Bb4-G4-D4-D5-B4-G4-D4-Eb5-C5-F#4-Eb4-F5-D5-B4-F4",
        "G5-Eb5-C5-G4-C5-G4-E4-C4-D5-B4-F4-D4-E5-Bb4-G4-E4",
        "F5-C5-Ab4-F4-F5-C5-A4-F4-G5-E5-Bb4-G4-A5-Eb5-C5-A4",
        sep = "-"
      )
    ),
    miv_seq(
      "Soprano", 35, 1,
      "Bb5-Gb5-Db5-Bb4-Gb4-Db4-Bb3-Gb3-Gb5-Db5-A4-Gb4-Db4-A3-Gb3-Db3-Gb5-Eb5-Db5-Ab4-Gb4-Eb4-Db4-Ab3-Gb4-Eb4-C4-Ab3-Gb3-Eb3-C3-Ab2"
    ),
    miv_seq(
      "Soprano", 39, 1.5,
      "Db3-F3-Ab3-Db4-F4-Ab4-Db5-Eb4-Db5-C5-Bb4-Ab4-Gb4-Eb4-C4-Db3-F3-Ab3-Db4-F4-Ab4-Db5-F5-Gb4-F5-Eb5-Db5-C5-A4-Gb4-Eb4"
    ),
    miv_seq("Soprano", 43, 1, "F3-Ab3-Db4-F4-Ab4-Db5-F5-Ab5"),
    miv_seq("Soprano", 44, 1, "F3-A3-Db4-F4-A4-Db5-F5-A5"),
    miv_seq("Soprano", 45, 1, "F3-Bb3-Db4-F4-Bb4-Db5-F5-Bb5"),
    miv_seq("Soprano", 46, 1, "F3-Ab3-C4-F4-C5-F5-Ab5-C6"),
    miv_seq("Soprano", 47, 1.5, "Ab5-F5-D5-B4-Ab4-F4-D4-B3-Ab3-F3"),
    miv_claim("pitch", "Soprano", 48, 3, pitch = "B2"),
    miv_seq("Soprano", 48, 3.5, "D3-B2-D3"),
    miv_claim("pitch", "Soprano", 49, 1, pitch = "G2"),
    miv_seq("Soprano", 49, 1.5, "G5-F5-D5-B4-G4-F4-D4-B3-G3-F3-D3"),
    miv_claim("pitch", "Soprano", 50, 3.5, pitch = "B2"),
    miv_seq("Soprano", 50, 4, "G2-B2"),
    miv_claim("pitch", "Soprano", 51, 1, pitch = "E2"),
    miv_seq("Soprano", 51, 1.5, "Bb5-G5-E5-C#5-Bb4-G4-E4-C#4-Bb3-G3-E3-C#3"),
    miv_seq("Soprano", 52, 3.5, "G2-E2-G2"),
    miv_claim("pitch", "Soprano", 53, 1, pitch = "C2"),
    miv_seq("Soprano", 53, 1.5, "E5-C5-Bb4-G4-E4-C4-Bb3-G3-E3"),
    miv_seq("Soprano", 54, 3.5, "Bb2-G2-C3"),
    miv_claim("pitch", "Soprano", 55, 1, pitch = "F5"),
    miv_seq("Soprano", 55, 1, "C3-F3-A3-C4-F4-A4-C5-F5"),
    miv_claim("pitch", "Soprano", 56, 1, pitch = "G4"),
    miv_seq("Soprano", 56, 1.5, "F5-E5-D5"),
    miv_claim("pitch", "Soprano", 56, 3, pitch = "G5"),
    miv_claim("pitch", "Soprano", 56, 4, pitch = "C5"),
    miv_seq("Soprano", 57, 1, "F3-A3-C4-F4-A4-C5-F5-A5"),
    miv_claim("pitch", "Soprano", 58, 1, pitch = "Bb4"),
    miv_seq("Soprano", 58, 1.5, "A5-G5-A5"),
    miv_claim("pitch", "Soprano", 58, 3, pitch = "Bb5"),
    miv_claim("pitch", "Soprano", 58, 4, pitch = "E5"),
    miv_seq("Soprano", 59, 1, "A3-C4-Eb4-F#4-A4-C5-Eb5-F#5"),
    miv_seq("Soprano", 60, 1, "D5-C6-Bb5-A5"),
    miv_claim("pitch", "Soprano", 60, 3, pitch = "Bb5"),
    miv_claim("pitch", "Soprano", 60, 4, pitch = "A5"),
    miv_claim("pitch", "Soprano", 61, 1, pitch = "G5"),
    miv_claim("pitch", "Soprano", 61, 2.5, pitch = "D5"),
    miv_claim("pitch", "Soprano", 61, 3, pitch = "E5"),
    miv_claim("pitch", "Soprano", 61, 4, pitch = "F5"),
    miv_claim("pitch", "Soprano", 62, 1, pitch = "E5"),
    miv_claim("pitch", "Soprano", 62, 3, pitch = "C5"),
    miv_claim("pitch", "Soprano", 63, 1.5, pitch = "A4"),
    miv_claim("pitch", "Soprano", 63, 2, pitch = "B4"),
    miv_claim("pitch", "Soprano", 63, 2.5, pitch = "C5", annotation_note = "Prose C4; score C5"),
    miv_claim("pitch", "Soprano", 63, 3, pitch = "D5"),
    miv_claim("pitch", "Soprano", 63, 4, pitch = "G4"),
    miv_claim("pitch", "Soprano", 64, 1, pitch = "E5", annotation_note = "Prose omitted pitch; score E5"),
    miv_claim("pitch", "Soprano", 64, 1.5, pitch = "G4"),
    miv_claim("pitch", "Soprano", 64, 2, pitch = "E4"),
    miv_claim("pitch", "Soprano", 64, 2.5, pitch = "F4"),
    miv_claim("pitch", "Soprano", 64, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 64, 4, pitch = "C4"),
    miv_claim("pitch", "Soprano", 65, 1, pitch = "F4"),
    miv_claim("pitch", "Soprano", 65, 1.5, pitch = "C5"),
    miv_claim("pitch", "Soprano", 65, 2, pitch = "D5"),
    miv_claim("pitch", "Soprano", 65, 2.5, pitch = "E5"),
    miv_claim("pitch", "Soprano", 65, 3, pitch = "F5"),
    miv_claim("pitch", "Soprano", 65, 4, pitch = "B4"),
    miv_claim("pitch", "Soprano", 66, 1, pitch = "G5", annotation_note = "Prose omitted pitch; score G5"),
    miv_claim("pitch", "Soprano", 66, 1.5, pitch = "G4"),
    miv_claim("pitch", "Soprano", 66, 2, pitch = "E5"),
    miv_claim("pitch", "Soprano", 66, 2.5, pitch = "D5"),
    miv_claim("pitch", "Soprano", 66, 3, pitch = "C5"),
    miv_claim("pitch", "Soprano", 66, 4, pitch = "G4"),
    miv_claim("pitch", "Soprano", 67, 1, pitch = "C5"),
    miv_seq("Soprano", 67, 1.5, "Bb5-G5-F5-E5-D5-C5-Bb4"),
    miv_seq("Soprano", 68, 1, "A4-C5-F5-D5", step = 1),
    miv_claim("pitch", "Soprano", 69, 1, pitch = "C5"),
    miv_claim("pitch", "Soprano", 69, 2, pitch = "A4"),
    miv_claim("pitch", "Soprano", 69, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 69, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 69, 4.5, pitch = "Bb4"),
    miv_seq("Soprano", 70, 1, "A4-F4-C5-F4", step = 1),
    miv_claim("pitch", "Soprano", 71, 1, pitch = "D5"),
    miv_claim("pitch", "Soprano", 71, 2, pitch = "F4"),
    miv_claim("pitch", "Soprano", 71, 3, pitch = "Eb5"),
    miv_claim("pitch", "Soprano", 71, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 71, 4.5, pitch = "C5"),
    miv_seq("Soprano", 72, 1, "F5-F5-Bb5-G5", step = 1),
    miv_claim("pitch", "Soprano", 73, 1, pitch = "F5"),
    miv_claim("pitch", "Soprano", 73, 2, pitch = "D5"),
    miv_claim("pitch", "Soprano", 73, 3, pitch = "C5"),
    miv_claim("pitch", "Soprano", 73, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 73, 4.5, pitch = "Eb5"),
    miv_seq("Soprano", 74, 1, "D5-Bb4-F5-Bb4-G5-Bb4-A5-Bb4", step = 1),
    miv_seq(
      "Soprano", 76, 1,
      "Bb5-A5-Bb5-A5-G5-F5-G5-F5-E5-D5-C5-G5-F5-E5-D5-A5-G5-F5-E5-D5-C5-Bb4-G4-E4-D5-C5-A4-F4-E5-C5-Bb4-G4"
    ),
    miv_claim("pitch", "Soprano", 80, 1, pitch = "F5"),
    miv_claim("pitch", "Soprano", 80, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 80, 4, pitch = "Bb4"),
    miv_seq("Soprano", 81, 1, "F4-A4-C5-F5-Bb4-F5-E5-D5"),
    miv_seq("Soprano", 82, 1, "C5-C5-F5-D5", step = 1),
    miv_claim("pitch", "Soprano", 83, 1, pitch = "C5"),
    miv_claim("pitch", "Soprano", 83, 2, pitch = "A4"),
    miv_claim("pitch", "Soprano", 83, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 83, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 83, 4.5, pitch = "Bb4"),
    miv_seq("Soprano", 84, 1, "A4-E4-F4-C4"),
    miv_claim("pitch", "Soprano", 84, 3, pitch = "C5"),
    miv_claim("pitch", "Soprano", 85, 2, pitch = "D5"),
    miv_claim("pitch", "Soprano", 85, 3, pitch = "Eb5"),
    miv_claim("pitch", "Soprano", 85, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 86, 1.5, pitch = "F#4"),
    miv_claim("pitch", "Soprano", 86, 2, pitch = "G4"),
    miv_claim("pitch", "Soprano", 86, 2.5, pitch = "D4"),
    miv_claim("pitch", "Soprano", 86, 3, pitch = "D5"),
    miv_claim("pitch", "Soprano", 87, 2, pitch = "E5"),
    miv_claim("pitch", "Soprano", 87, 3, pitch = "F5"),
    miv_claim("pitch", "Soprano", 87, 4, pitch = "E5"),
    miv_seq("Soprano", 88, 2, "E5-A5-F5-E5-C5-B4", step = 1),
    miv_claim("pitch", "Soprano", 89, 4, pitch = "C5"),
    miv_claim("pitch", "Soprano", 89, 4.5, pitch = "D5"),
    miv_seq("Soprano", 90, 1, "C5-Ab4-A4-E4"),
    miv_claim("pitch", "Soprano", 90, 3, pitch = "E5"),
    miv_seq(
      "Soprano", 91, 1,
      "D5-F5-E5-D5-G5-C#5-A4-G5-F5-A5-F5-D5-A4-F4-D4-A3-A4-F4-D4-A3-F3-D3-A2-F2-G2-Bb2-D3-F3-G3-Bb3-D4-F4-G4-D5-Bb5-A5-G5-F5-D5-Bb4-A4-F4"
    ),
    miv_claim("pitch", "Soprano", 96, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 96, 3, pitch = "F5"),
    miv_claim("pitch", "Soprano", 96, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 97, 1, pitch = "C5"),
    miv_claim("pitch", "Soprano", 97, 2, pitch = "A4"),
    miv_claim("pitch", "Soprano", 97, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 97, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 97, 4.5, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 98, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 98, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 98, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 98, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 98, 4.5, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 99, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 99, 2, pitch = "F5"),
    miv_claim("pitch", "Soprano", 99, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 99, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 99, 4.5, pitch = "Bb4"),
    miv_seq("Soprano", 100, 1, "A4-A5-F5-C5-A4-F4-C5-Bb4"),
    miv_seq("Soprano", 101, 1, "A4-C4-A3-Bb3-G3-F3-A2-E3"),
    miv_seq(
      "Soprano", 102, 1,
      "F3-E3-F3-F#3-G3-F#3-G3-A3-Bb3-A3-Bb3-B3-C4-B3-C4-C#4-D4-C#4-D4-E4-F4-E4-F4-F#4-G4-F#4-G4-A4-Bb4-A4-Bb4-B4-C5-B4-C5-C#5-D5-C#5-D5-E5-F5-E5-F5-F#5-G5-F#5-G5-A5"
    ),
    miv_claim("pitch", "Soprano", 108, 1, pitch = "Bb5"),
    miv_claim("pitch", "Soprano", 112, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 112, 3, pitch = "F5"),
    miv_claim("pitch", "Soprano", 112, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 113, 1, pitch = "C5"),
    miv_claim("pitch", "Soprano", 113, 2, pitch = "A4"),
    miv_claim("pitch", "Soprano", 113, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 113, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 113, 4.5, pitch = "Bb4"),
    miv_seq("Soprano", 114, 1, "A4-C5-F4-Bb4", step = 1),
    miv_claim("pitch", "Soprano", 115, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 115, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 116, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 116, 3, pitch = "F5"),
    miv_claim("pitch", "Soprano", 116, 4, pitch = "D5"),
    miv_claim("pitch", "Soprano", 117, 1, pitch = "C5"),
    miv_claim("pitch", "Soprano", 117, 2, pitch = "A4"),
    miv_claim("pitch", "Soprano", 117, 3, pitch = "G4"),
    miv_claim("pitch", "Soprano", 117, 4, pitch = "A4"),
    miv_claim("pitch", "Soprano", 117, 4.5, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 118, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 118, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 118, 4, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 119, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 119, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 119, 4, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 120, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 120, 2, pitch = "C5"),
    miv_claim("pitch", "Soprano", 120, 4, pitch = "Bb4"),
    miv_claim("pitch", "Soprano", 121, 1, pitch = "A4"),
    miv_claim("pitch", "Soprano", 121, 2, pitch = "F4"),
    miv_claim("pitch", "Soprano", 121, 4, pitch = "E4"),
    miv_seq(
      "Soprano", 122, 1,
      "C3-F3-A3-C4-F4-A4-C5-F5-A4-G5-F5-Eb5-D5-C5-A4-F4-D3-F3-Bb3-D4-F4-Bb4-D5-F5-Bb4-A5-G5-F5-E5-C5-Bb4-G4-F3-A3-C4-F4-A4-C5-F5-A5-C5-Bb5-A5-G5-F5-Eb5-C5-A4-B4-A5-G5-F5-D5-B4-G4-F4-E4-D5-C5-Bb4-G4-E4-C4-Bb3-A3-F3"
    ),
    miv_seq("Soprano", 130, 2, "C4-F4-D4-C4-F4-C5-G4-A4-C5-F5-D5-C5-F5-C6-G5", step = 1),
    miv_claim("pitch", "Soprano", 134, 1, pitch = "A5"),
    miv_seq(
      "Soprano", 138, 1.25,
      "D2-F2-G2-B2-D3-F3-G3-B3-D4-F4-G4-B4-D5-F5-G5-B5-G5-F5-D5-B4-G4-F4-D4-B3-G3-F3-D3-B2-G2-F2-D2-C2-F2-G2-Bb2-C3-F3-G3-Bb3-C4-F4-G4-Bb4-C5-F5-G5-Bb5-C6-Bb5-G5-F5-C5-Bb4-G4-F4-C4-Bb3-G3-F3-C3-Bb2-G2-F2",
      step = 0.25
    ),
    miv_claim("pitch", "Soprano", 142, 1, pitch = "C2"),
    miv_claim("pitch", "Soprano", 143, 1, pitch = "E5"),
    miv_claim("pitch", "Soprano", 144, 1, pitch = "F5")
  )
}
