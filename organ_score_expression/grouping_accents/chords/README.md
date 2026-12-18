# Diminished and Half-Diminished Chords

Score annotations on `df_interpretation_note_features.parquet` (`in_diminished_chord`, `diminished_label`, `diminished_kind` = `dim` / `dim7` / `halfdim7`, `diminished_bass`, window and first-onset / last-offset columns). Lists live in:

| Piece | File |
|---|---|
| 542a | `grouping_accents/542a/chords/_542a_diminished_chords.R` |
| 542b | `grouping_accents/542b/chords/_542b_diminished_chords.R` |
| MI | `grouping_accents/MI/chords/_MI_diminished_chords.R` |
| MIV | `grouping_accents/MIV/chords/_MIV_diminished_chords.R` |

A note is in the chord if its score span overlaps `[start, end)`. Rebuild with `setup/df_interpretation_note_features.R`.

## Rules for Every Piece

- dim: diminished triad: all three pitch classes (root, minor 3rd, diminished 5th).
- dim7: fully diminished seventh: at least root, 3rd, and 7th (5th optional when a listed 7th is incomplete).
- halfdim7: half-diminished seventh: all four pitch classes (dim triad + minor 7th).
- Labels that are primarily dominant 7ths, augs, m7s, sus, etc. are discarded even if they contain a dim triad as the 3rd–5th–7th of V7 (e.g. E–G–Bb inside C7).
- Extra pitch classes (passing / non-chord tones) were checked by hand; 1–2 extras were often kept, more only when confirmed.
- Automatic extra scans (complete dim7 tetrachords or leftover triads) were not encoded unless confirmed.

## 542a

Started from a manual harmony list. Non-diminished labels were dropped. Membership is a point event at the listed bar/beat (notes sounding then), except 23 / 2 `Abdim7`, which extends through 23 / 2.5 so a delayed Ab is included (23 / 2.25 is not a second chord). 13 / 4.25 and 17 / 4.5 were not encoded. Extra tetrachords from a sounding-at-onset scan were left out.

## MI (Mendelssohn I)

Started from a manual harmony list. Dominant 7ths and other non-dim labels were dropped. Membership is a point event, with two delayed-tone windows: 15 / 3 and 31 / 3 extend through beat 4. Relabels after the score check: 22 / 3 `ddim`, 69 / 4 `fdim`. Dropped after the check: 34 / 4, 41 / 3, 54 / 4, 110 / 1, 121 / 1. Extra scan tetrachords were left out.

## MIV (Mendelssohn IV)

Started from a manual harmony list for the whole movement; only dim / dim7 / half-dim7 labels were kept. Because the texture is largely arpeggiated, membership is the half-bar beginning at the listed onset (2 crotchets). One–two non-chord tones in that window were allowed after checking.

Same chord, later half-bar: do not add a second onset; lengthen the window. Whole-bar (or longer) windows: 5 / 1, 12 / 1, 42 / 1, 59 / 1; 47 / 1 `bdim7` through bar 48 (B arrives on beat 3); 51 / 1 `edim7` (not Eb7) through bar 52 (C# from 51 / 3).

Other confirmed adds/relabels: 12 / 1 `c#dim7` (not cdim7); 76 / 1 `edim`; 78 / 1 `edim` kept with three extras; 85 / 3 `F#dim7`.

An extra half-bar scan (beats 1 and 3) found further dim collections. Those that were primarily V7 / 7♭9 (16 / 1, 18 / 1, 90 / 3, 4 / 1, 14 / 3, 20 / 1, 40 / 1, 63 / 1, 69 / 3, 81 / 3, 88 / 3, 89 / 3, 109 / 1, 111 / 1, 113 / 3, …) were not encoded.

## 542b

No seed harmony list. Candidates came from every score attack on the 01 Q template (`bar_offset = 1.5`), using pitch classes sounding at that instant.

1. Full dim7 (all four pcs of a minor-third cycle), not only a V7 upper structure → encoded as point events: 89 / 1.5 `Bdim7`, 113 / 2.5, 113 / 4.5, 114 / 2.5 `F#dim7`.
2. Dim triads / half-dim7 with all required pcs, after dropping triads that are only the 3rd–5th–7th of a complete V7 at that same instant.
3. Discard if the V7 root a major 3rd below the dim root (F#–A–C → D, etc.) attacks or sounds a semiquaver before or after.
4. Discard remaining onsets that begin on beat .25 or .75.
5. After (3)–(4), encoded the remainder except 72 / 2, 81 / 2, and 109 / 1–1.75. 114 / 3.5 `Adim` spans through 114 / 3.75.
