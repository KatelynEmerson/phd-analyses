# Cadences

Note-level `cadence_key` (case-sensitive), `cadence_bass_is_third` (`63` = bass is the triad third), and `cadence_type` (PAC = top is the root; IAC = top is another triad tone). Do not store HC/IC as types; `cadence_key` is the sounding chord. Interrupted arrivals are included only when they were listed as that chord (usually the minor vi); otherwise they are phrase joins only. Phrase-constant copies attach when a phrase’s last onset matches a listed cadence. Phrase ends that are not in this list do not add extra cadence events.

| Piece | File | Membership |
|---|---|---|
| 542a | `grouping_accents/542a/phrases/_542a_cadences.R` | Attack at the listed beat |
| 542b | `grouping_accents/542b/phrases/_542b_phrase_spans.R` | Attack at the listed beat |
| MI | `grouping_accents/MI/phrases/_MI_cadences.R` | Score-span overlap with `[start, end)` |
| MIV | `grouping_accents/MIV/phrases/_MIV_cadences.R` | Half-bar from the listed onset |

## 542a

Manual list. 14 / 1.5 AM (not 13 / 1.5). 24 / 1.5 fm (not AbM). 4 / 1 and 6 / 1 are monophonic gm. 49 / 1 key is `g`.

## 542b

Already encoded with the 37 phrase-closing cadences (keys, `63`, PAC/IAC). 57 / 3 is FM 63 IAC. 115 / 1 key is `G`.

## MI

Manual list after a sounding check. Not encoded: 7 / 1 (interrupted), 111 / 1, 115 / 1. 62 / 1 is stored as 60 / 1 FM. 129 / 1 is `fm`. Windows (one onset, lengthened range): 40 / 1–3 cm (4–3 into 40 / 3), 46 / 1–2 abm, 53 / 1–3 `cm`.

## MIV

Manual list. Default window is a half-bar from the listed onset so arpeggiated triad tones after that beat still count; membership is by onset inside the window, not sounding overlap (a held pedal does not inherit later cadences). 8 / 1 is `CM` IAC; 15 / 1 is `EM` IAC. 122 / 1 is `FM` PAC (not 121 / 1), window one bar. Phrase spans: `grouping_accents/MIV/phrases/_MIV_phrase_spans.R` (L1 15 phrases; L2 38). Phrase-only ends (31, 62, 76, 84, 112, 116) are not extra cadence rows.
