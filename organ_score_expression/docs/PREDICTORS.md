# Predictor dictionary

Columns on `df_interpretation_note_features.parquet`, rebuilt from `notes.csv`. Signs and NA rules below. Literature hooks are brief; expand in the paper.

**Gaps vs the supervision list:** functional sevenths, triad-plus-non-chord-tone, and “asterisk = two or fewer notes struck” are not yet separate columns. Diminished / half-diminished lists are. Confirm cadence coverage in [grouping_accents/cadences/README.md](../grouping_accents/cadences/README.md).

## Keys and filters

| Column | Computation | NA / notes |
|---|---|---|
| `performer`, `organ`, `take` / `take_number` | From `notes.csv`. **`organ`:** `E` = Emmanuel, `Q` = Queens' (these names only) | Take-1 E/Q only in the default build |
| `piece` | `notes.csv` (`542a`, `542b`, `MendelssohnI`, `MendelssohnIV`) | MII/MIII dropped by default |
| `movement` | `542a`, `542b`, `MI`, `MIV` | Use this in models |
| `composer` | Bach vs Mendelssohn | Nested term OK; unlabeled pooled mean needs a caption |
| `performance` | Unique take identifier | |
| `partid`, `ppartid`, `pitch_score`, `onset_beat`, `duration_beat` | Score alignment | |
| `is_matched` | Finite `onset_sec` and `duration_sec` | Unmatched stay in the table |
| `score_onset_beat`, `score_duration_beat`, `score_pitch` | Rounded join keys | |
| `score_row_key` | `"orig"`, or the `partid` `n9xxx` of a restored row | Keeps a restored row apart from an original row on the same onset and pitch |
| `partnered_restored` | Restored row that shares its onset and pitch with an original row | Enters an isochronous run only when it is that line's voice. The run join includes `score_row_key` |

## Outcomes

| Column | Sign | Filter |
|---|---|---|
| `gap_pct_of_ioi` (and overlap on the same pair) | `100 * (offset_sec - next_onset_sec) / reference_ioi_sec` (= `100 * overlap_sec / IOI`). **Positive = overlap / over-legato; zero = join; negative = gap / silence.** Do not invert from the column name. `overlap_pct` is overlap as % of this note’s duration, not of IOI. | `filter_interpretation_abutted_articulation()` only |
| `score_gap_beat` | Next same-track onset minus this offset (score) | Articulation keeps `abs(.) <= 1e-6` |
| `log_note_relative_tempo` | **Default IOI DV** (never label this family Tempo). `-log(note_sec_per_beat / performance_sec_per_beat)`. **0 = in time; positive = faster / shorter IOI; negative = slower / longer IOI.** Do not invert. | Finite IOI |
| `note_relative_tempo` | Duration ratio `note_sec_per_beat / performance_sec_per_beat` (`> 1` = slower). Implementation column; **not** the plotted/modelled IOI DV. | Finite IOI |
| Relative IOI / IBI | `relative_* > 1` = slower than the performance median (duration ratio, unlike signed `log_note_relative_tempo`). **IBI** = beat-level; the v1 note family is **IOI**. | Do not confuse with long written notes |
| `onset_asynchrony_spread_sec` / `offset_asynchrony_spread_sec` | Larger = more rolled (amount). Default asynchrony DVs; **one model per series** (onset, offset). Plots: `spread_sec / performance_sec_per_beat` (fraction of a median crotchet; × 100 for percent). Seconds stay on the parquet. | `NA` unless ≥2 distinct pitches share that score onset or offset. Collapse to **one row per chord event** in regression. Do not use local `beat_span_duration_sec` as the denominator. |
| `*_asynchrony_start` / `*_asynchrony_order` | Direction of the roll, not amount | Descriptives or a later categorical model; not the default DV |

## Metre and texture (from `_note_articulation_features.R`)

Named **hypotheses**, not assumed strong-beat truth: `*_is_beat_1_or_3` (duple; `*_is_strong_beat` alias), `*_is_beat_1_or_4` (edge), `*_is_beat_2_or_4`, `*_is_beat_2_or_3`. **v1 regressions** use `onset_is_on_beat * onset_metrical_beat`, not an additive on-beat flag plus beat, and not 1+3. Reported rows are the on-beat shift at each beat (versus within that beat) and within beats 2–4 versus within beat 1. Do not put 1+3 and 2+4 in the same model. Also distance to next whole beat / barline / Beat 1–4; last onset and last offset before each Beat 1–4; `attacks_on_beat_k` vs `releases_into_beat_k`; holds (`n_beats_spanned`, `crosses_barline`, `crosses_beat_*`); local ritard/accel (`beat_span_tempo_change`); hypermeter (`bar_in_pair`, `two_bar_block`); within-beat first vs last subdivision IOI; dotted long–short; leap/step into Beat 1–4; previous-bar Beat 1–4 BPM, duple vs edge contrast, IBI shape-template id ([metrical_hierarchy/IBI/_shape_template_helpers.R](../metrical_hierarchy/IBI/_shape_template_helpers.R)). Rhythm/texture: previous/next notated durations, `rhythm_pattern`, chord/pedal flags.

## Asynchrony (chord events)

When ≥2 distinct pitches share an onset or offset, the table copies the same chord summary onto every member note: `*_asynchrony_n_pitches`, `*_asynchrony_spread_sec`, `*_asynchrony_start`, `*_asynchrony_order`. Duplicate MIDI at the same beat is averaged in time before the chord is summarised.

**Default models.** Two amount regressions: onset spread and offset spread. Drop rows with `NA` spread; do not treat missing as zero. Deduplicate to one row per `(performance, onset_beat)` or `(performance, offset_beat)` so SATB members of the same attack are not counted twice.

**Plots.** Convert with the performance-median beat, `spread_sec / performance_sec_per_beat` (× 100 if the axis is percent). That is the asynchrony analogue of articulation as % of IOI: the reader need not know BPM. Do **not** divide by local `beat_span_duration_sec` (a 20 ms roll would look smaller in a stretched bar).

**Start and order (not the default DV).** `onset_asynchrony_start` / `offset_asynchrony_start`: `lowest_first`, `highest_first`, `interior`, or `near_synchronous` if spread ≤ 5 ms (or both extremes fall inside the deadband of the first attack). `*_asynchrony_order`: `low_to_high`, `high_to_low`, or `mixed`. Pairwise inversions closer than **max(5 ms, 10% of chord spread)** are ignored. Spreads ≤ 5 ms are `mixed` for order. Keep that deadband in **milliseconds**; do not recode near-synchronous as a % of beat (5 ms is a smaller fraction of a slower crotchet). Use start/order for description or a later direction chapter.

## Isochronous runs

Joined from event builders (not iso-run paper scripts). Roles: `iso_run_role` = `group_start` / `interior` / `penultimate` / `terminator`. Semicolon-merged values (e.g. `group_start;interior`) are **multi** in analysis scripts — annotation join ambiguity on one note, not chord texture. v1 score-feature fits **drop** those rows; `iso_run_f` reference **interior** (start / penultimate / terminator vs interior; `not_in_run` vs interior). Also run length, terminator ratio, syncopation flag, line/voice/section ids. Notes not in an annotated run are not interior-by-default. A restored row (`n9xxx`) is kept in a line only when its voice claim is that line; `score_row_key` is part of the run summary join so a partnered pair does not share one annotation. The parquet keeps the hand-listed unterminated groups (`iso_run_unterminated_group_ids`) as runs with no Terminator (`iso_run_terminator_duration_beat` NA); since 2026-11-16 the v1 models recode their notes to `not_in_run`, so a modelled run is at least two equal notes followed by a Terminator.

**Release observed** (`release_observed`, `release_unobserved_reason`; 2026-11-16). FALSE for unmatched notes and for notes flagged by `tools/build_release_unobserved_flags.py`: `held_into_same_pitch`, `held_over_unpressed_same_pitch`, `short_press`, `shares_key_with_longer`, `shared_key_longer`, `queens_swell_68_71`, `restruck_before_end`. `held_over_unpressed_same_pitch` (2026-11-17): the linked press is still down at the expected onset of the next same-pitch note on the same key, and that note has no press of its own on that key (Emmanuel, any later same pitch; Queens', the same division). If the later note is struck on the same key, the earlier release was observed and is not flagged; at Queens' a press on a different division does not count as that note's own press. `short_press`: the linked press is shorter than 30 ms and `input/df_blip_release_merges.csv` did not supply a release. Where that file names a press, the note keeps the blip's onset and takes the release of an unused longer press of the same pitch on the same track starting within 50 ms (the longest of at least 80 ms if several). A press under 30 ms is never the target. The merge is not made when that press is still down at the expected onset of the next same-pitch note on the same key; a linked press under 30 ms on that later note is not a strike, and the note stays `short_press`. The `notes.csv` link stays the blip, so IOI and onset asynchrony use the same onset. The merged press counts as used in the held-over and restrike checks. `shared_key_longer`: the row is the shorter voice of two on one key (542a 36/4 F#4, 542b 51/2½ D4 and 92/2 G5, MI 66/4 Bb4 and 107/3 Eb4, MIV 70/2 F4), so the captured release belongs to the longer note. These notes keep onset and IOI; `gap_pct_of_ioi`, `overlap_sec`, `overlap_pct` are NA and their offsets do not enter `offset_asynchrony_*`.

## Voice and melody

| Column | Computation | NA |
|---|---|---|
| `score_voice` | Manual SATB–Pedal | Unison/split may share a score note |
| `score_voice_interval_from_prev_semitones` / `_to_next_` | Unsigned **size** of the pitch change (\|ΔMIDI\|) along that voice when attacks abut or overlap; **top strand** if the voice splits. 0 = repeated pitch; 1–2 = step; 3+ = skip. Not a leap/step dummy (the table also has `is_leap_into_next` as \|interval\| > 2, unused in v1). | `from_prev` NA after a rest or at voice start; `to_next` NA before a rest or at voice end; unvoiced; Pedal+manual shares whose two voices disagree |
| `score_voice_interval_to_next_signed_semitones` | Signed step to the next attack in that voice (semitones). **Positive = ascending, negative = descending, 0 = repeated pitch.** Same rest rule and top strand as the unsigned size. NA when voice copies of one note disagree on the sign. | Same as `_to_next_`, plus disagreeing shared strands |
| `ascending_next` / `descending_next` / `leap_missing` / `note_after_rest` (v1 model only) | Analysis recode. **Ascending-next** = semitones up to the next attack (0 otherwise). **Descending-next** = semitones down (0 otherwise). Both are divided by the SD of unsigned \|Δpitch\| in the fitted sample and are not centered, so 0 stays “no step that way” and the two slopes share a unit. `leap_semitones` is that unsigned size and is not a model term. `leap_missing` = 1 when `_to_next_` was NA (**note before rest** or line end). `note_after_rest` = 1 when `_from_prev_` was NA. Rest flags are forest band **Phrase**. A sign disagreement is filled 0; those rows are `voice_f == "other"`. | Filled 0 + dummy; do not drop rest rows |
| `score_voice_direction_change` | TRUE if incoming step reverses the previous connected step (needs **two** previous connected notes) | Rest, unison, or fewer than two previous connected notes |
| `score_voice_direction_change_kind` | `ascent_to_descent` / `descent_to_ascent` | NA unless the Boolean is TRUE |
| `score_voice_is_higher_than_prev` | Strictly higher vs lower than previous connected note | Rest, unison, first note |
| Melodic accent (Bisesi, MacRitchie & Parncutt 2019 window, equal peak/valley weights) | `score_voice_local_mean_pitch` = mean of previous attacks from the barline two bars back, or last 10 if shorter; CS1 = signed distance from that mean; CS2 = signed incoming leap; CS / salience = I1×\|I2\|/2.5 (positive = peak, negative = valley) | Their 0.7/0.2 down-weights, CS<1 cutoff, cap at 5, and stepwise-middle zero are **not** applied. CS2/CS/salience NA after rest, unvoiced, first of a voice, or disagreeing Pedal+manual shares |

## Phrases and register within phrase

Membership by **score onset**. `phrase_l1_id`, `phrase_l1_is_start` / `_is_end`, `phrase_l1_position` (0 at first onset, 1 at last). Shared cadence onsets may also appear in `phrase_l1b_*`. Nested MI/MIV level 2: `phrase_l2_*` / `phrase_l2b_*`.

**v1 phrase start** is not the primary-slot column alone. `recode_v1_predictors()` sets the fitted `phrase_l1_is_start` to 1 when the onset begins a level-1 phrase on either slot (`phrase_l1_is_start` or `phrase_l1b_is_start`). An elided boundary — the last onset of one phrase is the first onset of the next — is a phrase start. The parquet columns stay slot-specific. `phrase_l1_position` stays position in the primary-slot phrase, so that shared onset is at position 1 of the earlier phrase. Notes in no level-1 phrase stay NA and drop out of the complete-case sample. The model has no phrase-end term. Reads that call the recode must include `phrase_l1b_is_start`.

Within-phrase register: primary/secondary peak and valley flags (repeats kept at the same MIDI); `phrase_l1_max_pitch`, `_min_pitch`, `_range_semitones`, `n_*_attacks` constant within a phrase; `phrase_l1_rel_height` 0 at floor 1 at peak; `phrase_l1_semitones_below_peak`. Gaps between spans are NA.

| Piece | Level 1 | Level 2 |
|---|---|---|
| 542a | 10 phrases (`_542a_phrase_spans.R`); rests / texture | — |
| 542b | 37 phrases from successive cadences (`_542b_phrase_spans.R`); phrase 1 starts 1/2.5, phrase_37 ends 115/1 | — |
| MI | 16 phrases; dual membership at 11/1, 40/3, 107/1; 52/3 C5 vs C4–C3 not dual; phrase_7 ends 60/1, phrase_8 starts 60/2 | Nested; ends coincide with L1 where intended |
| MIV | 15 phrases, each starting on the previous last onset (`_MIV_phrase_spans.R`) | 38 phrases; some L2 gaps stay NA |

Phrase-constant cadence copies attach when the phrase’s last onset is a listed cadence.

## Cadences

Note-level `cadence_key` (case-sensitive, e.g. `gm` vs `G`), `cadence_bass_is_third` (`63` = bass is the triad third), `cadence_type` (PAC / IAC from the top note only; not HC/IC). `cadence_key` is the sounding chord. NA off listed onsets. Membership rules differ by piece (point vs overlap vs onset-in-window): see the cadences README. MIV 122/1 is `FM` PAC for attacks in that bar only. 542b 115/1 is `G` (minor vs Picardie is a performance choice).

**v1 regressions** collapse PAC and IAC to one binary (listed cadence vs not). Forest label **Cadential resolution**. Do not put separate PAC and IAC dummies in the first models. The column stays PAC/IAC for descriptives or a later split. Always report **n events** (distinct score onsets), not only n notes.

## Diminished / half-diminished chords

`in_diminished_chord`, `diminished_label`, `diminished_kind` (`dim` / `dim7` / `halfdim7`), `diminished_bass`, `n_diminished_chords`, window and first-onset / last-offset flags. Score-span overlap with `[start, end)`. MIV default window is the half-bar from the listed onset (arpeggiated). V7-as-dim-triad labels were dropped. Lists: `grouping_accents/<piece>/chords/_*.R` and the chords README.

In regression, treat these as **this chord vs everything else**. Do not drop non-annotated notes.

## Demographics / organ / pulse

Joined via `tools/performer_demographics.R`: `regular_organs`, region-matched pulse codes (`0` / `0.5` / `1` / `2` / `4`). Pulse is the player’s described pulse, not a measured Beat 1–4 profile. The interpretation table keeps `score_region`, `pulse_code`, `pulse_label`, and `regular_organs` from that join.

`gender` is a curated factor on the demographics frame (`woman`, then `man`), from `performer_gender_woman` in the same file. It is not a column of `performers_spreadsheet.csv`; every other performer is `man`. `load_performer_demographics()` and `attach_region_pulse()` carry it.
