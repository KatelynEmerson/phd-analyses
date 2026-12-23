# AGENTS

Repository for **score-feature** analyses of organ performances (Bach BWV 542a/542b, Mendelssohn I and IV). Sibling of `rhythmic_accents`, which keeps the metrical-hierarchy and isochronous-run papers.

Prior Cursor chats that built this table (feature design, voices, supervision, this repo) are in [docs/agent_history/](docs/agent_history/README.md). Prefer that index over rummaging `rhythmic_accents`.

Run all R scripts from the **project root**.

## Predictor names in the chapter

When a word is the name of a predictor, capitalise it as in `coef_term_labels_v1` (`analyses/_score_feature_v1_helpers.R`). The phrase predictors are Peak, Second peak, Valley, Second valley, Phrase-start, and Phrase position. The same rule covers Run-start, Interior, Penultimate, Terminator, Not-in-run, Post-rest, Pre-rest, Ascending-next, Descending-next, In-chord, Diminished, Cadential resolution, Note duration, On beat 1–4, Within beat 2–4, and the voices Soprano, Alto, Tenor, Bass, and Pedal. Only the first word of a two-word name takes the capital (Second peak, Phrase position). Ordinary musical description stays lowercase (“a registral peak”). Family names are Metre, Isochronous run, Phrase, Voice, Interval, Chord, and Note duration.

## Do not

- Do not read overlap CSVs (`df_*_overlap.csv`) or `df_note_articulation_features.csv` from `rhythmic_accents`. Rebuild from `input/notes.csv`.
- Do not commit `input/notes.csv` (gitignored: it is large and holds players' country of birth; commit `input/notes.csv.gz`, remade with `Rscript tools/write_notes_gz.R` after any change), `input/df_interpretation_note_features.parquet`, or `input/df_interpretation_note_annotations.csv`.
- Do not commit `publicity/` (bios and advert decks). It is gitignored and stays local.
- Do not start expectation-model work in this repo.
- Do not fit per-performer models in this repo. Those OLS fits and later case studies live in the sibling `mixed_methods_analyses` repo, which pins the v1 contract and reads this repo’s parquet. See [docs/OPEN_WORK.md](docs/OPEN_WORK.md). The equal-player canonic β (mean of those fits) is computed there; overlay it here with `analyses/canonic_mean_beta_vs_piece.R`.
- Do not add MII or MIII to the default corpus (triple metre / duration encoding).
- Do not invert the articulation sign, and do not treat positive `gap_pct_of_ioi` as a gap. Analysis sign is **positive = over-legato, negative = gap**. See **Outcomes and signs**. The column name is historical; do not “correct” it from the word gap.
- Do not plot or model raw `note_relative_tempo` (> 1 = *slower*, a duration ratio) as if larger meant faster. The signed IOI DV is `log_note_relative_tempo`: **0 = in time, positive = faster (shorter IOI), negative = slower (longer IOI)**. Do not flip that log.
- Do not label the **note-IOI** family as Tempo. That family is **IOI** (note inter-onset). **IBI** is beat-level. Column names `note_relative_tempo` / `log_note_relative_tempo` are historical; plots, captions, and scripts say IOI.

## Keep README and AGENTS current

When conventions, grain, filters, default DVs, corpus membership, layout, or the rebuild path change, update **[README.md](README.md)** (humans, quick start) and **this file** (agents) in the same change. Column-level detail goes in [docs/PREDICTORS.md](docs/PREDICTORS.md); remaining tasks in [docs/OPEN_WORK.md](docs/OPEN_WORK.md). Do not leave those two as the only record of a repo-wide rule.

Chapter 4 analyses use the 2026-11-17 freeze (`docs/DATA_FREEZE_2026-11-17.md`); any change to these files must be logged and the freeze file updated. The Chapter 4 supplement Google Doc has tables B1–B12 as real APA tables (2026-11-18). The previous copy below INACTIVE has been removed. Figure B1 is still the caption and note; the boxplot is a floating image in the Doc and has not been placed under that caption. Cadential-resolution IOI by event is `output/analyses/summaries/cadential_resolution_ioi_by_event_2026-11-18.csv`.

**Missing performances (do not treat as data errors).** Performer 28's Queens' Bach (542a, 542b) has no MIDI: the MIDI did not work at that session, so only the Emmanuel Bach is in the table. Performer 25 recorded no Mendelssohn. Counts: 59 performances per Bach movement (30 E, 29 Q), 58 per Mendelssohn movement (29 E, 29 Q). Take 1 only.

## Grain and rebuild

One row = one **score note** in one take-1 E (Emmanuel) or Q (Queens') performance (same grain as `notes.csv`). Unmatched notes stay as rows with NA performed values.

```r
source("setup/df_interpretation_note_features.R")
```

That script calls `build_interpretation_note_features()`, which fits the previous-bar IBI shape threshold once on all four pieces (`choose_mag_threshold()` on the same previous-bar profiles as a single full call), then builds one piece at a time. Each stage is cached in `input/cache/` (gitignored) with an md5 fingerprint of the files it reads or sources, and is reused when that fingerprint matches. `force = TRUE` rebuilds every stage; `force_stages` rebuilds named stages (`ibi_shape_fit`, `voices`, `base_<piece>`, `iso_<piece>`, `features_<piece>`). The pooled threshold is passed into each piece so `prev_bar_shape_id` matches the four-piece fit. Fallback `duration_label` values (`grid_…`) use four decimal places, because `format()` would otherwise take its decimal width from whichever notes are in the call. The pre-cache sources, not to be edited, are `setup/_interpretation_note_features_INACTIVE_2026-11-17.R`, `setup/df_interpretation_note_features_INACTIVE_2026-11-17.R`, and `setup/_note_articulation_features_INACTIVE_2026-11-17.R`. The script:

1. Reads `input/notes.csv` (default pieces: `542a`, `542b`, `MendelssohnI`, `MendelssohnIV`).
2. Builds note-level timing, texture, metre, IOI, and asynchrony via `setup/_note_articulation_features.R` (not a pre-exported CSV).
3. Joins iso-run roles from `grouping_accents/_isochronous_run_events.R` (builders only).
4. Joins voice, phrase, cadence, and diminished-chord lists from `grouping_accents/`.

Read selected columns:

```r
source("setup/_interpretation_note_features.R")
df <- read_interpretation_note_features(columns = c("performer", "movement", "organ", "gap_pct_of_ioi"))
```

Filter with `performer`, `movement` (`542a`, `542b`, `MI`, `MIV`), `organ`, `take_number`. **`organ` codes are fixed:** `E` = Emmanuel, `Q` = Queens'. Do not expand them any other way. Full column dictionary: [docs/PREDICTORS.md](docs/PREDICTORS.md).

Masters in `input/`: **local** `notes.csv` (gitignored), `notes_csv_changelog.md`, `performances_spreadsheet.csv`, `performers_spreadsheet.csv` / `.xlsx`, and the 542b subject **score** template `df_542b_all_subject_entries_template.csv`. Log `notes.csv` edits in the changelog. `tools/audit_notes_csv_changes.py` compared against git HEAD and will not work once `notes.csv` is untracked; keep a local backup if you need a diff.

**542b bar 106.** Alto F#4 (`n3012`) is a quaver on beat 4.5 in `notes.csv` (corrected 2026-09-22). Any later expectation-model MIDI may still have the old dotted-quaver encoding at 4.25.

**542b bars 87–88** are the majority edition (changelog 2026-11-17 (5)). Soprano: 87/3 Bb5 and 88/3 Ab5 are dotted minims. Alto semiquavers run 87/3–87/4.75 into the 88/1 C5, and 88/3–88/4.75 into the 89/1 B4. The 87/3.5 Ab5 quaver is a semiquaver at 87/3.25; the 87/3 G5 and 88/3 F5 are semiquavers; the original-edition 88/3.5 Soprano G5 quaver is not in `notes.csv`. Do not put the inner line back on the Soprano, and do not restore that G5.

## Outcomes and signs

**Articulation and IOI signs are fixed.** Never relabel, negate, or “correct” them in plots, captions, or models. Never caption the note-IOI family as Tempo. In tables, captions, and overlays, list **IOI before articulation**, then onset, then offset (`modelled_technique_levels` in `tools/playing_technique_colours.R`).

| Outcome | Rule |
|---|---|
| IOI (always; never “Tempo”) | Default DV column: `log_note_relative_tempo` = `-log(note_sec_per_beat / performance_sec_per_beat)` (note **IOI**, not IBI). **0 = in time; positive = faster / shorter IOI; negative = slower / longer IOI.** Raw `note_relative_tempo` is still the duration ratio (`> 1` = slower) — do not use that ratio as the plotted or modelled IOI DV. Must not stand in for a long *written* duration. IBI / beat-span columns are a different family. |
| Articulation `gap_pct_of_ioi` (always) | `100 × (offset_sec − next_onset_sec) / reference_ioi_sec` (= `100 × overlap_sec / IOI`). **Positive = overlap / over-legato; zero = join; negative = gap / silence.** 542b mass on the **negative** side is detached playing. Use only `filter_interpretation_abutted_articulation()` (`abs(score_gap_beat) <= 1e-6`). Composed overlaps and rests stay in the table but are excluded from articulation models. Same pair: `overlap_sec` has this sign (seconds); `overlap_pct` is overlap as % of this note’s duration, not of IOI. |
| Onset / offset asynchrony | Default DVs are **spread amount**, one model for onset and one for offset. Table stores `*_asynchrony_spread_sec`; plots use **% of the performance-median crotchet** (`spread_sec / performance_sec_per_beat`, × 100 if labelled percent). `NA` unless ≥2 distinct pitches share that score onset or offset. Model **one row per chord event** (spread is copied onto every member note). Start/order labels are descriptives or a later categorical chapter, not the default DV. Keep the 5 ms / 10%-of-spread deadband in **milliseconds** on the table; do not redefine near-synchronous in % of beat. Do not divide by local `beat_span_duration_sec` (that folds ritardandi into the DV). |
| Iso-run roles | `group_start`, `interior`, `penultimate`, `terminator` (`group_end`). Score positions, not GTTM groups. |

## Voices

`score_voice` is SATB–Pedal from the manual lists. Where a voice splits, **unsigned interval follows the top strand**. A lower strand or minimum voice-leading is a later sensitivity check, not the default. 542a voice annotations keep the performance row's duration: the 33/3 manual F#3 is a crotchet on the template (`n896`) and a quaver on the other performances (`n895`, and some `n896`), and that original row is Tenor on every performance. The pedal quaver is restored `n9109`.

## First score-feature fits

v1 articulation (then the same skeleton for IOI / asynchrony): drop `is_pedal` (Pedal vs manuals is the **Pedal** level of `score_voice`); drop `phrase_l1_rel_height` but keep the four peak/valley flags; **phrase start** is an onset that begins a level-1 phrase on either slot (`phrase_l1_is_start` or `phrase_l1b_is_start`): an elided boundary, where the next phrase begins on the previous phrase’s last onset, counts as a start (no phrase-end term; `phrase_l1_position` stays position in the primary-slot phrase, so that onset is at 1); **Ascending-next and Descending-next** are outgoing semitones in that direction (`score_voice_interval_to_next_signed_semitones`; positive = ascending). Each is 0 for unison and for the other direction. Both are divided by the SD of unsigned \|Δpitch\| and are not centered, so one unit is the same size either way. `leap_semitones` remains that unsigned size and is not in the formula. Names that say leap are historical; this is not a leap-vs-step dummy (`is_leap_into_next` is unused). A shared strand whose voices disagree on sign is filled 0; those labels contain `;` and leave as `voice_f == "other"`. **`leap_missing`** = note before rest or line end (filled 0 so the dummy is vs unison). **`note_after_rest`** = incoming interval NA (rest before or voice start). Both sit in forest band **Phrase**, not Interval. Rest-starts stay in the sample. **Drop `voice_f == "other"`** (unlabelled MIV manuals and semicolon split attacks); do not fit other-vs-soprano. Report n dropped in `articulation_v1_unlabelled_voice_drops.csv`. **Drop `iso_run_f == "multi"`** (semicolon-merged iso-run roles — annotation join ambiguity, not chord texture); do not fit multi-vs-not-in-run. Report n in `articulation_v1_iso_run_multi_drops.csv`. **Iso-run factor ref `interior`** (not `not_in_run`): forest order start / penultimate / terminator / not-in-run vs interior. **Iso-run definition (2026-11-16):** a run is at least two equal notes followed by a Terminator, judged on `iso_run_n_run_notes` and `iso_run_terminator_duration_beat` in `recode_v1_predictors()`. Notes of runs that fail (the three hand-listed unterminated groups: 542a `struct_09_t_04`, MIV `q_top_99_101`, and MIV `q_top_22_23`, the 22/1.5–22/4.5 arpeggio whose 23/1 A2 terminator was the deleted tie) enter the models as `not_in_run`. Every script that recodes must read both columns. Do not judge runs by grouping the visible roles on `iso_run_cell_id`: a Terminator shared by two runs carries a joined id, and dual-role notes are dropped as `multi`, so complete runs look partial. **Release not observed (2026-11-16):** a note keeps its onset and IOI, but its offset is left out of articulation (`gap_pct_of_ioi` NA) and offset asynchrony when its captured release is not its own: the key ran on into a same-pitch note (tied repeats, Pedal and manual on one pitch, held common tones, the Emmanuel coupled second note), the Queens' Swell 68–71 cluster, or the pitch was re-struck before the written end (trills), or the stored row is the shorter voice on a shared key (`shared_key_longer`), or the press is still down at the expected onset of the next same-pitch note on the same key and that note was not struck on that key (`held_over_unpressed_same_pitch`: Emmanuel, any later same pitch; Queens', the same division; a Queens' press on a different division does not count as the later note's own press), or the linked press is shorter than 30 ms and no longer press was merged in as its release (`short_press`; the onset stays). A blip keeps that onset and takes its release from an unused longer press of the same pitch on the same track that starts within 50 ms (`input/df_blip_release_merges.csv`; the longest press of at least 80 ms if several; not when that press is still down at the next same-pitch note on the same key, in which case the note stays `short_press`). The `notes.csv` link stays the blip. Flags: `tools/build_release_unobserved_flags.py` → `input/df_release_unobserved_flags.csv` (needs `../organ_alignment/output/*/ppart.csv`); parquet columns `release_observed`, `release_unobserved_reason`. **Fugue cadential resolution = Phrase-start (2026-11-16):** in 542b the two are the same events, so `fit_v1()` fits the cadential resolution only and copies that estimate into the Phrase-start row (`joint_term`, `is_joint_copy`); drop the copy (`drop_v1_joint_copies()`) before counting or correlating coefficients. **Metre:** `onset_is_on_beat * onset_metrical_beat` (beats 1–4). Do not use an additive on-beat flag. Do not use 1+3 (or 1+3 together with 2+4). Reported rows are the on-beat shift at each beat (versus within that beat) and, for notes within the beat, beats 2–4 versus within beat 1. Cadence in the **model** is listed PAC or IAC vs none — do not split PAC vs IAC; forest label **Cadential resolution**. Report **n cadence events** (distinct onsets), not only n notes. The parquet still stores `cadence_type`. Three tables, same predictors: **(a) pooled notes is a companion** (movement or composer term + `warn_composer_style_pool()`; do not lead with pooled β); (b) one row per score note averaged across performances; (c) four pieces or Bach vs Mendelssohn (lead). **(a) and (c)** use **CR1 cluster-robust SEs clustered on performer** (sandwich HC1, *t* on G−1; same OLS β; colour and forest bars from clustered *p* / SE). CR2’s hat-matrix correction is not used: it does not finish at this note count. **(b)** keeps ordinary OLS (players already averaged out). Do **not** include the `organ` dummy in (a)/(c); piece × Emmanuel/Queens' forests (`*_coefs_by_piece_organ.png`) stay for later organ work. Forest bands, top to bottom: **Metre, Isochronous run, Phrase, Voice, Interval, Chord** (was Harmony; asynchrony uses n pitches), **Note duration**. Forest colour is the clustered *p*-value (*p* < 0.001 / < 0.01 / < 0.05 / ≥ 0.05), not the |β| ≥ 0.1 flag. Do not draw ±0.1 SD guides. The noticeable flag stays on the coefficient tables as a magnitude note.

**IOI outliers:** drop `|log_note_relative_tempo| > 0.8` on the three IOI tables (`analyses/score_feature_ioi.R`). Never label this family Tempo. **Articulation outliers (report n dropped; one constant for all three tables).** Drop `|gap_pct_of_ioi| > 80`. These rows are still **abutted in the score** (`score_gap_beat ≈ 0`); the explosion is a tiny performed IOI in the denominator, not a composed overlap (those are already out via `filter_interpretation_abutted_articulation()`). Negative values cannot go below −100% of IOI; the wild tail is huge positive percents. Collinearity pass: about 1.8% (542b) to 7.6% (MIV) of complete-case notes. To change the cut, change **one** number and refit all three tables — do not mix thresholds. Spot-check: `analyses/score_feature_articulation_gap80_spotcheck.R`. Sensitivity `|gap| > 100` is `analyses/score_feature_articulation_gap100.R` (keep 80 unless that check plus the score rows say otherwise). **Asynchrony:** no frozen spread cut; do not use 80% of a median crotchet (too loose for onset, still populated for offset). Chord grain; `analyses/score_feature_asynchrony.R`. Range versus SD of the pitch times in the same chord, and chord-size shares, on that frozen sample (3 Dec 2026): `analyses/asynchrony_range_vs_sd.R` → `output/analyses/summaries/asynchrony_range_vs_sd_correlation.csv` and `asynchrony_chord_size_shares.csv`. Benjamini–Hochberg on the piece coefficients’ clustered *p* (3 Dec 2026; Fugue joint-copy rows dropped, unestimated asynchrony valley terms left out): `analyses/benjamini_hochberg_coefficients.R` → `output/analyses/summaries/benjamini_hochberg_counts.csv` and `benjamini_hochberg_coefficients.csv`. Articulation main versus the Table B11 capped refit, every term (3 Dec 2026): `analyses/articulation_main_vs_capped.R` → `output/analyses/summaries/articulation_main_vs_capped.csv`.

## Annotations

Expert, piece-specific lists (not an algorithm). Cadence and chord membership: [grouping_accents/cadences/README.md](grouping_accents/cadences/README.md), [grouping_accents/chords/README.md](grouping_accents/chords/README.md). Phrase spans: `grouping_accents/<piece>/phrases/_*.R`.

## Colours and pooling

Use `tools/playing_technique_colours.R`. IBI `#1E5AA8`, IOI `#2F86F0`, articulation `#D4A000`, onset asynchrony `#186B32`, offset asynchrony `#C42B3A`. Pieces: 542a `#FF3A2F`, 542b `#C65314`, MI `#C13AFF`, MIV `#5F56D6`. List modelled techniques **IOI, articulation, onset asynchrony, offset asynchrony** (not articulation then IOI).

A single unlabeled mean across Bach and Mendelssohn confounds composer/style, especially articulation. Caption that caution (`tools/composer_style_pool_caution.R`). Nested models with a `piece` or composer term are fine.

## Outputs

Write under `output/analyses/{figures,summaries,models,outliers,audit}/[<analysis>/]` via `output_fig("analyses", ...)` in `tools/output_paths.R`. Every figure uses Times New Roman for the title, subtitle, caption, axis text, legend, point labels, and any filename stamp. Filename prefixes choose the analysis folder (`schematics`, `check_model`, `score_feature`, …). Read current model CSVs through `output_model("analyses", ...)`, never a flat `output/analyses/models/*.csv` path. The old flat layout is in `output/analyses/ARCHIVED_superseded_pre_2026-10-05/` and must not be cited (same n, older specification). Piano-roll technique schematic (IOI, note and beat-boundary articulation, asynchrony; **no IBI**): `figures/schematics/figure_performance_accents_schematic.R`. Beat-boundary articulation uses the same overlap-positive sign as note articulation, not a percentage of that beat’s IBI.

## `notes.csv` columns (master)

- `onset_beat`, `duration_beat` — score time in crotchet beats from the start of the piece (`onset_quarter` / `duration_quarter` are the same; `onset_div` / `duration_div` are finer)
- `pitch_score`, `partid`, `ppartid`
- On the interpretation table, `score_row_key` is `"orig"`, or the `partid` `n9xxx` of a restored row, so a restored row stays apart from an original row on the same onset and pitch. `partnered_restored` marks a restored row that shares that onset and pitch. A restored row enters an isochronous run only when it is that line's voice (pedal claims on pedal lines, a manual claim on that manual line). The run join includes `score_row_key`, so the two rows of a pair do not share one annotation.
- `onset_sec`, `duration_sec`, `pitch_performance` — performed (`NA` if unmatched)
- `track` — Q (Queens'): 0 pedal, 1 manual; E (Emmanuel) captured notes are labelled `0` and are not pedal-only
- `performance`, `performer`, `organ` (`E` = Emmanuel, `Q` = Queens'), `piece`, `take`, `birth_country`

Bar offset: `542a` and Mendelssohn `0`; `542b` `1.5` (starts mid-bar).

Performer IDs 1–30 (01 … 30), pulse codes, and gender: `tools/performer_demographics.R`. Plot pulse as `Player's described pulse`. Gender is a curated factor (`woman`, then `man`) from `performer_gender_woman`. It is not a column of `performers_spreadsheet.csv`; every other performer is `man`. `load_performer_demographics()` and `attach_region_pulse()` carry `gender`. The interpretation table keeps `score_region`, `pulse_code`, `pulse_label`, and `regular_organs` from that join.

## Layout

```
organ_score_expression/
├── input/            # masters only; parquet rebuilt locally
├── setup/            # interpretation table builder
├── grouping_accents/ # annotation lists + iso-run event builders
├── metrical_hierarchy/IBI/_shape_template_helpers.R  # previous-bar IBI shape ids
├── tools/
├── figures/schematics/ # manuscript piano-roll technique schematic
├── analyses/         # normative regressions on the rebuilt table
│   └── score_feature_v1_contract.R  # formula, cuts, and signs pinned by mixed_methods_analyses
├── docs/             # PREDICTORS.md, OPEN_WORK.md
└── output/           # gitignored; nest by topic. Old flat copies: ARCHIVED_superseded_pre_2026-10-05/

Per-performer OLS and case studies are the sibling repo `mixed_methods_analyses` (not a folder here). It does not get a copy of `notes.csv`. Neither do `fugue_analyses`, `rhythmic_accents` or `Speech_music` (switched 2026-10-26): they all read `input/notes.csv` here through `ORGAN_SCORE_EXPRESSION_ROOT`, so an edit to this file reaches them on their next run. When the v1 contract changes, update this README and AGENTS if the rule changed, refit the normative tables, then update that repo’s pin on purpose.
```
