# Chapter 6: A Tale of Two Organs

The scripts in this folder produce the results of Chapter 6, which compares each participant's two performances, at the organs of Emmanuel College Chapel and Queens' College Chapel, and tests what participants said about their playing against the playing itself. Each script carries out one step of the analysis, reads the note table and the score features from `organ_score_expression`, and writes only under `output/organ_comparison/`, in `summaries/` for tables and `figures/` for figures.

## Running the Analysis

All the scripts run in order, from the `mixed_methods_analyses` folder, with one command:

```bash
Rscript analyses/organ_comparison/run_ch6.R
```

`run_ch6.R` sets the time zone to UTC, runs the R scripts and then the four Python scripts (with `python3`, or the interpreter named in `CH6_PYTHON`), and stops at the first script that fails. It needs `notes.csv` and `df_interpretation_note_features.parquet` in `organ_score_expression/input/` (found through `ORGAN_SCORE_EXPRESSION_ROOT`, which defaults to `../organ_score_expression`), and `stepP_added_notes.R` also reads the alignment folders in `organ_alignment/output/` (or `ORGAN_ALIGNMENT_OUTPUT`). The root README explains how to unpack `notes.csv`, which the repository keeps compressed, and where to find or rebuild the others. The minimums described below are on by default; `STEP7E_NO_MIN=1` removes the 20 ms minimum and `STEP7E_NO_TIME_MIN=1` removes the 2% minimum on durations compared as ratios, for the check reported in Appendix D.

The scripts use some earlier terms: a 'claim' is a statement, a 'sub-prediction', 'component', or 'point' is an expectation, and a 'probe' is a Point of inquiry. Files named `table64` produce Table D6. Code identifiers keep earlier names (`CHECK_chapter3_sample`, `ch4b` in older file names).

## Conventions

- `E` is Emmanuel and `Q` is Queens'. Every difference between the organs is Queens' minus Emmanuel, so a positive value is higher at Queens'.
- Every analysis uses each participant's first take at each organ.
- `542a` is the Fantasia and `542b` the Fugue of Bach's BWV 542, and `MI` and `MIV` are the first and fourth movements of Mendelssohn's Sonata I, Op. 65. The codes stay in the data and file names, and the names appear in labels.
- Articulation follows Chapter 4: a positive value is an overlap and a negative value a gap, as a percentage of the inter-onset interval.
- Participants are identified by their numbers, 01–30, as in the rest of the repository.

## Rules Shared by Every Script

**The beat grid.** Every script here takes its beats from `_organ_pacing.R`, which adds two rules to the repository's beat grid (`analyses/_pacing.R`). First, a written beat is kept only if it was captured at both organs for that participant and movement, so that the two performances are always compared on the same beats; without this rule, Queens' performances would include passages that Emmanuel did not record (other manuals and uncoupled pedal), which make up 6–18% of Queens' beats in each movement. Second, a beat at one organ with fewer than half its written notes captured, beside two written beats with nothing captured, is treated as uncaptured, because it is usually a single key held as the player moved to an uncaptured manual. Tempo, tempo variation, and the beat lengths in the statement tests use spans of one written beat only, and spans above the movement's ceiling (95 BPM in the Fantasia, 160 in the Fugue, 250 in MI, and 700 in MIV) or shorter than 100 ms are left out.

**Articulation.** The whole-movement measures use Chapter 4's note-level articulation (`gap_pct_of_ioi`) on notes captured at both organs, with values beyond ±80% left out, and take the median of each performance. The main version includes the pedal and a check leaves it out, because at Emmanuel manual notes and coupled pedal notes share one MIDI track. Releases follow Chapter 4's rules: merged blips take the merged release, releases that capture did not observe are left out, and tied notes keep their release.

**Capture at the two organs.** Emmanuel's MIDI recorded only the Great manual, with the pedal through the coupler, while Queens' recorded every manual and the pedal. Passages played on another manual at Emmanuel, such as Fugue bars 37–53 for several participants and the chorale after bar 121 of MI, therefore have no Emmanuel data, and the same-beats rule removes them at Queens' too wherever a comparison needs both organs.

**Minimums.** A difference counts only when it exceeds the minimum for the unit in which its measure is expressed (§6.2.3): 2% for durations compared as ratios (`TIME_RATIO_HI_7E`, `TIME_RATIO_LO_7E`, and `MIN_TIME_RATIO_7E`); 20 ms for asynchronies, gaps or overlaps between two notes, and silences (`MIN_SEC_7E`); and 2 percentage points for beat-to-beat tempo variation and for articulation as a percentage of the inter-onset interval. The constants are set in `step7e_helpers.R`. A difference in the stated direction but within the minimum is labelled as such.

**The local beat.** Silences beyond a written rest, and lengths compared with a written value, are measured against the participant's local beat: the median length of the spans in the eight beats before the place. A span counts if it lasts one written beat, or if it is longer only because the score has no note on the beats it skips, in which case it is divided by its number of beats; a span is left out if any beat it skips has a written note that was not captured. The window widens backwards one beat at a time until it holds at least three such spans, up to 16 beats, and a place with fewer than three is not measurable (`MIN_LOCAL_BEAT_SPANS_7E`, `LOCAL_BEAT_WINDOW_7E`, and `LOCAL_BEAT_WINDOW_MAX_7E`). Each result records the number of spans and the window used.

**When an expectation holds.** An expectation is read at each organ separately, at Queens' first and at Emmanuel only where the notes on either side of the place were captured, and a statement comparing the organs needs both. A chord hold needs three captured pitches and less than 12 s, and overlaps over 3 s and silences over 8 s are rejected as capture faults. 'The next note' is always the next written note; if it was not captured, the value is missing rather than taken from a later note.

## The Scripts, in Run Order

**Whole movements (§6.3; Figures 6.2 and 6.5).**

| Script | What it does |
|---|---|
| `step1_mean_tempo_by_organ.R` | Mean tempo (60 divided by the mean beat length) at each organ, and the difference as a percentage. |
| `step1b_median_tempo_by_organ.R` | Median tempo, the basic pace, beside the mean, and the extra time (mean change minus median change) that comes from time taken at particular places (Table D8). |
| `step2_ibi_cv_by_organ.R` | Beat-to-beat tempo variation (IBI CV), for the whole movement and without its final two bars. |
| `step3_articulation_coverage.R` | How many notes each filter on the articulation measure leaves, and whether each performance's mean and median agree. |
| `step3_articulation_by_organ.R` | Articulation at each organ, with and without the pedal, by the median and the mean. |
| `step3b_articulation_range.R` | How much articulation varies within each performance (from the 10th to the 90th percentile of its notes), as a percentage of the inter-onset interval and in milliseconds, as measured and at the participant's Emmanuel tempo; and the share of notes joined to or overlapping the next (§6.3.2). |
| `step4_order_check.R` | The six participants who played Queens' first against the others, and the repeat takes of the same movement on the same organ as a benchmark for the minimums. |
| `step4b_changes_together.R` | Whether the changes in tempo, tempo variation, and articulation between the organs go together across participants. |

**How alike each participant's two performances are (§6.4; Table D10).**

| Script | What it does |
|---|---|
| `step5_self_similarity.R` | Correlates each participant's note-to-note timing and articulation profiles between their two performances, against their correlations with other participants; also the note-level timing variation at each organ. |
| `step5b_asynchrony_self_similarity.R` | The same for onset and offset asynchrony, on chords whose captured pitches are the same at both organs. |
| `step5c_asynchrony_change_ms.R` | The change in asynchrony between the organs in milliseconds and as a percentage of the crotchet. |
| `step5d_offset_chord_sets.R` | The change in offset asynchrony on all shared chords against chords with identical captured pitches (Appendix D). |
| `step5e_bars_35_44.R` | How much participants differ from one another in offset asynchrony at Fantasia bars 35 and 44, against every other offset in the movement. |

**Added notes, listening, and figures.**

| Script | What it does |
|---|---|
| `stepP_added_notes.R` | Trills and other added notes, found in the alignment files as played notes with no score note, at the places participants named. Queens' is the main source, and Emmanuel's capture faults are settled by listening. |
| `step6_listening_bars.R`, `step6_listening_beats.R` | The two bars per participant and movement where the two performances differ most, and the beat within each, for the listening checks (Appendix D). |
| `step6_12_tempo_maps.R` | Beat-level tempo maps at both organs for one participant, for the listening checks. |
| `step6_chapter_figures.R` | The chapter's tempo and articulation figures (Figures 6.2 and 6.5) and Figure 6.7, the self-similarity figure (timing, articulation, and both asynchronies). |
| `step8_self_similarity_figure.R` | A separate self-versus-others display, one panel per movement. Not Figure 6.7. |

**Statements tested against the playing (§6.2.4; Table D6 in Appendix D).** The 'places' scripts measure each named place for every participant at both organs, so that a participant's playing can be read against their own playing elsewhere and against the group; the 'claims' scripts then test each statement's expectations. `step7e_helpers.R` holds the shared functions and is not run on its own.

| Script | What it does |
|---|---|
| `step7e_fantasia_places.R`, `step7e_fugue_places.R`, `step7e_fugue_entries.R`, `step7e_mi_places.R` | Named places in the Fantasia, joins by voice in the Fugue, the Fugue's 18 subject entries, and named places in MI and MIV. |
| `step7e_setM.R`, `step7e_setM_own.R` | MI bars 120–122 (Point of inquiry 9): the hold of the bar 121 chord, the chorale re-entry, and each participant's own holds and bar-line silences as their baseline. |
| `step7e_setN.R`, `step7e_setO.R` | The Fantasia's delayed cadences (Point of inquiry 1) and bars 31–37 (Point of inquiry 3). |
| `step7e_setN_all_pairs.R` | The gap into the resolution, and the silence after it, at all ten of the Fantasia's delayed cadences, so that bar 44 can be read against the other nine (§6.3.2). |
| `step7e_resolution_pairs.R`, `step7e_phrase_transitions.R` | Silences after every dissonance-resolution pair, and at every phrase transition, in the Fantasia. |
| `step7e_same_spot_contrasts.R`, `step7e_vague_profiles.R` | Places where several participants described the same spot by different means, and descriptive profiles for statements too general to test. |
| `step7e_setM_claims.R`, `step7e_setN_claims.R`, `step7e_setO_claims.R`, `step7e_fantasia_claims.R`, `step7e_fugue3942_claims.R`, `step7e_fugue_entry_claims.R`, `step7e_mi_claims.R` | The tests of each statement's expectations at those places. |
| `step7e_located_places.R`, `step7e_point_lists.R` | Places located from a participant's own words, and the point lists agreed before any result was seen. |
| `step7e_02_03_hold36.R`, `step7e_06_08_lift121.R`, `step7e_20_016_spread.R`, `step7e_25_04_bass.R` | Single statements read with the playing of every participant. |
| `step7e_group_readings.R` | Each tested place read against the other participants at the same place and organ, for 'distinctive or shared' in the joint display. |
| `step7e_same_at_both_passages.py` | Passages that participants said they played the same way at both organs. |
| `step7e_table64_counts.py` | Counts the named-place rows of Table D6 from the results files, through `step7e_table64_expectation_ids.csv`, which lists each expectation's results file and row. |

**Post-play and end-of-interview statements (§6.3; Table D6, whole movements or performances).**

| Script | What it does |
|---|---|
| `step7g_postplay_measures.R` | Whole-movement measures for these statements: the spread of articulation, articulation in each half, and the hold of the final chord. |
| `step7g_retests.R` | The readings revised after the first results: beat timing within and between bars, and the articulation of upper against lower manual voices. |
| `step7g_bar_split_ranks.R` | Where each participant's change in bar-to-bar tempo variation falls in the group (§6.3.1). |
| `step8_same_at_both_consistency.py`, `step8b_permutation_ps.py` | The 11 participants who said they played the same at both organs, set against the others, with permutation tests (§6.4). |

## Files Not in the Repository

The statement lists, the point lists, and the workbook of results were built from the interview transcripts, so the scripts that built them are not in this repository; the cleaned workbooks are in `../../supplementary_files/`. The scripts here do not open those workbooks. `step7e_setN.R` takes its bar positions from the standard notes fixed for Point of inquiry 1, written into the script; `step7g_postplay_measures.R` and `step7g_retests.R` read only the note table and this folder's summaries; and `step8_same_at_both_consistency.py` lists its 11 participants in the script.
