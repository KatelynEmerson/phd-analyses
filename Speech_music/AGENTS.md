# AGENTS

This repo holds the analyses for Chapter 5 (speech and music timing) of Interviewer's thesis. Start with [README.md](README.md): it explains the data sources, the run order, and how each measure is built. This file lists the rules.

Run every script from the repo root.

## Keep the docs current

Every change ends with three steps:
1. Update README.md and this file (and `docs/OPEN_WORK.md`, `docs/speech_music/figures_tables.md`, or `docs/speech_music/checks/README.md` where relevant) to match the code.
2. Re-read them against the code for stale numbers, file names, rules, and contradictions.
3. Tell [interviewer] what changed.

**Isochronous runs and the note fixes (organ_score_expression, 2026-11-16/17):** the v1 helpers now treat a run as at least two equal notes followed by a Terminator, judged on `iso_run_n_run_notes` and `iso_run_terminator_duration_beat`, so every script that calls `recode_v1_predictors()` must read those two columns (they are in `NOTE_FEATURE_COLS`; `recode_v1_predictors()` stops if they are missing). The parquet also gains `release_observed` / `release_unobserved_reason` (articulation and offset asynchrony leave out releases that are not the note's own), and `notes.csv` gains restored score notes (changelog there). Take both with `Rscript tools/update_model_pin.R` and `Rscript tools/update_table_pin.R` before refitting.

## Do not

- Do not copy `notes.csv`, the parquet, the speech `*.xlsx` workbooks, or the per-player OLS outputs into this repo. Read them through `ORGAN_SCORE_EXPRESSION_ROOT`, `SPEECH_ANALYSES_ROOT`, and `MIXED_METHODS_ANALYSES_ROOT`.
- Do not add fallback paths (for example to a chat or upload folder). If an input is missing, stop and say which variable to set or which script to run.
- Do not hand-edit anything under `vendor/`, `tools/performer_demographics.R`, `tools/playing_technique_colours.R`, or `input/performers_spreadsheet.csv`: a byte change fails `assert_pins()`. Change them in organ_score_expression and retake the pin.
- Do not let an analysis call `tools/update_*_pin.R`. A person runs those only when they mean to take a new contract, table, or speech workbook.
- Never mix written note durations inside an nPVI (see README, "How the measures are built").
- Do not apply the v1 regression mask to nPVI, mean tempo, tempo SD, IBI CV, or tempo maps.
- Do not compare note nPVI across written values as if the difference were musical.
- Do not shuffle event order as a baseline for nPVI: the order of the music matters ([interviewer], 27 Oct 2026).
- Do not invert IOI (positive = faster) or articulation (positive = overlap), and do not label the note-IOI family Tempo.
- Do not expand organ codes (`E` = Emmanuel, `Q` = Queens'). In labels and prose, `542a` is the Fantasia and `542b` the Fugue; keep the codes in data, joins, and file names.
- Do not add MII or MIII.
- Do not read from, or copy back, any file with `INACTIVE` or `_before_` in its name.
- Every figure uses Times New Roman for the title, subtitle, caption, axis text, legend, point labels, and the filename stamp from `save_figure()`.

## Changing the Section 3 scripts

- `analyses/speech_music/results_section3_values.R` computes the Section 3 values and those of Exploratory Metre and Phrasing (Appendix C, Tables C17–C23) and compares them with `docs/speech_music/checks/results_section3_expected_values.csv`, which the Python check writes. Rerun the Python check before the R script whenever an input changes.
- Bootstrap CIs (2,000 resamples, seed 20261101) are drawn in one sequence: add a new CI at the end of `ex_ci` so the earlier CIs do not change.
- `analyses/speech_music/permutation_tests.py` uses seed 20261108.
- Before replacing one of these scripts or its expected values, copy the old file to `docs/speech_music/archive/<name>_before_<change>_<date>.<ext>`.

## Git

- Commit or push only when [interviewer] asks. Do not force-push, rewrite history, or change git config unless she asks.
- The earlier R project is in the history (ee8d2c8). Do not restore its files: the workbooks and `notes.csv` are read from sibling repos.
