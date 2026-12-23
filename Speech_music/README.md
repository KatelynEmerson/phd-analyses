# Speech and Music

This folder holds the analyses of Chapter 5, 'Speech and Music', which asks whether organists' timing in speech relates to their timing in performance. Thirty organists read English prose (the Rainbow Passage) and a metrical poem (Emily Dickinson's 'It's all I have to bring today'), and the 15 whose first language is not English also read a passage in that language; all of them played Bach's Fantasia and Fugue in G minor, BWV 542, and the first and fourth movements of Mendelssohn's Sonata I, Op. 65, at both organs. The chapter compares three measures in both domains: local durational variability (the nPVI), speed, and overall durational variability (the coefficient of variation, CV).

## Inputs

The scripts copy no data. They read it from the neighbouring folders, found through these environment variables:

| Variable | Default | What is read |
| --- | --- | --- |
| `ORGAN_SCORE_EXPRESSION_ROOT` | `../organ_score_expression` | `input/notes.csv` (performed onsets) and the table of score features |
| `SPEECH_ANALYSES_ROOT` | `../speech_analyses` | `input/*.xlsx`, the syllable timings of every reading |
| `MIXED_METHODS_ANALYSES_ROOT` | `../mixed_methods_analyses` | `output/performer_ols/models/performer_ols_<piece>_ioi_coefs.csv`, the per-player IOI models (for the metre and phrasing checks only) |

On macOS, `../speech_analyses` also finds `Speech_analyses`, because the file system ignores letter case; elsewhere, set the variable. Birth country, native language, and self-rated English proficiency come from `input/performers_spreadsheet.csv`, the questionnaire, which is supplied with the ORgAN dataset rather than with this repository. Proficiency is coded EP, LP, PP, FP, and NP (EP lowest), and English-L1 readers have no code. Gender is not on the questionnaire and is added by `tools/performer_demographics.R`.

## Pins

A script stops if a neighbouring folder has changed since it was last read, so that a change there is never taken up unnoticed. `vendor/MODEL_PIN` records the copies of Chapter 4's model files and the questionnaire, `vendor/TABLE_PIN` the contents of the table of score features, and `vendor/SPEECH_PIN` the speech workbooks. To take a new version deliberately, run `tools/update_model_pin.R`, `tools/update_table_pin.R`, or `tools/update_speech_pin.R`. (`vendor/NVIVO_PIN` is not used here.)

`vendor/TABLE_PIN` is the SHA-256 of a UTF-8 CSV of that table: a plain data frame with no attributes, factors written as their labels, numbers printed with `sprintf("%.17g")` and missing values as `NA`, rows and columns sorted, and no row names. The hash does not depend on the R or arrow version. A rewrite that leaves the cells unchanged still matches.

## Running the Chapter

Run every script from this folder. The per-player IOI models must exist first, from `Rscript analyses/performer_ols.R` in `../mixed_methods_analyses`. Then, in this order:

```bash
Rscript analyses/npvi/note_value_npvi.R                          # note nPVI by written value
Rscript analyses/speech_music/speech_performance_reliability.R   # the main measures, tables, and Figures 5.1–5.4
Rscript analyses/speech_music/speech_sample_means_figure.R
Rscript analyses/speech_music/speech_correlation_figure.R
python3 docs/speech_music/checks/results_section3_expected_values.py   # the independent Python check
Rscript analyses/speech_music/results_section3_values.R          # the §5.3 values and Tables C17–C23 (Exploratory Metre and Phrasing, Appendix C), compared with the check
python3 analyses/speech_music/permutation_tests.py               # Table C16
```

The two figure scripts read the speech table written by `speech_performance_reliability.R`, so they are rerun whenever it changes. The Python check computes the chapter's values independently and is run before `results_section3_values.R`, which prints any value on which the two disagree (see `docs/speech_music/checks/README.md`). `permutation_tests.py` reassigns the speech values across players 100,000 times (seed 20261108).

The other scripts here are earlier or supporting work, and none of the chapter's numbers comes from them: `analyses/npvi/performer_npvi.R` (note nPVI across written values, within each voice), `analyses/npvi/speech_sample_npvi.R` and `analyses/npvi/speech_vs_note_value_npvi.R` (earlier speech figures), `analyses/speech_music/scouts/speech_vs_performance.R` (the first exploration), and `analyses/performer_pacing.R` (tempo maps, whose limits set the movement ceilings below).

## How the Measures Are Built

**Speech.** A syllable shorter than 1 ms, or with no time, was not noticeably pronounced (an elision, the second half of a contraction, or an omitted word), so it is not counted in speaking rate or the CV and is skipped in the nPVI, leaving the pronounced syllables on either side as a pair. A pause (a `-` of at least 1 ms), or unlabelled time between two pronounced syllables, ends an nPVI run. Speaking rate counts pronounced syllables over the time from the first to the last, so pauses stay in the time. The main measure of variability is the CV of syllable durations (`cv_syllable_duration_pct`, 100 × SD / mean); the standard deviation of instantaneous rate is an appendix measure.

**Performance.** Note nPVI stays within one written value: at each score onset we take the highest written pitch, in any voice, and a note of written value d at onset b has an IOI from its own onset to the performed onset at b + d. A note is left out if nothing begins at b + d or an onset was not captured, and a run chains notes of one written value, so that composed rhythm is never counted as performed variability. Beats come from `notes.csv`: simultaneous onsets at a whole-beat score time are averaged, and only consecutive spans of one beat are kept, leaving out spans above the movement's ceiling (95 BPM in the Fantasia, 160 in the Fugue, 250 in MI, and 700 in MIV) or shorter than 100 ms. Mean tempo is 60 divided by the mean beat length, and the main measure of tempo variability is the CV of beat lengths (IBI CV), which does not depend on tempo and so can be averaged across movements. Beat nPVI uses the same spans and is a check at a second timescale, not independent evidence. Every measure is taken at each organ and then averaged within each player, and reported correlations use those averages; a correlation at each organ counts each player twice and is a check only.

**Reporting.** Note nPVI rises for short notes because neighbouring differences stay at a few tens of milliseconds, so it is not compared across written values. Figures show Pearson's r, and Spearman's *r*ₛ stays in the tables; the prose gives both where they disagree. Figures are not coloured by p value and do not mark significance with asterisks.

## Conventions

IOI is positive when a note is shorter (faster) than the performance's median, and is never labelled tempo; articulation is positive for an overlap. `E` is Emmanuel and `Q` is Queens', and `542a` and `542b` (the Fantasia and the Fugue) stay as codes in the data and file names. `AGENTS.md` sets out these conventions in more detail for anyone, including an AI coding assistant, working in this folder.

## Outputs

Outputs are written under `output/<analysis>/`, in `models/`, `summaries/`, and `figures/`, and are not part of the repository. Every figure is saved with `save_figure()` (`analyses/_figure_file.R`), which writes the file name small in the top-right margin so that it can be cropped off, and every figure's text is in Times New Roman. The chapter's figures are in `output/speech_music/figures/reader/`, whose file names keep an earlier numbering: Figure 5.1 is `figure11_syllable_npvi_between_readings.png`, Figure 5.2 is `figure12_note_beat_npvi_across_movements.png`, Figure 5.3 is `figure14_poetry_npvi_note_composite.png`, and Figure 5.4 is `figure07_prose_rate_relative_tempo_by_organist.png`. The other files there are not in the chapter, and `docs/speech_music/figures_tables.md` lists every table and figure with the script that makes it.
