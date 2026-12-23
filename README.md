# The Accent of Performance: analysis code

This repository contains the analysis code for the PhD thesis *The Accent of Performance: Mixed-Methods Analyses of Organists' Rubato and Articulation* (Katelyn Emerson, University of Cambridge). The thesis studies how 30 professional organists shape timing and articulation in complete performances of Bach and Mendelssohn on two organs, and how that shaping relates to the score, to each player's speech, and to the instrument and room.

The recordings, interviews, and score-aligned MIDI analysed here come from the ORgAN dataset (Organists, Recordings, And iNterviews), described in Chapter 3. This repository holds the code that turns those data into the thesis' results; the data themselves are in the dataset.

## Participants are numbered, not named

Participants are identified throughout by the two-digit numbers `01`–`30`. These are the participant numbers used in the ORgAN dataset (for example, in its file names), so any result here can be traced to the matching recordings and interviews in the dataset. The thesis chapters name participants, with their consent; this repository and its files do not. No file here links a number to a name.

Every R and Python script that reads a CSV or TSV file begins with a short block headed `Pseudonymised IDs (added 1 Dec 2026)`. It makes `read_csv`, `read_tsv`, `read.csv`, `read.delim`, `fread`, and pandas `read_csv` keep participant numbers as two-digit text ('01', not 1) in these columns: performer, player, performers, dropped_performer, leave_one_out_most_influential, largest_departure, largest_mismatch, strongest_negative, strongest_positive, and source_name. Parquet and xlsx files already store the numbers as text. A new script, or a new column of participant numbers, needs the same block.

## Which folder belongs to which chapter

| Thesis chapter | Folder | What it contains |
|---|---|---|
| 2 Extant Open-access Multimodal Datasets | (none) | A review of published datasets; there is no analysis code. |
| 3 The ORgAN Dataset | `organ_alignment/` | Alignment of each performance's MIDI to the score (partitura and parangonar, then manual correction in Parangonada), and the stacking of all alignments into one note table. |
| 4 Normative Model | `organ_score_expression/` | The note table (`input/notes.csv`), the score features, and the normative regressions of IOI, articulation, and onset and offset asynchrony. |
| 5 Speech and Music | `Speech_music/`, with `Speech_analyses/` | `Speech_analyses/` holds the syllable timings of every reading (`input/*.xlsx`) and early speech scripts. `Speech_music/` holds the chapter's analyses: nPVI, speaking rate, tempo, and their correlations. |
| 6 A Tale of Two Organs | `mixed_methods_analyses/` | Per-player models, and the comparison of each player's performances at the two organs (`analyses/organ_comparison/`), including the tests of players' statements against their playing; the chapter's supplementary files are in `supplementary_files/`. |

Comments and working notes use these chapter numbers. Archived copies (a file with `_before_` in its name, and `Speech_music/docs/speech_music/archive/`) still use the draft numbers: 'Chapter 3' there is Chapter 4, 'Chapter 4a' is Chapter 5, and 'Chapter 4b' or an older 'Chapter 5' is Chapter 6.

## Where each table and figure comes from

Each folder's README gives its scripts in run order. The main scripts behind each chapter are listed below; detailed inventories are in the files named.

**Chapter 3.** `organ_alignment/README.md`, 'Pipeline': `fix_performance_midi_from_midi.py` (performance MIDI), `score-performance_alignment.py` (automatic alignment), and the top section of `example-analysis.R` (formatting and stacking into `output/notes_stacked_raw.csv`). Hand corrections to the stacked table are logged in `organ_score_expression/input/notes_csv_changelog.md`.

**Chapter 4** (`organ_score_expression/`; details in `analyses/README.md` and `docs/PREDICTORS.md`):
- the table of score features, in this order: `tools/build_blip_release_merges.py`, then `tools/build_release_unobserved_flags.py`, then `setup/df_interpretation_note_features.R`;
- the schematic of the four techniques: `figures/schematics/figure_performance_accents_schematic.R`;
- agreement between players (Table 4.2, Tables B4 and B5): `analyses/performer_agreement.R`;
- the regressions and coefficient figures: `analyses/score_feature_ioi.R`, `analyses/score_feature_articulation.R`, and `analyses/score_feature_asynchrony.R`, with the per-piece figures from `analyses/ioi_articulation_coefs_by_piece.R` and `analyses/onset_offset_asynchrony_coefs_by_piece.R`;
- the mean-profile model after Jones and Friberg (2023): `analyses/jones_mean_profile_svr.R`;
- appendix checks: `analyses/score_feature_collinearity.R`, `analyses/score_feature_vif.R`, `analyses/score_feature_sensitivity.R`, `analyses/score_feature_articulation_gap100.R`, `analyses/signed_interval_predictor.R`, `analyses/pedal_manual_asynchrony.R`, and `analyses/onset_offset_asynchrony_spread_histogram.R`;
- the appendix tables as spreadsheets: `analyses/ioi_articulation_coefs_table.R`, then `analyses/si_tables_for_sheets.R`, after all the scripts above and `analyses/score_feature_check_model.R` and `analyses/asynchrony_range_vs_sd.R`.

**Chapter 5** (`Speech_music/`; every table and figure is listed in `docs/speech_music/figures_tables.md`). In this order:

```bash
Rscript analyses/npvi/note_value_npvi.R
Rscript analyses/speech_music/speech_performance_reliability.R
Rscript analyses/speech_music/speech_sample_means_figure.R
Rscript analyses/speech_music/speech_correlation_figure.R
python3 docs/speech_music/checks/results_section3_expected_values.py
Rscript analyses/speech_music/results_section3_values.R
python3 analyses/speech_music/permutation_tests.py
```

The Python script before `results_section3_values.R` recomputes the chapter's values independently, and the R script prints any value on which the two disagree.

**Chapter 6** (`mixed_methods_analyses/analyses/organ_comparison/`; that folder's README describes each script and the rules they share). Every script runs in order with `Rscript analyses/organ_comparison/run_ch6.R`, from `mixed_methods_analyses/`:
- tempo, tempo variation, and articulation at the two organs: `step1_mean_tempo_by_organ.R`, `step1b_median_tempo_by_organ.R`, `step2_ibi_cv_by_organ.R`, `step3_articulation_by_organ.R`, and `step3b_articulation_range.R`;
- organ order and repeat takes: `step4_order_check.R` and `step4b_changes_together.R`;
- how alike each player's two performances are (Table D10): `step5_self_similarity.R`, with the asynchrony measures in `step5b_asynchrony_self_similarity.R` to `step5e_bars_35_44.R`;
- added notes such as trills: `stepP_added_notes.R`;
- the listening checks and the chapter's figures: the `step6_*.R` scripts. Figure 6.7 (timing, articulation, and both asynchronies) is `step6_chapter_figures.R`. `step8_self_similarity_figure.R` draws a separate self-versus-others display, one panel per movement;
- tests of players' statements against their playing (Table D6): the `step7e_*` and `step7g_*` scripts, with the counts from `step7e_table64_counts.py`.

The interview coding and the statement tests (the framework matrix, the joint display, and the statements and tests) are in the supplementary workbooks described in Appendix D, in `mixed_methods_analyses/supplementary_files/`.

## Running the code

The folders read each other's files, so run them in this order: `organ_alignment` (Chapter 3), `organ_score_expression` (Chapter 4), `mixed_methods_analyses` (per-player models, then Chapter 6), and `Speech_music` (Chapter 5, which reads the per-player models). Run each script from its own folder. Each folder finds the others through environment variables, which default to the neighbouring folders:

| Variable | Default |
|---|---|
| `ORGAN_SCORE_EXPRESSION_ROOT` | `../organ_score_expression` |
| `SPEECH_ANALYSES_ROOT` | `../speech_analyses` |
| `MIXED_METHODS_ANALYSES_ROOT` | `../mixed_methods_analyses` |

The default `../speech_analyses` finds `Speech_analyses` on macOS, whose file system ignores letter case. On Linux, set `SPEECH_ANALYSES_ROOT=../Speech_analyses`.

Several scripts stop if a neighbouring folder has changed since they last read it. The records of what they read ('pins') are in each folder's `vendor/` folder, and the README beside them explains how to take a new one.

**The note table.** `organ_score_expression/input/notes.csv.gz` is the note table that the analyses read: every score note of every performance, with its performed onset and release. Unpack it before running anything, with `gunzip -k organ_score_expression/input/notes.csv.gz`, which writes `notes.csv` beside it. It is the ORgAN dataset's `notes.csv` without the players' country of birth, which no script reads from it.

**The alignment files.** `organ_alignment/alignment_files.tar.gz` holds the three files that the analyses read from each alignment folder: `ppart.csv` (the performed notes), `part.csv` (the score's notes), and `new_alignment.csv` (the corrected matches between them), for the 252 performances of the four movements analysed. Unpack it from this folder with `tar -xzf organ_alignment/alignment_files.tar.gz`, which writes them to `organ_alignment/output/`. They include performed notes that match no note in the score, which are not in `notes.csv`. The first two Chapter 4 commands need them, and stop if any is missing, as does `stepP_added_notes.R` in Chapter 6.

**Data not included.** The two tables built from `notes.csv` (`df_interpretation_note_features.parquet` and `df_interpretation_note_annotations.csv`) are too large to keep in this repository. The full alignment folders (`organ_alignment/output/`) are left out for the same reason, apart from the three files described above. The participant questionnaire (`performers_spreadsheet.csv` and `.xlsx`), which several scripts read for each player's native language, birth country, and self-rated English, is left out because it holds personal details; it is in the ORgAN dataset, and goes in `organ_score_expression/input/`, `Speech_music/input/`, and `mixed_methods_analyses/input/`. The score-aligned MIDI they are built from is in the ORgAN dataset. Once `notes.csv` and the alignment files are unpacked and the questionnaire is in place, the two tables can be rebuilt with the three commands under Chapter 4, in that order.

**After rebuilding the table.** On another kind of computer, or with other versions of R, some values in the rebuilt table differ from ours in about the sixteenth digit. The results are the same, but the pin on the table (`vendor/TABLE_PIN`) no longer matches, and `performer_ols.R` and the Chapter 5 scripts stop. Accept the rebuilt table by running `Rscript tools/update_table_pin.R` once in `mixed_methods_analyses/` and once in `Speech_music/`.

**Time and memory.** On an ordinary computer, building the table of score features takes about 15 minutes, `jones_mean_profile_svr.R` about 30, and `run_ch6.R` about 30; most other scripts take from a few seconds to a few minutes. Some steps use about 9 GB of memory, so a computer with 16 GB is needed, and the scripts should be run one at a time.

**Software.** The analyses were run in R 4.5.0 and Python 3.11. The R packages used most are tidyverse (dplyr, readr, ggplot2, tidyr, purrr, and others), data.table, arrow, broom, sandwich, lme4, performance, patchwork, cowplot, readxl, writexl, ggrepel, xml2, e1071, forcats, gtable, psych, ragg, scales, see, stringi, systemfonts, and zoo. The Python packages are listed in `requirements.txt` (and, for the alignment, in `organ_alignment/requirements.txt`). `SESSION_INFO.txt`, written by `Rscript tools/session_info.R`, records the exact versions used. The figures use Times New Roman, which must be installed on the system.

## Notes for readers

Each folder has its own README and an `AGENTS.md`. The AGENTS files set out the conventions the code follows (for example, that a positive articulation value is an overlap, and a positive IOI value is faster than the performance's median) for anyone, including an AI coding assistant, working in the folder. Where AI assistance was used in the analyses is set out in the thesis' declaration.

Folders and files with 'INACTIVE' in their names, and archived copies of earlier code, are kept locally as a record but are not part of this repository.

## Licence and citation

The code is released under the MIT Licence (see `LICENSE`). To cite it, see `CITATION.cff`.
