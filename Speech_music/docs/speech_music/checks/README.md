# Checks of the Chapter 5 Results

Two scripts compute the values reported in §5.3 independently, one in R and one in Python, so that a mistake in either shows up as a mismatch.

| File | What it does |
|---|---|
| `analyses/speech_music/results_section3_values.R` | Computes every §5.3 value that the other scripts do not write, and the exploratory metre and phrasing values (Exploratory Metre and Phrasing, Appendix C, Tables C17–C23), into `output/speech_music/summaries/results_section3_values.csv`. |
| `results_section3_expected_values.py` (this folder) | Computes the same values in Python, into `results_section3_expected_values.csv` in this folder. |
| `output/speech_music/summaries/results_section3_check.csv` | Written by the R script: each value beside its Python counterpart. Any that differ by more than 0.0005 are printed as a mismatch, so a run is checked by reading that output. |

The values cover the group splits of single movements, the composite note nPVI and note CV, the values by movement and group, the partial correlations, the overlap between CV and nPVI, the rank-order and group-SD values of the appendix, the proficiency checks, and the metre and phrasing measures.

## Running the Checks

Run both from the `Speech_music` folder, after `speech_performance_reliability.R`, and the Python check first whenever an input changes, so that the R script does not compare against outdated values. The metre and phrasing measures also need the per-player IOI models, from `Rscript analyses/performer_ols.R` in `../mixed_methods_analyses`.

```bash
python3 docs/speech_music/checks/results_section3_expected_values.py
Rscript analyses/speech_music/results_section3_values.R
```

Both scripts read this folder's `output/` and the three neighbouring folders, through the same variables as the chapter's scripts: `SPEECH_ANALYSES_ROOT` (the speech workbooks), `ORGAN_SCORE_EXPRESSION_ROOT` (`input/notes.csv`), and `MIXED_METHODS_ANALYSES_ROOT` (the per-player models). If one is missing, both stop and say which; neither falls back on a copy.

The Python check does not reproduce the bootstrap confidence intervals, which the R script writes to `output/speech_music/summaries/exploratory_metre_phrasing_ci.csv` (2,000 resamples, seed 20261101). They are drawn in one sequence, so a new interval is added at the end of `ex_ci` to leave the earlier ones unchanged. The last row, `1c_no_inverted`, is the interval for the strong-weak ratio without the inverted openings against on-beat lengthening (§5.3.4), added 20 December 2026. The row before it, `comp_poetry`, is the interval for poetry nPVI with the composite note nPVI (a main result, §5.3.1.2), added 19 December 2026.
