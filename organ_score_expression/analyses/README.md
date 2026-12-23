# Chapter 4 Analyses

The scripts in this folder fit and check the normative regressions of Chapter 4. Each reads `input/df_interpretation_note_features.parquet` (built as the folder's main README describes) through `read_interpretation_note_features(columns = ...)` in `setup/_interpretation_note_features.R`, recodes the predictors with `_score_feature_v1_helpers.R`, and writes under `output/analyses/`. `score_feature_v1_contract.R` fixes the model (its predictors, samples, and cuts), and the per-player models in `../mixed_methods_analyses` and the speech analyses in `../Speech_music` keep exact copies of it, checked by their pins. Run every script from the `organ_score_expression` folder with `Rscript analyses/<script>.R`.

## The Model

Every regression has the same predictors, grouped as in the chapter's figures:

- **Metre:** on-beat × beat (`is_on_beat * metrical_beat_f`), reported as each beat's onset against notes within that beat, and notes within beats 2–4 against notes within beat 1.
- **Isochronous run:** Run-start, Penultimate, Terminator, and Not-in-run, each against the run's Interior. A run is at least two equal notes followed by a Terminator; the three hand-listed groups that have no Terminator (542a `struct_09_t_04` and MIV `q_top_99_101` and `q_top_22_23`) enter as not in a run.
- **Phrase:** Phrase-start (including elided starts), position in the phrase, the phrase's first and second peaks and valleys, Post-rest, and Pre-rest.
- **Voice** (alto, tenor, bass, and Pedal against the soprano), **Interval** (Ascending-next and Descending-next: the outgoing interval in that direction, in semitones, divided by the piece's standard deviation of interval size), **Chord** (In-chord, Diminished, and Cadential resolution, a perfect or imperfect authentic cadence; asynchrony uses the number of pitches in the chord instead of In-chord), and **Note duration**.

There is no organ term in the piece models. In the Fugue, cadential resolutions and phrase starts are the same events, so `fit_v1()` fits the cadential resolution only and copies its estimate into the Phrase-start row; `drop_v1_joint_copies()` removes the copy before coefficients are counted or correlated. Every cadence is reported with its number of events beside its number of notes.

The samples follow the same rules throughout. Notes without a labelled voice (mostly MIV's inner manual voices) and notes given two run roles are left out, and the numbers dropped are written under `output/analyses/audit/`. IOI leaves out `|log_note_relative_tempo| > 0.8`. Articulation uses only notes written to abut the next note on the same track (`filter_interpretation_abutted_articulation()`) and leaves out `|gap_pct_of_ioi| > 80`, values that come from a very short performed IOI in the denominator; the number dropped is written with each model. A note whose captured release is not its own (a key held into a same-pitch note, a re-struck pitch in a trill, a press under 30 ms, or a key still down at the next same-pitch onset) keeps its onset and IOI but is left out of articulation and offset asynchrony. Asynchrony has one row per chord event, the spread of its onsets or releases as a percentage of the performance's median crotchet, with no cut.

Each technique is fitted three ways: on the notes of every performance within each piece (the main model), on the notes of every performance pooled across pieces (a companion, not reported as a main result), and on each score note averaged across performances. Coefficients are in standard deviations of the fitted sample, and the piece and pooled models use standard errors clustered on performer (CR1). The 0.1 flag on |β| stays in the coefficient tables and is not drawn on the figures.

## Scripts

**Main models and agreement between players (§4.3; Tables 4.2–4.4; Figures 4.3 and 4.4).**

| Script | What it does |
|---|---|
| `score_feature_collinearity.R`, `score_feature_vif.R` | Correlations between predictors and their variance inflation factors in the model's design, before any outcome is fitted. |
| `score_feature_ioi.R` | The IOI models. |
| `score_feature_articulation.R` | The articulation models. |
| `score_feature_asynchrony.R` | The onset and offset asynchrony models. |
| `ioi_articulation_coefs_table.R`, `ioi_articulation_coefs_by_piece.R` | The IOI and articulation coefficients by piece, as a table and as one figure, with the agreement in sign and size between pieces. |
| `onset_offset_asynchrony_coefs_by_piece.R` | The onset and offset asynchrony coefficients by piece as one figure. |
| `performer_agreement.R`, `performer_agreement_magnitude.R` | How far players agree with one another on each technique (Table 4.2; Tables B4 and B5): pairwise correlations, the intraclass correlation of the shared contour, and Cronbach's α as the reliability of the mean. |
| `jones_mean_profile_svr.R` | The mean profile of each technique across players predicted from the score features, with ordinary regression and a support vector regression, after Jones and Friberg (2023), with 10-fold cross-validated R² and each group of features' independent contribution. |

**Appendix B.**

| Script | What it does |
|---|---|
| `pedal_manual_asynchrony.R` | Whether the pedal sounds before or after the manuals at shared onsets and releases (Table B1; a positive value is a later pedal), as a companion to the asynchrony models. |
| `outlier_cut_composition.R` | What the IOI and articulation cuts remove (with Table B2). |
| `onset_offset_asynchrony_spread_histogram.R`, `asynchrony_range_vs_sd.R` | The distribution of onset and offset spread (Table B6 and Figure B1), and the range of a chord's times against their standard deviation, with the share of chords of each size. |
| `benjamini_hochberg_coefficients.R` | The Benjamini–Hochberg correction of the piece coefficients of Table B8, across all models and within each technique. |
| `score_feature_sensitivity.R`, `articulation_main_vs_capped.R` | IOI with a same-voice successor only, and IOI and articulation with extreme values capped at the cut instead of left out (Table B11), beside the main model's coefficients. |
| `asynchrony_refit_b13.R` | The asynchrony refits of Table B13. |

**Further checks, not reported in the thesis.** These informed decisions about the model and are kept as a record. Some of their saved outputs predate the current code, so a rerun gives different numbers from the files of 1 December 2026; none of those numbers appears in the thesis.

| Script | What it does |
|---|---|
| `score_feature_articulation_gap100.R`, `score_feature_articulation_gap80_spotcheck.R` | The articulation cut at 100% instead of 80%, and a spot-check of about 20 notes beyond the cut against the score. |
| `signed_interval_predictor.R` | The single unsigned interval term beside the model's ascending and descending terms. |
| `phrase_vs_bisesi.R` | The phrase peaks and valleys against the score-based accent model of Bisesi et al. (2019). |
| `score_feature_check_model.R` | The regression assumptions, a mixed model with a performer intercept for the Fantasia, and the models' R² beside the mixed models' marginal and conditional R². |
| `canonic_mean_beta_vs_piece.R` | The unweighted mean of the per-player coefficients (from `../mixed_methods_analyses`) drawn over the piece models. |
| `si_tables_for_sheets.R` | The appendix tables as tab-separated files for pasting into a spreadsheet; the saved files predate the current tables. |

The model outputs are read through `output_model("analyses", ...)`, which points to `output/analyses/models/score_feature/`. An older set of outputs, from a specification with an organ term and no Post-rest flag, is kept apart under `output/analyses/ARCHIVED_superseded_pre_2026-10-05/` and is not cited.
