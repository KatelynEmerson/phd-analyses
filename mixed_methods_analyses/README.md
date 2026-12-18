# Mixed-methods analyses

This folder holds the analyses of individual players: one regression per player on Chapter 4's score-feature model, and Chapter 6, which compares each participant's two performances and tests their statements against their playing. It reads the note table and the score features from the neighbouring `organ_score_expression` folder rather than keeping its own copies.

| Folder or script | What it contains |
|---|---|
| `analyses/organ_comparison/` | Chapter 6, 'A Tale of Two Organs'. Its README describes each step and how to run them all. |
| `supplementary_files/` | The Chapter 6 supplementary files described in Appendix D: the framework matrix, the joint display, and the statements and tests. |
| `analyses/performer_ols*.R` | The per-player regressions and the maps drawn from them. |
| `analyses/qualitative_evidence.R`, `analyses/qualitative_results.R` | Inventories of the NVivo coding of the interviews, which need the NVivo project (see below). |

The speech analyses of Chapter 5 are in `../Speech_music/`.

## Inputs

The scripts read `input/df_interpretation_note_features.parquet` and `input/notes.csv` from `organ_score_expression` (found through `ORGAN_SCORE_EXPRESSION_ROOT`, which defaults to `../organ_score_expression`), and never copy or rebuild them. The participant questionnaire (`input/performers_spreadsheet.csv`) holds personal details, so it is supplied with the ORgAN dataset rather than with this repository. Run every script from this folder.

The interview transcripts, the NVivo project, and the researcher's reflections are not in this repository. Scripts that need them find them through environment variables: `PHD_DATA_COLLECTION_ROOT` for the pseudonymised interview folder (default `../interviews`), and `NVIVO_QDPX_PATH` and `QUAL_REFLECTIONS_PATH`, which have no default because those files are not pseudonymised.

## Pins

The score-feature model is defined in `organ_score_expression` (`analyses/score_feature_v1_contract.R`, `analyses/_score_feature_v1_helpers.R`, and `docs/PREDICTORS.md`), and `vendor/` holds exact copies of the files used here. The pins record what each script last read: `vendor/MODEL_PIN` the model files and the questionnaire, `vendor/TABLE_PIN` the contents of the note table, and `vendor/SPEECH_PIN` and `vendor/NVIVO_PIN` the speech workbooks and the NVivo project. `vendor/TABLE_PIN` is the SHA-256 of a UTF-8 CSV of that table: a plain data frame with no attributes, factors written as their labels, numbers printed with `sprintf("%.17g")` and missing values as `NA`, rows and columns sorted, and no row names. The hash does not depend on the R or arrow version, so a rewrite that leaves the cells unchanged still matches. A script stops if what it reads no longer matches its pin, so a change in `organ_score_expression` is never taken up unnoticed. To take a new version deliberately, run the matching script:

```bash
Rscript tools/update_model_pin.R
Rscript tools/update_table_pin.R
Rscript tools/update_speech_pin.R
Rscript tools/update_nvivo_pin.R
```

## Per-Player Regressions

`analyses/performer_ols.R` fits one ordinary least-squares regression per player and movement for each of the four techniques (IOI, articulation, and onset and offset asynchrony), on Chapter 4's predictors, for every player with at least 80 complete rows. The sample follows Chapter 4: for articulation, notes abutted in the score; IOI and articulation values beyond the Chapter 4 cuts left out; notes without a labelled voice, and isochronous runs labelled `multi`, left out. Asynchrony is measured per chord (the highest pitch of each chord event), as a percentage of the performance's median crotchet, with no cut on its size. Continuous predictors are z-scored once on each piece's sample, and outcomes stay in musical units. We fit separate regressions rather than a mixed model with a performer intercept because the question is which players' coefficients cluster, which a shared random effect would shrink together.

| Script | What it produces |
|---|---|
| `performer_ols.R` | The regressions for all four movements (`performer_ols_542a.R` for the Fantasia's IOI and articulation only). The fitting code they share is `../Speech_music/analyses/_performer_ols.R`, so `Speech_music` must sit beside this folder. |
| `performer_ols_maps.R` | Maps of each player's coefficients across movements, the terms they share, and their stability. |
| `performer_ols_organs.R` | The same movement at Emmanuel against Queens', for players recorded at both. |
| `performer_ols_canonic.R` | The unweighted mean of the players' coefficients within each movement. |

## Conventions

- Articulation: a positive value is an overlap (over-legato) and a negative value a gap. IOI: a positive value is a shorter note (faster) than the performance's median. Onset and offset asynchrony: a positive value is more spread, as a percentage of the performance's median crotchet. IOI is not labelled as tempo.
- Organs: `E` is Emmanuel and `Q` is Queens'. In the data, `542a` is the Fantasia and `542b` the Fugue; in labels and prose they are named.
- The interview prompts are Points of inquiry, numbered 1–10 in score order in the thesis (P01→1, P02→2, P03→3, P04→4, P05→5, P06→6, P08→7, P09→8, P07→9, P15→10); the P-codes stay in the data and file names.
- Participants are quoted in their exact words, in the language they spoke.
- `AGENTS.md` sets out these conventions in more detail for anyone, including an AI coding assistant, working in this folder.

## Outputs

Outputs are written under `output/<analysis>/`, in `models/`, `summaries/`, and `figures/`, and are not part of the repository; running the scripts recreates them. Every figure is saved with `save_figure()` (`analyses/_figure_file.R`), which writes the file name small in the top-right margin so that it can be cropped off, and every figure's text is in Times New Roman.
