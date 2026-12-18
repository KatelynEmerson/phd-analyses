# Chapter 4 data freeze, 2026-11-17

Chapter 4 analyses use these files as they stood at the end of 17 November 2026. Modification times are local. MD5 is of the file bytes. This note does not change the files.

Changelog last entry: **2026-11-17 (9)** in `input/notes_csv_changelog.md` (longest press of at least 80 ms; no merge into a held key).

IBI-shape threshold: **20.71436806337159**, from `input/cache/ibi_shape_fit.rds` (`mag_threshold`; `n_bars` = 20048; pieces 542a, 542b, MendelssohnI, MendelssohnIV).

## Files

| File | MD5 | Modified |
|---|---|---|
| `input/notes.csv` | `5505c81e370fa2d0d68d77f5ce92e760` | 2026-11-17 13:39:36 |
| `input/df_release_unobserved_flags.csv` | `70828c10f723c53a845c65a147e1a705` | 2026-11-17 15:52:47 |
| `input/df_blip_release_merges.csv` | `b6a39add62f004e424e8dcbb5092776d` | 2026-11-17 15:52:23 |
| `input/df_interpretation_note_features.parquet` | `7b4b27fd428ab489471c0be61d138933` | 2026-11-17 16:51:58 |
| `input/df_interpretation_note_annotations.csv` | `e8f67dbcb3ede929e87d5600115a6460` | 2026-11-17 16:51:58 |

## Fitted N

`n` in `output/analyses/models/score_feature/{family}_v1_glance.csv`, rows 542a, 542b, MI, MIV.

| Family | 542a | 542b | MI | MIV |
|---|---:|---:|---:|---:|
| IOI | 63639 | 167757 | 79121 | 55946 |
| Articulation | 45995 | 124586 | 52880 | 34417 |
| Onset asynchrony | 11786 | 54543 | 23221 | 21890 |
| Offset asynchrony | 11380 | 52632 | 22596 | 23892 |

## Pseudonymised copy, 1 December 2026

The files above were copied into this pseudonymised repository on 1 December 2026. Their bytes changed, so the 17 November checksums no longer match. The fitted sample sizes above still match `output/analyses/models/score_feature/{family}_v1_glance.csv`. Refitting the four piece models on 2 December 2026 reproduced those coefficients.

| File | MD5 | Modified |
|---|---|---|
| `input/notes.csv` | `07c07d59c528fff8f3e4df458ce44a5e` | 2026-12-01 11:14:02 |
| `input/df_release_unobserved_flags.csv` | `5890998be741407a99c6ed32b944cc91` | 2026-12-01 11:13:48 |
| `input/df_blip_release_merges.csv` | `d0dc6127275fe17c469553b62a654f6b` | 2026-12-01 11:13:55 |
| `input/df_interpretation_note_features.parquet` | `2d4e0102ba6020d25693e956e7c2a340` | 2026-12-01 11:15:03 |
| `input/df_interpretation_note_annotations.csv` | `c77b57b120f99663bb9bbd78d4350d4f` | 2026-12-01 11:13:59 |
