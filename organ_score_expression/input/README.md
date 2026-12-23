# Inputs

The files in this folder are sources rather than analysis outputs.

| File | What it is |
|---|---|
| `notes.csv` | Every score note of every performance, with its performed onset and release, from the score-aligned MIDI. It is not in the repository itself: unpack it from `notes.csv.gz` before building anything. It is the only note table the analyses read: `../mixed_methods_analyses` and `../Speech_music` read it from here through `ORGAN_SCORE_EXPRESSION_ROOT`. |
| `notes.csv.gz` | `notes.csv`, compressed, without the players' country of birth (which is in the ORgAN dataset's copy). `gunzip -k notes.csv.gz` writes `notes.csv`; `Rscript tools/write_notes_gz.R` remakes the compressed copy after any change. |
| `notes_csv_changelog.md` | Every hand correction to `notes.csv`, with its date, reason, and old and new values. |
| `performances_spreadsheet.csv` | The recording sessions: the audio, video, and MIDI clocks, and each take's number. |
| `performers_spreadsheet.csv`, `.xlsx` | The participant questionnaire, which holds personal details and so is supplied with the ORgAN dataset rather than with this repository. |
| `df_542b_all_subject_entries_template.csv` | The Fugue's subject entries in the score (not performed data). |

The remaining files are built from `notes.csv` and are not part of the repository: `df_blip_release_merges.csv` and `df_release_unobserved_flags.csv` (by the two Python scripts in `tools/`, each with a `.notes_sha256` file recording the `notes.csv` it read), `df_interpretation_note_features.parquet` and `df_interpretation_note_annotations.csv` (by `setup/df_interpretation_note_features.R`), and the builder's stages in `cache/`. `organ_alignment` builds a raw stacked table without the corrections in the changelog, which is never copied over `notes.csv`.
