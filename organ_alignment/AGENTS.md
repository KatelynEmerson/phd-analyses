# AGENTS

Score–performance alignment for the ORgAN recordings. Read [README.md](README.md) first.

## Do not

- Participants are two-digit numbers (`01`–`30`) and are read as text. Never add a participant's name to any file or folder here; follow the top-level `AGENTS.md`.

- Do not edit `notes.csv` rows by `row_number()`, line number or position. Select rows by `performance` + `partid`, and confirm afterwards that exactly the intended rows changed.
- Do not treat `output/notes_stacked_raw.csv` as the master or copy it over `organ_score_expression/input/notes.csv`. The master has later score edits, logged in its `notes_csv_changelog.md`. To take a realignment into the master, replace only that performance's performed columns (`ppartid`, `onset_sec`, `duration_sec`, `pitch_performance`, `track`) and log it there.
- Do not invent performed times for unmatched notes. Leave them NA (`ppartid = undefined`).
- Do not hand-edit `align.csv`, `part.csv` or `ppart.csv`. Corrections go through Parangonada into `new_alignment.csv`, then `format_alignment()`.
- Do not run the scratch code below `write_csv(all_data, "output/notes_stacked_raw.csv")` in `example-analysis.R`.
- Do not create alignment folders outside `<NN>_<E|Q>_<Piece>_take<N>_alignment` (no spaces, no extra underscores). The stacking step parses the folder name.

## Conventions

- `E` = Emmanuel, `Q` = Queens'. Piece codes `542a`, `542b`, `MendelssohnI`–`IV`. In prose, 542a = Fantasia and 542b = Fugue.
- `output/16_E_MendelssohnIV_take3_alignment` duplicates take 1 (same notes, onsets shifted by 719.0 s). The real third take's MIDI is missing or mis-exported. Do not rename the folder `_INACTIVE`: `example-analysis.R` stacks every directory under `output/`. Do not use it as a separate performance.
- Queens' performance IDs are track-prefixed (`P00_n0`); Emmanuel IDs are plain (`n0`). A mismatch signals a bad row.
- Queens' Great manual MIDI is +36 semitones after `fix_performance_midi_from_midi.py`; pedals are not transposed.
- Python scripts have hard-coded input/output paths. Change them deliberately per file; do not commit a run's paths as if they were general.

## After a change

Update README.md and this file in the same change. If `notes.csv` changed, also update the master changelog, and list the downstream rebuilds (organ_score_expression parquet → mixed_methods_analyses `tools/update_table_pin.R` → reruns) and note that fugue_analyses, rhythmic_accents and Speech_music read the master directly.
