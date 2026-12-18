# Agent notes

This is an R speech-timing project. Analyses live in `Speech_analyses.R`, `Speech_summary_stats.R`, `Speech_detailed_stats.R`, and `Speech_nPVI.R`. They read performer sheets from `input/*.xlsx` and write to `output/`.

## Workbook rules

- Before changing any workbook in `input/`, copy the current file into a dated backup folder named for what it contains (e.g. `backups_YYYY-MM-DD_INACTIVE_before_<change>/`). Never delete backup folders.
- Never copy anything from a backup folder, or from another repo, into `input/` unless the user asks for that specific restore. Folders and files marked `INACTIVE` are records, not sources.
- Do not revert the 24 October pause fix. The eleven `-` rows listed in `README.md` must end at the next syllable's `tmin` (they have a real, positive length). Zero-length versions of those rows are the old, wrong state.
- Do not revert the 25 October 2026 30 edit in `input/german.xlsx` (rows 45–46 and 66–67: `te`, `ver-`, `grüß-`, `te`).
- After any workbook change, check against `mixed_methods_analyses/vendor/SPEECH_PIN`. If the change was intended, the user retakes the pin (`Rscript tools/update_speech_pin.R` in mixed_methods_analyses). If a pin mismatch was not intended, stop and report it.
- Keep `Speech_music/input/` workbooks byte-identical to these (`mandarin.xlsx` there = `chinese.xlsx` here). Copy from here to there, never the other way.
- Sheet names, performer names, and the `position` / `syllable` / `tmin` / `tmax` columns are part of the analysis contract. Nationality and native-language labels are added in the R scripts, not stored as the only source of those fields in every workbook.
- Ignore Excel lock files (`~$*.xlsx`). Do not commit them.
- Keep `README.md` and this file in step with every workbook change: what changed, why, and which backup holds the old version. Re-read both against the data after each change.

## Analysis conventions

- Syllable duration is `tmax - tmin`.
- nPVI uses passage order and drops placeholder `-` labels and non-positive durations before the index is calculated.
- English L1 duration and nPVI comparisons use the Rainbow prose reading. French L1 comparisons use `input/french.xlsx`, not the French speakers’ English prose.
- Colour palettes for language and birthplace are defined in the scripts. Reuse those hex values instead of inventing new ones.
- Paths inside the scripts are absolute. If you move the repo, update every `excel_file_*` path together.

## Version control

- Do not commit `.Rproj.user/`, `.Rhistory`, `.DS_Store`, `Rplots.pdf`, `Untitled`, or `input/notes.csv`.
- Do not update git config, force-push, or skip hooks unless the user explicitly asks.
- Commit only when the user asks. Workbooks are binary: say which sheets changed and why in the commit message.
