# Organ Alignment

This folder aligns each performance's MIDI with the score, note by note, and stacks the alignments into one table (Chapter 3). Its output, `output/notes_stacked_raw.csv`, is not the note table the analyses read: that is `../organ_score_expression/input/notes.csv`, which carries later hand corrections to the score columns, logged in `../organ_score_expression/input/notes_csv_changelog.md`, that this folder does not reproduce. The stacked file is therefore never copied over it. The full alignment folders in `output/` are too large for GitHub. The three files that the later analyses read from them (`ppart.csv`, `part.csv`, and `new_alignment.csv`), for the 252 performances of the four movements analysed, are in `alignment_files.tar.gz`, which the main README explains how to unpack.

Participants are identified by their numbers, 01–30, as in the rest of the repository and in the dataset's file names. The participants' names were removed from every file and folder name, the scripts, the stacked table, and the MIDI files' track names. The input paths in the Python scripts point to the original recording folders and must be edited before running.

## Pipeline

1. **Performance MIDI.** Queens' records the Great manual three octaves low, so `fix_performance_midi_from_midi.py` transposes every track not named `pedals` up 36 semitones and writes `output/<NN>_<Organ>_<Piece>_adjustedmidiinput.mid`. (`fix_performance_midi_from_csv.py` is an older route through CSV files, kept for reference.)
2. **Score MIDI.** One file per piece, `output/<piece>_score.mid`, made from the score CSVs in `sync_organ_example/data_csv/`. (`score_to_midi.py` is an unfinished draft.)
3. **Automatic alignment.** `score-performance_alignment.py` loads both MIDI files with partitura, matches them with parangonar's `TheGlueNoteMatcher`, and saves the files that Parangonada reads to `output/<NN>_<Organ>_<Piece>_take<N>_alignment/`: `align.csv` and `zalign.csv` (the matches), `part.csv` (score notes), `ppart.csv` (performed notes), and `feature.csv`.
4. **Manual correction.** Each folder is opened in [Parangonada](https://github.com/sildater/parangonada), the matches corrected by hand, and the result saved as `new_alignment.csv` in the same folder. This is the alignment used from here on.
5. **Formatting and stacking.** The top section of `example-analysis.R` joins `new_alignment.csv`, `part.csv`, and `ppart.csv` into `formatted_alignment.csv` in every alignment folder (one row per score note, with missing performed values for unmatched notes) and stacks them into `output/notes_stacked_raw.csv`, taking the participant, organ, piece, and take from the folder name. The code after `write_csv(...)` is scratch and is not run.

## Folder Names

Alignment folders are named `<NN>_<E|Q>_<Piece>_take<N>_alignment`, where `E` is Emmanuel and `Q` is Queens', and the piece is `542a`, `542b`, `MendelssohnI`, `MendelssohnII`, `MendelssohnIII`, or `MendelssohnIV`. The stacking step splits the name on underscores, so any other pattern gives wrong values. Performed-note IDs differ by organ: Queens' MIDI has one track per division, so its IDs carry a track prefix (`P00_n0`, `P01_n0`), while Emmanuel's are plain (`n0`, `n1`).

## Changing an Alignment

1. Save the corrected `new_alignment.csv` from Parangonada and rebuild that folder's `formatted_alignment.csv` with `format_alignment("output/<folder>")`.
2. In `../organ_score_expression/input/notes.csv`, replace only that performance's performed columns (`ppartid`, `onset_sec`, `duration_sec`, `pitch_performance`, and `track`), matching rows on `performance` and `partid`, and log the change, with its old and new values, in `notes_csv_changelog.md`.
3. Rebuild the table of score features in `../organ_score_expression`, take a new table pin in `../mixed_methods_analyses` and `../Speech_music`, and rerun the analyses.

A correction always selects rows by recording and note (`performance` and `partid`), never by row number, because row numbers shift whenever a folder is added, renamed, or realigned. After any correction, we check that the intended rows changed and no others did.

## Other Files

- `queens_swell_clusters.py` counts simultaneous swell-box notes (MIDI 68–71) in a Queens' file, as a diagnostic.
- `sync_organ_example/` and `assets/` hold the score CSVs and images.
- `requirements.txt` lists the Python packages the scripts use (mido, pretty-midi, partitura, and parangonar; synctoolbox is optional).
- `performanceMIDI_output_adjusted.mid` is an early example file, and is incomplete (its track has no end-of-track event).

## Known Issues

- **The Fantasia's score file changed between alignment rounds.** The earliest Fantasia alignments (25 Queens' takes, November 2025) used a score of 1,342 notes, including a G4 at bar 12, beat 3.5, lasting 2.75 beats (`n384`); the later ones used a score of 1,341 notes without it. It touches 24 of about 79,000 first-take Fantasia rows and is never the top line, so note nPVI and tempo are unaffected, and it adds one two-note chord to asynchrony in those performances. Note IDs after it differ by one between the two versions, so those takes are compared on onset and pitch, not on ID.
- **Participant 28's opening chord** in the first take of Mendelssohn I at Queens' is unmatched (all seven notes are missing).
- **Participant 16's third take of Mendelssohn IV at Emmanuel** duplicates the first take's MIDI (the same notes, offset by 719.0 s), so the real third take's MIDI is missing. The folder is kept because `example-analysis.R` stacks every folder, and it is not treated as a third performance.
- **Score corrections live only in the note table.** The note table carries logged corrections to the score (snapped onsets and durations, deleted and restored notes, and pitch fixes) that a rebuild from this folder does not reproduce, so a realignment has to be patched into it by hand. Moving those corrections into the score files here and each alignment's `part.csv` would let `example-analysis.R` reproduce the note table.
