# Organ Score Expression

This folder holds the normative model of Chapter 4, which asks how far the score accounts for the way organists shape timing, articulation, and onset and offset asynchrony. It builds the table of score features for every performed note (metre, isochronous runs, phrasing, voice, interval, chord, and note duration) from the score-aligned note table, and fits note-level regressions of each technique on those features. The per-player models in `../mixed_methods_analyses` and the speech analyses in `../Speech_music` read the table built here.

## Pieces and Performances

The default table holds Bach's Fantasia and Fugue in G minor, BWV 542 (`542a` and `542b`), and the first and fourth movements of Mendelssohn's Sonata I, Op. 65 (`MendelssohnI` and `MendelssohnIV` in the data, MI and MIV in labels). Mendelssohn II and III are left out. Every analysis uses each participant's first take at each organ. Every participant recorded at both organs, with two exceptions: participant 28's Queens' Bach has no usable MIDI, and participant 25 did not record the Mendelssohn. Each Bach movement therefore has 59 performances (30 at Emmanuel and 29 at Queens') and each Mendelssohn movement 58 (29 at each organ).

## Inputs

`input/notes.csv` holds every score note of every performance with its performed onset and release. The repository keeps it compressed, as `input/notes.csv.gz`; unpack it before building anything, with `gunzip -k input/notes.csv.gz`. The compressed copy leaves out the players' country of birth, which is in the ORgAN dataset's `notes.csv` and which no script reads from it. After any change to `notes.csv`, rerun `Rscript tools/write_notes_gz.R` so that the two stay in step. Its hand corrections are logged in `input/notes_csv_changelog.md`, and `input/README.md` describes the other inputs. The analyses use the version fixed on 17 November 2026 (`docs/DATA_FREEZE_2026-11-17.md`); any later change to `notes.csv` is logged there and in the changelog.

## Building the Table of Score Features

Three commands, in this order, rebuild the table from `notes.csv`:

```bash
python3 tools/build_blip_release_merges.py
python3 tools/build_release_unobserved_flags.py
Rscript setup/df_interpretation_note_features.R
```

The first finds very short key presses ('blips') whose release belongs to a longer press of the same pitch. The second flags every release that is not the note's own, from the performed notes of each alignment. Both need the `ppart.csv` files of `../organ_alignment/output/`, which are unpacked from `../organ_alignment/alignment_files.tar.gz` (see the main README), and stop if any is missing. The third builds `input/df_interpretation_note_features.parquet`. The two Python scripts record the SHA-256 of the `notes.csv` they read, and the builder stops if the file has changed since, so the three must be rerun together after any change to `notes.csv`. The builder saves each stage under `input/cache/` and reuses it while its inputs are unchanged; `Rscript setup/df_interpretation_note_features.R --force` rebuilds every stage, which is also needed after updating R or its packages. The score annotations behind the features (voices, phrases, cadences, diminished chords, and isochronous runs) are in `grouping_accents/`.

## The Analyses

`analyses/README.md` describes each script, in the order in which the chapter reports them. The schematic of the four techniques is drawn by `figures/schematics/figure_performance_accents_schematic.R`.

## Conventions

- **IOI** is stored as `log_note_relative_tempo`, the log ratio of the performance's median beat length to the note's: 0 is in time, a positive value is shorter (faster) than the performance's median, and a negative value longer (slower). It is a note-level measure and is never labelled tempo, which is measured from beats.
- **Articulation** is stored as `gap_pct_of_ioi`, which, despite its name, is the overlap as a percentage of the performed IOI: 100 × (this note's release − the next onset on the same track) / IOI. A positive value is an overlap (over-legato), zero a join, and a negative value a gap.
- **Onset and offset asynchrony** are measured per chord, as the spread of its notes' onsets or releases, as a percentage of the performance's median crotchet.
- Tables and captions report IOI first, then articulation, onset asynchrony, and offset asynchrony, in the colours set in `tools/playing_technique_colours.R`.
- `E` is Emmanuel and `Q` is Queens'.
- Participants are identified by their numbers, 01–30. `tools/performer_demographics.R` reads the questionnaire (supplied with the ORgAN dataset) and adds gender, which is not on the questionnaire.

`docs/PREDICTORS.md` defines every column of the table, with its sign and missing-value rules, and `AGENTS.md` sets out these conventions for anyone, including an AI coding assistant, working in this folder.

## Outputs

Outputs are written under `output/analyses/`, in `models/`, `summaries/`, `figures/`, `outliers/`, and `audit/`, and are not part of the repository. Every figure uses Times New Roman.
