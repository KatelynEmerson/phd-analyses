# Speech Analyses

This folder holds the syllable timings of every reading recorded for the thesis, which the speech analyses of Chapter 5 (in `../Speech_music`) read, and four early R scripts that summarise them. Each workbook in `input/` has one sheet per participant, named by their number, with the columns `position`, `syllable`, `tmin`, and `tmax` (the syllable's start and end in seconds); a syllable labelled `-` is a pause.

| Workbook | Reading |
| --- | --- |
| `input/prose.xlsx` | The Rainbow Passage, in English |
| `input/poetry.xlsx` | Emily Dickinson, 'It's all I have to bring today' |
| `input/french.xlsx`, `input/german.xlsx`, `input/italian.xlsx`, `input/korean.xlsx`, `input/swedish.xlsx`, `input/chinese.xlsx` | A passage in the reader's first language (Mandarin for `chinese.xlsx`) |

## Early Scripts

These scripts came before Chapter 5's analyses, and none of the chapter's numbers comes from them. Each reads the workbooks from `input/`, computes syllable durations (`tmax − tmin`), and writes tables and figures to `output/`.

| Script | What it does |
| --- | --- |
| `Speech_analyses.R` | Syllable durations, speaking rate, and durations by first language |
| `Speech_summary_stats.R` | Summary statistics of speaking rate |
| `Speech_detailed_stats.R` | More detailed summaries of duration and rate |
| `Speech_nPVI.R` | The nPVI of each reading |

## Corrections to the Workbooks

**Pauses (24 October 2026).** Eleven pause rows had no length (`tmax` equal to `tmin`) although the reader paused there, because the pause time sat unlabelled between the `-` row and the next syllable. Each now ends where the next syllable starts, so that the pause is measured; exactly 11 cells (`tmax`) changed:

| Workbook | Sheet (row `position`) | Pause now |
|---|---|---|
| prose | 18 (87) | 18.215–19.177 s |
| prose | 20 (87) | 19.558–20.290 s |
| prose | 13 (149) | 34.618–35.133 s |
| prose | 15 (149) | 28.752–29.165 s |
| prose | 19 (149) | 32.911–33.189 s |
| poetry | 02 (55) | 12.643–13.465 s |
| poetry | 19 (66) | 19.110–19.589 s |
| poetry | 24 (66) | 19.757–20.076 s |
| poetry | 14 (41) | 12.524–12.686 s |
| french | 27 (70) | 19.953–20.398 s |
| german | 24 (42) | 10.830–11.145 s |

After this correction there is no unlabelled time between pronounced syllables, which the rules of Chapter 5 assume. The Korean pause rows were corrected in the same way earlier.

**Participant 30's German boundaries (25 October 2026).** Two boundaries in `input/german.xlsx` were moved: between `te` and `ver-` (rows 45–46, from 11.200 to 11.228 s) and between `grüß-` and `te` (rows 66–67, from 15.641 to 15.596 s, lengthening that `te` from 22 to 67 ms). The neighbouring onsets and releases were kept contiguous.

`../Speech_music/vendor/SPEECH_PIN` records the SHA-256 of each workbook, and the Chapter 5 scripts stop if a workbook no longer matches, so that a workbook is never changed unnoticed. After an intended change, run `Rscript tools/update_speech_pin.R` in `../Speech_music` (and in `../mixed_methods_analyses`).
