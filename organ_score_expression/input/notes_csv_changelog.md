# `notes.csv` manual edit log

This file records **manual edits** to `input/notes.csv`. That file is **gitignored** (too large for GitHub); keep a local copy. Document changes here **before or immediately after** editing `notes.csv` so edits can be reviewed.

**Baseline for diffs:** a local backup of `notes.csv`, not GitHub. Older changelog entries still name git commits from when the file was tracked (e.g. `cf0b5d5`, 2026-07-24). `git checkout HEAD -- input/notes.csv` will not restore it.

**Template performance for bar/beat:** `01_Q_542b_take1_alignment` (bar offset 1.5, beats per bar 4).

## How to check current drift

```bash
python3 tools/audit_notes_csv_changes.py              # summary
python3 tools/audit_notes_csv_changes.py --piece 542b # 542b only
python3 tools/audit_notes_csv_changes.py --markdown   # paste into changelog
```

## How to revert

### Revert the entire file

```bash
git checkout HEAD -- input/notes.csv
```

Warning: discards **all** uncommitted `notes.csv` edits (542b and other pieces).

### Revert one `partid` (all performances of one piece)

From repo root:

```bash
python3 tools/audit_notes_csv_changes.py --restore-partid n2883 --piece 542b
```

Or restore from git manually for piece `542b` and partid `nXXXX`:

```python
import csv, subprocess
PIECE, PARTID = "542b", "n2883"
head = subprocess.check_output(["git", "show", "HEAD:input/notes.csv"], text=True)
baseline = {r["performance"]: r for r in csv.DictReader(head.splitlines())
            if r.get("piece") == PIECE and r["partid"] == PARTID}
rows = []
with open("input/notes.csv") as f:
    fields = csv.DictReader(f).fieldnames
    for r in csv.DictReader(open("input/notes.csv")):
        if r.get("piece") == PIECE and r["partid"] == PARTID:
            rows.append(baseline.get(r["performance"], r))  # drop if absent in HEAD
        else:
            rows.append(r)
# write back (see tools/audit_notes_csv_changes.py --restore-partid)
```

### Re-insert a deleted partid

Use `git show HEAD:input/notes.csv`, filter `partid == "n1580"` and `piece == "542b"`, append those rows to the current file (or use `--restore-partid n1580`).

---

## Edit log

Add a dated section for each batch of edits. Include: **why**, **partid(s)**, **field(s)**, **old → new**, **performances affected**, and **revert status** if later undone.

### 2026-09-03 — BWV 542b voice labeling (`grouping_accents/542b/voices/`)

Context: score-based SATB voice assignments; durations and spurious attacks corrected to match score rhythm and crossing/shared-note logic. Most rows below: **65 performances** (all 542b takes) unless noted.

#### Deletions

| partid | Bar | Beat | Pitch | Rows | Reason |
|--------|-----|------|-------|------|--------|
| `n1580` | 60 | 1.25 | D4 | 65 | Spurious attack; soprano line is G quaver at beat 1 (`n1577`) without separate D at 1.25. |

#### Duration (`duration_beat`; `duration_quarter` / `duration_div` updated in parallel where present)

| partid | Bar | Beat | Pitch | Old → New | Reason |
|--------|-----|------|-------|-----------|--------|
| `n472` | 21 | 2.0 | C4 | 0.5 → 0.25 | Tenor C semiquaver (voice crossing). |
| `n488` | 21 | 4.0 | C4 | 0.25 → 0.5 | Alto C quaver (shared with soprano semiquaver). |
| `n1334` | 51 | 3.0 | C#4 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1336` | 51 | 3.0 | A4 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1361` | 52 | 3.0 | A3 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1363` | 52 | 3.0 | F4 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1388` | 53 | 3.0 | F3 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1390` | 53 | 3.0 | D5 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1416` | 54 | 3.0 | E3 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1418` | 54 | 3.0 | C5 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n1577` | 60 | 1.0 | G4 | 0.25 → 0.5 | Soprano G **quaver** at beat 1. |
| `n1750` | 64 | 1.0 | D3 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n2883` | 101 | 4.0 | Bb4 | 0.5 → 0.25 | Soprano semiquaver (beat 4: Bb–D–G–Bb). |
| `n2945` | 104 | 1.25 | G4 | 0.5 → 0.25 | Semiquaver duration for voice line. |
| `n2959` | 104 | 4.0 | A3 | 0.5 → **2.0** | Tenor A **minim** tied into bar 105 beat 1. |
| `n3180` | 112 | 1.0 | Bb3 | 2.4 → 2.0 | Tenor minim duration normalization (bar 112). |

Musician durations: 0.25 = semiquaver, 0.5 = quaver, 1.0 = crotchet, 2.0 = minim.

#### Track metadata only (no pitch/onset/duration change)

| partid | Bar | Beat | Old → New track | Performances | Notes |
|--------|-----|------|-----------------|--------------|-------|
| `n624` | 26 | 2.0 | 0 → NA | 1 | Alignment metadata. |
| `n634` | 26 | 2.0 | 0 → NA | 1 | Alignment metadata. |
| `n627` | 26 | 2.5 | NA → 0 | 1 | Alignment metadata. |
| `n2485` | 87 | 4.0 | 1 → NA | 2 | Alignment metadata. |
| `n2516` | 88 | 4.0 | 1 → NA | 1 | Alignment metadata. |

#### Attempted then reverted (no net change vs git HEAD)

| partid | Bar | What was tried | Final state |
|--------|-----|----------------|-------------|
| `n2470` | 87 | 3.5 | Deleted as spurious F4; restored — tenor F quaver at 3.5. | Same as HEAD. |
| `n2466`, `n2474`, `n2477` | 87 | Duration toggled 0.5 ↔ 0.25 for tenor quaver line. | Same as HEAD (0.5). |
| `n3118` | 110 | Moved to beat 2.0, dur 1.0, track 1, assigned tenor D crotchet. | **Reverted** — pedal D3 quaver at beat 2.5, track 0. |

#### Other pieces (not 542b)

The working copy also differs from git HEAD for **non-542b** rows (~244 `duration_beat` changes and ~950 deletions). Run `python3 tools/audit_notes_csv_changes.py` without `--piece 542b` for the current list. Document those edits in a new dated section when they are intentional.

### 2026-09-21 — MIV bar 101 G2 (`n1236`)

Context: score G2 at bar 101 beat 3 was stored as a non-notated duration (0.7 beats / 154 div on 14 performances; 0.3 beats at beat 3.7 / 66 div on 51). Parallel inner note on beat 2 is A2 quaver; G3 on beat 3 is a crotchet.

| partid | Bar | Beat | Pitch | Field | Old → New | Rows | Reason |
|--------|-----|------|-------|-------|-----------|------|--------|
| `n1236` | 101 | 3 | G2 | `onset_beat` / `onset_quarter` / `onset_div` | 402.7 / 88594 → **402** / **88440** (51 rows; 14 already at 402) | 65 MIV | Align all performances to beat 3. |
| `n1236` | 101 | 3 | G2 | `duration_beat` / `duration_quarter` / `duration_div` | 0.7/154 or 0.3/66 → **0.5** / **110** | 65 MIV | Quaver, a real note value. |

Performed `onset_sec` / `duration_sec` / `pitch_performance` / `track` unchanged. `pitch_score` still 43 on 14 Q-like rows and 55 on 51 others (pre-existing alignment mix; not changed here).

### 2026-09-21 — MIV remaining 0.7 beat-3 notes → quaver

Same non-notated 0.7 / 154-div encoding as `n1236`, on beat 3 of bars 100–107 and 134–137. Onsets left unchanged. Partner 0.3 notes at beat 3.7 were **not** edited.

| Bar | Beat | Pitches | `partid`s (alignment mix) | Field | Old → New | Rows |
|-----|------|---------|---------------------------|-------|-----------|------|
| 100 | 3 | A4 | `n1223` | `duration_beat` / `duration_quarter` / `duration_div` | 0.7 / 154 → **0.5** / **110** | 66 |
| 101 | 3 | Bb3 | `n1234` | same | 0.7 / 154 → **0.5** / **110** | 52 |
| 102 | 3 | Bb2, D3, G3 | `n1250`–`n1253` | same | 0.7 / 154 → **0.5** / **110** | 196 |
| 103 | 3 | E3, G3, C4 | `n1274`–`n1277` | same | 0.7 / 154 → **0.5** / **110** | 195 |
| 104 | 3 | A3, C4, F4 | `n1298`–`n1301` | same | 0.7 / 154 → **0.5** / **110** | 195 |
| 105 | 3 | D4, F4, Bb4 | `n1322`–`n1325` | same | 0.7 / 154 → **0.5** / **110** | 195 |
| 106 | 3 | F4, A4, D5 | `n1346`–`n1349` | same | 0.7 / 154 → **0.5** / **110** | 195 |
| 107 | 3 | Bb4, D5, G5 | `n1370`–`n1373` | same | 0.7 / 154 → **0.5** / **110** | 195 |
| 134 | 3 | G3 | `n1664`, `n1665` | same | 0.7 / 154 → **0.5** / **110** | 66 |
| 135 | 3 | C3 | `n1672`, `n1673` | same | 0.7 / 154 → **0.5** / **110** | 65 |
| 136 | 3 | C3 | `n1680`, `n1681` | same | 0.7 / 154 → **0.5** / **110** | 65 |
| 137 | 3 | F2 | `n1688`, `n1689` | same | 0.7 / 154 → **0.5** / **110** | 66 |

Total **1551** MIV rows. Performed times unchanged. No remaining MIV `duration_beat` of 0.7.

### 2026-09-21 — MIV 0.3 beat-3.7 notes → beat 3.5 quaver

Partner fragments of the 0.7 beat-3 notes: stored at beat 3.7 with duration 0.3 / 66 div. Written as quavers starting at the offset of the beat-3 quaver (beat 3.5). Onset moved 0.2 beats earlier (`onset_div` = onset × 220).

| Bar | Old beat | New beat | Pitches | Field | Old → New | Rows |
|-----|----------|----------|---------|-------|-----------|------|
| 102 | 3.7 | **3.5** | C3, Eb3, F#3 | onset + duration | 406.7 / 0.3 / 66 → **406.5** / **0.5** / **110** | 196 |
| 103 | 3.7 | **3.5** | F3, Ab3, B3 | same | 410.7 / 0.3 / 66 → **410.5** / **0.5** / **110** | 195 |
| 104 | 3.7 | **3.5** | Bb3, C#4, E4 | same | 414.7 / 0.3 / 66 → **414.5** / **0.5** / **110** | 195 |
| 105 | 3.7 | **3.5** | Eb4, F#4, A4 | same | 418.7 / 0.3 / 66 → **418.5** / **0.5** / **110** | 195 |
| 106 | 3.7 | **3.5** | G4, Bb4, C#5 | same | 422.7 / 0.3 / 66 → **422.5** / **0.5** / **110** | 195 |
| 107 | 3.7 | **3.5** | C5, Eb5, F#5 | same | 426.7 / 0.3 / 66 → **426.5** / **0.5** / **110** | 195 |
| 134 | 3.7 | **3.5** | A3 | same | 534.7 / 0.3 / 66 → **534.5** / **0.5** / **110** | 65 |
| 135 | 3.7 | **3.5** | D3 | same | 538.7 / 0.3 / 66 → **538.5** / **0.5** / **110** | 65 |
| 136 | 3.7 | **3.5** | D3 | same | 542.7 / 0.3 / 66 → **542.5** / **0.5** / **110** | 65 |
| 137 | 3.7 | **3.5** | G2 | same | 546.7 / 0.3 / 66 → **546.5** / **0.5** / **110** | 67 |

Total **1433** MIV rows. Fields: `onset_beat` / `onset_quarter` / `onset_div` and `duration_beat` / `duration_quarter` / `duration_div`. Performed times unchanged. No remaining MIV `duration_beat` of 0.3 or 0.7.

### 2026-09-22 — 542a demisemiquavers (27/28-tick MIDI rounding)

Context: `542a_score.mid` is 220 PPQ, so a demisemiquaver (`220/8 = 27.5` ticks) was stored as **27** (`0.1227`) or **28** (`0.1273`). Only those notes were edited. 64ths (13/14), dotted semiquavers (82/83), and other off-grid lengths were left unchanged.

| Field | Old | New |
|-------|-----|-----|
| `duration_beat` / `duration_quarter` | 0.122727275 or 0.12727273 | **0.125** |
| `duration_div` | 27 or 28 | **27.5** (`0.125 × 220`) |
| `onset_beat` / `onset_quarter` | 27/28-tick positions | nearest **0.125** grid |
| `onset_div` | integer ticks | **onset_beat × 220** (may be `*.5`) |

**24877** rows, **465** score `partid`s, **61** performances (`piece == 542a`). Of those rows, **12967** also had the onset snapped (the rest were already on the 0.125 grid). The same 27/28 encoding on the `BIredo` 542a redo (25 Q, **405** rows) was corrected the same way. Performed `onset_sec` / `duration_sec` unchanged. No remaining `duration_div` of 27 or 28 on 542a or BIredo. 64ths, dotted 16ths, and other off-grid lengths were not edited.

### 2026-09-22 — 25 Q `BIredo` becomes 542a take 2

The existing `25_Q_542a_take2_alignment` rows were a near-duplicate of take 1. Spreadsheet take 2 for 25 Q is the BIredo MIDI (`25_Q_BIredo_alignedmidi`).

- Deleted **1341** `piece == BIredo` rows (`25_Q_BIredo_alignment`).
- Replaced **1358** `25_Q_542a_take2_alignment` rows with the take-1 542a score skeleton (`partid`, onset/duration, `pitch_score`) and BIredo performed times joined by pitch + onset (same track first, then any track within 0.12 beat).
- **1336** take-2 rows have performed times; **22** have `onset_sec` NA. Score notes with no BIredo match: `n384` (G4 at beat 46.5) and `n1008` on the manual track at 151.5 (BIredo has pedal only). Other NAs are take-1 style placeholder copies, or notes BIredo itself left unmatched.

`performance` is `25_Q_542a_take2_alignment`; `piece` `542a`; `take` `take2`. No extra score rows added.

### 2026-09-22 — 542a hemidemisemiquavers (13/14-tick MIDI rounding)

Context: 220 PPQ cannot store a 64th (`220/16 = 13.75` ticks), so those notes were **13** (`0.0591`) or **14** (`0.0636`). Only `duration_div` 13/14 on 542a was edited. Preceding 69-tick / dotted-16th notes were left unchanged.

| Field | Old | New |
|-------|-----|-----|
| `duration_beat` / `duration_quarter` | 0.05909091 or 0.06363636 | **0.0625** |
| `duration_div` | 13 or 14 | **13.75** (`0.0625 × 220`) |
| `onset_beat` / `onset_quarter` | 13/14-tick positions | nearest **0.0625** grid |
| `onset_div` | integer ticks | **onset_beat × 220** |

**856** rows, **18** `partid`s (`n13`–`n15`, `n29`–`n31`, and the bar 15 / 44 64ths), **61** performances. All 856 onsets were snapped. Performed times unchanged. No remaining 542a `duration_div` of 13 or 14.

### 2026-09-22 — 542b / BIIredo semiquaver jitter (bars 62–63, 68) and n3180

542b has no 27/28-tick 32nds. Bars 62–63 and one pair in bar 68 stored 46–63 ticks around a 55-tick semiquaver (220 PPQ). Snapped to `duration_beat` **0.25** / `duration_div` **55**; off-grid onsets to the 0.25 grid. Bar 62 is all 16ths; bar 63 already mixed 16ths and 8ths (8ths left as 0.5). Bar 68 8ths/quarters/16ths left except the G3–Bb3 pair.

| Location | `partid` | Field | Old → New | 542b rows | BIIredo rows |
|----------|----------|-------|-----------|-----------|--------------|
| 62 beat 3 | `n1687`–`n1689` | duration | 56 ticks → **0.25** / **55** | 195 | 3 |
| 62 beat 3.25 | `n1690`–`n1692` | onset + duration | 244.75455 / 63 → **244.75** / **0.25** | 195 | 3 |
| 62 beat 3.5 | `n1693`–`n1695` | onset + duration | 245.04091 / 46 → **245** / **0.25** | 195 | 3 |
| 63 beat 1 | `n1711`–`n1713` | duration | 56 ticks → **0.25** / **55** | 195 | 3 |
| 63 beat 1.25 | `n1714`–`n1716` | onset + duration | 246.75455 / 54 → **246.75** / **0.25** | 195 | 3 |
| 68 beat 2–2.25 | `n1875`, `n1876` | duration; n1876 onset | 59 / 51 ticks, 267.7682 → **0.25**; **267.75** | 130 | 2 |
| 112 beat 1 Bb3 | `n3180` | duration | 542b `duration_beat` already 2, `duration_div` 528; BIIredo 2.4 / 528 → **2.0** / **440** | 65 | 1 |

Total **1130** 542b + **18** BIIredo rows. Performed times unchanged.

### 2026-09-22 — MIII bar 29 beat 1 B3 dotted semibreve

B3 at onset 112 (`pitch_score` 59) was 4.4 / 968 ticks (`n264` on 01 Q and 17 Q; `n265` elsewhere). Written as **6** crotchets / **1320** ticks so offset is 118 (bar 30 beat 3). Did not change other `n264` rows (F5 duration 3). **61** rows. Performed times unchanged.

### 2026-09-22 — MIV bar 40 beat 2 C5 quaver

`n502` C5 at onset 157 was 0.6181818 / 136 ticks. Written as **0.5** / **110**. **65** rows. Performed times unchanged.

### 2026-09-22 — 542b bar 106 F#4 (`n3012`) to beat 4.5 quaver

Score MIDI stored alto F#4 at bar 106 beat 4.25 as a dotted quaver (`onset_beat` 421.75, duration 0.75). Written as a **quaver on beat 4.5** (`422` / `0.5` / `110` ticks); offset still bar 107 beat 1. Tenor D4/C4 at 4.00/4.25 were **not** moved. Performed times unchanged.

| partid | Bar | Old beat | New beat | Pitch | Field | Old → New | Rows |
|--------|-----|----------|----------|-------|-------|-----------|------|
| `n3012` | 106 | 4.25 | **4.5** | F#4 | onset + duration | 421.75 / 0.75 / 92785 / 165 → **422** / **0.5** / **92840** / **110** | 65 |

Same score change applied to `organ_alignment` `542b_score.csv`, `output/542b_score.mid` (note-on tick 92785 → 92840), `output/notes.csv`, and 65 `*542b*_alignment/formatted_alignment.csv` files. Derived 542b overlap / interpretation / note-feature rows for this `partid` updated to the new onset and quaver duration.

**Expectation models (upcoming):** treat 542b bar 106 with care. Confirm the model's MIDI input has F#4 as a quaver at beat 4.5, not a dotted quaver at 4.25, before using predicted values in that bar. Older copies of `542b_score.mid` (before this edit) still have the error.

### 2026-09-23 — MIV bar 87 beat 3.5 quaver Bb4 → B4

Inner quaver `n1069` at onset 346.5 was stored as Bb4 (`pitch_score` 70). Score is **B4** (71). `notes.csv` in this project already has 71 (75 rows). Performed `pitch_performance` unchanged (most takes already 71).

Same score pitch applied in `organ_alignment`: `sync_organ_example/data_csv/MendelssohnIV_score.csv` (written ID 1089), `output/MendelssohnIV_score.mid` (note-on tick 76230, 70 → 71), and **75** `n1069` rows in **65** MIV `formatted_alignment.csv` files (`pitch_score` only). Derived MIV overlap / interpretation / note-feature tables rebuilt after this.

### 2026-09-23 — MIV bars 102–107 and 134–137 even quavers (score MIDI/CSV)

Score CSV/MIDI still had 0.7 + 0.3 beat splits (154/66 ticks) on beat 3–3.7. Snapped to even quavers: beat 3 duration 0.125 bar (`*.5`–`*.625`) and beat 3.5 (`*.625`–`*.75`). **44** score rows; matching **44** MIDI notes. `notes.csv` already had 0.5 / 110 in these bars. Left 132–133 crotchets and 134 long holds unchanged.

### 2026-09-23 — 542a bar 3 C6 dotted semiquaver to Bb5

C6 (`n76`) at bar 3 beat 2.25 was a 32nd (`0.125` / 27.5) ending before Bb5. Offset now equals the 14th 32nd of the bar (beat **2.625**): duration **0.375** / **82.5**. Bb5 (`n77`) onset snapped **9.627273** / 2118 → **9.625** / **2117.5**. Duration of Bb5 unchanged. **61** 542a rows each. Performed times unchanged.

### 2026-09-25 — 542a bar 14 beat 4.5 Bb2 releases at 15/1.5

Pedal Bb2 (`n427` on E, `n428` on Q; some Q rows use `n427`) at onset 55.5 was stored as duration **1.5** (through 15/2). Score release is the onset of **15 / 1.5**. `duration_beat` / `duration_quarter` **1.5 → 1**; `duration_div` **330 → 220**. **61** 542a rows. Performed times unchanged.

### 2026-10-26 — 14 Emmanuel MI bar 1 beat 3 to bar 2 beat 1: misapplied row-number correction removed

**Cause.** `organ_alignment/example-analysis.R` had a hand-correction block keyed on `row_number()` (rows 262187–262193 of the combined table). It set `onset_sec = 1.2`, Queens'-style `ppartid`s (`P00_n0`, `P01_n0`–`P01_n5`), durations 0.86–0.93 s and the pitches of the Mendelssohn I opening chord (41, 53, 77, 56, 72, 60, 80). Row numbers had shifted as performances were added, so it overwrote **`14_E_MendelssohnI_take1_alignment`**, score notes `n18`–`n24` (onset beats 2, 2, 2, 3.5, 4, 4, 4), instead of its target. The most likely target is the uncaptured opening chord of `28_Q_MendelssohnI_take1_alignment`, the only MI take with all seven beat-0 notes missing. The 14 alignment itself was correct: KE's re-saved `new_alignment.csv` (2026-10-26) has identical note matches to the version these rows came from.

**Effect.** Those notes sat ~8 s before the piece began. The bar-2 downbeat mean onset was pulled to ~7.6 s, so its IBI read 5.46 s (8.1× the player's median). The 1→2 span exceeded the 200 BPM map cap and was clipped, and 2→4 is not a one-beat span, so the beats around it also dropped out of the tempo summaries. IOI, articulation and asynchrony features for these notes were also wrong in the parquet.

**Fix.** These 7 rows now take `ppartid`, `onset_sec`, `duration_sec`, `pitch_performance` and `track` from `organ_alignment/output/14_E_MendelssohnI_take1_alignment/formatted_alignment.csv`. Score columns are unchanged. `n22` (pedal A♭2, beat 4) is unmatched in the alignment and is now NA. The same 7 rows were fixed in `organ_alignment/output/notes.csv`, and the row-number block was removed from `example-analysis.R` (old version in `organ_alignment/archive/example-analysis_before_2026-10-26_rowfix.R`). Exactly 7 lines changed in each file. **28's opening chord is untouched** (still NA) pending KE's decision.

| partid | beat | pitch | before (ppartid, onset, dur, perf pitch, track) | after |
|---|---|---|---|---|
| n18 | 2 | 68 | P00_n0, 1.2, 0.93, 41, 0 | n26, 11.0026045, 0.61510414, 68, 0 |
| n19 | 2 | 72 | P01_n0, 1.2, 0.867, 53, 1 | n27, 11.0026045, 0.6380208, 72, 0 |
| n20 | 2 | 77 | P01_n1, 1.2, 0.86, 77, 1 | n28, 11.023958, 0.59375, 77, 0 |
| n21 | 3.5 | 65 | P01_n2, 1.2, 0.864, 56, 1 | n33, 12.007292, 0.25677082, 65, 0 |
| n22 | 4 | 44 | P01_n3, 1.2, 0.86, 72, 1 | undefined, NA, NA, NA, NA |
| n23 | 4 | 56 | P01_n4, 1.2, 0.86, 60, 1 | n34, 12.359896, 0.60833335, 56, 0 |
| n24 | 4 | 61 | P01_n5, 1.2, 0.86, 80, 1 | n35, 12.36875, 0.48072916, 61, 0 |

**Revert:** put the "before" values back into those 7 rows (`performance` = `14_E_MendelssohnI_take1_alignment`, partids above).

**Still to do (KE, in R):** rebuild the parquet (`source("setup/df_interpretation_note_features.R")`); in `mixed_methods_analyses` run `Rscript tools/update_table_pin.R`, then rerun the analyses (performer OLS, pacing, nPVI, speech_performance_reliability). Nothing else in `notes.csv` has `onset_sec == 1.2` with these placeholder values.

### 2026-10-26 — 25 Q `BIIredo` becomes 542b take 2 (mirrors the 2026-09-22 542a fix)

The existing `25_Q_542b_take2_alignment` rows were a re-alignment of the take-1 recording (2,815 of 2,816 performed onset values identical to take 1; the organ_alignment folders have identical `ppart.csv`). 25's real second Queens' Fugue was stored as `25_Q_BIIredo_alignment` (`piece` `BIIredo`, `take` `alignment`), so every 542b analysis ignored it. It is 25's genuine redo: a different performance, first note at 366.8 s, last at 744.7 s in the session MIDI.

- **3,324** `25_Q_542b_take2_alignment` rows were rebuilt on the take-1 score skeleton: same rows, same order, same `partid`s and score columns as `25_Q_542b_take1_alignment`, so every logged 542b score edit is included. That covers the n1580 deletion, the n2470 restore, the n3012 and n3180 fixes, and the jitter snaps; 16 of these had not been applied to the BIIredo rows.
- The performed columns (`ppartid`, `onset_sec`, `duration_sec`, `pitch_performance`, `track`) come from the BIIredo rows, matched by `partid`. Same score file, so this is an exact match, unlike the pitch + onset join used for 542a. 3,286 rows took BIIredo values. `n2470`, missing from the BIIredo rows because it was deleted and restored for 542b only, took its value from `organ_alignment/output/25_Q_542b_take2_alignment/formatted_alignment.csv` (P01_n2123, 651.9203 s). 37 rows are placeholder copies (`undefined`/NA) exactly where take 1 has them. `n1580` (spurious, deleted from 542b) is not carried over.
- Deleted the **3,287** `25_Q_BIIredo_alignment` rows.
- Checks: score columns identical to take 1 row by row; 3,267 performed onsets, all from the redo (8 coincide in value with take 1 at different beats); pitch mismatches unchanged (38). Every other row in the file is unchanged apart from 13's `birth_country` (next entry).
- organ_alignment folders renamed to match: `25_Q_BIredo_alignment` → `25_Q_542a_take2_alignment`, `25_Q_BIIredo_alignment` → `25_Q_542b_take2_alignment`. The old take-1 re-alignments are in `organ_alignment/archive/25_take1_realignments_2026-10-26/`.

**Analyses:** take-1 analyses are unaffected. Anything comparing takes (e.g. fugue_analyses `542b/takes/exploratory_take_reliability.R`, `542b_performance_tempo_by_take.R`, `tempo_map_542b_by_organ_take.R`) previously treated 25's Fugue take 2 as a near-copy of take 1, so it needs rerunning.

### 2026-10-26 — 13 `birth_country` Australia → Germany

13 was born in Wuppertal, Germany, and raised in Australia (she volunteered the upbringing; where participants grew up was not collected for anyone else). All **26,612** 13 rows: `birth_country` `Australia` → `Germany`. Same correction in `performers_spreadsheet.csv` / `.xlsx` (Birth city Sydney → Wuppertal, Birth country → Germany), which gains a **`Birth country note`** column (NA except 13) recording the upbringing. Also fixed in `organ_alignment/example-analysis.R` (`nationality_lookup`).

Full pre-edit copy of `notes.csv` for both 2026-10-26 entries above: `input/backups_2026-10-26/notes_before_25_542b_take2_and_13.csv` (gitignored). Spreadsheet originals are in the same folder.

### 2026-11-16 — Written note lengths checked against the printed score (chapter 3 review)

Why: the score files gave the wrong written length for these notes (KE checked each against the print). Mostly tied notes encoded as their first segment only, plus a few lengths that run on too long. Matched by **piece + onset + score pitch**, not `partid`, because several notes carry different `partid`s across performances (alignment mix). Only `duration_beat`, `duration_quarter` and `duration_div` (= 220 × beats) changed; onsets, pitches, `partid`s, performed columns and row count are unchanged.

| Piece | Bar | Beat | Voice | Pitch | `partid`(s) | Old → New (beats) | Rows |
|---|---|---|---|---|---|---|---|
| 542a | 14 | 4½ | Pedal | Bb2 | `n427`, `n428` | 1 → 0.5 | 61 |
| 542a | 44 | 4½ | Alto | Bb3 | `n1201`, `n1202` | 1 → 0.5 | 62 |
| 542b | 34 | 1 | Soprano | Eb5 | `n842` | 0.25 → 2.25 | 66 |
| 542b | 104 | 4 | Alto | F3 | `n2969` | 2 → 0.5 | 65 |
| MI | 21 | 2 | Alto (Tenor shares the key) | Eb4 | `n313` | 1 → 3.5 | 61 |
| MI | 39 | 3 | Tenor | G3 | `n657` | 1.5 → 5 | 61 |
| MI | 40 | 3 | Alto | G3 | `n668` | 1 → 3 | 61 |
| MI | 55 | 2½ | | C3 | `n806` | 0.5 → 2.5 | 61 |
| MI | 56 | 2 | Tenor | C4 | `n818` | 1 → 2 | 61 |
| MIV | 1 | 1 | | C3 | `n18` | 12 → 8 | 65 |
| MIV | 1 | 2½ | Soprano | C4 | `n2` | 2.5 → 6.5 | 65 |
| MIV | 22 | 3 | | A2 | `n258` | 2 → 10 | 73 |
| MIV | 23 | 1 | | A2 | `n263` | 0.5 → 8 | 65 |
| MIV | 37 | 1 | Pedal | Ab2 | `n478` | 4 → 8 | 65 |
| MIV | 38 | 4½ | | Ab2 | `n492` | 4.5 → 8.5 | 65 |
| MIV | 39 | 1 | Pedal | Db2 | `n491` | 4 → 16 | 65 |
| MIV | 39 | 2½ | Soprano | Ab3 | `n495` | 2.5 → 6.5 | 65 |
| MIV | 43 | 1 | Pedal | Db3 | `n533` | 4 → 12 | 65 |
| MIV | 55 | 1½ | | F3 | `n639` | 7.5 → 3.5 | 66 |
| MIV | 55 | 2 | | A3 | `n641` | 7 → 3 | 66 |

Total **1,284** rows. Rows above one per performance are pre-existing double matches of one score note (same `partid` twice in a performance; e.g. 09 E 542a `n1201`, 21 Q 542b `n842`, eight Q MIV performances for `n258`); every copy was edited.

Checks: line-by-line comparison with the backup (same 579,778 data rows; the only differing lines are these 1,284; only the three duration columns differ; `duration_quarter` = `duration_beat` and `duration_div` = 220 × beats on every edited row).

Backup: `input/backups_2026-11-16/notes_before_duration_fixes.csv`, with the pre-rebuild parquet beside it (`df_interpretation_note_features_before_2026-11-16.parquet`) for the rebuild comparison (`tools/compare_rebuild_2026-11-16.R`).

Not changed (KE's reading: the written length is right; players hold or lift for tempo, fermata, phrase ending or a held same pitch): MI 78/1 Ab4, 120/2, 121 (fermata), 127/3 C4, 128, 129 (final chord); MIV 15/3, 19/3, 35/3, 36/3, 36/3½, 54/4½, 121/1, 121/4, 122/3, 124/3, 138/2¼, 142/1, 144 (final chord). Follow-up the same day (KE's print check): MI 40/3 Soprano C4 (`n669`) is a composed minim, 1 → **2** beats (61 rows; backup before this edit: `input/backups_2026-11-16/notes_before_batch2_MI40.csv`). MI 87/4 Soprano F4 is a composed crotchet, as stored; players who hold it into the Alto F4 at 88/1 are handled by the release-not-observed flags, not by a length change. Cumulative check against `notes_before_duration_fixes.csv`: 1,345 changed rows, three duration columns only.

### 2026-11-17 — Fugue: notes restored from the score MIDI; bar 31 and bar 106 corrected

Why: where two notes of the same pitch overlap or start together in `organ_alignment/output/542b_score.mid` (e.g. Alto holds Bb3 while the Pedal plays Bb3 semiquavers), the alignment's score loader kept only one, so the other never reached `notes.csv`. KE confirmed each against the print.

**Rows added** (one per 542b performance, all takes: 65 each, 455 in all). New `partid`s `n9001`–`n9007`. Each is linked to the performed note players actually pressed: an unmatched note in `organ_alignment/output/<performance>/ppart.csv` of that pitch, at least 0.08 s long, within 0.15 s of the expected time (longest if several), never one already linked to another row. Otherwise `ppartid` is `undefined` with NA performed values.

| `partid` | Bar | Beat | Voice | Pitch | Beats | Linked |
|---|---|---|---|---|---|---|
| `n9001` | 33 | 3 | Alto | Bb3 | 2.25 (minim tied to a semiquaver) | 40 of 65 |
| `n9002` | 34 | 3 | Alto | A3 | 2.25 (minim tied to a semiquaver) | 63 |
| `n9003` | 110 | 2 | Tenor | D3 | 1 (Pedal D3 quaver at 2½ stays) | 54 |
| `n9004` | 66 | 4 | Pedal | F3 | 0.5 (Tenor F3 row stays) | 31 (Queens') |
| `n9005` | 67 | 4 | Pedal | D3 | 0.5 (Tenor D3 row stays) | 32 |
| `n9006` | 69 | 2 | Pedal | G3 | 0.5 (Tenor G3 row stays) | 32 |
| `n9007` | 91 | 3 | Pedal | G3 | 1 (Tenor G3 quaver row stays) | 33 |

For the four Pedal/Tenor pairs at Queens', the existing row had been linked to the pedal press in some performances. There the performed columns (`ppartid`, `onset_sec`, `duration_sec`, `pitch_performance`, `track`) of the existing row and the new row were swapped, so the Pedal row always holds the track-0 press and the Tenor row the manual press (64 rows; no performed note gained or lost). At Emmanuel the coupled pedal is one key, so the Pedal row stays unlinked.

**Rows edited:** bar 31 beat 1¾ Pedal D3: 0.75 → **0.25** beats (65 rows). Bar 106 beat 4: Tenor D4 onset beat 4 → **4¼** (66 rows); Tenor C4 onset 4¼ → **4½** and 0.5 → **0.25** beats (66 rows). Players' timing agrees (about 4.15 and 4.4). Voice claims updated in `grouping_accents/542b/voices/_542b_voice_data.R`.

Checks: removing the 455 new rows gives the original file line for line; the only other differences are the three edits (score columns only) and the 64 swaps (performed columns only); 7 rows added to every 542b performance; no performed note linked twice that was not already; no performed note lost. Backup: `input/backups_2026-11-16/notes_before_batch3_fugue_added_notes.csv`.

### 2026-11-17 (2) — Notes restored in all four movements; shared lengths; Swell/Great; Fugue majority edition

Same cause as the Fugue entry above: same-pitch notes that overlap or start together in the score MIDIs, of which the score loader kept one. Each restored note was confirmed by KE against the print (lengths are her readings where the MIDI pairing was ambiguous). Rows added to every performance of the piece (all takes), linked as before (unmatched press of that pitch, at least 0.08 s, within 0.15 s of the expected time), with a role: at Queens', a Pedal row takes a track-0 press, a manual row a track-1/2 press, a Great row track 1 and a Swell row track 2. Where the existing partner row held the press of the other role, the two rows' performed columns were swapped.

**Added (2,963 rows):**
- Fantasia (`n9101`–`n9112`): 2/3 C5 crotchet (Alto 1); 12/3½ G3 dotted quaver (Tenor); 30/3 G3 1¼ (Tenor, shared upper/lower LH); 34/1 Ab3 semibreve (Tenor); 38/4½ D5 2¾ (Alto 1); 39/1 D3 crotchet (Tenor); Pedal 4/1 G2 (16 beats), 18/1 D3 (9), 33/3 F#3 (½, `n9109`; the manual crotchet F#3 is `n896`, `n895` on some performances, Tenor), 38/4½ F3 (½), 47/3 G3 (½), 47/4½ G3 (½).
- Fugue (`n9008`, `n9009`): Pedal 71/2 C4 quaver; Alto 69/3½ G4 quaver (majority edition).
- MI (`n9201`–`n9211`): Pedal 4/3 C3 (9), 74/1 Bb3 (½), 75/1 Ab3 (½), 28/2 C4 (1), 93/2 C3 (1); 37/3 Ab4 crotchet; 40/1 C4 dotted minim (Great); 65/3 Bb4 crotchet (Tenor); Swell 40/3 Eb3 semibreve, 60/1 F4 (6), 62/1 F4 crotchet.
- MIV (`n9301`, `n9303`–`n9323`): Pedal 19/1 A2 (16), 28/1 Bb2 (2), 28/3 A2 (2), 32/1 Ab2 (2), 47/1 B2 (6½), 62/1 C2 (12), 66/1 E2 (8), 92/1 D3 (8), 94/1 Bb2 (5), 118/4 G3 (1), 119/4 G3 (1), 121/1 C3 (4), 138/1 D2 (8), 140/1 C2 (6), 143/1 C3 (3); manual 48/2½ D3 (2½), 50/3 B2 (2), 54/2 C3 (3), 54/2½ Bb2 (2½), 54/3 G2 (2), 129/1 Bb3 (4), 134/1 A3 (16).

**Edited:** shared one-key notes set to the longer voice's length: Fantasia 36/4 F#4 1 → 1.5; Fugue 51/2½ D4 0.25 → 0.5, 92/2 G5 0.25 → 0.5; MI 66/4 Bb4 0.5 → 1, 107/3 Eb4 0.5 → 1; MIV 70/2 F4 0.5 → 1. Fantasia 47/4½ G3 (manual) 0.5 → 0.75. MI 40/3 Eb3 (Great) 2 → 1. Fugue majority edition: 87/4 Bb5 → 87/3, 2 → 3 beats; 88/4 Ab5 → 88/3, 2 → 3; 69/3 G4 1 → 0.5 (plus the 69/3½ G4 above). The moved Bb5/Ab5 rows were relinked to the beat-3 press (52 of 65 performances); the 28 beat-4 presses of minority players are now unlinked. MI 60/2 and 62/1½ Great F4 rows that held a Swell press gave it to the new Swell row (4 rows).

Checks: removing the added rows gives the original line for line apart from 837 rows at the listed spots (score columns, performed columns, or both for the moved Fugue notes and swapped pairs); no performed note linked twice that was not already; 1,813 presses newly linked; the only presses released are the 28 Fugue minority-edition presses. Backup: `input/backups_2026-11-16/notes_before_batch4_restored_notes.csv`; parquet before this batch: `input/backups_2026-11-16/df_interpretation_note_features_before_2026-11-17.parquet`.

Resolved the same day (next entry): MIV 23/1 A2 and MIV 25/1 D3.

### 2026-11-17 (3) — MIV bar 23 A2 tie; bar 25 D3

- **Deleted** `n263` (MIV 23/1 A2, 8 beats, 65 rows): the continuation of the manual A2 tied from 22/3 (minim tied to a semibreve tied to a semibreve; `n258`, 10 beats), stored as a separate note. The Pedal A2 is `n9301` (19/1, 16 beats, to the Pedal's D2 at 23/1). The 11 presses that had been linked to `n263` (10 take-1 performances plus one take 2: 10 E and Q, 11 E, 15 Q, 18 E and Q, 22 E and Q, 29 E and Q) are players re-striking the tied A2 at 23/1; they are now unlinked. That A2 was the terminator of the Top arpeggio `q_top_22_23` (22/1.5–22/4.5, G5 down to C#4); the group is kept as a run with no terminator.
- **Moved** `n281` (MIV D3, 65 rows): onset 25/1½ → **25/1**, 3.5 → **4** beats (KE: struck on beat 1 and held the bar; the only note on 1½ is F#3). The score MIDI's second D3 at 25/1½ is an error. Players strike once, at about 25/1.

Checks: removing `n263` from the old file aligns it line for line with the new one; the only other difference is `n281`'s six score columns. Backup: `input/backups_2026-11-16/notes_before_batch5_MIV_23_25.csv`.

### 2026-11-17 (4) — Shared-key durations restored to the print

Reverted the lengthened shared-key durations to their print values: 542a 36/4 F#4 to 1 beat; 542b 51/2½ D4 to 0.25 and 92/2 G5 to 0.25; MI 66/4 Bb4 to 0.5 and 107/3 Eb4 to 0.5; MIV 70/2 F4 to 0.5. Lengthening broke the 542b soprano line at 51/2¾ and an MIV run at bar 70. These notes share a key with a longer note, so their releases are not observed: `tools/build_release_unobserved_flags.py` marks them with the new reason `shared_key_longer`. Backup: `input/backups_2026-11-16/notes_before_batch6_shared_revert.csv`.

### 2026-11-17 (5) — 542b bars 87–88 set to the majority edition

542b bars 87-88 set to the majority edition: Soprano 87/3 Bb5 and 88/3 Ab5 dotted minims; Alto semiquavers 87/3-4 G5 Ab5 F5 G5 Eb5 F5 C#5 Eb5 and 88/3-4 F5 G5 Eb5 F5 C#5 Eb5 C5 C#5. The 87/3.5 Ab5 quaver moved to 87/3.25 as a semiquaver; the 87/3 G5 and 88/3 F5 quavers became semiquavers; the 88/3.5 G5 Soprano quaver (original edition only) removed.

All 65 542b performances (59 take 1, 6 take 2). Quarter columns follow the beat columns; div = beats × 220. Performed times were not changed except on the moved Ab5.

| Edit | Rows | Presses |
|------|------|---------|
| 87/3 G5 (onset 344.5, pitch 79): duration 0.5 → 0.25 | 65 | unchanged |
| 87/3.5 Ab5 (onset 345, pitch 80) → onset 344.75, duration 0.25 | 65 | 65 linked (43 kept the same press, 22 newly linked); 0 left empty |
| 88/3 F5 (onset 348.5, pitch 77): duration 0.5 → 0.25 | 65 | unchanged |
| 88/3.5 G5 Soprano quaver (onset 349, pitch 79, duration 0.5) removed | 65 removed | 15 released (50 were already unlinked) |

The moved Ab5 was relinked to an unused ppart press of pitch 80, at least 0.08 s long, within 0.15 s of the onset interpolated from that performance's other linked notes, longest press wins, and not track 0 at Queens'. The Alto G5 semiquaver at 88/3.25 (onset 348.75, duration 0.25) was not touched. Cell-by-cell against the backup, no other row changed. Duplicate ppart ids were unchanged (45 keys). Backup: `input/backups_2026-11-17/notes_before_batch7_542b_87_88.csv`.

### 2026-11-17 (6) — Release still down at the next same-pitch note

`notes.csv` was not edited. `tools/build_release_unobserved_flags.py` adds `held_over_unpressed_same_pitch`: a linked press is still down (within 50 ms) at the expected onset of a later same-pitch note on the same key, whether or not that later note has its own press. Same key: at Emmanuel, any later same pitch; at Queens', the same division (track). An unlinked Queens' note takes the modal track of that `partid` on Queens'. The expected onset is the median of linked notes at that score time, otherwise the time interpolated from the nearest linked onsets. Backup of the previous flags: `input/backups_2026-11-17/df_release_unobserved_flags_before_held_over.csv`.

### 2026-11-17 (7) — Held-over only if the next note was not struck; short presses

`notes.csv` was not edited. Two changes in `tools/build_release_unobserved_flags.py`, correcting (6).

`held_over_unpressed_same_pitch` now applies only when the next same-pitch note on the same key has no linked press of its own, or at Queens' that press is on a different division. If the later note has its own press on the same key, the earlier release was observed and is not flagged. Same key and expected onset are unchanged from (6).

`short_press`: a linked press shorter than 30 ms is not an observed release. The onset stays; only the release is unobserved. Some of these notes have a longer same-pitch press on the same track starting within 50 ms (a possible re-link). No link was changed. See `docs/OPEN_WORK.md`.

Backup of the flags before this change: `input/backups_2026-11-17/df_release_unobserved_flags_before_short_press.csv`.

### 2026-11-17 (8) — Blip onset kept; release taken from a longer unused press

`notes.csv` was not edited. `tools/build_blip_release_merges.py` writes `input/df_blip_release_merges.csv`. For a linked press shorter than 30 ms, if an unused longer press of the same pitch on the same track starts within 50 ms, the note keeps the blip onset and takes that press's release. If several qualify, the earliest is used. The flag script treats the merged press as used, so the note is not `short_press` unless another release reason still applies. Backup of the flags before this change: `input/backups_2026-11-17/df_release_unobserved_flags_before_blip_merge.csv`.

### 2026-11-17 (9) — Longest press of at least 80 ms; no merge into a held key

`notes.csv` was not edited. `tools/build_blip_release_merges.py` now takes the longest unused press of at least 80 ms, not the earliest. A press under 30 ms is never the target. The merge is skipped when that press is still down (within 50 ms) at the expected onset of the next same-pitch note on the same key, the same test as `held_over_unpressed_same_pitch`. A linked press under 30 ms on that later note does not count as a strike. A skipped note stays `short_press`. Backups: `input/backups_2026-11-17/df_blip_release_merges_before_longest_80ms.csv` and `input/backups_2026-11-17/df_release_unobserved_flags_before_longest_80ms.csv`.

---

## Changelog maintenance

When editing `notes.csv`:

1. Run `python3 tools/audit_notes_csv_changes.py --piece 542b` (or without filter) after edits.
2. Add a dated subsection under **Edit log** with reason and table rows.
3. If reverting an edit, note **Revert status** in the log and run the audit script to confirm clean diff.
