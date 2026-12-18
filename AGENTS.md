# Instructions for AI agents (Cursor, Claude, and any other assistant)

This folder holds the **pseudonymised** research data and analysis code for KE's PhD. It is the only folder AI agents should work in. Created 1 December 2026.

## Rules
1. **Work and write only inside this folder.** Never open, read, search, copy, quote, or modify files outside it, including KE's other `~/git` repositories, her backups, or the original interview folder. Those contain participants' real names, subject only to the read-only literature exception below.
   - **Read-only literature exception (agreed with KE, 7 Dec 2026):** agents may open, read, search, and quote scholarly files within `/Users/katelynemerson/Documents/Graduate School/2023-2026 Cambridge PhD/ARTICLES/Instrument/De Souza - Music at Hand/`. Do not edit, create, delete, rename, or move anything there; do not inspect its parent or sibling folders; and do not follow links from it into other local folders. This exception is solely for analysing academic literature and does not permit access to original interviews or other participant materials.
2. **Never write a participant's name** into any file, script, commit message, spreadsheet, note, or reply. Refer to participants only by their two-digit number, `01`–`30`.
3. **Never try to work out who a number refers to**, and never add a column, comment, or mapping that links numbers to names.
4. If a task seems to need files outside this folder, **stop and ask KE**.
5. If you find a name that was missed (a participant, a teacher, a colleague, or the interviewer), **do not repeat it**: tell KE the file and line so it can be replaced.
6. Participant IDs are text, not numbers: always read them as character strings (`"01"`, not `1`), in R (`col_types`/`colClasses`) and in Python (`dtype=str`). Scripts that read CSV/TSV start with a block headed `Pseudonymised IDs (added 1 Dec 2026)` that does this; copy it into any new script.
7. **Checking a quotation from a chapter** (agreed with KE, 1 Dec 2026): you may search the transcripts for the quotation's own words and report the passage ID and whether the wording matches. Report only the passage ID: never write the name from the chapter next to the ID or the participant number, and never record the link in a file. KE confirms the speaker.

## The numbering scheme
| What | Pseudonymised form |
|---|---|
| Participant | `22` (two digits, `01`–`30`, as in the dataset's file prefixes) |
| Transcript file | `interviews/22_interview1.txt`, `22_E_post-play.txt`, `22_Q_post-play.txt` |
| Passage ID (framework matrix) | `22-071` |
| Statement ID | `02-01`, `02-PP05`, `09-V01`, `17-M01` |
| Expectation ID | `02-01.3` |
| The interviewer (KE) | `Interviewer` as a speaker label; `[interviewer]` in text |
| A participant's first name used alone | `[name]` |

`P01`–`P15` are **Points of inquiry** (places in the music), not people. `E` = Emmanuel College Chapel organ; `Q` = Queens' College Chapel organ.

## What this is and is not
- The data are **pseudonymised, not anonymous**: instruments, institutions, careers, and the open dataset's audio and video can still identify people. Treat everything here as confidential research data, and keep the GitHub repositories private.
- The thesis chapters (Google Docs) use participants' real names, with their consent for publication. Do not copy names from the chapters into this folder.

## Google Docs

An empty object in a fetched chapter is a footnote. The export does not include the note. Do not comment that the note has gone, and do not suggest deleting the object.

## Prose (agreed with KE, 16 Dec 2026)

Never use em dashes (`—`). Prefer commas, colons, parentheses, or a new sentence. Do not use `--` as a stand-in.

## Layout
- `interviews/`: transcripts, analysis workbooks, joint display, and clean supplementary files (see `interviews/AGENTS.md`).
- One folder per analysis repository (each its own private GitHub repository), added as they are pseudonymised.
