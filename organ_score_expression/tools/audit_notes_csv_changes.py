#!/usr/bin/env python3
"""
Compare input/notes.csv to git HEAD and report manual drift.

Usage:
  python3 tools/audit_notes_csv_changes.py
  python3 tools/audit_notes_csv_changes.py --piece 542b
  python3 tools/audit_notes_csv_changes.py --markdown
  python3 tools/audit_notes_csv_changes.py --restore-partid n2883 --piece 542b
"""

from __future__ import annotations

import argparse
import csv
import subprocess
import sys
from collections import defaultdict
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[1]
NOTES_PATH = REPO_ROOT / "input" / "notes.csv"
BAR_OFFSET = 1.5
BEATS_PER_BAR = 4
TEMPLATE_PERF = "01_Q_542b_take1_alignment"
NOTE_NAMES = ["C", "C#", "D", "Eb", "E", "F", "F#", "G", "Ab", "A", "Bb", "B"]

FIELDS = [
    "onset_beat",
    "duration_beat",
    "onset_quarter",
    "duration_quarter",
    "onset_div",
    "duration_div",
    "pitch_score",
    "track",
]


def midi_name(midi: str) -> str:
    m = int(float(midi))
    return NOTE_NAMES[m % 12] + str(m // 12 - 1)


def bar_beat(onset_beat: str) -> tuple[int, float]:
    ob = float(onset_beat)
    bar = int((ob + BAR_OFFSET) // BEATS_PER_BAR) + 1
    beat = round((ob + BAR_OFFSET) % BEATS_PER_BAR + 1, 2)
    return bar, beat


def load_csv(path: Path, piece: str | None) -> dict[tuple[str, str, str], dict]:
    rows: dict[tuple[str, str, str], dict] = {}
    with path.open(newline="") as f:
        for row in csv.DictReader(f):
            if piece and row.get("piece") != piece:
                continue
            key = (row.get("piece", ""), row["performance"], row["partid"])
            rows[key] = row
    return rows


def load_head(piece: str | None) -> dict[tuple[str, str, str], dict]:
    try:
        text = subprocess.check_output(
            ["git", "show", "HEAD:input/notes.csv"],
            cwd=REPO_ROOT,
            text=True,
        )
    except subprocess.CalledProcessError as exc:
        sys.exit(f"Could not read HEAD:input/notes.csv: {exc}")

    rows: dict[tuple[str, str, str], dict] = {}
    for row in csv.DictReader(text.splitlines()):
        if piece and row.get("piece") != piece:
            continue
        key = (row.get("piece", ""), row["performance"], row["partid"])
        rows[key] = row
    return rows


def aggregate_by_partid(
    old: dict[tuple[str, str, str], dict],
    new: dict[tuple[str, str, str], dict],
) -> dict[tuple[str, str], dict]:
    """Key: (piece, partid)."""
    by_pid: dict[tuple[str, str], dict] = defaultdict(
        lambda: {
            "removed": 0,
            "added": 0,
            "field_changes": defaultdict(set),
            "perf_field_counts": defaultdict(int),
        }
    )

    old_keys = set(old)
    new_keys = set(new)

    for key in old_keys - new_keys:
        piece, _perf, partid = key
        by_pid[(piece, partid)]["removed"] += 1

    for key in new_keys - old_keys:
        piece, _perf, partid = key
        by_pid[(piece, partid)]["added"] += 1

    for key in old_keys & new_keys:
        piece, perf, partid = key
        o, n = old[key], new[key]
        pid_key = (piece, partid)
        for field in FIELDS:
            if o.get(field) != n.get(field):
                by_pid[pid_key]["field_changes"][field].add((o.get(field), n.get(field)))
                by_pid[pid_key]["perf_field_counts"][field] += 1

    return by_pid


def reference_row(
    partid: str,
    piece: str,
    old: dict[tuple[str, str, str], dict],
    new: dict[tuple[str, str, str], dict],
) -> dict | None:
    for src in (new, old):
        for key, row in src.items():
            if key[0] == piece and key[2] == partid:
                if key[1] == TEMPLATE_PERF:
                    return row
        for key, row in src.items():
            if key[0] == piece and key[2] == partid:
                return row
    return None


def format_changes(
    by_pid: dict[tuple[str, str], dict],
    old: dict[tuple[str, str, str], dict],
    new: dict[tuple[str, str, str], dict],
    markdown: bool = False,
) -> str:
    lines: list[str] = []
    items = []
    for (piece, partid), info in by_pid.items():
        if not (
            info["removed"]
            or info["added"]
            or info["field_changes"]
        ):
            continue
        ref = reference_row(partid, piece, old, new)
        if ref:
            bar, beat = bar_beat(ref["onset_beat"])
            pitch = midi_name(ref["pitch_score"])
        else:
            bar, beat, pitch = "?", "?", "?"

        items.append((piece, bar if isinstance(bar, int) else 999, beat, partid, pitch, info))

    items.sort(key=lambda x: (x[0], x[1], x[2], x[3]))

    for piece, bar, beat, partid, pitch, info in items:
        parts = [f"{piece} bar {bar} beat {beat} | {partid} ({pitch})"]
        if info["removed"]:
            parts.append(f"DELETED ({info['removed']} rows)")
        if info["added"]:
            parts.append(f"ADDED ({info['added']} rows)")
        for field in sorted(info["field_changes"]):
            old_val, new_val = sorted(info["field_changes"][field])[0]
            n = info["perf_field_counts"][field]
            parts.append(f"{field}: {old_val} → {new_val} ({n} perfs)")
        line = " | ".join(parts)
        lines.append(line if not markdown else f"| {line.replace(' | ', ' | ')} |")

    return "\n".join(lines)


def restore_partid(partid: str, piece: str) -> int:
    old = load_head(piece)
    baseline = {k: v for k, v in old.items() if k[2] == partid and k[0] == piece}

    with NOTES_PATH.open(newline="") as f:
        reader = csv.DictReader(f)
        fields = reader.fieldnames
        current = list(reader)

    if not fields:
        sys.exit("notes.csv has no header")

    updated = 0
    removed = 0
    out: list[dict] = []
    for row in current:
        if row.get("piece") == piece and row["partid"] == partid:
            key = (piece, row["performance"], partid)
            if key in baseline:
                out.append(baseline[key])
                updated += 1
            else:
                removed += 1
            continue
        out.append(row)

    # Re-insert rows that exist in HEAD but missing in current
    present = {(r["piece"], r["performance"], r["partid"]) for r in out}
    for key, row in baseline.items():
        if key not in present:
            out.append(row)
            updated += 1

    with NOTES_PATH.open("w", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=fields)
        writer.writeheader()
        writer.writerows(out)

    return updated - removed


def main() -> None:
    parser = argparse.ArgumentParser(description="Audit notes.csv drift vs git HEAD")
    parser.add_argument("--piece", help="Filter to one piece code (e.g. 542b)")
    parser.add_argument("--markdown", action="store_true", help="Markdown-friendly lines")
    parser.add_argument("--restore-partid", metavar="PARTID", help="Restore one partid from HEAD")
    args = parser.parse_args()

    if args.restore_partid:
        if not args.piece:
            sys.exit("--restore-partid requires --piece (e.g. 542b)")
        n = restore_partid(args.restore_partid, args.piece)
        print(f"Restored {args.restore_partid} ({args.piece}): {n} rows aligned to HEAD")
        return

    if not NOTES_PATH.is_file():
        sys.exit(f"Missing {NOTES_PATH}")

    old = load_head(args.piece)
    new = load_csv(NOTES_PATH, args.piece)
    by_pid = aggregate_by_partid(old, new)

    changed_pids = sum(
        1
        for info in by_pid.values()
        if info["removed"] or info["added"] or info["field_changes"]
    )
    removed_rows = sum(info["removed"] for info in by_pid.values())
    added_rows = sum(info["added"] for info in by_pid.values())

    piece_label = args.piece or "all pieces"
    print(f"notes.csv drift vs git HEAD ({piece_label})")
    print(f"  partids with changes: {changed_pids}")
    print(f"  rows removed: {removed_rows}")
    print(f"  rows added: {added_rows}")
    print()

    body = format_changes(by_pid, old, new, markdown=args.markdown)
    if body:
        print(body)
    else:
        print("No differences from HEAD for this filter.")


if __name__ == "__main__":
    main()
