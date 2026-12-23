#!/usr/bin/env python3
"""
Recover the release of a note whose linked press is a key blip.

A linked press shorter than 30 ms keeps the note's onset (the first key
contact). If an unused press of the same pitch on the same track starts within
50 ms, lasts at least 80 ms, and no score note uses it, the note takes its
release from that press. A shorter press is a blip and is never the target.
notes.csv is not edited. The interpretation builder applies
input/df_blip_release_merges.csv, and the release-flag script treats the merged
press as used so the note is not short_press. This script writes the SHA-256
of the notes.csv it read to input/df_blip_release_merges.csv.notes_sha256.
Later steps compare that hash with the current notes.csv.

When more than one press qualifies, the longest is used. The merge is skipped
when that press is still down at the expected onset of the next same-pitch
note on the same key (the held-over rule, 50 ms). A linked press under 30 ms
on that later note is a blip, not a strike. A skipped note stays short_press.

Usage (repo root):
  python3 tools/build_blip_release_merges.py
"""
from __future__ import annotations
import argparse, csv, math, os, statistics, sys
from collections import Counter, defaultdict
from pathlib import Path

from notes_sha import write_notes_sha

REPO = Path(__file__).resolve().parents[1]
PIECES = {"542a", "542b", "MendelssohnI", "MendelssohnIV"}
BAR_OFFSET = {"542a": 0.0, "542b": 1.5, "MendelssohnI": 0.0, "MendelssohnIV": 0.0}
SHORT_PRESS_SEC = 0.03
MIN_LINK_SEC = 0.08       # linking rule: a real press is at least 80 ms
WINDOW_SEC = 0.05
HELD_TOL_SEC = 0.05
FIELDS = [
    "performance", "piece", "organ", "partid", "onset_beat", "pitch_score",
    "blip_ppartid", "merged_ppartid", "blip_onset_sec", "merged_release_sec",
    "new_duration_sec",
]


def fnum(x):
    try:
        v = float(x)
        return v if math.isfinite(v) else None
    except (TypeError, ValueError):
        return None


def same_track(a, b):
    return a is not None and b is not None and abs(a - b) < 0.1


def expected_onset(onset_beat, ev_time, ks, sec_per_beat):
    """Score onset in seconds: links at that beat, else neighbours."""
    key = round(onset_beat, 6)
    if key in ev_time:
        return ev_time[key]
    lo = hi = None
    for b in ks:
        if b < key - 1e-9:
            lo = b
        elif b > key + 1e-9:
            hi = b
            break
    if lo is not None and hi is not None and hi > lo:
        frac = (key - lo) / (hi - lo)
        return ev_time[lo] + frac * (ev_time[hi] - ev_time[lo])
    if lo is not None and sec_per_beat:
        return ev_time[lo] + (key - lo) * sec_per_beat
    if hi is not None and sec_per_beat:
        return ev_time[hi] - (hi - key) * sec_per_beat
    return None


def on_same_key(current, later, q_division):
    if current["organ"] == "E":
        return True
    ct = current["_trk"]
    if ct is None:
        return False
    if later["_trk"] is not None and same_track(ct, later["_trk"]):
        return True
    return same_track(ct, q_division.get(later["partid"]))


def later_note_struck(current, later):
    """A real strike on this key. A blip under 30 ms is not one."""
    if later["_on_s"] is None or later["_dur_s"] is None or later["_dur_s"] < SHORT_PRESS_SEC:
        return False
    if current["organ"] == "E":
        return True
    return same_track(current["_trk"], later["_trk"])


def held_over_next(current, release, by_pitch, ev_time, ks, sec_per_beat, q_division):
    """True when this release is still down at the next same-pitch note."""
    later = [j for j in by_pitch.get(current["_p"], [])
             if j is not current and j["_on_b"] > current["_on_b"] + 1e-9
             and on_same_key(current, j, q_division)]
    if not later:
        return False
    first_on = min(j["_on_b"] for j in later)
    cohort = [j for j in later if abs(j["_on_b"] - first_on) < 1e-9]
    if any(later_note_struck(current, j) for j in cohort):
        return False
    t_exp = expected_onset(first_on, ev_time, ks, sec_per_beat)
    return t_exp is not None and release >= t_exp - HELD_TOL_SEC


def whole_beat_times(rows, bar_offset):
    buckets = defaultdict(list)
    for r in rows:
        if r["_on_s"] is None:
            continue
        pos = r["_on_b"] + bar_offset
        if abs(pos - round(pos)) < 1e-6:
            buckets[int(round(pos))].append(r["_on_s"])
    return {b: statistics.median(v) for b, v in buckets.items()}


def local_sec_per_beat(onset_b, dur_b, whole):
    """Seconds per beat across the written span, from whole-beat onsets."""
    start = onset_b
    end = onset_b + dur_b
    lo = math.floor(start + 1e-9)
    hi = math.ceil(end - 1e-9)
    if hi <= lo:
        hi = lo + 1
    if lo in whole and hi in whole and whole[hi] > whole[lo]:
        return (whole[hi] - whole[lo]) / (hi - lo)
    steps = []
    for b, t in whole.items():
        if b + 1 in whole and not (b + 1 <= lo or b >= hi):
            dt = whole[b + 1] - t
            if dt > 0:
                steps.append(dt)
    if steps:
        return statistics.median(steps)
    steps = [whole[b + 1] - t for b, t in whole.items()
             if b + 1 in whole and whole[b + 1] > t]
    return statistics.median(steps) if steps else None


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--notes", default=str(REPO / "input" / "notes.csv"))
    ap.add_argument("--alignment-root", default=os.environ.get(
        "ORGAN_ALIGNMENT_ROOT", str(REPO.parent / "organ_alignment")))
    ap.add_argument("--out", default=str(REPO / "input" / "df_blip_release_merges.csv"))
    a = ap.parse_args()

    perfs = defaultdict(list)
    with open(a.notes, newline="") as f:
        for r in csv.DictReader(f):
            if r["piece"] not in PIECES:
                continue
            r["_on_b"] = float(r["onset_beat"])
            r["_dur_b"] = float(r["duration_beat"])
            r["_on_s"] = fnum(r["onset_sec"])
            r["_dur_s"] = fnum(r["duration_sec"])
            r["_trk"] = fnum(r["track"])
            r["_p"] = int(round(float(r["pitch_score"])))
            r["_pp"] = int(round(float(r["pitch_performance"]))) if fnum(r["pitch_performance"]) is not None else None
            perfs[r["performance"]].append(r)

    q_tracks = defaultdict(list)
    for rows in perfs.values():
        if rows and rows[0]["organ"] == "Q":
            for r in rows:
                if r["_trk"] is not None:
                    q_tracks[r["partid"]].append(r["_trk"])
    q_division = {p: Counter(ts).most_common(1)[0][0] for p, ts in q_tracks.items()}

    merges = []
    multi = []
    held_skips = []
    missing_align = []
    lacking = [p for p in perfs if not (Path(a.alignment_root) / "output" / p / "ppart.csv").exists()]
    if lacking:
        sys.exit(f"No ppart.csv for {len(lacking)} performances under {a.alignment_root}/output, "
                 "so nothing was written. Unpack organ_alignment/alignment_files.tar.gz (see the main "
                 "README), or set ORGAN_ALIGNMENT_ROOT, then rerun.")
    for perf, rows in perfs.items():
        used = {r["ppartid"] for r in rows}
        matched = [r for r in rows if r["_on_s"] is not None]
        ev = defaultdict(list)
        for r in matched:
            ev[round(r["_on_b"], 6)].append(r["_on_s"])
        ev_time = {k: statistics.median(v) for k, v in ev.items()}
        ks = sorted(ev_time)
        spb = [(ev_time[b] - ev_time[a_]) / (b - a_)
               for a_, b in zip(ks, ks[1:]) if 0 < b - a_ <= 1.0001]
        sec_per_beat = statistics.median(spb) if spb else None
        by_pitch = defaultdict(list)
        for r in rows:
            by_pitch[r["_p"]].append(r)
        pp_path = Path(a.alignment_root) / "output" / perf / "ppart.csv"
        presses = []
        if not pp_path.exists():
            missing_align.append(perf)
            continue
        with open(pp_path, newline="") as f:
            for q in csv.DictReader(f):
                dur = float(q["duration_sec"])
                if dur < MIN_LINK_SEC or q["id"] in used:
                    continue
                presses.append({
                    "onset": float(q["onset_sec"]),
                    "dur": dur,
                    "pitch": int(float(q["pitch"])),
                    "track": float(q["track"]),
                    "id": q["id"],
                })
        shorts = [r for r in rows
                  if r["_on_s"] is not None and r["_dur_s"] is not None
                  and r["_dur_s"] < SHORT_PRESS_SEC and r["_trk"] is not None]
        shorts.sort(key=lambda r: (r["_on_s"], r["partid"]))
        claimed = set()
        for k in shorts:
            pitch = k["_pp"] if k["_pp"] is not None else k["_p"]
            cands = [p for p in presses
                     if p["id"] not in claimed and p["pitch"] == pitch
                     and same_track(p["track"], k["_trk"])
                     and 0 < p["onset"] - k["_on_s"] <= WINDOW_SEC]
            if not cands:
                continue
            cands.sort(key=lambda p: (-p["dur"], p["onset"], p["id"]))
            if len(cands) > 1:
                multi.append((k, cands))
            pick = cands[0]
            release = pick["onset"] + pick["dur"]
            if held_over_next(k, release, by_pitch, ev_time, ks, sec_per_beat, q_division):
                held_skips.append((k, pick))
                continue
            claimed.add(pick["id"])
            merges.append({
                "performance": perf,
                "piece": k["piece"],
                "organ": k["organ"],
                "partid": k["partid"],
                "onset_beat": k["onset_beat"],
                "pitch_score": k["pitch_score"],
                "blip_ppartid": k["ppartid"],
                "merged_ppartid": pick["id"],
                "blip_onset_sec": f"{k['_on_s']:.10f}",
                "merged_release_sec": f"{release:.10f}",
                "new_duration_sec": f"{release - k['_on_s']:.10f}",
                "_dur_b": k["_dur_b"],
                "_bar": k["_on_b"] + BAR_OFFSET[k["piece"]],
                "_take": k["take"],
            })

    merges.sort(key=lambda r: (r["performance"], float(r["onset_beat"]), r["partid"]))
    with open(a.out, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=FIELDS, extrasaction="ignore", lineterminator="\n")
        w.writeheader()
        w.writerows(merges)
    write_notes_sha(a.out, a.notes)

    # Ratio of the recovered duration to the written length at the local tempo.
    by_perf_rows = perfs
    whole = {}
    for perf, rows in by_perf_rows.items():
        if not rows:
            continue
        whole[perf] = whole_beat_times(rows, BAR_OFFSET[rows[0]["piece"]])
    ratios = []
    for m in merges:
        spb = local_sec_per_beat(m["_bar"], m["_dur_b"], whole.get(m["performance"], {}))
        written = None if spb is None else m["_dur_b"] * spb
        ratio = None if not written else float(m["new_duration_sec"]) / written
        ratios.append((m, ratio, spb))

    def show(subset, label):
        vals = sorted(r for _, r, _ in subset if r is not None)
        print(f"{label}: {len(subset)} merges, {len(vals)} with a local tempo")
        if not vals:
            return
        def q(p):
            i = min(len(vals) - 1, max(0, int(round(p * (len(vals) - 1)))))
            return vals[i]
        print(f"  ratio min {vals[0]:.3f}  p10 {q(0.10):.3f}  p25 {q(0.25):.3f}  "
              f"median {q(0.50):.3f}  p75 {q(0.75):.3f}  p90 {q(0.90):.3f}  max {vals[-1]:.3f}")
        bins = [("<0.2", 0), ("0.2-0.5", 0), ("0.5-0.8", 0), ("0.8-1.2", 0),
                ("1.2-2", 0), ("2-3", 0), (">3", 0)]
        for v in vals:
            if v < 0.2: bins[0] = (bins[0][0], bins[0][1] + 1)
            elif v < 0.5: bins[1] = (bins[1][0], bins[1][1] + 1)
            elif v < 0.8: bins[2] = (bins[2][0], bins[2][1] + 1)
            elif v <= 1.2: bins[3] = (bins[3][0], bins[3][1] + 1)
            elif v <= 2: bins[4] = (bins[4][0], bins[4][1] + 1)
            elif v <= 3: bins[5] = (bins[5][0], bins[5][1] + 1)
            else: bins[6] = (bins[6][0], bins[6][1] + 1)
        print("  " + "  ".join(f"{name} {n}" for name, n in bins))

    c = Counter((m["piece"], m["organ"], m["_take"] == "take1") for m in merges)
    print(f"wrote {a.out}: {len(merges)} merges")
    for key in sorted(c):
        print(f"  {key[0]} {key[1]} take1={key[2]}: {c[key]}")
    take1 = [(m, r, s) for m, r, s in ratios if m["_take"] == "take1"]
    show(take1, "take 1 duration / written length at local tempo")
    odd = [(m, r, s) for m, r, s in take1 if r is not None and (r > 3 or r < 0.2)]
    print(f"take 1 outside 0.2-3: {len(odd)}")
    for m, r, s in odd:
        print(f"  {m['performance']} {m['partid']} onset {m['onset_beat']} pitch {m['pitch_score']} "
              f"written {m['_dur_b']} beats  new {float(m['new_duration_sec']):.3f}s  "
              f"local {s:.3f}s/beat  ratio {r:.2f}  merge {m['merged_ppartid']}")
    print(f"more than one qualifying press: {len(multi)} (longest used)")
    for k, cands in multi:
        if k["take"] != "take1":
            continue
        ids = ", ".join(f"{p['id']} +{(p['onset']-k['_on_s'])*1000:.0f}ms/{p['dur']*1000:.0f}ms" for p in cands)
        print(f"  {k['performance']} {k['partid']} onset {k['onset_beat']} pitch {k['pitch_score']}: {ids}")
    print(f"not merged because the longest press is still down at the next same-pitch note: {len(held_skips)}")
    for k, pick in held_skips:
        if k["take"] == "take1":
            print(f"  {k['performance']} {k['partid']} onset {k['onset_beat']} pitch {k['pitch_score']} "
                  f"press {pick['id']} {pick['dur']*1000:.0f} ms")
    if missing_align:
        print(f"WARNING: no ppart.csv for {len(missing_align)} performances", file=sys.stderr)


if __name__ == "__main__":
    main()
