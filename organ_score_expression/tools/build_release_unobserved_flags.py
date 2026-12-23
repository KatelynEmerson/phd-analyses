#!/usr/bin/env python3
"""
Flag score-aligned notes whose captured release is not the release of that note
("release not observed"; agreed 2026-11-16, chapter 3 review).

Writes input/df_release_unobserved_flags.csv (gitignored, derived): one row per
flagged (performance, partid, ppartid) with a reason. The interpretation builder
reads it and drops these notes' offsets from offset asynchrony and articulation.
Rerun this whenever input/notes.csv changes. The script writes the SHA-256 of
the notes.csv it read to input/df_release_unobserved_flags.csv.notes_sha256,
and it stops unless the blip-merge table's notes hash matches that file.
The builder compares those hashes with the current notes.csv.

Reasons
  held_into_same_pitch   The key was still down when the next note of the same
                         pitch (any voice; Pedal and manual included) was due,
                         and that note was not separately struck: it is
                         unmatched, matched to the same performed note, or
                         matched on the same track with an onset before this
                         note's release. Covers tied repeats, Pedal and manual
                         on one pitch, held common tones, and the Emmanuel
                         coupled second note (never captured).
  held_over_unpressed_same_pitch
                         The linked press is still down at the expected onset
                         of the next same-pitch note on the same key, and that
                         note has no press of its own on that key (2026-11-17).
                         If the later note is struck on the same key, this
                         release was observed and is not flagged. At Queens' a
                         press on a different division does not count as that
                         note's own press. Same key: at Emmanuel, any later
                         same pitch (one captured keyboard); at Queens', the
                         same division (track). An unlinked Queens' note takes
                         the modal track of that partid on Queens'. Expected
                         onset is the median of linked notes at that score
                         time, or the time interpolated from the nearest
                         linked onsets.
  short_press            The linked press is shorter than 30 ms (a key blip) and
                         df_blip_release_merges.csv did not supply a release.
                         A merged note keeps the blip onset and takes the
                         longer press's release, so it is not short_press.
                         The merged press counts as used.
  shares_key_with_longer A same-pitch note starts at the same score onset and is
                         written to end later, and it is unmatched or matched to
                         the same performed note, so the release belongs to it.
  queens_swell_68_71     As held_into_same_pitch, at Queens' on the Swell
                         (track 2) for pitches 68-71 (Ab4-B4), which the capture
                         treats as one key (do not re-attack; sound together).
  shared_key_longer      One row stands for two voices on one key whose written
                         lengths differ (listed below); the row carries the
                         shorter voice's length, so the captured release is the
                         longer voice's (2026-11-17, KE's print check).
  restruck_before_end    The same pitch was struck again (an unmatched performed
                         note on the same track) before this note's written end:
                         trills and other ornaments, where only the first stroke
                         is matched (e.g. 542b bar 32 beat 3 F5).

Usage (repo root):
  python3 tools/build_release_unobserved_flags.py
  python3 tools/build_release_unobserved_flags.py --alignment-root ../organ_alignment
"""
from __future__ import annotations
import argparse, csv, math, os, statistics, sys
from collections import defaultdict, Counter
from pathlib import Path

from notes_sha import file_sha256, read_notes_sha, write_notes_sha

REPO = Path(__file__).resolve().parents[1]
PIECES = {"542a", "542b", "MendelssohnI", "MendelssohnIV"}
SWELL_CLUSTER = {68, 69, 70, 71}
HELD_TOL_SEC = 0.05     # key still down within 50 ms of the next same-pitch note
RESTRIKE_MARGIN_SEC = 0.02
# Shared one-key notes (piece, onset_beat, MIDI pitch): two voices, one key,
# different written lengths; the row keeps the shorter length.
SHARED_KEY_LONGER = {
    ("542a", 143.0, 66),          # bar 36 beat 4 F#4: crotchet + dotted crotchet
    ("542b", 200.0, 62),          # bar 51 beat 2½ D4: soprano semiquaver + alto quaver
    ("542b", 363.5, 79),          # bar 92 beat 2 G5: soprano semiquaver + alto quaver
    ("MendelssohnI", 263.0, 70),  # bar 66 beat 4 Bb4: tenor quaver + alto crotchet
    ("MendelssohnI", 426.0, 63),  # bar 107 beat 3 Eb4: tenor quaver + crotchet above
    ("MendelssohnIV", 277.0, 65), # bar 70 beat 2 F4: inner quaver + soprano crotchet
}
# Emmanuel logs many zero- or near-zero-length key-contact blips; a restrike must
# sound for at least this long (trill strokes are ~50-150 ms).
RESTRIKE_MIN_DUR_SEC = 0.03
SHORT_PRESS_SEC = 0.03          # shorter than 30 ms is not an observed release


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


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--notes", default=str(REPO / "input" / "notes.csv"))
    ap.add_argument("--alignment-root", default=os.environ.get(
        "ORGAN_ALIGNMENT_ROOT", str(REPO.parent / "organ_alignment")))
    ap.add_argument("--out", default=str(REPO / "input" / "df_release_unobserved_flags.csv"))
    ap.add_argument("--merges", default=str(REPO / "input" / "df_blip_release_merges.csv"))
    a = ap.parse_args()

    if not os.path.exists(a.merges):
        sys.exit(f"{a.merges} is missing. Run python3 tools/build_blip_release_merges.py first.")
    recorded = read_notes_sha(a.merges)
    if recorded is None:
        sys.exit(
            f"{a.merges} has no notes hash. Rerun python3 tools/build_blip_release_merges.py."
        )
    if recorded != file_sha256(a.notes):
        sys.exit(
            f"{a.merges} was not built from {a.notes}. "
            "Rerun python3 tools/build_blip_release_merges.py."
        )
    merge_dur = {}
    merged_ids = defaultdict(set)
    with open(a.merges, newline="") as f:
        for r in csv.DictReader(f):
            merge_dur[(r["performance"], r["partid"], r["blip_ppartid"])] = float(r["new_duration_sec"])
            merged_ids[r["performance"]].add(r["merged_ppartid"])

    perfs = defaultdict(list)
    with open(a.notes, newline="") as f:
        for r in csv.DictReader(f):
            if r["piece"] not in PIECES:
                continue
            r["_on_b"] = float(r["onset_beat"]); r["_dur_b"] = float(r["duration_beat"])
            r["_off_b"] = r["_on_b"] + r["_dur_b"]
            r["_p"] = int(round(float(r["pitch_score"])))
            r["_on_s"] = fnum(r["onset_sec"]); r["_dur_s"] = fnum(r["duration_sec"])
            r["_off_s"] = None if r["_on_s"] is None or r["_dur_s"] is None else r["_on_s"] + r["_dur_s"]
            r["_trk"] = fnum(r["track"])
            r["_pp"] = int(round(float(r["pitch_performance"]))) if fnum(r["pitch_performance"]) is not None else None
            perfs[r["performance"]].append(r)

    # Queens' division of a score note, for rows whose own track is empty.
    q_tracks = defaultdict(list)
    for rows in perfs.values():
        if rows and rows[0]["organ"] == "Q":
            for r in rows:
                if r["_trk"] is not None:
                    q_tracks[r["partid"]].append(r["_trk"])
    q_division = {p: Counter(ts).most_common(1)[0][0] for p, ts in q_tracks.items()}

    def on_same_key(current, later):
        """Later score note is the same captured key as current."""
        if current["organ"] == "E":
            return True
        ct = current["_trk"]
        if ct is None:
            return False
        if later["_trk"] is not None and same_track(ct, later["_trk"]):
            return True
        return same_track(ct, q_division.get(later["partid"]))

    def own_press_on_same_key(current, later):
        """Later note was struck on this key, so the earlier release is real."""
        if later["_on_s"] is None:
            return False
        if current["organ"] == "E":
            return True
        return same_track(current["_trk"], later["_trk"])

    out = []
    missing_align = []
    lacking = [p for p in perfs if not (Path(a.alignment_root) / "output" / p / "ppart.csv").exists()]
    if lacking:
        sys.exit(f"No ppart.csv for {len(lacking)} performances under {a.alignment_root}/output, "
                 "so nothing was written. Unpack organ_alignment/alignment_files.tar.gz (see the main "
                 "README), or set ORGAN_ALIGNMENT_ROOT, then rerun.")
    for perf, rows in perfs.items():
        matched = [r for r in rows if r["_on_s"] is not None and r["_off_s"] is not None]
        ev = defaultdict(list)
        for r in matched:
            ev[round(r["_on_b"], 6)].append(r["_on_s"])
        ev_time = {k: statistics.median(v) for k, v in ev.items()}
        # performance seconds per beat (median over consecutive whole-beat event pairs)
        ks = sorted(ev_time)
        spb = [(ev_time[b] - ev_time[a_]) / (b - a_) for a_, b in zip(ks, ks[1:]) if 0 < b - a_ <= 1.0001]
        sec_per_beat = statistics.median(spb) if spb else None

        by_key = defaultdict(list)       # pitch -> rows sorted by onset
        for r in rows:
            by_key[r["_p"]].append(r)
        for v in by_key.values():
            v.sort(key=lambda r: r["_on_b"])

        # A merged release replaces the blip. The longer press is used, so it
        # is not an unmatched restrike, and the note's release is the merged one.
        for k in rows:
            new_dur = merge_dur.get((perf, k["partid"], k["ppartid"]))
            if new_dur is None or k["_on_s"] is None:
                continue
            k["_dur_s"] = new_dur
            k["_off_s"] = k["_on_s"] + new_dur
        # inserted performed notes (in ppart.csv, not matched to any score row)
        inserted = defaultdict(list)     # (pitch, track) -> onset secs
        pp_path = Path(a.alignment_root) / "output" / perf / "ppart.csv"
        if pp_path.exists():
            used = {r["ppartid"] for r in rows} | merged_ids.get(perf, set())
            with open(pp_path, newline="") as f:
                for q in csv.DictReader(f):
                    if q["id"] not in used and float(q["duration_sec"]) >= RESTRIKE_MIN_DUR_SEC:
                        inserted[(int(float(q["pitch"])), float(q["track"]))].append(float(q["onset_sec"]))
        else:
            missing_align.append(perf)

        is_q = rows[0]["organ"] == "Q"
        for k in matched:
            reasons = []
            cluster = is_q and k["_trk"] == 2 and k["_p"] in SWELL_CLUSTER
            pitches = SWELL_CLUSTER if cluster else {k["_p"]}
            # next same-key note(s) after this onset
            later = [j for p in pitches for j in by_key.get(p, []) if j["_on_b"] > k["_on_b"] + 1e-9]
            if later:
                first_on = min(j["_on_b"] for j in later)
                for j in (j for j in later if abs(j["_on_b"] - first_on) < 1e-9):
                    j_matched = j["_on_s"] is not None
                    t_j = j["_on_s"] if j_matched else ev_time.get(round(j["_on_b"], 6))
                    if t_j is None or k["_off_s"] < t_j - HELD_TOL_SEC:
                        continue
                    same_note = j_matched and j["ppartid"] == k["ppartid"]
                    same_track_overlap = j_matched and j["_trk"] == k["_trk"] and j["_on_s"] < k["_off_s"] - 0.01
                    if (not j_matched) or same_note or same_track_overlap:
                        reasons.append("queens_swell_68_71" if cluster and j["_p"] != k["_p"] or cluster and same_track_overlap else "held_into_same_pitch")
                        break
            # Press still down at the next same-pitch note on the same key,
            # and that note was not struck on this key.
            later_same = [j for j in by_key.get(k["_p"], [])
                          if j["_on_b"] > k["_on_b"] + 1e-9 and on_same_key(k, j)]
            if later_same:
                first_on = min(j["_on_b"] for j in later_same)
                cohort = [j for j in later_same if abs(j["_on_b"] - first_on) < 1e-9]
                struck = any(own_press_on_same_key(k, j) for j in cohort)
                t_exp = expected_onset(first_on, ev_time, ks, sec_per_beat)
                if (not struck) and t_exp is not None and k["_off_s"] >= t_exp - HELD_TOL_SEC:
                    reasons.append("held_over_unpressed_same_pitch")
            if k["_dur_s"] is not None and k["_dur_s"] < SHORT_PRESS_SEC:
                reasons.append("short_press")
            # same onset, same pitch, written to end later
            for i in by_key.get(k["_p"], []):
                if i is k or abs(i["_on_b"] - k["_on_b"]) > 1e-9 or i["_off_b"] <= k["_off_b"] + 1e-9:
                    continue
                if i["_on_s"] is None or i["ppartid"] == k["ppartid"]:
                    reasons.append("shares_key_with_longer"); break
            if (k["piece"], round(k["_on_b"], 4), k["_p"]) in SHARED_KEY_LONGER:
                reasons.append("shared_key_longer")
            # re-struck before the written end
            if k["_pp"] is not None and k["_trk"] is not None:
                t_end = ev_time.get(round(k["_off_b"], 6))
                if t_end is None and sec_per_beat:
                    t_end = k["_on_s"] + k["_dur_b"] * sec_per_beat
                if t_end is not None:
                    hits = [t for t in inserted.get((k["_pp"], k["_trk"]), [])
                            if k["_on_s"] + RESTRIKE_MARGIN_SEC < t < t_end - RESTRIKE_MARGIN_SEC]
                    if hits:
                        reasons.append("restruck_before_end")
            if reasons:
                out.append({"performance": perf, "piece": k["piece"], "organ": k["organ"],
                            "partid": k["partid"], "ppartid": k["ppartid"],
                            "onset_beat": k["onset_beat"], "pitch_score": k["pitch_score"],
                            "track": k["track"], "release_unobserved_reason": ";".join(dict.fromkeys(reasons))})

    with open(a.out, "w", newline="") as f:
        w = csv.DictWriter(
            f,
            fieldnames=list(out[0].keys()) if out else
            ["performance", "piece", "organ", "partid", "ppartid", "onset_beat",
             "pitch_score", "track", "release_unobserved_reason"],
            lineterminator="\n",
        )
        w.writeheader(); w.writerows(out)
    write_notes_sha(a.out, a.notes)
    n_matched = sum(1 for rows in perfs.values() for r in rows if r["_on_s"] is not None)
    print(f"wrote {a.out}: {len(out)} flagged of {n_matched} matched notes")
    c = Counter((r["piece"], r["organ"], r["release_unobserved_reason"]) for r in out)
    for k_, v in sorted(c.items()):
        print("  ", *k_, v)
    if missing_align:
        print(f"WARNING: no organ_alignment ppart.csv for {len(missing_align)} performances "
              f"(restrike check skipped there): {', '.join(sorted(missing_align)[:10])}...", file=sys.stderr)


if __name__ == "__main__":
    main()
