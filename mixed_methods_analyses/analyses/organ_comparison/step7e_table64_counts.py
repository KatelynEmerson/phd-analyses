"""Count Table 6.4's named-place expectations from the shipped step 7e results.

The list beside this script names each main-interview expectation and the
results row that carries its verdict. It has no transcript excerpts. Post-play
expectations are not in this count. The results already apply the chapter's
minimums (the copies under check_no_min are not read).

A verdict counts as hold when it starts with 'holds', as do not when it starts
with 'does not', and as neither otherwise.

Run from the mixed_methods_analyses root:

  python3 analyses/organ_comparison/step7e_table64_counts.py
"""
import pandas as pd

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
_PSEUDO_ID_COLS = [
    "performer", "player", "performers", "dropped_performer",
    "leave_one_out_most_influential", "largest_departure", "largest_mismatch",
    "strongest_negative", "strongest_positive", "source_name",
]
_pseudo_orig_read_csv = pd.read_csv


def _pseudo_read_csv(*args, **kwargs):
    frame = _pseudo_orig_read_csv(*args, **kwargs)
    if isinstance(frame, pd.DataFrame):
        for col in _PSEUDO_ID_COLS:
            if col in frame.columns and pd.api.types.is_numeric_dtype(frame[col]):
                frame[col] = frame[col].map(
                    lambda v: None if pd.isna(v) else "%02d" % int(round(v))
                )
    return frame


pd.read_csv = _pseudo_read_csv
# -----------------------------------------------------------------------------

LIST = "analyses/organ_comparison/step7e_table64_expectation_ids.csv"
SUMMARIES = "output/organ_comparison/summaries/"
OUT = SUMMARIES + "step7e_table64_counts.csv"

ids = pd.read_csv(LIST, dtype=str, keep_default_na=False)
tables = {}


def outcome(result):
    text = str(result or "").strip().lower()
    if text.startswith("holds"):
        return "hold"
    if text.startswith("does not"):
        return "do_not"
    return "neither"


counts = {"hold": 0, "do_not": 0, "neither": 0}
for rec in ids.itertuples(index=False):
    if rec.results_file not in tables:
        tables[rec.results_file] = pd.read_csv(
            SUMMARIES + rec.results_file, dtype=str, keep_default_na=False
        )
    table = tables[rec.results_file]
    row = table.iloc[int(rec.row) - 1]
    counts[outcome(row.result)] += 1

order = ["hold", "do_not", "neither"]
pd.DataFrame({"outcome": order, "n": [counts[name] for name in order]}).to_csv(
    OUT, index=False
)
print(counts["hold"], counts["do_not"], counts["neither"], "of", len(ids))
