"""Section 6.4 permutation tests for the 11 players who said they played the same at both organs.

Two results, both seed 20261210 unless noted:
- timing and articulation: position from the mean of each family's within-movement
  self-similarity ranks (method min), 20,000 permutations, seed 20261202.
  Reported p .708.
- offset asynchrony, like-for-like chords: mean within-movement rank of self r,
  then a rank across players (method min), 10,000 permutations, seed 20261210.
  Reported p .473.

Run from the mixed_methods_analyses root:
  python3 analyses/organ_comparison/step8b_permutation_ps.py
"""
import numpy as np
import pandas as pd

# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"); keep them as text after reading.
_PSEUDO_ID_COLS = [
    "performer", "player", "performers", "dropped_performer",
    "leave_one_out_most_influential", "largest_departure", "largest_mismatch",
    "strongest_negative", "strongest_positive", "source_name",
]
_pseudo_orig_read_csv = pd.read_csv


def _pseudo_read_csv(*args, **kwargs):
    d = _pseudo_orig_read_csv(*args, **kwargs)
    if isinstance(d, pd.DataFrame):
        for c in _PSEUDO_ID_COLS:
            if c in d.columns and pd.api.types.is_numeric_dtype(d[c]):
                d[c] = d[c].map(lambda v: None if pd.isna(v) else "%02d" % int(round(v)))
    return d


pd.read_csv = _pseudo_read_csv
# -----------------------------------------------------------------------------

S = "output/organ_comparison/summaries/"
SAME_AT_BOTH = ["03", "04", "06", "07", "12", "15", "17", "18", "19", "20", "30"]
MV = {"Fantasia": "542a", "Fugue": "542b", "Mendelssohn I": "MI", "Mendelssohn IV": "MIV"}


def perm_p(values, group, n, seed):
    rng = np.random.default_rng(seed)
    obs = np.median(values[group]) - np.median(values[~group])
    k = 0
    for _ in range(n):
        gg = group[rng.permutation(len(values))]
        if abs(np.median(values[gg]) - np.median(values[~gg])) >= abs(obs) - 1e-12:
            k += 1
    return dict(
        range=(int(values[group].min()), int(values[group].max())),
        med11=float(np.median(values[group])),
        med19=float(np.median(values[~group])),
        p=round((k + 1) / (n + 1), 3),
        p_full=(k + 1) / (n + 1),
        n_perm=n,
        seed=seed,
    )


lv = pd.read_csv(S + "step4b_changes_wide.csv", dtype={"performer": str}).replace({"movement": MV})
lv = lv[["performer", "movement", "tempo_pct", "art_median"]]
ss = pd.read_csv(S + "step5_self_similarity_players.csv", dtype={"performer": str})
ss = ss[ss.version == "MAIN"].replace({"movement": MV})
w = ss.pivot_table(index=["performer", "movement"], columns="family", values=["self_r", "self_minus_same"])
w.columns = [f"{a}_{b}" for a, b in w.columns]
d = lv.merge(w.reset_index(), on=["performer", "movement"])
d["rank_ioi"] = d.groupby("movement").self_r_IOI.rank(ascending=False, method="min")
d["rank_art"] = d.groupby("movement").self_r_Articulation.rank(ascending=False, method="min")
pp = d.groupby("performer").agg(mean_rank_ioi=("rank_ioi", "mean"), mean_rank_art=("rank_art", "mean"))
pp["position"] = ((pp.mean_rank_ioi + pp.mean_rank_art) / 2).rank(method="min")
g_time = np.asarray(pp.index.isin(SAME_AT_BOTH))
time = perm_p(pp.position.to_numpy(), g_time, 20000, 20261202)
time["measure"] = "Timing and articulation"

off = pd.read_csv(S + "step5b_selfsim_offset_like.csv", dtype={"performer": str})
off["rk"] = off.groupby("movement").self_r.rank(ascending=False)
pos = off.groupby("performer").rk.mean().rank(method="min")
g_off = np.asarray(pos.index.isin(SAME_AT_BOTH))
offset = perm_p(pos.to_numpy(), g_off, 10000, 20261210)
offset["measure"] = "Offset asynchrony, like-for-like"

out = pd.DataFrame([time, offset])
out.to_csv(S + "step8b_permutation_ps.csv", index=False)
print(out.to_string(index=False))
