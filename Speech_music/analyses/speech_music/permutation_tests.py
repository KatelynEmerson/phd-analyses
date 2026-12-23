"""Permutation tests of the primary speech-performance associations (Methods 2.6; Results 3.3.2;
appendix Table C16), added 8 Nov 2026. Speech values are reassigned at random to players
(B = 100,000 times by default), keeping each player's performance values together. For the 12
movement x composed-duration combinations the statistic is the median Pearson r across combinations.
Two-sided p = (1 + #|T*| >= |T|) / (B + 1). Holm across the six primary tests; the two note-CV tests
are secondary and uncorrected. Also prints, for the 12 poetry combinations, how many have p < .05
uncorrected, with Benjamini-Hochberg, and with Bonferroni.

Run from the project root after note_value_npvi.R and speech_performance_reliability.R:
    python3 analyses/speech_music/permutation_tests.py [output_dir] [B] [seed] [out_csv]
Defaults: output, 100000, 20261108, output/speech_music/summaries/permutation_tests.csv.
"""
import sys, numpy as np, pandas as pd
# ---- Pseudonymised IDs (added 1 Dec 2026; see AGENTS.md) --------------------
# Participant IDs are two-digit text ("01"-"30"); keep them as text after reading.
import pandas as _pd_pseudo
_PSEUDO_ID_COLS = ['performer', 'player', 'performers', 'dropped_performer', 'leave_one_out_most_influential', 'largest_departure', 'largest_mismatch', 'strongest_negative', 'strongest_positive', 'source_name']
_pseudo_orig_read_csv = _pd_pseudo.read_csv
def _pseudo_read_csv(*args, **kwargs):
    d = _pseudo_orig_read_csv(*args, **kwargs)
    if isinstance(d, _pd_pseudo.DataFrame):
        for c in _PSEUDO_ID_COLS:
            if c in d.columns and _pd_pseudo.api.types.is_numeric_dtype(d[c]):
                d[c] = d[c].map(lambda v: None if _pd_pseudo.isna(v) else "%02d" % int(round(v)))
    return d
_pd_pseudo.read_csv = _pseudo_read_csv
# -----------------------------------------------------------------------------

O = sys.argv[1] if len(sys.argv) > 1 else "output"; B = int(sys.argv[2]) if len(sys.argv) > 2 else 100000; SEED = int(sys.argv[3]) if len(sys.argv) > 3 else 20261108
MV = {"542a": "Fantasia", "542b": "Fugue", "MI": "MI", "MIV": "MIV"}; MVS = list(MV.values())
sp = pd.read_csv(f"{O}/speech_music/summaries/speech_sample_measure_table.csv")
wide = lambda col: sp.pivot(index="performer", columns="sample", values=col)
npv, rate, scv = wide("nPVI"), wide("speaking_rate"), wide("cv_syllable_duration_pct")
nv = pd.read_csv(f"{O}/npvi/summaries/note_value_npvi_by_performance.csv"); nv = nv[np.isfinite(nv.nPVI) & (nv.n_pairs > 0)].copy()
nv["movement"] = nv.movement.map(MV)
med = nv.groupby(["movement", "note_value"]).n_pairs.median()
cells = [c for c in med.index if med[c] >= 12]; assert len(cells) == 12
nnp = nv.groupby(["performer", "movement", "note_value"]).nPVI.mean().unstack(["movement", "note_value"])[cells]
nc = pd.read_csv(f"{O}/speech_music/summaries/note_ioi_cv_by_performance.csv")
ncv = nc.groupby(["performer", "movement", "note_value"]).cv_pct.mean().unstack(["movement", "note_value"])
ncv = ncv[[c for c in cells]]
pm = pd.read_csv(f"{O}/speech_music/summaries/performance_movement_measure_table.csv")
pa = pm.groupby(["performer", "movement"])[["mean_tempo", "cv_ibi_pct"]].mean()
tempo = pa.mean_tempo.unstack()[MVS]; reltempo = ((tempo - tempo.mean()) / tempo.std()).mean(axis=1, skipna=False)
beatcv = pa.cv_ibi_pct.unstack()[MVS].mean(axis=1, skipna=False)
players = sorted(set(sp.performer)); assert len(players) == 30

def r_vec(x, Y):
    """Pearson r of speech vector x (players) with each column of Y, using players present in each column."""
    out = []
    for j in range(Y.shape[1]):
        m = ~np.isnan(Y[:, j]) & ~np.isnan(x)
        out.append(np.corrcoef(x[m], Y[m, j])[0, 1])
    return np.array(out)
tests = [  # (label, speech series, performance frame or series, statistic)
    ("Poetry nPVI × note nPVI (median of 12)", npv.Poetry, nnp, "median"),
    ("Prose nPVI × note nPVI (median of 12)", npv.Prose, nnp, "median"),
    ("Prose syllable CV × beat CV", scv.Prose, beatcv, "r"),
    ("Prose speaking rate × relative tempo", rate.Prose, reltempo, "r"),
    ("Poetry speaking rate × relative tempo", rate.Poetry, reltempo, "r"),
    ("Poetry syllable CV × beat CV", scv.Poetry, beatcv, "r"),
    ("Secondary: Prose syllable CV × note CV (median of 12)", scv.Prose, ncv, "median"),
    ("Secondary: Poetry syllable CV × note CV (median of 12)", scv.Poetry, ncv, "median"),
]
rng = np.random.default_rng(SEED)
perms = [rng.permutation(30) for _ in range(B)]   # the same reassignments for every test
rows = []
for lab, s, perf, stat in tests:
    x = s.reindex(players).to_numpy(float)
    Y = (perf if isinstance(perf, pd.DataFrame) else perf.to_frame()).reindex(players).to_numpy(float)
    f = (lambda v: np.median(r_vec(v, Y))) if stat == "median" else (lambda v: r_vec(v, Y)[0])
    T = f(x); null = np.array([f(x[p]) for p in perms])
    p = (1 + np.sum(np.abs(null) >= abs(T) - 1e-12)) / (B + 1)
    n = int((~np.isnan(Y).all(axis=1) & ~np.isnan(x)).sum())
    rows.append(dict(test=lab, r=T, p=p, n=n))
df = pd.DataFrame(rows)
prim = df.index[:6]; order = df.loc[prim].p.sort_values().index
adj, run = {}, 0.0
for i, k in enumerate(order):
    run = max(run, min(1.0, (6 - i) * df.at[k, "p"])); adj[k] = run
df["p_holm"] = df.index.map(adj)
# secondary uncorrected; also report BH/Bonferroni counts over the 12 poetry combinations
x = npv.Poetry.reindex(players).to_numpy(float); Y = nnp.reindex(players).to_numpy(float)
obs = r_vec(x, Y); nulls = np.array([r_vec(x[p], Y) for p in perms])
pc = (1 + (np.abs(nulls) >= np.abs(obs) - 1e-12).sum(axis=0)) / (B + 1)
srt = np.sort(pc); bh_k = max([i + 1 for i in range(12) if srt[i] <= 0.05 * (i + 1) / 12] or [0])
print(df.round(4).to_string())
print(f"poetry combinations: p<.05 uncorrected {int((pc < .05).sum())} of 12; BH {bh_k}; Bonferroni {int((pc < .05/12).sum())}")
df.to_csv(sys.argv[4] if len(sys.argv) > 4 else f"{O}/speech_music/summaries/permutation_tests.csv", index=False)
