"""Step 8 re-run with the 11 players who said they played the same at both organs (2 Dec 2026).

The earlier list had six (KE, 16 Nov). The 'Same at both' sheet of
interviews/Analysis/3_Statement_tests/statement_tests_postplay_2026-11-20.xlsx tests 11 (Table 7, row 4),
so this re-runs the step 8 comparison with those 11. It reproduces step8_level_grammar.R's measures
(checked: with the old six it gives the same medians as step8_same_at_both.csv) and adds a permutation
test on per-player summaries. Run from the mixed_methods_analyses root: python3 analyses/organ_comparison/step8_same_at_both_consistency.py
"""
import numpy as np, pandas as pd
S = "output/organ_comparison/summaries/"
SAME_AT_BOTH = ["03", "04", "06", "07", "12", "15", "17", "18", "19", "20", "30"]
MV = {"Fantasia": "542a", "Fugue": "542b", "Mendelssohn I": "MI", "Mendelssohn IV": "MIV"}
lv = pd.read_csv(S + "step4b_changes_wide.csv", dtype={"performer": str}).replace({"movement": MV})
lv = lv[["performer", "movement", "tempo_pct", "art_median"]]
ss = pd.read_csv(S + "step5_self_similarity_players.csv", dtype={"performer": str})
ss = ss[ss.version == "MAIN"].replace({"movement": MV})
w = ss.pivot_table(index=["performer", "movement"], columns="family", values=["self_r", "self_minus_same"])
w.columns = [f"{a}_{b}" for a, b in w.columns]
d = lv.merge(w.reset_index(), on=["performer", "movement"])
d["abs_tempo"], d["abs_art"] = d.tempo_pct.abs(), d.art_median.abs()
d["rank_ioi"] = d.groupby("movement").self_r_IOI.rank(ascending=False, method="min")
d["rank_art"] = d.groupby("movement").self_r_Articulation.rank(ascending=False, method="min")
d["same_at_both"] = d.performer.isin(SAME_AT_BOTH)
agg = dict(players=("performer", "nunique"), median_abs_tempo=("abs_tempo", "median"), median_abs_art=("abs_art", "median"),
           median_self_minus_same_ioi=("self_minus_same_IOI", "median"), median_self_minus_same_art=("self_minus_same_Articulation", "median"),
           median_rank_ioi=("rank_ioi", "median"), median_rank_art=("rank_art", "median"))
by_same = pd.concat([d.groupby("same_at_both").agg(**agg).assign(movement="all four"),
                     d.groupby(["same_at_both", "movement"]).agg(**agg).reset_index("movement")]).reset_index()
by_same.to_csv(S + "step8_same_at_both_11.csv", index=False)
pp = d.groupby("performer").agg(mean_rank_ioi=("rank_ioi", "mean"), mean_rank_art=("rank_art", "mean"),
                                sms_ioi=("self_minus_same_IOI", "median"), sms_art=("self_minus_same_Articulation", "median"))
pp["mean_rank_both"] = (pp.mean_rank_ioi + pp.mean_rank_art) / 2
pp["position"] = pp.mean_rank_both.rank(method="min").astype(int)
pp["same_at_both"] = pp.index.isin(SAME_AT_BOTH)
rng = np.random.default_rng(20261202); g = pp.same_at_both.values; rows = []
for c in ["position", "sms_ioi", "sms_art"]:
    x = pp[c].values; obs = np.median(x[g]) - np.median(x[~g])
    null = np.array([(lambda p: np.median(x[p]) - np.median(x[~p]))(rng.permutation(g)) for _ in range(20000)])
    rows.append(dict(measure=c, median_11=np.median(x[g]), median_others=np.median(x[~g]), diff=obs,
                     p_perm=(np.sum(np.abs(null) >= abs(obs) - 1e-12) + 1) / (len(null) + 1)))
pd.DataFrame(rows).to_csv(S + "step8_same_at_both_11_test.csv", index=False)
print(by_same[by_same.movement == "all four"].round(3).to_string(index=False))
print("\npositions of the 11 (1 = most consistent of 30):", sorted(pp[g].position.tolist()))
print("in the more consistent half:", int((pp[g].position <= 15).sum()), "of 11; others", int((pp[~g].position <= 15).sum()), "of 19")
print(pd.DataFrame(rows).round(3).to_string(index=False))
