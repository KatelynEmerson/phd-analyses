"""Passage-level test of statements that the player did the same at both organs.

For each named place, the absolute Emmanuel-to-Queens' difference for the
player who made the statement is set against the other players' differences.
It holds when the player's difference is below the others' median. A second
table compares the named places with that player's own other places.

The inputs are the step 7e tables already written under
output/organ_comparison/summaries/. Run from the mixed_methods_analyses root:

  python3 analyses/organ_comparison/step7e_same_at_both_passages.py
"""
import numpy as np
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

S = "output/organ_comparison/summaries/"


def read_step(name):
    return pd.read_csv(S + name, dtype={"performer": str})


N = read_step("step7e_setN_resolutions.csv")
M = read_step("step7e_setM_own_baselines.csv")
B = read_step("step7e_MI_beats.csv")
BS = read_step("step7e_MI_barline_silences.csv")
J = read_step("step7e_MI_joins_by_voice.csv")
H = read_step("step7e_MI_joins_hands.csv")
F = read_step("step7e_fugue_entries.csv")
MS = read_step("step7e_MI_silences.csv")

CLAIM = {"26-01": "26", "17-05": "17", "17-M03": "17", "06-05": "06"}
vals = {}


def put(key, series):
    vals[key] = series


N = N.copy()
N["hold"] = N.resolution_hold_sec / (0.5 * N.local_beat_sec)
for bar in [9, 15, 16, 24, 25, 44]:
    put(
        ("26-01", "resolution hold (x written)", str(bar)),
        N[N.bar == bar].set_index(["performer", "organ"]).hold,
    )

B1 = B[np.isclose(B.span_beats, 1)]
beats_117 = (
    B1[B1.bar.between(117, 119)].groupby(["performer", "organ"]).beat_length_sec.mean()
)
beats_120 = B1[B1.bar == 120].groupby(["performer", "organ"]).beat_length_sec.mean()
put(("17-05", "slowing into 121 (beat 120 / 117-119)", "120"), beats_120 / beats_117)
put(
    ("17-05", "fermata hold (beats)", "121"),
    M.set_index(["performer", "organ"]).hold_121_beats,
)


def voice_minus_others(group, voice):
    named = group.lift_sec[group.score_voice == voice]
    other = group.lift_sec[group.score_voice != voice]
    if len(named) == 0 or len(other) == 0:
        return np.nan
    return named.iloc[0] - other.median()


for voice, (b1, t1), (b2, t2) in [
    ("Tenor", (72, 1), (72, 2)),
    ("Tenor", (73, 3), (73, 4)),
    ("Alto", (74, 1), (74, 2)),
]:
    joins = J[
        (J.bar == b1)
        & np.isclose(J.beat_in_bar, t1)
        & (J.to_bar == b2)
        & np.isclose(J.to_beat_in_bar, t2)
    ]

    def _voice(group, voice=voice):
        return voice_minus_others(group, voice)

    put(
        (
            "17-M03",
            f"{voice} {b1}/{t1}-{b2}/{t2}: lift minus chord others (s)",
            str(b1),
        ),
        joins.groupby(["performer", "organ"]).apply(_voice),
    )


def between_minus_within(group):
    on_beat = np.isclose(group.to_beat_in_bar, np.round(group.to_beat_in_bar))
    beat = np.round(group.to_beat_in_bar)
    between = group.lift_sec[on_beat & beat.isin([1, 3])]
    within = group.lift_sec[on_beat & beat.isin([2, 4])]
    if len(between) < 3 or len(within) < 3:
        return np.nan
    return between.median() - within.median()


hands = H[
    (H.bar >= 71) & ((H.to_bar < 75) | ((H.to_bar == 75) & np.isclose(H.to_beat_in_bar, 1)))
]
put(
    ("17-M03", "chord pairs: between minus within (s)", "71-75"),
    hands.groupby(["performer", "organ"])[["to_beat_in_bar", "lift_sec"]].apply(
        between_minus_within
    ),
)
put(
    ("17-05", "silence before 121/1 (s)", "121"),
    MS[MS.point == "121/1"].set_index(["performer", "organ"]).silence_before,
)

entries = F[F.entry_id.isin([9, 10, 16])]
for column in ["time_into", "time_on", "voice_lift_before"]:
    put(
        ("06-05", column, "44, 51, 101"),
        entries.groupby(["performer", "organ"])[column].median(),
    )

rows = []
for key, series in vals.items():
    wide = series.dropna().unstack("organ")
    if not {"E", "Q"} <= set(wide.columns):
        continue
    wide = wide.dropna(subset=["E", "Q"])
    diff = (wide.Q - wide.E).abs()
    player = CLAIM[key[0]]
    if player not in diff.index:
        continue
    others = diff.drop(player)
    player_diff = diff[player]
    rows.append(
        dict(
            statement=key[0],
            measure=key[1],
            place=key[2],
            E=wide.loc[player, "E"],
            Q=wide.loc[player, "Q"],
            player_diff=player_diff,
            others_median_diff=others.median(),
            rank_smallest=int((diff < player_diff).sum()) + 1,
            n_both=len(diff),
            holds=bool(player_diff < others.median()),
        )
    )
main = pd.DataFrame(rows)


def under_min(key):
    wide = vals[key].dropna().unstack("organ").dropna(subset=["E", "Q"])
    diff = (wide.Q - wide.E).abs()
    if "(s)" in key[1]:
        threshold = 0.020
    else:
        threshold = 0.02 * wide[["E", "Q"]].abs().mean(axis=1)
    return round(float((diff < threshold).mean()), 2)


main["share_all_under_min"] = [
    under_min((row.statement, row.measure, row.place)) for row in main.itertuples()
]

own_rows = []
player_06 = F[F.performer == "06"]
wide_06 = player_06.pivot_table(
    index="entry_id", columns="organ", values=["time_into", "time_on"]
)
for column in ["time_into", "time_on"]:
    diff = (wide_06[(column, "Q")] - wide_06[(column, "E")]).abs().dropna()
    named = diff[diff.index.isin([9, 10, 16])]
    other = diff[~diff.index.isin([9, 10, 16])]
    own_rows.append(
        dict(
            statement="06-05",
            measure=column,
            named_median_diff=named.median(),
            own_other_median_diff=other.median(),
            n_named=len(named),
            n_other=len(other),
            pctile_of_named=round(float((other < named.median()).mean()), 2),
            holds=bool(named.median() < other.median()),
        )
    )

for voice, (b1, t1), (b2, t2) in [
    ("Tenor", (72, 1), (72, 2)),
    ("Tenor", (73, 3), (73, 4)),
    ("Alto", (74, 1), (74, 2)),
]:
    one = J[
        (J.performer == "17")
        & (J.bar == b1)
        & np.isclose(J.beat_in_bar, t1)
        & (J.to_bar == b2)
        & np.isclose(J.to_beat_in_bar, t2)
    ]
    wide = one.pivot_table(
        index=["score_voice", "pitch_score"], columns="organ", values="lift_sec"
    )
    if {"E", "Q"} <= set(wide.columns):
        wide = wide.dropna(subset=["E", "Q"])
        diff = (wide.Q - wide.E).abs()
        named = diff[diff.index.get_level_values(0) == voice]
        other = diff[diff.index.get_level_values(0) != voice]
    else:
        named = other = pd.Series(dtype=float)
    own_rows.append(
        dict(
            statement="17-M03",
            measure=f"{voice} {b1}/{t1}-{b2}/{t2} lift",
            named_median_diff=named.median() if len(named) else np.nan,
            own_other_median_diff=other.median() if len(other) else np.nan,
            n_named=len(named),
            n_other=len(other),
            pctile_of_named=np.nan,
            holds=bool(named.median() < other.median())
            if len(named) and len(other)
            else None,
        )
    )

own = pd.DataFrame(own_rows)
main.to_csv(S + "step7e_same_at_both_passage_main.csv", index=False)
own.to_csv(S + "step7e_same_at_both_passage_own.csv", index=False)
print("main", len(main), "own", len(own))
print(main[["statement", "place", "holds"]].to_string(index=False))
