"""
audit_2026_tag_trends.py -- same tag/decision-frequency summary as
audit_tag_trends_by_year_quarter.py, but for the current season from the live
ESPN-scraped index (data/fourth_down_index/2026.json) rather than nflfastR PBP
(2026 isn't in nfl_data_py yet -- see AGENTS.md). Lets the Deepthrow "evolution
of going for it" piece plot 2015-2026 on one axis, same engine both ends.

Inputs : data/fourth_down_index/2026.json (build_fourth_down_index.py's cache).
Outputs: stdout table + appends a "season=2026" row to
         docs/eda_outputs/fourth_down_trends/by_season.csv (idempotent: drops
         any prior 2026 row first) and a 2026 block to by_season_quarter.csv.
"""
import json
import os
import numpy as np
import pandas as pd

d = json.load(open("data/fourth_down_index/2026.json", encoding="utf-8"))
games = d["games"].values() if isinstance(d["games"], dict) else d["games"]
cards = [c for g in games for c in g["cards"]]
df = pd.DataFrame(cards)
df["act"] = df.called_action.str.lower()
df = df[df.act.isin(["go", "punt", "fg"])].copy()
df["rec"] = df.recommendation.fillna("NONE").str.lower()
df = df[df.coach_grade.notna()].copy()

OUT_DIR = "docs/eda_outputs/fourth_down_trends"
os.makedirs(OUT_DIR, exist_ok=True)


def pct_table(sub, col, labels):
    vc = sub[col].value_counts(normalize=True) * 100
    return {lab: round(vc.get(lab, 0.0), 1) for lab in labels}


def summarize(sub):
    row = {"n": len(sub)}
    row.update({f"coach_{k}%": v for k, v in pct_table(sub, "act", ["go", "punt", "fg"]).items()})
    row.update({f"rec_{k}%": v for k, v in pct_table(sub, "rec", ["go", "punt", "fg"]).items()})
    row.update({f"tag_{k}%": v for k, v in pct_table(sub, "coach_grade", ["best", "toss_up", "acceptable", "wrong"]).items()})
    row["mean_regret_pts"] = round(sub.coach_regret.mean(), 2)
    row["median_regret_pts"] = round(sub.coach_regret.median(), 2)
    return pd.Series(row)


print("=" * 100)
print(f"2026 SEASON TO DATE (meta: {d['meta']})")
print("=" * 100)
season_row = summarize(df)
print(season_row)

print("\nHeadline check: disagreements (coach != our rec), tag split")
disagree = df[df.act != df.rec]
print("total graded:", len(df), " disagreements:", len(disagree))
print(disagree.coach_grade.value_counts())

print("\nBy quarter, 2026:")
by_q = df[df.qtr.isin([1, 2, 3, 4])].groupby("qtr").apply(summarize, include_groups=False)
print(by_q)

# -- merge into the historical CSVs --
season_path = f"{OUT_DIR}/by_season.csv"
by_season = pd.read_csv(season_path, index_col="season")
by_season = by_season[by_season.index != 2026]
season_row.name = 2026
by_season = pd.concat([by_season, season_row.to_frame().T])
by_season.index.name = "season"
by_season.to_csv(season_path)

sq_path = f"{OUT_DIR}/by_season_quarter.csv"
by_sq = pd.read_csv(sq_path, index_col=["season", "qtr"])
by_sq = by_sq[by_sq.index.get_level_values("season") != 2026]
by_q2 = by_q.copy()
by_q2.index = pd.MultiIndex.from_product([[2026], by_q2.index], names=["season", "qtr"])
by_sq = pd.concat([by_sq, by_q2])
by_sq.to_csv(sq_path)

print(f"\nMerged 2026 into {season_path} and {sq_path}")
