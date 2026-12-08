"""
audit_tag_trends_by_year_quarter.py -- "evolution of going for it", 2015-2025.

Inputs : data/interim/_fd_audit_engine_full.parquet (run_engine_full_history.py).
Outputs: tables on stdout + data/eda_outputs/fourth_down_trends/by_season.csv and by_season_quarter.csv.
Purpose: for every real 4th down 2015-2025, three comparison points:
  1. coach decision frequency -- go / punt / fg %, by season and by season x quarter.
  2. our recommendation frequency -- same split for the engine's own rec (sanity: should be stable
     year to year, since nothing about the WP model or the policy changes across seasons; a 2026
     "coaches are converging on the model" narrative needs this NOT drifting).
  3. our tag on the coach's actual choice (best / toss_up / acceptable / wrong) -- frequency of each,
     plus mean regret (win-prob points the coach's choice trailed our best option). This is the
     "535 decisions we disagree with, 122 wrong / 413 acceptable" framing extended across history.
Excludes kneels/spikes (not real decisions) by construction -- the source parquet only has
run/pass/punt/field_goal plays on 4th down (see run_engine_full_history.py's filter).
"""
import os
import numpy as np
import pandas as pd

pd.set_option("display.width", 220)
pd.set_option("display.max_columns", 40)

d = pd.read_parquet("data/interim/_fd_audit_engine_full.parquet")
d = d[d.err.isna()].copy() if "err" in d else d.copy()

d["act"] = np.select(
    [d.play_type.isin(["run", "pass"]), d.play_type == "punt", d.play_type == "field_goal"],
    ["go", "punt", "fg"], default="other")
d = d[d.act != "other"].copy()
d["rec"] = d.rec.fillna("none")

# the grade/regret of the coach's OWN choice, pulled from the per-option columns the engine already graded
grade_col = d.act.map({"go": "go_grade", "punt": "punt_grade", "fg": "fg_grade"})
regret_col = d.act.map({"go": "go_regret", "punt": "punt_regret", "fg": "fg_regret"})
d["coach_grade"] = [d.iloc[i][c] if pd.notna(c) else None for i, c in enumerate(grade_col)]
d["coach_regret"] = [d.iloc[i][c] if pd.notna(c) else np.nan for i, c in enumerate(regret_col)]
d = d[d.coach_grade.notna()].copy()  # a handful of rows have no modeled option for the coach's actual branch (e.g. a suppressed punt)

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
print("BY SEASON (2015-2025)")
print("=" * 100)
by_season = d.groupby("season").apply(summarize, include_groups=False)
print(by_season)
by_season.to_csv(f"{OUT_DIR}/by_season.csv")

print("\n" + "=" * 100)
print("BY SEASON x QUARTER")
print("=" * 100)
dq = d[d.qtr.isin([1, 2, 3, 4])].copy()
by_sq = dq.groupby(["season", "qtr"]).apply(summarize, include_groups=False)
print(by_sq)
by_sq.to_csv(f"{OUT_DIR}/by_season_quarter.csv")

print("\n" + "=" * 100)
print("BY QUARTER, ALL SEASONS POOLED (2015-2025)")
print("=" * 100)
by_q = dq.groupby("qtr").apply(summarize, include_groups=False)
print(by_q)
by_q.to_csv(f"{OUT_DIR}/by_quarter_pooled.csv")

print("\n" + "=" * 100)
print("HEADLINE: disagreement split (coach act != engine rec), pooled 2015-2025")
print("=" * 100)
disagree = d[d.act != d.rec]
print("total 4th downs graded:", len(d))
print("disagreements (coach != our rec):", len(disagree))
print(disagree.coach_grade.value_counts())
print("\n2026-comparable framing: of the disagreements, 'wrong' vs 'acceptable/toss_up/best' share:")
print(disagree.coach_grade.value_counts(normalize=True).round(3) * 100)

print("\nWritten:", f"{OUT_DIR}/by_season.csv,", f"{OUT_DIR}/by_season_quarter.csv,", f"{OUT_DIR}/by_quarter_pooled.csv")
