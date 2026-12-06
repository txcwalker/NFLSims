"""
audit_engine_vs_history.py -- 4th-down audit: engine outputs vs real outcomes and real coaches.

Inputs : data/interim/_fd_audit_engine.parquet (run_engine_on_history.py).
Outputs: tables on stdout (-> docs/audit/fourth_down_audit/engine_vs_history_output.txt).
Purpose: (1) BRANCH BIAS -- for plays where the coach actually went / punted / kicked, compare the
         engine's predicted WP for that branch with nflfastR's realized post-play WP (wp + wpa),
         an independent reference. A branch that sits systematically above/below is biased.
         (2) DISAGREEMENT -- engine recommendation vs what coaches did, by situation bucket.
"""
import numpy as np, pandas as pd
pd.set_option("display.width", 220); pd.set_option("display.max_columns", 40)
d = pd.read_parquet("data/interim/_fd_audit_engine.parquet")
print("rows:", len(d), " engine errors:", d["err"].notna().sum() if "err" in d else 0)
d = d[d.go_ev.notna()].copy()
d["post_wp"] = d.wp + d.wpa            # realized posteam WP after the play (nflfastR)
d["act"] = np.select([d.play_type.isin(["run", "pass"]), d.play_type == "punt", d.play_type == "field_goal"], ["go", "punt", "fg"], default="other")
d["rec"] = d.rec.str.lower()
d["dist_b"] = pd.cut(d.ydstogo, [0, 1, 2, 3, 5, 9, 99], labels=["1", "2", "3", "4-5", "6-9", "10+"])
d["zone"] = pd.cut(d.yardline_100, [0, 10, 20, 35, 50, 65, 100], labels=["opp 1-10", "opp 11-20", "opp 21-35", "opp 36-50", "own 35-49", "own 1-34"])
sd, t = d.score_differential, d.game_seconds_remaining
d["state"] = np.select([(t < 600) & (sd < 0), (t < 600) & (sd > 0), t >= 600], ["late trailing", "late leading", "early/mid"], "late tied")

print("\n" + "=" * 100, "\n1. BRANCH BIAS: engine predicted WP vs realized nflfastR post-play WP (where that action was actually taken)\n", "=" * 100)
print("   (engine - realized): positive = engine is too optimistic about that branch\n")
def bias(sub, col, name):
    x = sub.dropna(subset=[col, "post_wp"])
    return pd.Series({"n": len(x), f"engine_{name}": x[col].mean(), "realized": x.post_wp.mean(), "bias(pts)": (x[col] - x.post_wp).mean() * 100})
tab = pd.DataFrame({"GO": bias(d[d.act == "go"], "go_ev", "go"), "PUNT": bias(d[(d.act == "punt") & d.punt_wp.notna()], "punt_wp", "punt"),
                    "FG": bias(d[(d.act == "fg") & d.fg_ev.notna()], "fg_ev", "fg")}).T
print(tab.round(3))
g = d[d.act == "go"].copy(); g["conv"] = g.fourth_down_converted.fillna(0)
print("\nGO split by outcome: engine success/failure WP vs realized post-play WP")
print(pd.DataFrame({"engine_succ_wp": g[g.conv == 1].go_succ_wp.mean(), "realized_if_conv": g[g.conv == 1].post_wp.mean(), "engine_fail_wp": g[g.conv == 0].go_fail_wp.mean(),
                    "realized_if_fail": g[g.conv == 0].post_wp.mean(), "n_conv": (g.conv == 1).sum(), "n_fail": (g.conv == 0).sum()}, index=["all"]).round(3))
print("\nGO bias by distance and by field zone (engine_go_ev - realized, pts):")
for key in ["dist_b", "zone", "state"]:
    x = g.dropna(subset=["post_wp"]).groupby(key, observed=True).apply(lambda s: pd.Series({"n": len(s), "engine": s.go_ev.mean(), "realized": s.post_wp.mean(), "bias": (s.go_ev - s.post_wp).mean() * 100}), include_groups=False)
    print(x.round(3), "\n")
f = d[(d.act == "fg") & d.fg_ev.notna()]
print("FG make/miss split: engine make_wp vs realized if made; miss_wp vs realized if missed")
fm = f.field_goal_result == "made"
print(pd.DataFrame({"engine_make_wp": f[fm].fg_make_wp.mean(), "realized_made": f[fm].post_wp.mean(), "engine_miss_wp": f[~fm].fg_miss_wp.mean(), "realized_missed": f[~fm].post_wp.mean(), "n_made": fm.sum(), "n_miss": (~fm).sum()}, index=["all"]).round(3))
print("\nFG bias by state:")
print(f.groupby("state").apply(lambda s: pd.Series({"n": len(s), "engine": s.fg_ev.mean(), "realized": s.post_wp.mean(), "bias": (s.fg_ev - s.post_wp).mean() * 100}), include_groups=False).round(3))
p = d[(d.act == "punt") & d.punt_wp.notna()]
print("\nPUNT bias by zone:")
print(p.groupby("zone", observed=True).apply(lambda s: pd.Series({"n": len(s), "engine": s.punt_wp.mean(), "realized": s.post_wp.mean(), "bias": (s.punt_wp - s.post_wp).mean() * 100}), include_groups=False).round(3))
print("\nbase_wp (engine WP at the 4th-down state) vs nflfastR pre-play wp: mean diff (pts)", round((d.base_wp - d.wp).mean() * 100, 2), "| mean abs", round((d.base_wp - d.wp).abs().mean() * 100, 2))

print("\n" + "=" * 100, "\n2. ENGINE vs COACHES\n", "=" * 100)
print("overall: coaches go", round((d.act == "go").mean(), 3), "punt", round((d.act == "punt").mean(), 3), "fg", round((d.act == "fg").mean(), 3))
print("         engine  go", round((d.rec == "go").mean(), 3), "punt", round((d.rec == "punt").mean(), 3), "fg", round((d.rec == "fg").mean(), 3))
print("exact agreement:", round((d.rec == d.act).mean(), 3))
print("\nconfusion (rows = what coach did, cols = engine rec):")
print(pd.crosstab(d.act, d.rec, margins=True))
d["gap_go"] = 0.0
def agg(sub):
    return pd.Series({"n": len(sub), "coach_go%": (sub.act == "go").mean() * 100, "engine_go%": (sub.rec == "go").mean() * 100,
                      "go_gap": ((sub.rec == "go").mean() - (sub.act == "go").mean()) * 100,
                      "coach_fg%": (sub.act == "fg").mean() * 100, "engine_fg%": (sub.rec == "fg").mean() * 100,
                      "coach_punt%": (sub.act == "punt").mean() * 100, "engine_punt%": (sub.rec == "punt").mean() * 100})
by = d.groupby(["zone", "dist_b"], observed=True).apply(agg, include_groups=False)
by = by[by.n >= 30]
print("\nBy field zone x distance (n>=30):"); print(by.round(1))
print("\nCells where |engine - coach| >= 40 pts on ANY of go / fg / punt:")
by["max_gap"] = (by[["engine_go%", "engine_fg%", "engine_punt%"]].values - by[["coach_go%", "coach_fg%", "coach_punt%"]].values).__abs__().max(axis=1)
print(by[by.max_gap >= 40].round(1))
by2 = d.groupby(["state", "dist_b"], observed=True).apply(agg, include_groups=False); by2 = by2[by2.n >= 30]
print("\nBy game state x distance (n>=30):"); print(by2.round(1))
d["margin_best_2nd"] = d[["go_ev", "punt_wp", "fg_ev"]].apply(lambda r: np.sort(r.dropna().values)[::-1][0] - (np.sort(r.dropna().values)[::-1][1] if r.notna().sum() > 1 else np.nan), axis=1) * 100
print("\nhow close are engine decisions? WP gap between best and 2nd-best option (pts):")
print(d.margin_best_2nd.describe().round(2))
print("share of 4th downs where engine's best beats coach's actual choice by >3 pts WP:",
      round((d.apply(lambda r: (r.rec_wp - {"go": r.go_ev, "punt": r.punt_wp, "fg": r.fg_ev}[r.act]) > 0.03 if pd.notna({"go": r.go_ev, "punt": r.punt_wp, "fg": r.fg_ev}[r.act]) else True, axis=1)).mean(), 3))
