"""
audit_whatif_and_case.py -- 4th-down audit: (1) one fully-expanded example, (2) crude what-if.

Inputs : data/interim/_fd_audit_engine.parquet; live engine.
Outputs: stdout (-> docs/audit/fourth_down_audit/whatif_output.txt).
Purpose: (1) show every number behind one early-game 4th & 7 at own 30 so the arithmetic can be read by eye.
         (2) apply the measured branch biases (T1) as flat offsets and see how much of the engine-vs-coach
             gap that alone removes. DIAGNOSTIC ONLY -- nothing here changes the engine.
"""
import sys, numpy as np, pandas as pd
sys.path.insert(0, ".")
from src.live.decision_engine import evaluate_fourth_down as ev, _wp_model
pd.set_option("display.width", 200)
print("(1) 4th & 7 at own 30 (yardline_100=70), tied, 2400 s left, 3 TOs each")
s = dict(down=4, yardline_100=70, ydstogo=7, game_seconds_remaining=2400, score_differential=0, posteam_timeouts_remaining=3, defteam_timeouts_remaining=3)
r = ev(s)
for k in ["base_wp", "fd_prob", "go_for_it_success_wp", "go_for_it_failure_wp", "go_for_it_ev", "punt_wp"]:
    print(f"   {k:24s} {r[k]*100:6.1f}")
st = dict(s, yardline_100=70 - 7 - 1, down=1, ydstogo=10, game_seconds_remaining=2392)
print("   success state -> 1st&10 at own", 100 - st["yardline_100"], " (real conversions gain ~6 yards past the sticks, engine +1)")
print("   punt: opponent starts at their own", 100 - min(85, 145 - 70), "(real avg ~ same)")

d = pd.read_parquet("data/interim/_fd_audit_engine.parquet")
d = d[d.go_ev.notna()].copy()
d["act"] = np.select([d.play_type.isin(["run", "pass"]), d.play_type == "punt", d.play_type == "field_goal"], ["go", "punt", "fg"], default="other")
def rec(df, go_off=0.0, kick_off=(0.0, 0.0)):
    go = df.go_ev + go_off; pu = df.punt_wp + kick_off[0]; fg = df.fg_ev + kick_off[1]
    M = pd.concat([go.rename("go"), pu.rename("punt"), fg.rename("fg")], axis=1)
    return M.idxmax(axis=1)
for name, args in [("engine as shipped", {}), ("T1 offsets (go -0.85, punt +1.7, fg +2.2)", dict(go_off=-0.0085, kick_off=(0.017, 0.022))), ("+ conversions land +5 yd not +1 (not modeled; see transitions)", None)]:
    if args is None: continue
    d["r"] = rec(d, **args)
    print(f"\n{name}: engine go {np.mean(d.r=='go'):.3f} punt {np.mean(d.r=='punt'):.3f} fg {np.mean(d.r=='fg'):.3f} | coaches go {np.mean(d.act=='go'):.3f} punt {np.mean(d.act=='punt'):.3f} fg {np.mean(d.act=='fg'):.3f} | exact agreement {np.mean(d.r==d.act):.3f}")
    d["dist_b"] = pd.cut(d.ydstogo, [0, 1, 2, 3, 5, 9, 99], labels=["1", "2", "3", "4-5", "6-9", "10+"])
    d["zone"] = pd.cut(d.yardline_100, [0, 20, 35, 50, 65, 100], labels=["opp 1-20", "opp 21-35", "opp 36-50", "own 35-49", "own 1-34"])
    g = d.groupby(["zone", "dist_b"], observed=True).apply(lambda s: pd.Series({"n": len(s), "coach_go%": (s.act == "go").mean() * 100, "engine_go%": (s.r == "go").mean() * 100}), include_groups=False)
    g = g[g.n >= 30]; g["gap"] = g["engine_go%"] - g["coach_go%"]
    print("  cells with go-gap >= 40 pts:", int((g.gap.abs() >= 40).sum()), "of", len(g))
    print(g[g.gap.abs() >= 40].round(1).to_string())
