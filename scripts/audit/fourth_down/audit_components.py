"""
audit_components.py -- 4th-down audit: is each of the three models right on real data?

Inputs : data/interim/_fd_audit_pbp.parquet (build_pbp_cache.py), the three live models
         (src/nfl_sim/models/{fourth_down_conversion,fg,win_probability}_v_0_1_0).
Outputs: tables on stdout (redirect to docs/audit/fourth_down_audit/components_output.txt).
Purpose: separates "a model is miscalibrated" from "the decision arithmetic is wrong".
         Models were trained on 2015-2024, so 2025 is the only true holdout; both are shown.
"""
import numpy as np, pandas as pd, sys
sys.path.insert(0, ".")
from src.nfl_sim.models.win_probability_v_0_1_0.inference import WinProbabilityModelV010
from src.nfl_sim.models.fg_v_0_1_0.inference import FieldGoalModelV010
from src.nfl_sim.models.fourth_down_conversion_v_0_1_0.inference import FourthDownConversionModelV010

pd.set_option("display.width", 200); pd.set_option("display.max_columns", 30)
df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
wp_m, fg_m, fd_m = WinProbabilityModelV010(), FieldGoalModelV010(), FourthDownConversionModelV010()

# ---------------------------------------------------------------- A. conversion
print("=" * 90, "\nA. FOURTH-DOWN CONVERSION MODEL vs real go-for-it plays\n", "=" * 90)
go = df[(df.down == 4) & df.play_type.isin(["run", "pass"]) & df.ydstogo.notna() & df.yardline_100.notna()].copy()
go["conv"] = go.fourth_down_converted.fillna(0).astype(int)
go = go[(go.fourth_down_converted.fillna(0) + go.fourth_down_failed.fillna(0)) > 0]
X = go[["ydstogo", "yardline_100", "score_differential", "game_seconds_remaining"]].astype(float)
go["pred"] = fd_m.predict_conversion_probability(X)
go["split"] = np.where(go.season == 2025, "2025 holdout", "2015-24 train")
print(f"attempts: {len(go)}  (2025: {(go.season==2025).sum()})")
go["dist_b"] = pd.cut(go.ydstogo, [0, 1, 2, 3, 4, 5, 7, 10, 99], labels=["1", "2", "3", "4", "5", "6-7", "8-10", "11+"])
print(go.groupby(["split", "dist_b"], observed=True).agg(n=("conv", "size"), actual=("conv", "mean"), pred=("pred", "mean")).round(3).unstack(0))
go["zone"] = pd.cut(go.yardline_100, [0, 5, 20, 35, 50, 65, 100], labels=["1-5", "6-20", "21-35", "36-50", "51-65", "66+"])
print("\nby field zone (all years):")
print(go.groupby("zone", observed=True).agg(n=("conv", "size"), actual=("conv", "mean"), pred=("pred", "mean")).round(3))
go["late_trail"] = (go.game_seconds_remaining < 600) & (go.score_differential < 0)
print("\nsituation selection (conversion rate depends on WHEN teams go for it):")
neutral = (go.score_differential.abs() <= 8) & (go.game_seconds_remaining > 600)
print(go.assign(kind=np.where(neutral, "neutral game state", np.where(go.late_trail, "late & trailing", "other"))).groupby(["kind", "dist_b"], observed=True)
        .agg(n=("conv", "size"), actual=("conv", "mean"), pred=("pred", "mean")).round(3).unstack(0))

# 3rd-down same-distance reference (what a "neutral" offense converts)
t3 = df[(df.down == 3) & df.play_type.isin(["run", "pass"]) & df.ydstogo.notna() & (df.season >= 2021)].copy()
t3["conv"] = (t3.yards_gained >= t3.ydstogo).astype(int)
t3["dist_b"] = pd.cut(t3.ydstogo, [0, 1, 2, 3, 4, 5, 7, 10, 99], labels=["1", "2", "3", "4", "5", "6-7", "8-10", "11+"])
print("\nreference: 3rd-down conversion rate by distance, 2021-25 (a 4th-down model should sit near this):")
print(t3.groupby("dist_b", observed=True).conv.mean().round(3).to_frame("3rd_down_conv").T)

# ---------------------------------------------------------------- B. field goals
print("\n" + "=" * 90, "\nB. FIELD GOAL MODEL vs real attempts\n", "=" * 90)
fg = df[(df.play_type == "field_goal") & df.field_goal_result.notna() & df.yardline_100.notna()].copy()
fg["make"] = (fg.field_goal_result == "made").astype(int)
fg["kd"] = fg.yardline_100 + 17
fg["pred"] = fg_m.predict_success_probability(fg.yardline_100.values.astype(float))
fg["kd_b"] = pd.cut(fg.kd, [0, 29, 34, 39, 44, 49, 54, 59, 65, 99], labels=["<30", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-65", "66+"])
fg["era"] = np.where(fg.season >= 2021, "2021-25", "2015-20")
print(fg.groupby(["kd_b", "era"], observed=True).agg(n=("make", "size"), actual=("make", "mean"), pred=("pred", "mean")).round(3).unstack(1))
print("\nnote: real attempts above 55 are rare and self-selected (strong kicker, good conditions, end of half).")

# ---------------------------------------------------------------- C. win probability
print("\n" + "=" * 90, "\nC. WIN PROBABILITY MODEL: calibration + shape\n", "=" * 90)
f = df[(df.down.notna()) & df.score_differential.notna() & df.wp.notna() & df.game_seconds_remaining.notna() & (df.season == 2025)].copy()
f["won"] = np.where(f.posteam == f.home_team, f.result > 0, f.result < 0).astype(int)
f = f[f.result != 0]
Xw = pd.DataFrame({"score_differential": f.score_differential, "game_seconds_remaining": f.game_seconds_remaining, "down": f.down,
                   "ydstogo": f.ydstogo, "yardline_100": f.yardline_100, "posteam_timeouts_remaining": f.posteam_timeouts_remaining,
                   "defteam_timeouts_remaining": f.defteam_timeouts_remaining, "receive_2h_ko": 0.0}).astype(float)
f["pred"] = wp_m.model.predict_proba(Xw.values)[:, 1]
f["bin"] = pd.cut(f.pred, np.linspace(0, 1, 11))
print("2025 holdout calibration (all scrimmage plays):")
print(f.groupby("bin", observed=True).agg(n=("won", "size"), actual=("won", "mean"), pred=("pred", "mean")).round(3))
print("corr(our WP, nflfastR wp) on same plays:", round(f[["pred", "wp"]].corr().iloc[0, 1], 3), "  mean abs diff:", round((f.pred - f.wp).abs().mean(), 3))

print("\nshape check: WP as score margin changes, 1st & 10 own 25 (yl=75), Q2 start (1800s left), 3 TOs each, receive_2h_ko=0:")
rows = []
for sd in range(-14, 15, 1):
    rows.append(dict(score_differential=sd, game_seconds_remaining=1800, down=1, ydstogo=10, yardline_100=75, posteam_timeouts_remaining=3, defteam_timeouts_remaining=3, receive_2h_ko=0))
ps = wp_m.model.predict_proba(pd.DataFrame(rows)[wp_m.features].values.astype(float))[:, 1]
print(" ".join(f"{r['score_differential']:+d}:{p*100:.0f}" for r, p in zip(rows, ps)))
d = np.diff(ps)
print("monotone (non-decreasing in margin)?", bool((d >= -1e-9).all()), "| worst dip:", round(d.min() * 100, 2), "pts")
print("jump from 0 -> +3:", round((ps[17] - ps[14]) * 100, 1), "pts; 0 -> +7:", round((ps[21] - ps[14]) * 100, 1), "pts")

print("\nreceive_2h_ko effect (kickoff state, tied, 3600s left, 1st&10 at yl=75):")
for r2 in (0, 1):
    s = dict(score_differential=0, game_seconds_remaining=3600, down=1, ydstogo=10, yardline_100=75, posteam_timeouts_remaining=3, defteam_timeouts_remaining=3, receive_2h_ko=r2)
    print(f"  receive_2h_ko={r2}: WP={wp_m.predict_win_probability(s)*100:.1f}%")
