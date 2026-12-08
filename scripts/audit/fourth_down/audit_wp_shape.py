"""
audit_wp_shape.py -- 4th-down audit: is the WP model smooth enough to compare Go vs FG?

Inputs : data/interim/_fd_audit_pbp.parquet; wp_model.joblib.
Outputs: stdout (-> docs/audit/fourth_down_audit/wp_shape_output.txt).
Purpose: a FG is worth +3 points and Go is worth field position; the decision is decided by
         small WP differences, so any step/noise in WP-vs-margin directly distorts it.
         Compares the model's WP at each score margin with (a) the realized win rate on
         real 1st-down plays at the same time/field, and (b) nflfastR's own wp.
"""
import sys, numpy as np, pandas as pd
sys.path.insert(0, ".")
from src.nfl_sim.models.win_probability_v_0_1_0.inference import WinProbabilityModelV010
m = WinProbabilityModelV010()
df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
f = df[(df.down == 1) & df.score_differential.notna() & df.wp.notna() & (df.result != 0)].copy()
f["won"] = np.where(f.posteam == f.home_team, f.result > 0, f.result < 0).astype(int)
f["pred"] = m.model.predict_proba(pd.DataFrame({"score_differential": f.score_differential, "game_seconds_remaining": f.game_seconds_remaining, "down": f.down, "ydstogo": f.ydstogo,
        "yardline_100": f.yardline_100, "posteam_timeouts_remaining": f.posteam_timeouts_remaining, "defteam_timeouts_remaining": f.defteam_timeouts_remaining, "receive_2h_ko": 0.0})[m.features].fillna(3).values.astype(float))[:, 1]
for lo, hi, label in [(2400, 3000, "Q1 end/Q2 start"), (900, 1500, "Q3"), (300, 700, "Q4 mid")]:
    s = f[(f.game_seconds_remaining.between(lo, hi)) & f.yardline_100.between(55, 80)]
    print(f"\n{label}: 1st downs, own 20-45 ({lo}-{hi}s left). Realized win rate vs model vs nflfastR wp, by margin")
    t = s[s.score_differential.between(-10, 10)].groupby("score_differential").agg(n=("won", "size"), realized=("won", "mean"), model=("pred", "mean"), nflfastR=("wp", "mean")).round(3)
    print(t.T.to_string())
    r = t.model.values; print("  model step 0 -> +1:", round((t.model.get(1, np.nan) - t.model.get(0, np.nan)) * 100, 1), "pts | realized:", round((t.realized.get(1, np.nan) - t.realized.get(0, np.nan)) * 100, 1),
          "| model 0 -> +3:", round((t.model.get(3, np.nan) - t.model.get(0, np.nan)) * 100, 1), "pts | realized:", round((t.realized.get(3, np.nan) - t.realized.get(0, np.nan)) * 100, 1), "| nflfastR:", round((t.nflfastR.get(3, np.nan) - t.nflfastR.get(0, np.nan)) * 100, 1))
print("\nroughness: mean |WP(sd+1) - WP(sd)| in model vs nflfastR on a fixed grid (Q2, 1st&10 own 25)")
rows = [dict(score_differential=s, game_seconds_remaining=1800, down=1, ydstogo=10, yardline_100=75, posteam_timeouts_remaining=3, defteam_timeouts_remaining=3, receive_2h_ko=0) for s in range(-20, 21)]
ps = m.model.predict_proba(pd.DataFrame(rows)[m.features].values.astype(float))[:, 1]
print("  model step sizes (pts):", " ".join(f"{x*100:+.0f}" for x in np.diff(ps)))
