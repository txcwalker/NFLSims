"""
audit_flip_bias.py -- 4th-down audit: why are Punt/FG predicted ~2.5 pts below realized, but Go is not?

Inputs : data/interim/_fd_audit_engine.parquet, data/interim/_fd_audit_pbp.parquet, wp_model.joblib.
Outputs: stdout (-> docs/audit/fourth_down_audit/flip_bias_output.txt).
Purpose: Tests three candidate causes separately:
  T1  ground truth: engine branch WP vs how often the acting team ACTUALLY won the game.
  T2  WP-model level bias at the real post-kick states (receiver's first snap): our WP vs nflfastR wp vs
      actual win rate -- isolates the WP model from the engine's hand-built next-state.
  T3  clock: engine deducts 5/8/10 s; real elapsed time to the next snap.
"""
import sys, numpy as np, pandas as pd
sys.path.insert(0, ".")
from src.nfl_sim.models.win_probability_v_0_1_0.inference import WinProbabilityModelV010
m = WinProbabilityModelV010()
pd.set_option("display.width", 200)
e = pd.read_parquet("data/interim/_fd_audit_engine.parquet")
e["act"] = np.select([e.play_type.isin(["run", "pass"]), e.play_type == "punt", e.play_type == "field_goal"], ["go", "punt", "fg"], default="other")
e["won"] = np.where(e.posteam == e.home_team, e.result > 0, e.result < 0).astype(float); e.loc[e.result == 0, "won"] = 0.5
print("T1. engine branch WP vs ACTUAL game-win rate of the team that took the branch")
rows = []
for act, col in [("go", "go_ev"), ("punt", "punt_wp"), ("fg", "fg_ev")]:
    s = e[(e.act == act) & e[col].notna()]
    rows.append(dict(branch=act, n=len(s), engine=s[col].mean(), nflfastR_post=(s.wp + s.wpa).mean(), actual_win_rate=s.won.mean(), engine_minus_actual=(s[col].mean() - s.won.mean()) * 100))
print(pd.DataFrame(rows).round(3).to_string(index=False))
s = e[e.act != "other"]
print("   base_wp (engine WP at 4th down state) mean", round(s.base_wp.mean(), 3), "| nflfastR pre-play wp", round(s.wp.mean(), 3), "| actual win rate", round(s.won.mean(), 3))

print("\nT2. WP model at the receiver's real first-snap state after a punt")
pb = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
pb = pb[pb.season >= 2021].sort_values(["game_id", "play_id"]).reset_index(drop=True)
sc = pb[pb.play_type.isin(["run", "pass"]) & pb.yardline_100.notna() & pb.posteam.notna() & pb.wp.notna() & (pb.down == 1)]
sc = sc[["game_id", "play_id", "posteam", "score_differential", "game_seconds_remaining", "ydstogo", "yardline_100", "posteam_timeouts_remaining", "defteam_timeouts_remaining", "wp"]].rename(columns=lambda c: "n_" + c if c not in ("game_id",) else c)
pu = pb[(pb.down == 4) & (pb.play_type == "punt")][["game_id", "play_id", "posteam", "home_team", "result", "game_seconds_remaining"]]
mm = pd.merge_asof(pu.sort_values("play_id"), sc.sort_values("n_play_id"), left_on="play_id", right_on="n_play_id", by="game_id", direction="forward")
mm = mm[(mm.n_posteam != mm.posteam) & mm.n_wp.notna()].copy()
mm["recv_won"] = np.where(mm.n_posteam == mm.home_team, mm.result > 0, mm.result < 0).astype(float)
X = pd.DataFrame({"score_differential": mm.n_score_differential, "game_seconds_remaining": mm.n_game_seconds_remaining, "down": 1, "ydstogo": mm.n_ydstogo, "yardline_100": mm.n_yardline_100,
                  "posteam_timeouts_remaining": mm.n_posteam_timeouts_remaining, "defteam_timeouts_remaining": mm.n_defteam_timeouts_remaining, "receive_2h_ko": 0.0})[m.features].fillna(3).astype(float)
mm["our"] = m.model.predict_proba(X.values)[:, 1]
print(f"n={len(mm)}  receiver WP:  our model {mm.our.mean():.3f} | nflfastR {mm.n_wp.mean():.3f} | actual win rate {mm.recv_won.mean():.3f}")
print(f"=> our model is {(mm.our.mean()-mm.recv_won.mean())*100:+.1f} pts vs actual and {(mm.our.mean()-mm.n_wp.mean())*100:+.1f} vs nflfastR at the receiver's real starting states")
print("   (positive = our model OVER-credits the team receiving the punt => punt branch looks too weak)")
mm["early"] = mm.game_seconds_remaining > 600
print(mm.groupby("early").apply(lambda s: pd.Series({"n": len(s), "our": s.our.mean(), "nflfastR": s.n_wp.mean(), "actual": s.recv_won.mean()}), include_groups=False).round(3))
print("by receiver margin bucket:")
mm["mb"] = pd.cut(mm.n_score_differential, [-99, -8, -1, 0, 7, 99], labels=["<=-8", "-7..-1", "0", "1..7", ">=8"])
print(mm.groupby("mb", observed=True).apply(lambda s: pd.Series({"n": len(s), "our": s.our.mean(), "nflfastR": s.n_wp.mean(), "actual": s.recv_won.mean(), "our-actual": (s.our.mean() - s.recv_won.mean()) * 100}), include_groups=False).round(3))

print("\nT3. clock: real seconds from the 4th-down snap to the receiver's first snap (punt) vs engine's 10 s")
mm["elapsed"] = mm.game_seconds_remaining - mm.n_game_seconds_remaining
print(mm[(mm.elapsed >= 0) & (mm.elapsed < 200)].elapsed.describe().round(1))
