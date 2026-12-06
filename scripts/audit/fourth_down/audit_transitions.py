"""
audit_transitions.py -- 4th-down audit: are the engine's "what happens next" assumptions realistic?

Inputs : data/interim/_fd_audit_pbp.parquet (2021-25 used).
Outputs: tables on stdout (-> docs/audit/fourth_down_audit/transitions_output.txt).
Purpose: decision_engine.py hard-codes the resulting field position of each branch
         (conversion -> yl - ydstogo - 1, ydstogo reset to 10; punt -> receiver at 145 - yl capped 85;
         FG miss -> receiver at 100 - yl; FG make -> receiver at 70). This compares each to what
         actually happened.
"""
import numpy as np, pandas as pd
pd.set_option("display.width", 200)
df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
df = df[df.season >= 2021].sort_values(["game_id", "play_id"]).reset_index(drop=True)

print("A. CONVERSIONS: real extra yards beyond the marker (engine assumes exactly +1 yard past the sticks)")
g = df[(df.down == 4) & df.play_type.isin(["run", "pass"]) & (df.fourth_down_converted == 1)].copy()
g["extra"] = g.yards_gained - g.ydstogo
g["dist_b"] = pd.cut(g.ydstogo, [0, 1, 2, 3, 5, 9, 99], labels=["1", "2", "3", "4-5", "6-9", "10+"])
print(g.groupby("dist_b", observed=True).extra.agg(["size", "mean", "median"]).round(2))
print("share of conversions that were TDs:", round(g.touchdown.mean(), 3), "| overall mean extra:", round(g.extra.mean(), 2))
# for conversions NOT ending in a TD, where does the next 1st down start relative to yl - ydstogo - 1?
print("\nB. FIRST-AND-GOAL: after a conversion near the goal line the engine sets ydstogo=10 even when yardline_100<10")
print("   (an impossible state; real 1st&goal has ydstogo == yardline_100). Affected conversions:",
      int(((g.yardline_100 - g.ydstogo - 1) < 10).sum()), "of", len(g), f"({((g.yardline_100 - g.ydstogo - 1) < 10).mean():.1%})")

print("\nC. PUNTS: where does the receiving team's first scrimmage play start (their yardline_100)?")
p = df[(df.down == 4) & (df.play_type == "punt") & df.yardline_100.notna()][["game_id", "play_id", "posteam", "yardline_100"]].copy()
sc = df[df.play_type.isin(["run", "pass"]) & df.yardline_100.notna() & df.posteam.notna()][["game_id", "play_id", "posteam", "yardline_100"]].rename(columns={"play_id": "nplay", "posteam": "nteam", "yardline_100": "recv_yl"})
m = pd.merge_asof(p.sort_values("play_id"), sc.sort_values("nplay"), left_on="play_id", right_on="nplay", by="game_id", direction="forward")
m = m[(m.nteam != m.posteam) & m.recv_yl.notna()]
m["engine"] = np.minimum(85, 145 - m.yardline_100)
m["zone"] = pd.cut(m.yardline_100, [35, 50, 60, 70, 80, 100], labels=["opp36-50", "own 35-49", "own 30-39", "own 20-29", "own 1-19"])
print(m.groupby("zone", observed=True).agg(n=("recv_yl", "size"), real_recv_yl=("recv_yl", "mean"), engine_recv_yl=("engine", "mean")).round(1))
print("(positive real-engine = receiving team gets a LONGER field than the engine assumes, i.e. punt is better than modeled)")
print("overall mean real-engine:", round((m.recv_yl - m.engine).mean(), 1), "yards")

print("\nD. FG MISS: receiving team's start vs engine (100 - yl)")
f = df[(df.down == 4) & (df.play_type == "field_goal") & (df.field_goal_result != "made") & df.yardline_100.notna()][["game_id", "play_id", "posteam", "yardline_100"]].copy()
m2 = pd.merge_asof(f.sort_values("play_id"), sc.sort_values("nplay"), left_on="play_id", right_on="nplay", by="game_id", direction="forward")
m2 = m2[(m2.nteam != m2.posteam) & m2.recv_yl.notna()]
m2["engine"] = 100 - m2.yardline_100
print("n:", len(m2), "| mean real receiver yardline_100:", round(m2.recv_yl.mean(), 1), "| engine:", round(m2.engine.mean(), 1), "| real-engine:", round((m2.recv_yl - m2.engine).mean(), 1))

print("\nE. FG MADE: receiver's first scrimmage play (engine assumes yardline_100 = 70)")
f = df[(df.down == 4) & (df.play_type == "field_goal") & (df.field_goal_result == "made")][["game_id", "play_id", "posteam"]].copy()
m3 = pd.merge_asof(f.sort_values("play_id"), sc.sort_values("nplay"), left_on="play_id", right_on="nplay", by="game_id", direction="forward")
m3 = m3[(m3.nteam != m3.posteam) & m3.recv_yl.notna()]
print("n:", len(m3), "| mean real:", round(m3.recv_yl.mean(), 1), "| by season:", m3.groupby(df.loc[m3.index, 'season'] if False else m3.game_id.str[:4]).recv_yl.mean().round(1).to_dict())
