"""
run_engine_on_history.py -- 4th-down audit: run the LIVE engine on every real 4th down.

Inputs : data/interim/_fd_audit_pbp.parquet; src/live/decision_engine.evaluate_fourth_down
         (the exact function the API calls -- no re-implementation, so it can't drift).
Outputs: data/interim/_fd_audit_engine.parquet -- one row per real 4th-down snap (2021-25)
         with the engine's go/punt/fg WPs, probabilities, recommendation, and what the coach
         actually did + nflfastR's wp/wpa for that play.
Purpose: feeds audit_branches.py (is each branch biased vs an independent WP?) and
         audit_decisions.py (engine vs coach disagreement by situation).
"""
import sys, numpy as np, pandas as pd
from multiprocessing import Pool
sys.path.insert(0, ".")

def work(chunk):
    from src.live.decision_engine import evaluate_fourth_down as ev
    out = []
    for r in chunk:
        try:
            s = ev(r)
        except Exception as e:
            out.append({"idx": r["idx"], "err": str(e)}); continue
        out.append(dict(idx=r["idx"], base_wp=s["base_wp"], go_ev=s["go_for_it_ev"], go_succ_wp=s["go_for_it_success_wp"],
                        go_fail_wp=s["go_for_it_failure_wp"], punt_wp=s["punt_wp"], fg_ev=s["field_goal_ev"],
                        fg_make_wp=s["field_goal_make_wp"], fg_miss_wp=s["field_goal_miss_wp"], fd_prob=s["fd_prob"], go_td_prob=s["go_td_prob"],
                        eng_fg_prob=s["fg_prob"], punt_supp=s["punt_suppressed"], fg_supp=s["fg_suppressed"],
                        rec=s["recommendation"]["action"], rec_wp=s["recommendation"]["wp"]))
    return out

if __name__ == "__main__":
    df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
    # true receive_2h_ko (nflfastR definition): 1 if the team with the ball kicked off to start the
    # game (so it receives the 2nd-half kickoff), first half only. posteam on a kickoff row = kicker.
    opener = df[df.play_type == "kickoff"].sort_values(["game_id", "play_id"]).groupby("game_id").posteam.first().rename("opening_kicker")
    df = df.join(opener, on="game_id")
    df["rk2h"] = ((df.posteam == df.opening_kicker) & (df.qtr <= 2)).astype(float)
    d = df[(df.season >= 2021) & (df.down == 4) & df.play_type.isin(["run", "pass", "punt", "field_goal"])
           & df.yardline_100.notna() & df.ydstogo.notna() & df.game_seconds_remaining.notna() & df.score_differential.notna()].copy()
    d["idx"] = np.arange(len(d))
    rows = [dict(idx=int(i), down=4, yardline_100=float(y), ydstogo=float(t), game_seconds_remaining=float(g), score_differential=float(sd),
                 posteam_timeouts_remaining=int(p if pd.notna(p) else 3), defteam_timeouts_remaining=int(q if pd.notna(q) else 3),
                 receive_2h_ko=float(rk))
            for i, y, t, g, sd, p, q, rk in zip(d.idx, d.yardline_100, d.ydstogo, d.game_seconds_remaining, d.score_differential,
                                              d.posteam_timeouts_remaining, d.defteam_timeouts_remaining, d.rk2h)]
    chunks = [rows[i::8] for i in range(8)]
    with Pool(4) as p:
        res = [x for part in p.map(work, chunks) for x in part]
    r = pd.DataFrame(res).set_index("idx")
    out = d.set_index("idx").join(r)
    out.to_parquet("data/interim/_fd_audit_engine.parquet")
    print(len(out), "rows; errors:", out.get("err", pd.Series(dtype=object)).notna().sum())
