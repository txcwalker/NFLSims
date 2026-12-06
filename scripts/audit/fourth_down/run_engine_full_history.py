"""
run_engine_full_history.py -- 4th-down audit: run the LIVE engine on every real 4th down, 2015-2025.

Inputs : data/interim/_fd_audit_pbp.parquet (build_pbp_cache.py); src/live/decision_engine.evaluate_fourth_down
         (the exact function the API calls -- no re-implementation, so it can't drift).
Outputs: data/interim/_fd_audit_engine_full.parquet -- one row per real 4th-down snap (2015-25) with
         the engine's go/punt/fg WPs, the grade_options() verdict for EVERY modeled option (not just
         the one the coach picked), and what the coach actually did.
Purpose: feeds audit_tag_trends_by_year_quarter.py (tag frequency / coach frequency / mean regret by
         season and by quarter, for the Deepthrow "evolution of going for it" piece). Unlike
         run_engine_on_history.py (2021-25 only, built for branch-bias auditing against nflfastR's
         wp/wpa), this script keeps the full 2015-2025 window and captures the grade dict so no
         per-row re-grading is needed downstream.
"""
import sys, json, numpy as np, pandas as pd
from multiprocessing import Pool
sys.path.insert(0, ".")


def work(chunk):
    from src.live.decision_engine import evaluate_fourth_down as ev
    out = []
    for r in chunk:
        try:
            s = ev(r)
        except Exception as e:
            out.append({"idx": r["idx"], "err": str(e)})
            continue
        grades = s.get("grades") or {}
        out.append(dict(
            idx=r["idx"], go_ev=s["go_for_it_ev"], punt_wp=s["punt_wp"], fg_ev=s["field_goal_ev"],
            rec=(s["recommendation"] or {}).get("action"),
            go_grade=(grades.get("go") or {}).get("grade"), go_regret=(grades.get("go") or {}).get("regret"),
            punt_grade=(grades.get("punt") or {}).get("grade"), punt_regret=(grades.get("punt") or {}).get("regret"),
            fg_grade=(grades.get("fg") or {}).get("grade"), fg_regret=(grades.get("fg") or {}).get("regret"),
        ))
    return out


if __name__ == "__main__":
    df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
    opener = df[df.play_type == "kickoff"].sort_values(["game_id", "play_id"]).groupby("game_id").posteam.first().rename("opening_kicker")
    df = df.join(opener, on="game_id")
    df["rk2h"] = ((df.posteam == df.opening_kicker) & (df.qtr <= 2)).astype(float)
    d = df[(df.down == 4) & df.play_type.isin(["run", "pass", "punt", "field_goal"])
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
    out.to_parquet("data/interim/_fd_audit_engine_full.parquet")
    print(len(out), "rows; errors:", out.get("err", pd.Series(dtype=object)).notna().sum())
    print(out.groupby("season").size())
