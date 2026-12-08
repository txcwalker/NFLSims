"""Goal-line play-calling and TD conversion, sim vs real (diagnoses the 1-yard passing-TD excess).

Purpose: analyze_sim_touchdown_lengths.py found the sim makes ~6pp more of all TDs from 1-yard
passes than real. A 1-yard TD needs (a) a snap from the 1, (b) a pass-vs-run call, (c) a TD
outcome. This script decomposes the gap into those three pieces, per yardline (1-10) and down:
  snaps_per_game(yl)  ->  pass_rate(yl, down)  ->  P(TD | pass), P(TD | run)

Real : nflverse PBP 2021-2025 regular season, scrimmage plays with yardline_100 <= 10, excluding
       kneels/spikes. "Pass" = dropbacks (attempts + sacks); "run" = designed runs + scrambles.
Sim  : drives NFLGameEngine like analyze_sim_touchdown_lengths.py and records every scrimmage
       play from yardline_100 <= 10 (pre-play down/distance/yardline, pass/run/sack/scramble
       flags, offensive TD = possessing team's score +7). Sim "pass" = is_pass, "run" = is_run.
Outputs: docs/eda_outputs/touchdown_lengths/goalline_*.csv, goalline_summary.json, goalline_sim_raw.csv.gz
Usage  : venv\\Scripts\\python.exe scripts/eda/analyze_goalline_plays.py [N_per_matchup] [--from-raw] [--quick]
"""
import json
import os
import sys

import nfl_data_py as nfl
import numpy as np
import pandas as pd

sys.path.append(os.getcwd())
OUT = os.path.join("docs", "eda_outputs", "touchdown_lengths")
REAL_CACHE = os.path.join("data", "interim", "_goalline_pbp_cache.parquet")
YEARS = list(range(2021, 2026))
COLS = ["game_id", "season", "season_type", "posteam", "down", "ydstogo", "yardline_100", "play_type",
        "pass", "rush", "sack", "qb_scramble", "qb_kneel", "qb_spike", "pass_touchdown", "rush_touchdown",
        "td_team", "complete_pass", "interception", "fumble_lost", "yards_gained"]


def real_plays():
    """Output: real goal-line (yl<=10) scrimmage plays with unified columns (side, td, yl, down, game)."""
    if os.path.exists(REAL_CACHE):
        df = pd.read_parquet(REAL_CACHE)
    else:
        df = nfl.import_pbp_data(YEARS, columns=COLS, include_participation=False)
        df = df[(df["season_type"] == "REG")].copy()
        df.to_parquet(REAL_CACHE)
    df = df[(df["yardline_100"] <= 10) & (df["down"].between(1, 4))]
    df = df[(df["qb_kneel"] != 1) & (df["qb_spike"] != 1)]
    df = df[(df["pass"] == 1) | (df["rush"] == 1)].copy()
    df["side"] = np.where(df["pass"] == 1, "pass", "run")  # nflverse "pass" includes sacks, "rush" includes scrambles
    df["td"] = (((df["pass_touchdown"] == 1) | (df["rush_touchdown"] == 1)) & (df["td_team"] == df["posteam"])).astype(int)
    df["yl"] = df["yardline_100"].astype(int)
    return df[["game_id", "yl", "down", "ydstogo", "side", "td"]], df["game_id"].nunique()


def sim_plays(n_per_matchup, quick=False):
    """Input: iterations per matchup. Output: DataFrame of sim goal-line scrimmage plays, plus game count."""
    from src.nfl_sim.batch import BatchSimulator
    from src.nfl_sim.game_engine import NFLGameEngine
    sched = pd.read_csv("data/external/schedule_2025.csv")
    games = sched[(sched["week"].isin([1, 2, 3, 4])) & (sched["game_type"] == "REG")]
    if quick:
        games = games.head(3)
    rows = []
    for _, g in games.iterrows():
        away, home = g["away_team"], g["home_team"]
        print(f"Simulating {away} @ {home} (N={n_per_matchup})", flush=True)
        batch = BatchSimulator(away, home, year=2025)
        eng = NFLGameEngine(away, home, year=2025, dna=batch.dna, team_coaches=batch.team_coaches,
                            rosters=batch.rosters, trench_tiers=batch.trench_tiers, N=n_per_matchup)
        while not np.all(eng.game_over):
            pre_poss = eng.possession_is_away.copy()
            pre_a, pre_h = eng.score_away.copy(), eng.score_home.copy()
            pre_down, pre_dist = eng.down.copy(), eng.distance.copy()
            eng.simulate_play_step()
            m = eng.last_play_scrimmage_mask & (eng.last_play_is_pass | eng.last_play_is_run) & (eng.last_play_pre_yardline_100 <= 10)
            if not m.any():
                continue
            off_gain = np.where(pre_poss, eng.score_away - pre_a, eng.score_home - pre_h)
            for i in np.flatnonzero(m):
                rows.append((f"{away}@{home}#{i}", int(eng.last_play_pre_yardline_100[i]), int(pre_down[i]), int(pre_dist[i]),
                             bool(eng.last_play_is_pass[i]), bool(eng.last_play_is_run[i]),
                             bool(eng.last_play_is_sack[i]), bool(eng.last_play_is_scramble[i]),
                             int(off_gain[i] == 7)))
    df = pd.DataFrame(rows, columns=["game_id", "yl", "down", "ydstogo", "is_pass", "is_run", "is_sack", "is_scramble", "td"])
    return df, len(games) * n_per_matchup


def summarize(df, n_games):
    """Input: unified plays (yl, down, side, td), game count. Output: per-yardline table."""
    rows = []
    for yl, g in df.groupby("yl"):
        p, r = g[g["side"] == "pass"], g[g["side"] == "run"]
        rows.append({"yl": yl, "snaps_per_game": round(len(g) / n_games, 4), "pass_rate_pct": round(100 * len(p) / len(g), 1),
                     "td_per_pass_pct": round(100 * p["td"].mean(), 1) if len(p) else np.nan,
                     "td_per_run_pct": round(100 * r["td"].mean(), 1) if len(r) else np.nan,
                     "td_per_snap_pct": round(100 * g["td"].mean(), 1),
                     "pass_td_per_game": round(p["td"].sum() / n_games, 4), "run_td_per_game": round(r["td"].sum() / n_games, 4)})
    return pd.DataFrame(rows)


def main():
    n = int(next((a for a in sys.argv[1:] if a.isdigit()), 30))
    raw = os.path.join(OUT, "goalline_sim_raw.csv.gz")
    real, real_games = real_plays()
    if "--from-raw" in sys.argv:
        sim = pd.read_csv(raw)
        n_games = int(open(raw + ".games").read())  # games simulated, saved next to the raw plays
    else:
        sim, n_games = sim_plays(n, quick="--quick" in sys.argv)
        sim.to_csv(raw, index=False)
        open(raw + ".games", "w").write(str(n_games))
    # Sim side: pass = is_pass (incl. sacks); run = is_run (is_scramble is reported separately below).
    simu = sim.assign(side=np.where(sim["is_pass"], "pass", "run"))
    real_t, sim_t = summarize(real, real_games), summarize(simu, n_games)
    cmp_df = real_t.merge(sim_t, on="yl", suffixes=("_real", "_sim"))
    cmp_df.to_csv(os.path.join(OUT, "goalline_by_yardline.csv"), index=False)

    def by_down(df, label):
        t = df[df["yl"] <= 5].groupby("down").apply(lambda g: pd.Series({
            f"snaps_{label}": len(g), f"pass_rate_{label}": round(100 * (g["side"] == "pass").mean(), 1),
            f"td_per_snap_{label}": round(100 * g["td"].mean(), 1)}), include_groups=False)
        return t
    dn = by_down(real, "real").join(by_down(simu, "sim"))
    dn.to_csv(os.path.join(OUT, "goalline_by_down_inside5.csv"))
    one = {"real": real_t[real_t.yl == 1].to_dict("records")[0], "sim": sim_t[sim_t.yl == 1].to_dict("records")[0]}
    summary = {"real_games": int(real_games), "sim_games": int(n_games), "yardline_1": one,
               "sim_scramble_share_of_goalline_pct": round(100 * sim[sim.yl <= 5]["is_scramble"].mean(), 2),
               "sim_sack_share_of_goalline_pct": round(100 * sim[sim.yl <= 5]["is_sack"].mean(), 2)}
    with open(os.path.join(OUT, "goalline_summary.json"), "w") as f:
        json.dump(summary, f, indent=2, default=float)
    print(cmp_df.to_string(index=False))
    print(dn)
    print(json.dumps(summary, indent=2, default=float))


if __name__ == "__main__":
    main()
