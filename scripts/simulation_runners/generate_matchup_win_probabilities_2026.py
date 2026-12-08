"""Generates a per-matchup win-probability breakdown for every one of the 272
real 2026 regular-season games, organized by week, from the games parquet
cache written by run_full_season_sim_2026.py.

Unlike the season Monte Carlo (one random simulated game per matchup per season,
so each season is a discrete win/loss record), this reports the
RAW win rate across all 1,000 pre-simulated iterations for each matchup
directly -- i.e. "what percentage of the time did each team win this
specific game," not a discrete season outcome.

FREEZE: a week that is already in the past (week < current week) is written
ONCE to data/frozen/{year}/rest_of_season_matchups/week_NN.json and from then
on is always read back from that snapshot, so later re-sims, roster changes or
line moves never rewrite what the sims said before that week was played.
Current and future weeks always show the latest sims. A snapshot is only
replaced by hand (delete the file, or run with --refreeze WEEK[,WEEK...]).

Usage: python generate_matchup_win_probabilities_2026.py [--refreeze 3,4]
"""
import os
import sys
import json
import pandas as pd

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
if REPO_ROOT not in sys.path:
    sys.path.insert(0, REPO_ROOT)
from src.data_pipeline.current_week_v_0_1_0 import get_current_week  # noqa: E402
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from dfs_week_overlay import overlay_dfs_rows, matchup_rows_from_games, dfs_matchup_stats  # noqa: E402

SIM_YEAR = 2026
GAMES_CACHE = f"data/interim/sim_results_{SIM_YEAR}_games.parquet"
SCHEDULE_CSV = f"data/external/schedule_{SIM_YEAR}.csv"
OUTPUT_DIR = "docs/reports"
FREEZE_DIR = f"data/frozen/{SIM_YEAR}/rest_of_season_matchups"


def freeze_past_weeks(weeks_json, current_week, freeze_dir=FREEZE_DIR, refreeze=()):
    """Swap every already-played week for its frozen snapshot, creating it if needed.

    Inputs:  weeks_json -- {"<week>": [game dicts]} computed from the latest sims.
             current_week -- int; weeks strictly before it are "past".
             freeze_dir -- folder holding week_NN.json snapshots (tracked in git).
             refreeze -- iterable of week ints whose snapshot is overwritten from
                         the live values (explicit manual override only).
    Outputs: new dict, same shape; past weeks come from the snapshot, others untouched.
    Purpose: write-once record of what the rest-of-season sims said for a week
             before it was played. Atomic write so a crash cannot leave a half file.
    """
    out = dict(weeks_json)
    os.makedirs(freeze_dir, exist_ok=True)
    for wk, games in weeks_json.items():
        if int(wk) >= current_week:
            continue
        path = os.path.join(freeze_dir, f"week_{int(wk):02d}.json")
        if os.path.exists(path) and int(wk) not in set(refreeze):
            with open(path, encoding="utf-8") as f:
                out[wk] = json.load(f)["games"]
            continue
        tmp = path + ".tmp"
        with open(tmp, "w", encoding="utf-8") as f:
            json.dump({"week": int(wk), "frozen_at_current_week": int(current_week), "games": games}, f)
        os.replace(tmp, path)
        print(f"  froze week {wk} ({len(games)} games) -> {path}")
    return out


def generate(refreeze=()):
    if not os.path.exists(GAMES_CACHE):
        print(f"Error: {GAMES_CACHE} not found -- run run_full_season_sim_{SIM_YEAR}.py first.")
        return

    games_df = pd.read_parquet(GAMES_CACHE)
    sched = pd.read_csv(SCHEDULE_CSV)
    sched = sched[sched["game_type"] == "REG"][[
        "game_id", "week", "gameday", "spread_line", "total_line",
        "away_moneyline", "home_moneyline",
    ]]
    current_week = get_current_week(SIM_YEAR)

    # ONE SET OF SIMS (2026-11-06): the current week reads the DFS week sims directly
    # (always fresh, no season-sim rerun needed); future weeks keep the season-long sims.
    dfs_cur = os.path.join("data", "interim", f"dfs_week_{current_week}_games.parquet")
    if os.path.exists(dfs_cur):
        # All DFS iterations (10k), not the 1,000 the season cache keeps: this tab only needs win % and
        # average score, and using every iteration makes it match the DFS site / Current Season tab exactly.
        dfs_games = pd.read_parquet(dfs_cur)
        games_df, _ = overlay_dfs_rows(games_df, dfs_games, int(dfs_games["iteration"].max()) + 1)

    win_pct = matchup_rows_from_games(games_df)

    merged = win_pct.merge(sched, on="game_id", how="left").sort_values(["week", "game_id"])
    # PAST weeks: the pre-kickoff DFS sims (frozen snapshot / kickoff-locked parquet), not the
    # season-long sims. Only matters the first time a week freezes below, or with --refreeze.
    sim_cols = ["away_win_pct", "home_win_pct", "tie_pct", "avg_away_score", "avg_home_score"]
    for wk in sorted(int(w) for w in merged["week"].dropna().unique() if int(w) < current_week):
        for gid, stats in dfs_matchup_stats(SIM_YEAR, wk).items():
            m = merged["game_id"] == gid
            if m.any():
                for c in sim_cols:
                    merged.loc[m, c] = stats[c]

    # Moneylines are whole numbers (e.g. -148, +124). Cast to pandas' nullable
    # Int so missing odds stay <NA> (later mapped to JSON null) instead of
    # becoming 124.0 floats in the output.
    for col in ("away_moneyline", "home_moneyline"):
        merged[col] = merged[col].astype("Int64")

    # Structured JSON sibling for the analytics dev site (frontend_analysis
    # Season2026 page), grouped by week -- same data as the markdown above.
    weeks_json = {}
    for week in sorted(merged["week"].dropna().unique()):
        wk = merged[merged["week"] == week].round(2)
        # Most weeks this far out have no posted line yet -- NaN isn't valid
        # JSON, so convert to null (object dtype) rather than leaving the
        # literal NaN token, which would break JSON.parse on the frontend.
        wk = wk.astype(object).where(wk.notna(), None)
        weeks_json[str(int(week))] = wk.drop(columns=["gameday"]).to_dict("records")
    weeks_json = freeze_past_weeks(weeks_json, current_week, refreeze=refreeze)

    md = f"# NFL {SIM_YEAR} Matchup Win Probabilities\n"
    md += "**Raw win rate across the 1,000 pre-simulated iterations for each of the 272 real matchups.**\n"
    md += "*(Different from the season Monte Carlo, which draws ONE simulated game per matchup per season to produce discrete W/L records.)*\n"
    md += f"*Weeks before week {current_week} are frozen snapshots of the sims as they stood before those weeks were played.*\n\n"

    for wk_key, games in weeks_json.items():
        md += f"## Week {int(wk_key)}\n\n"
        md += "| Away | Win % | Avg Score | | Home | Win % | Avg Score |\n"
        md += "| :--- | :---: | :---: | :---: | :--- | :---: | :---: |\n"
        for r in games:
            fav_away = "**" if r["away_win_pct"] >= r["home_win_pct"] else ""
            fav_home = "**" if r["home_win_pct"] > r["away_win_pct"] else ""
            md += (f"| {fav_away}{r['away_team']}{fav_away} | {fav_away}{r['away_win_pct']:.1f}%{fav_away} | "
                   f"{r['avg_away_score']:.1f} | @ | {fav_home}{r['home_team']}{fav_home} | "
                   f"{fav_home}{r['home_win_pct']:.1f}%{fav_home} | {r['avg_home_score']:.1f} |\n")
        md += "\n"

    out_path = os.path.join(OUTPUT_DIR, f"matchup_win_probabilities_{SIM_YEAR}.md")
    os.makedirs(OUTPUT_DIR, exist_ok=True)
    with open(out_path, "w", encoding="utf-8") as f:
        f.write(md)
    print(f"Wrote {out_path} ({len(merged)} games across {merged['week'].nunique()} weeks)")

    json_path = os.path.join(OUTPUT_DIR, f"matchup_win_probabilities_{SIM_YEAR}.json")
    with open(json_path, "w", encoding="utf-8") as f:
        json.dump({"current_week": current_week,
                   "frozen_weeks": [int(w) for w in weeks_json if int(w) < current_week],
                   "weeks": weeks_json}, f)
    print(f"Wrote {json_path}")


if __name__ == "__main__":
    rf = ()
    if "--refreeze" in sys.argv:
        rf = tuple(int(x) for x in sys.argv[sys.argv.index("--refreeze") + 1].split(","))
    generate(refreeze=rf)
