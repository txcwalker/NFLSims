"""Re-simulate a subset of a week's games in place, without touching the
other games already cached in data/interim/dfs_week_{week}_{games,players}.parquet.

run_week_sim_2026.py always rebuilds the whole week (every game gets a fresh
RNG draw), which is wasteful and needlessly perturbs unrelated games' numbers
when only one or two teams' rosters actually changed (e.g. a confirmed
inactive/starter update after a roster override edit). This script reruns
only the named games and splices their rows back into the existing parquet,
leaving every other game's cached rows byte-for-byte untouched.

Before running, make sure data/current_rosters/dfs/*_traits_2026.json is
current for the affected teams:
    venv\\Scripts\\python.exe scripts/roster_management/apply_team_week_overrides_v_0_1_0.py <week> <TEAM>

Usage:
    venv\\Scripts\\python.exe scripts/simulation_runners/resim_games_2026.py <week> <AWAY>_<HOME> [<AWAY>_<HOME> ...] [--iterations N] [--force]

Kickoff lock (2026-09-25): games that already kicked off are skipped (their
pre-kickoff sim stays frozen for the Evaluation tab) unless --force is passed.

Example:
    venv\\Scripts\\python.exe scripts/simulation_runners/resim_games_2026.py 1 ATL_PIT TB_CIN
"""
import os
import sys
import time

sys.path.append(os.getcwd())

import pandas as pd  # noqa: E402

from src.nfl_sim.batch import BatchSimulator  # noqa: E402
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from sim_run_status import (run_marker, atomic_to_parquet,  # noqa: E402
                            has_kicked_off, SIM_RUN_AT_COL)
from attribution_chain import launch_attribution  # noqa: E402  (2026-10-28: chains "What the Sims Think")

SIM_YEAR = 2026
ROSTERS_DIR = os.path.join("data", "current_rosters", "dfs")
SCHEDULE_PATH = os.path.join("data", "external", f"schedule_{SIM_YEAR}.csv")


def resim_games(week, matchups, iterations=10000, force=False, attribution=True):
    """Inputs: week (int), matchups (list of (away, home)), iterations (int per game),
    force (bool -- re-sim games that already kicked off).
    Output: none -- merges fresh sims for just those games into the week's
    dfs_week_{week}_*.parquet caches. Wrapped in sim_run_status.run_marker
    (2026-09-23) so the site shows "sims running" and auto-refreshes after.
    Kickoff lock (2026-09-25): matchups that already kicked off are skipped
    (their pre-kickoff sim stays frozen for the Evaluation tab); if EVERY
    requested matchup is locked this raises, so the roster-toggle job in
    app.py surfaces "locked" to the UI instead of silently doing nothing.
    2026-10-28: after the marker closes, attribution for just these matchups is recomputed in a detached background
    process (attribution_chain.py) and merged into the week's attribution file. attribution=False skips it."""
    with run_marker(week, iterations=iterations, games=[f"{a}@{h}" for a, h in matchups]):
        result = _resim_games(week, matchups, iterations, force)
    launch_attribution(week, matchups, enabled=attribution)
    return result


def _resim_games(week, matchups, iterations, force=False):
    games_cache_path = os.path.join("data", "interim", f"dfs_week_{week}_games.parquet")
    players_cache_path = os.path.join("data", "interim", f"dfs_week_{week}_players.parquet")
    if not os.path.exists(games_cache_path) or not os.path.exists(players_cache_path):
        raise SystemExit(f"No existing week {week} cache found -- run run_week_sim_2026.py {week} first.")

    sched_df = pd.read_csv(SCHEDULE_PATH)
    week_games = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]

    existing_games = pd.read_parquet(games_cache_path)
    existing_players = pd.read_parquet(players_cache_path)

    fresh_games_list, fresh_players_list = [], []
    resimmed_game_ids = []
    start_time = time.time()
    for away, home in matchups:
        row = week_games[(week_games["away_team"] == away) & (week_games["home_team"] == home)]
        if row.empty:
            raise SystemExit(f"No week {week} schedule entry for {away} @ {home}.")
        row = row.iloc[0]
        game_id = row["game_id"]
        if not force and has_kicked_off(row):
            print(f"LOCKED {away} @ {home}: already kicked off -- pre-kickoff sim kept, not re-simmed.")
            continue
        resimmed_game_ids.append(game_id)

        print(f"Re-simulating {away} @ {home} ({game_id}), {iterations} iterations...")
        batch = BatchSimulator(away, home, year=SIM_YEAR, rosters_dir=ROSTERS_DIR)
        game_df, player_df = batch.run_batch(iterations=iterations, vectorized=True)

        game_df = game_df.rename(columns={"game_id": "iteration"})
        game_df["game_id"] = game_id
        game_df["away_team"] = away
        game_df["home_team"] = home
        game_df["div_game"] = row["div_game"]
        game_df[SIM_RUN_AT_COL] = time.time()
        fresh_games_list.append(game_df)

        if player_df is not None and not player_df.empty:
            player_df = player_df.rename(columns={"game_id": "iteration"})
            player_df["game_id"] = game_id
            fresh_players_list.append(player_df)

    if not resimmed_game_ids:
        raise ValueError("All requested games have already kicked off -- their sims are locked "
                         "(pass force=True / --force to override).")
    print(f"Re-simulation complete in {time.time() - start_time:.2f}s.")

    fresh_games_df = pd.concat(fresh_games_list, ignore_index=True)
    fresh_players_df = pd.concat(fresh_players_list, ignore_index=True)

    kept_games = existing_games[~existing_games["game_id"].isin(resimmed_game_ids)]
    kept_players = existing_players[~existing_players["game_id"].isin(resimmed_game_ids)]

    merged_games = pd.concat([kept_games, fresh_games_df], ignore_index=True)
    merged_players = pd.concat([kept_players, fresh_players_df], ignore_index=True)

    # atomic (tmp + rename) so the API never reads a half-written parquet
    atomic_to_parquet(merged_players, players_cache_path)
    atomic_to_parquet(merged_games, games_cache_path)
    print(f"Saved {games_cache_path}\nSaved {players_cache_path}")
    print(f"Re-simmed: {resimmed_game_ids} -- all other games in the week left untouched.")

    # Same staleness guard run_week_sim_2026.py uses -- app.py's own
    # mtime-staleness check on these baked JSON caches doesn't know the DFS
    # parquet exists, so they'd otherwise keep serving pre-resim numbers.
    for stale in (os.path.join("data", "interim", f"week_{week}_full_projections.json"),
                 os.path.join("data", "interim", f"week_{week}_sim_results.json")):
        if os.path.exists(stale):
            os.remove(stale)
            print(f"Removed stale baked cache: {stale}")

    return merged_games, merged_players


if __name__ == "__main__":
    if len(sys.argv) < 3:
        print(__doc__)
        sys.exit(1)
    wk = int(sys.argv[1])
    iters = 10000
    args = sys.argv[2:]
    if "--iterations" in args:
        i = args.index("--iterations")
        iters = int(args[i + 1])
        args = args[:i] + args[i + 2:]
    force = "--force" in args
    pairs = [tuple(a.split("_", 1)) for a in args if a not in ("--force", "--no-attribution")]
    resim_games(wk, pairs, iterations=iters, force=force, attribution="--no-attribution" not in args)
