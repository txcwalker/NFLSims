"""Make the season-long (Rest of Season) sims agree with the DFS sims for the weeks
the DFS site has already simulated.

# Status: live | 2026-11-06

Why this exists
---------------
Two sim pipelines exist on purpose:
  * DFS weekly sim  (run_week_sim_2026.py / resim_games_2026.py): rosters from
    data/current_rosters/dfs/ -- week sheets, injuries, hand edits, QB overrides;
    10,000 iterations; written to data/interim/dfs_week_{N}_{games,players}.parquet.
  * Season sim      (run_full_season_sim_2026.py): rosters from the season-long
    tree data/current_rosters/ -- live blend through the last refreshed week (week 8 on
    2026-11-06) but NO injury/availability layer and none of the week-sheet hand edits;
    1,000 iterations; written to data/interim/sim_results_2026_{games,players}.parquet.
Run side by side they give different numbers for the SAME game (a controlled A/B on
Week 9 moved margins by up to ~9 points, pure roster-tree effect). Cam's rule: one
set of sims. So for the CURRENT week the season cache is overlaid with the DFS
rows, and for PAST weeks the Matchups tab reads the DFS pre-kickoff snapshots.
Future weeks still use the season-long tree (Stage 2, not built).

Public functions
----------------
overlay_dfs_rows(season_df, dfs_df, iterations)
    Inputs : season frame (games or players), DFS frame for the same kind,
             iterations (int, how many DFS iterations to keep -- the season
             cache's own iteration count, normally 1000).
    Output : (new season frame, sorted list of replaced game_ids)
    Purpose: pure function; swaps each DFS game's rows into the season frame
             (first `iterations` iterations, season column order, DFS-only
             columns such as sim_run_at dropped).
sync_current_week(week, iterations, ...)
    Reads the DFS parquets for `week`, overlays both season parquets, writes them
    back atomically ONLY when the replaced rows actually differ. Cheap (seconds);
    safe to rerun. Returns the replaced game_ids.
matchup_rows_from_games(games_df)
    Win %/avg score rows (same shape generate_matchup_win_probabilities_2026 uses).
dfs_matchup_stats(year, week)
    Per-game matchup stats for a PAST week: data/frozen/{year}/week_NN/sim_results.json
    first (last pre-kickoff payload), dfs_week_N parquet as fallback.

CLI:  python scripts/simulation_runners/dfs_week_overlay.py [week]   (default: current week)
"""
import json
import os
import sys
import time

import numpy as np
import pandas as pd

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
if REPO_ROOT not in sys.path:
    sys.path.insert(0, REPO_ROOT)
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

SIM_YEAR = 2026


def overlay_dfs_rows(season_df, dfs_df, iterations):
    """See module docstring. Never mutates its inputs."""
    if dfs_df is None or dfs_df.empty:
        return season_df, []
    keep = dfs_df[dfs_df["iteration"] < iterations]
    keep = keep[[c for c in season_df.columns if c in keep.columns]]
    ids = sorted(set(keep["game_id"]))
    rest = season_df[~season_df["game_id"].isin(ids)]
    out = pd.concat([rest, keep], ignore_index=True)
    return out[season_df.columns], ids


def _already_synced(dst, keep, ids, cols):
    """True when the season parquet's rows for `ids` already equal `keep` (the DFS rows) on `cols`.

    Reads ONLY those games' rows from `dst` (parquet filter), never the whole 9M-row players file --
    the full-file read is what ran the 2026-11-06 refresh out of memory when the season script already
    held a copy."""
    keys = ["game_id", "iteration"] + (["Player", "Team"] if "Player" in keep.columns else [])
    cur = pd.read_parquet(dst, filters=[("game_id", "in", list(ids))], columns=keys + cols)
    new = keep[keys + cols]
    if len(cur) != len(new):
        return False
    a = cur.sort_values(keys)[cols].to_numpy(dtype=float)
    b = new.sort_values(keys)[cols].to_numpy(dtype=float)
    return bool(np.array_equal(a, b, equal_nan=True))


def _rewrite_with_overlay(dst, keep, ids):
    """Replace `ids`' rows in the parquet at `dst` with `keep`, via Arrow (about one extra copy of the
    file in memory instead of pandas' several), atomically. Returns nothing."""
    import pyarrow as pa
    import pyarrow.compute as pc
    import pyarrow.parquet as pq

    tbl = pq.read_table(dst)
    rest = tbl.filter(pc.invert(pc.is_in(tbl["game_id"], value_set=pa.array(list(ids)))))
    del tbl
    missing = [c for c in rest.schema.names if c not in keep.columns]
    if missing:
        raise ValueError(f"DFS parquet lacks season columns {missing}; refusing to overlay.")
    add = pa.Table.from_pandas(keep[rest.schema.names], preserve_index=False).cast(rest.schema.remove_metadata())
    out = pa.concat_tables([rest.replace_schema_metadata(None), add])
    del rest, add
    tmp = dst + ".tmp"
    pq.write_table(out, tmp)
    # Windows refuses the swap while another process (the running API) has dst open
    # for reading; those reads are short, so wait and try again.
    for attempt in range(24):
        try:
            os.replace(tmp, dst)
            return
        except PermissionError:
            if attempt == 23:
                raise
            time.sleep(5)


def sync_current_week(week, iterations=1000, year=SIM_YEAR, interim_dir=None, verbose=True):
    """See module docstring. Returns the list of replaced game_ids ([] = nothing to do)."""
    d = interim_dir or os.path.join(REPO_ROOT, "data", "interim")
    paths = {
        "games": (os.path.join(d, f"dfs_week_{week}_games.parquet"), os.path.join(d, f"sim_results_{year}_games.parquet")),
        "players": (os.path.join(d, f"dfs_week_{week}_players.parquet"), os.path.join(d, f"sim_results_{year}_players.parquet")),
    }
    for src, dst in paths.values():
        if not (os.path.exists(src) and os.path.exists(dst)):
            if verbose:
                print(f"dfs overlay: {src} or {dst} missing -- nothing to overlay.")
            return []
    replaced_all = []
    for kind, (src, dst) in paths.items():
        keep = pd.read_parquet(src, filters=[("iteration", "<", iterations)])
        ids = sorted(set(keep["game_id"]))
        if not ids:
            continue
        cols = ["away_score", "home_score"] if kind == "games" else             ["pYds", "rYds", "recYds", "pTD", "rTD", "recTD"]
        cols = [c for c in cols if c in keep.columns]
        if _already_synced(dst, keep, ids, cols):
            if verbose:
                print(f"dfs overlay: {kind} already match the DFS week {week} sims ({len(ids)} games).")
            continue
        _rewrite_with_overlay(dst, keep, ids)
        replaced_all = ids
        if verbose:
            print(f"dfs overlay: {kind} -- replaced {len(ids)} week {week} games with DFS sims "
                  f"(first {iterations} iterations) -> {dst}")
    return replaced_all


def matchup_rows_from_games(games_df):
    """games_df (iteration-level, any weeks) -> one row per game: away/home team,
    win % (away/home/tie) and average scores, unrounded."""
    return games_df.groupby("game_id").apply(
        lambda g: pd.Series({
            "away_team": g["away_team"].iloc[0],
            "home_team": g["home_team"].iloc[0],
            "away_win_pct": (g["away_score"] > g["home_score"]).mean() * 100,
            "home_win_pct": (g["home_score"] > g["away_score"]).mean() * 100,
            "tie_pct": (g["away_score"] == g["home_score"]).mean() * 100,
            "avg_away_score": g["away_score"].mean(),
            "avg_home_score": g["home_score"].mean(),
        }),
        include_groups=False,
    ).reset_index()


def dfs_matchup_stats(year, week, repo_root=REPO_ROOT):
    """Past-week matchup stats from the DFS side: {game_id: {away_win_pct, home_win_pct,
    tie_pct, avg_away_score, avg_home_score}}. Frozen JSON wins over the parquet."""
    out = {}
    pq = os.path.join(repo_root, "data", "interim", f"dfs_week_{week}_games.parquet")
    if os.path.exists(pq):
        for r in matchup_rows_from_games(pd.read_parquet(pq)).to_dict("records"):
            out[r["game_id"]] = {k: r[k] for k in ("away_win_pct", "home_win_pct", "tie_pct",
                                                    "avg_away_score", "avg_home_score")}
    fz = os.path.join(repo_root, "data", "frozen", str(year), f"week_{int(week):02d}", "sim_results.json")
    if os.path.exists(fz):
        with open(fz, encoding="utf-8") as f:
            for gid, g in json.load(f).get("games", {}).items():
                s = g.get("summary") or {}
                if "win_probability_away" not in s:
                    continue
                a, h = float(s["win_probability_away"]), float(s["win_probability_home"])
                out[gid] = {"away_win_pct": a, "home_win_pct": h, "tie_pct": max(0.0, round(100 - a - h, 2)),
                            "avg_away_score": float(s["away_avg_score"]), "avg_home_score": float(s["home_avg_score"])}
    return out


if __name__ == "__main__":
    from src.data_pipeline.current_week_v_0_1_0 import get_current_week
    wk = int(sys.argv[1]) if len(sys.argv) > 1 else get_current_week(SIM_YEAR)
    sync_current_week(wk)
