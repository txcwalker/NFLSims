"""
tests/test_dfs_week_overlay.py
==============================
# Status: live | 2026-11-06

Tests for scripts/simulation_runners/dfs_week_overlay.py -- the "one set of sims" rule:
the season cache's current-week games take the DFS sim rows, past weeks read the DFS
pre-kickoff snapshots. Tiny synthetic frames, no sims.

Run from repo root:  python -m pytest tests/test_dfs_week_overlay.py -v
"""
import json
import os
import sys

import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, ROOT)
sys.path.insert(0, os.path.join(ROOT, "scripts", "simulation_runners"))
from dfs_week_overlay import overlay_dfs_rows, sync_current_week, dfs_matchup_stats  # noqa: E402


def _games(gid, n, away, home, extra=False):
    df = pd.DataFrame({"iteration": range(n), "away_score": away, "home_score": home,
                       "game_id": gid, "away_team": "A", "home_team": "H"})
    if extra:
        df["sim_run_at"] = 123.0
    return df


def test_overlay_replaces_only_dfs_games_truncates_iterations_and_keeps_columns():
    season = pd.concat([_games("g1", 5, 10, 20), _games("g2", 5, 1, 2)], ignore_index=True)
    dfs = _games("g1", 12, 30, 7, extra=True)
    out, ids = overlay_dfs_rows(season, dfs, iterations=5)
    assert ids == ["g1"]
    assert list(out.columns) == list(season.columns)          # sim_run_at dropped, order kept
    g1, g2 = out[out.game_id == "g1"], out[out.game_id == "g2"]
    assert len(g1) == 5 and (g1.away_score == 30).all()          # DFS numbers, first 5 iterations only
    assert len(g2) == 5 and (g2.home_score == 2).all()           # untouched game


def test_overlay_without_dfs_rows_is_a_noop():
    season = _games("g1", 3, 1, 2)
    out, ids = overlay_dfs_rows(season, None, 3)
    assert ids == [] and out.equals(season)


def test_sync_current_week_writes_once_then_is_idempotent(tmp_path):
    d = str(tmp_path)
    season_g = pd.concat([_games("g1", 4, 10, 20), _games("g2", 4, 1, 2)], ignore_index=True)
    season_p = pd.DataFrame({"iteration": [0, 1, 0, 1], "game_id": ["g1", "g1", "g2", "g2"],
                             "Player": "x", "Team": "A", "pYds": 100.0, "rYds": 0.0, "recYds": 0.0,
                             "pTD": 0.0, "rTD": 0.0, "recTD": 0.0})
    dfs_p = season_p[season_p.game_id == "g1"].assign(pYds=250.0)
    season_g.to_parquet(os.path.join(d, "sim_results_2026_games.parquet"))
    season_p.to_parquet(os.path.join(d, "sim_results_2026_players.parquet"))
    _games("g1", 8, 31, 3, extra=True).to_parquet(os.path.join(d, "dfs_week_9_games.parquet"))
    dfs_p.to_parquet(os.path.join(d, "dfs_week_9_players.parquet"))

    assert sync_current_week(9, iterations=4, interim_dir=d, verbose=False) == ["g1"]
    g = pd.read_parquet(os.path.join(d, "sim_results_2026_games.parquet"))
    p = pd.read_parquet(os.path.join(d, "sim_results_2026_players.parquet"))
    assert (g[g.game_id == "g1"].away_score == 31).all() and len(g) == 8
    assert (p[p.game_id == "g1"].pYds == 250.0).all() and (p[p.game_id == "g2"].pYds == 100.0).all()

    before = os.path.getmtime(os.path.join(d, "sim_results_2026_games.parquet"))
    assert sync_current_week(9, iterations=4, interim_dir=d, verbose=False) == []   # nothing changed -> no rewrite
    assert os.path.getmtime(os.path.join(d, "sim_results_2026_games.parquet")) == before


def test_sync_missing_files_does_nothing(tmp_path):
    assert sync_current_week(9, interim_dir=str(tmp_path), verbose=False) == []


def test_past_week_stats_prefer_frozen_snapshot_over_parquet(tmp_path):
    root = str(tmp_path)
    os.makedirs(os.path.join(root, "data", "interim"))
    os.makedirs(os.path.join(root, "data", "frozen", "2026", "week_03"))
    _games("g1", 10, 20, 10).to_parquet(os.path.join(root, "data", "interim", "dfs_week_3_games.parquet"))
    frozen = {"games": {"g1": {"summary": {"win_probability_away": 40.0, "win_probability_home": 59.5,
                                           "away_avg_score": 17.0, "home_avg_score": 21.0}}}}
    with open(os.path.join(root, "data", "frozen", "2026", "week_03", "sim_results.json"), "w") as f:
        json.dump(frozen, f)
    s = dfs_matchup_stats(2026, 3, repo_root=root)["g1"]
    assert s["away_win_pct"] == 40.0 and s["home_win_pct"] == 59.5 and s["tie_pct"] == 0.5
    assert s["avg_home_score"] == 21.0                 # frozen wins; the parquet said away wins 100%


def test_past_week_stats_fall_back_to_parquet(tmp_path):
    root = str(tmp_path)
    os.makedirs(os.path.join(root, "data", "interim"))
    _games("g1", 10, 20, 10).to_parquet(os.path.join(root, "data", "interim", "dfs_week_3_games.parquet"))
    s = dfs_matchup_stats(2026, 3, repo_root=root)["g1"]
    assert s["away_win_pct"] == 100.0 and s["avg_away_score"] == 20.0
