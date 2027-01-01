"""FastAPI service bridging the React frontends and the simulation engine.

Exposes endpoints to compile team rosters/settings, apply in-memory scenario
overlays (target/carry/pressure/pace overrides with touchdown & carry
redistribution), dispatch vectorized Monte Carlo simulations via
ProcessPoolExecutor, and post-process results into DraftKings/FanDuel scoring
(averages, floors, ceilings, salaries) plus Vegas cover / over-under
frequencies.

Run via uvicorn (see start_backend_api.bat and AGENTS.md §3 for the port map).
Full design rationale (endpoints, multiprocessing notes): see app.md.
"""

import os
import re
import sys
import json
import glob
import math
import time
import zlib
import itertools
import functools
import hashlib
import threading
import numpy as np
import pandas as pd
import pulp
from typing import Dict, List, Any, Literal, Optional, Tuple, Union
from fastapi import FastAPI, HTTPException, Query, Body, BackgroundTasks
from fastapi.middleware.cors import CORSMiddleware
from fastapi.responses import JSONResponse
from pydantic import BaseModel, Field

# Try loading environment variables from .env
try:
    from dotenv import load_dotenv
    load_dotenv()
except ImportError:
    pass

from src.nfl_sim.batch import BatchSimulator, StatAggregator
from src.nfl_sim.scoring import calculate_fantasy_points
from src.nfl_sim.field_simulator import (build_field_sample, build_field_sample_matched,
                                      score_field_at_iteration, load_archetype_params)
import src.nfl_sim.field_simulator as field_simulator_module  # only its __file__, for the ETR field cache signature
from src.nfl_sim import showdown_field_model
from src.scrapers import dk_classic_slates
from src.scrapers.dk_scraper import (
    get_dk_salaries, get_dk_contests, get_dk_contest_payout, lookup_dk_contest, get_dk_slates, resolve_dk_salary,
    get_dk_showdown_slates, get_dk_showdown_salaries, resolve_main_slate_draft_group_id,
    get_main_slate_pin, load_prelock_salary_snapshot,
)
from src.api import portfolio_select
from src.ownership.heuristic import _ownership_soft_cap, _compute_ownership, _compute_showdown_ownership
from src.ownership.model_inference import predict_classic_ownership, predict_showdown_ownership
from src.api import optimizer_store
from src.api import etr_projections
from src.api import etr_field_cache
from src.api import workspace_store
from src.api import paper_store
from src.api import post_mortem
from src.api import player_leaderboard
from src.api import sim_replay_store
from src.api import account_store
from src.api import actual_bankroll, actual_bankroll_charts
from src.api import cash_pool_store
from src.api import week_freeze
from src.api import injury_report_job
from src.data_pipeline.week_availability import name_key, unavailable_players
from src.data_pipeline.dk_roster_check import run_check as run_roster_check
from src.api.lineup_stats import (
    get_default_payout_structure as _get_default_payout_structure,
    compute_lineup_field_stats_batch as _compute_lineup_field_stats_batch,
)
from src.data_pipeline.current_week_v_0_1_0 import get_current_week
from src.data_pipeline.vegas_lines_refresh import refresh_vegas_lines
from src.evaluation.game_line_eval import (build_eval as build_game_lines_eval,
                                           summarize as summarize_game_lines,
                                           running_by_week as running_game_lines)
from src.evaluation.player_proj_eval import (build_player_eval, summarize_players,
                                             ALL_STATS as PLAYER_EVAL_STATS,
                                             STAT_LABELS as PLAYER_STAT_LABELS,
                                             POS_STATS as PLAYER_POS_STATS)
from src.evaluation.player_actuals import (refresh_player_actuals,
                                           cache_path as player_actuals_cache_path)
from src.evaluation.rankings_eval import (build_rankings_eval, summarize_rankings,
                                          FORMATS as RANKING_FORMATS,
                                          FORMAT_LABELS as RANKING_FORMAT_LABELS)
from src.evaluation.season_rankings import snapshot_summary as season_snapshot_summary
from src.evaluation import cash_lineup_eval, tournament_pool_eval, contest_structure, rake_payers
from src.evaluation import sim_thinking
from src.evaluation.prop_markets import build_week_props, SIM_COLUMNS as PROP_SIM_COLUMNS
from src.data_pipeline.polymarket_us_client import fetch_events_for_games
from src.evaluation.game_line_eval import _kickoff_ts as kickoff_ts_eval

# Positional (chess-style) evaluator — lazily constructed singleton so the heavy
# WP/EP model loads + KEP curve build happen once, not per request.
_POSITIONAL_EVALUATOR = None

def get_positional_evaluator():
    """Returns the process-wide PositionalEvaluator, building it on first use."""
    global _POSITIONAL_EVALUATOR
    if _POSITIONAL_EVALUATOR is None:
        from src.nfl_sim.nfl_positional_evaluator import PositionalEvaluator
        _POSITIONAL_EVALUATOR = PositionalEvaluator()
    return _POSITIONAL_EVALUATOR

# Default impartial matchup for roster-agnostic slider evaluations. The positional
# evaluator measures situational value, not roster talent (see AGENTS.md), so the
# slider tool defaults to a fixed neutral matchup unless teams are supplied.
DEFAULT_OFF_TEAM = "KC"
DEFAULT_DEF_TEAM = "BUF"

def weighted_quantile(values, quantiles, sample_weight=None):
    values = np.array(values)
    quantiles = np.array(quantiles)
    if sample_weight is None:
        sample_weight = np.ones(len(values))
    sample_weight = np.array(sample_weight)
    
    sorter = np.argsort(values)
    values = values[sorter]
    sample_weight = sample_weight[sorter]
    
    weighted_quantiles = np.cumsum(sample_weight) - 0.5 * sample_weight
    weighted_quantiles /= np.sum(sample_weight)
    return np.interp(quantiles, weighted_quantiles, values)

app = FastAPI(title="NFLSims Week-to-Week Simulator API", version="0.2.0")

# Enable CORS for both React frontends (DFS site: 5173, strategy site: 5174)
allowed_origins = os.environ.get(
    "ALLOWED_ORIGINS",
    "http://localhost:5173,http://127.0.0.1:5173,http://localhost:5174,http://127.0.0.1:5174"
).split(",")

app.add_middleware(
    CORSMiddleware,
    allow_origins=allowed_origins,
    allow_credentials=True,
    allow_methods=["*"],
    allow_headers=["*"],
)

@app.middleware("http")
async def no_store_cache_headers(request, call_next):
    """Every /api/* response reflects data that changes underneath it (DK
    salaries, live sim caches) on a timescale the browser's own HTTP cache
    has no way to know about. Without this, a GET to an unchanged URL (e.g.
    switching slates and back) can silently replay a stale response instead
    of re-hitting the server -- caught live during DK integration testing,
    where a browser reload kept re-displaying a salary from several backend
    restarts ago purely because the URL hadn't changed."""
    response = await call_next(request)
    response.headers["Cache-Control"] = "no-store"
    return response

# -------------------------------------------------------------------------
# PATH RESOLUTION & DATA LOADERS
# -------------------------------------------------------------------------
BASE_DIR = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

# scripts/roster_management and scripts/simulation_runners are flat modules
# (no __init__.py -- same convention those scripts already use for their own
# peer imports), added here so POST /api/dfs/roster_status below can call
# apply_team_week_overrides()/build_team_week_rows()/resim_games() in-process
# instead of shelling out -- this codebase already removed a subprocess-based
# solver from a request path because it "occasionally hung, dominating the
# endpoint" (see the CBC ILP solver notes), so a live-triggered roster
# recompute + resim follows the same in-process-import precedent instead.
for _scripts_dir in (os.path.join(BASE_DIR, "scripts", "roster_management"),
                     os.path.join(BASE_DIR, "scripts", "simulation_runners")):
    if _scripts_dir not in sys.path:
        sys.path.insert(0, _scripts_dir)
from apply_team_week_overrides_v_0_1_0 import apply_team_week_overrides  # noqa: E402
from roster_feed_v_0_1_0 import read_rows as roster_read_rows, write_rows as roster_write_rows, match_key as roster_match_key  # noqa: E402
from resim_games_2026 import resim_games  # noqa: E402
from sim_run_status import read_run_marker as read_sim_run_marker, run_marker as sim_run_marker  # noqa: E402
from build_week_overrides_v_0_1_0 import build_team_week_rows  # noqa: E402
import injury_apply  # noqa: E402
from dfs_status_ledger import load_ledger as load_dfs_ledger, save_ledger as save_dfs_ledger, record_toggle as record_dfs_toggle  # noqa: E402

# DFS site is scoped to 2026 Weeks 1-2 for now (see /api/weeks below) -- those
# are the only weeks with real DraftKings salaries live (get_dk_salaries()) and
# the only ones currently relevant to a pre-season dev build.
SCHEDULE_CSV_PATH = os.path.join(BASE_DIR, "data", "external", "schedule_2026.csv")
TEAM_COACHES_PATH = os.path.join(BASE_DIR, "data", "dna", "team_to_coach_2026.json")
COACH_DNA_PATH = os.path.join(BASE_DIR, "data", "dna", "coach_dna.json")
GAMES_CACHE_PATH = os.path.join(BASE_DIR, "data", "interim", "sim_results_2026_games.parquet")
PLAYERS_CACHE_PATH = os.path.join(BASE_DIR, "data", "interim", "sim_results_2026_players.parquet")

# Pre-load cached simulation data into memory and reload if files are updated on disk
ALL_GAMES_CACHED = None
ALL_PLAYERS_CACHED = None
LAST_LOADED_TIME_GAMES = 0.0
LAST_LOADED_TIME_PLAYERS = 0.0
WEEK_PROJECTIONS_CACHE = {}
# cache_key -> the _dfs_week_input_mtime() token in effect when that entry was
# computed, so a stale entry (rerun sim / injury update since) is detected
# and recomputed instead of served forever for the life of the process.
WEEK_PROJECTIONS_CACHE_FRESHNESS: Dict[tuple, float] = {}
# Per-(week,year,draft_group_id) lock so concurrent /api/week_projections callers
# wait for the first computation instead of each kicking off their own optimal-
# lineup solve. Same stampede failure mode as WEEK_SIM_RESULTS_CACHE below (see
# WORKLOG 2026-09-09/2026-09-13) -- even the exact MILP solve
# (solve_optimal_lineup_milp) used for OPTIMAL_LINEUP_SAMPLE_ITERATIONS below
# costs real time per call, so a handful of concurrent cold hits (the frontend
# fires one request per draft_group_id variant on load) would otherwise each
# kick off their own redundant sample.
_WEEK_PROJECTIONS_LOCKS: Dict[tuple, "threading.Lock"] = {}
_week_projections_locks_guard = threading.Lock()
# Live-request fallback sample size for optimal_pct, used only when
# scripts/simulation_runners/compute_optimal_pct_2026.py hasn't been run yet
# for this week (that script solves every iteration offline instead of
# sampling -- see its use below). 50 keeps a cold solve to a few seconds with
# the exact MILP solver.
OPTIMAL_LINEUP_SAMPLE_ITERATIONS = 50

# game_id -> sub-dataframe lookups, rebuilt whenever the parquet caches reload.
# run_simulation()'s cache-hit path used to filter the full ~11M-row players
# cache with a linear `== game_id` scan on every single call (~1s each, the
# dominant non-optimizer cost per /api/week_sim_results profiling) — these
# dicts turn that into an O(1) lookup instead.
GAMES_BY_GAME_ID = {}
PLAYERS_BY_GAME_ID = {}

# In-memory + disk cache for /api/week_sim_results — see that endpoint for details.
WEEK_SIM_RESULTS_CACHE = {}
# Same staleness guard as WEEK_PROJECTIONS_CACHE_FRESHNESS above.
WEEK_SIM_RESULTS_CACHE_FRESHNESS: Dict[tuple, float] = {}
# Per-(week,year) lock so concurrent /api/week_sim_results callers wait for the
# first computation instead of each kicking off their own full 16-game re-sim.
# This is a genuinely expensive endpoint (minutes when starters don't match the
# season parquet) and the frontend + its retries hammer it on every page load;
# without this, a handful of concurrent cold hits saturate every CPU and none
# ever finish. See WORKLOG 2026-09-09.
_WEEK_SIM_LOCKS: Dict[tuple, "threading.Lock"] = {}
_week_sim_locks_guard = threading.Lock()

# DFS-specific per-week simulation cache (2026-09-04) — separate from
# ALL_GAMES_CACHED/ALL_PLAYERS_CACHED, which hold the SEASON-LONG sim (every
# player at their healthy, "if everyone's available" usage). A week's real
# availability (IR/PUP/suspensions/etc., see data/overrides/2026/week_NN/)
# is compiled into its own roster tree (data/current_rosters/dfs/) by
# apply_team_week_overrides_v_0_1_0.py and simulated by
# scripts/simulation_runners/run_week_sim_2026.py into
# data/interim/dfs_week_{N}_players.parquet — get_week_projections() below
# prefers that file when it exists, so DFS projections reflect the week's
# actual injury news instead of a slice of the season-long average.
DFS_WEEK_PLAYERS_CACHE: Dict[int, Any] = {}     # week -> (mtime, DataFrame)
# week -> (players_mtime, games_mtime, {game_id: (games_df_slice, players_df_slice)})
# Lets run_simulation() serve a whole week straight from the DFS-week parquet
# (which was simulated from data/current_rosters/dfs/, so its starters match
# the week's real availability by construction) instead of live-re-simming
# every game whose starters differ from the season-long "everyone healthy"
# parquet. See _compute_week_sim_results / SimulationRequest.use_dfs_week.
DFS_WEEK_BY_GAME_ID: Dict[int, Tuple[float, float, Dict[str, Tuple[Any, Any]]]] = {}


def _get_dfs_week_players(week: int):
    """Loads (and mtime-based-reloads) data/interim/dfs_week_{week}_players.parquet
    if it exists. Returns None if there is no DFS-specific sim for this week
    yet — callers should fall back to slicing the season-long cache."""
    path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet")
    if not os.path.exists(path):
        return None
    mtime = os.path.getmtime(path)
    cached = DFS_WEEK_PLAYERS_CACHE.get(week)
    if cached is not None and cached[0] == mtime:
        return cached[1]
    df = pd.read_parquet(path)
    DFS_WEEK_PLAYERS_CACHE[week] = (mtime, df)
    return df


def _build_week_trial_scores(week: Optional[int], teams: set) -> Tuple[Dict[tuple, np.ndarray], int, str]:
    """Per-player, iteration-aligned dk_score arrays for ONE week's slate --
    the "real sim draws" the classic optimizer grades lineups (and the field)
    against.

    Inputs:
        week  (int|None) -- the slate's week (OptimizeRequest.week).
        teams (set[str]) -- teams present in the request's player pool; rows
              for other teams are skipped.
    Outputs (to /api/optimize's grading block):
        trial_map  {(name, team, pos): np.ndarray[n_iter]} -- arr[k] is that
                   player's dk_score in slate-wide sim iteration k. DST rows are
                   also keyed as ("{team} DST", team, "DST") and
                   ("Defense", team, "DST"), matching the frontend's payloads.
        n_iter     (int) -- iterations in the source (10,000 or 1,000 today;
                   read from the data, never assumed).
        source     (str) -- 'dfs_week_{N}' | 'season_parquet_week_{N}' | 'none'.

    Purpose: replaces an older inline build that grouped the SEASON-LONG
    parquet by (Player, Team, Pos) with no week filter -- concatenating a
    player's 17 games x 1000 iterations and then indexing 0-999 into that
    17,000-row array, so "iteration k" was really a mix of early iterations
    against different opponents (found 2026-09-23). Preference order mirrors
    get_week_projections(): the week's DFS-specific sim (real injury news)
    first, else the season-long parquet restricted to THIS week's game_ids,
    else nothing (callers fall back to synthetic draws rather than
    wrong-week ones).

    Tricky bit: arrays are filled by the iteration column itself
    (arr[iterations] = scores), not by sorted row order, so array index ==
    iteration id even if a file ever skipped or reordered iterations -- that
    is what lets a Game Distribution box-select (which sends raw iteration
    ids) index straight into these arrays.
    """
    if week is None:
        return {}, 0, 'none'
    df = _get_dfs_week_players(week)
    source = f'dfs_week_{week}'
    if df is None or df.empty:
        source = f'season_parquet_week_{week}'
        df = None
        if ALL_PLAYERS_CACHED is not None and os.path.exists(SCHEDULE_CSV_PATH):
            sched = pd.read_csv(SCHEDULE_CSV_PATH)
            week_ids = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]["game_id"].unique()
            df = ALL_PLAYERS_CACHED[ALL_PLAYERS_CACHED["game_id"].isin(week_ids)]
    if df is None or df.empty:
        return {}, 0, 'none'

    if source == f'dfs_week_{week}':
        # The DFS week's sim only changes when its parquet is re-simmed, and
        # _get_dfs_week_players returns the SAME DataFrame object until then,
        # so the all-teams map is built once per (re)load instead of once per
        # request (was 1.6-7 s each, paid by both optimizer steps). Callers
        # only read these arrays (indexing/scaling makes copies) -- never
        # mutate them in place.
        with _WEEK_TRIAL_MAP_LOCK:
            hit = WEEK_TRIAL_MAP_CACHE.get(week)
            if hit is None or hit[0] is not df:
                full_map, full_n = _trial_map_from_df(df)
                WEEK_TRIAL_MAP_CACHE[week] = hit = (df, full_map, full_n)
        trial_map = {k: v for k, v in hit[1].items() if k[1] in teams}
        if not trial_map:
            return {}, 0, 'none'
        return trial_map, hit[2], source

    df = df[df["Team"].isin(teams)]
    if df.empty:
        return {}, 0, 'none'
    trial_map, n_iter = _trial_map_from_df(df)
    return trial_map, n_iter, source


# week -> (the DataFrame the map was built from, {(name, team, pos): arr}, n_iter).
# Identity-checked against _get_dfs_week_players' mtime-reloaded frame, so a
# re-simmed parquet invalidates it automatically. One week at a time is typical.
WEEK_TRIAL_MAP_CACHE: Dict[int, tuple] = {}
_WEEK_TRIAL_MAP_LOCK = threading.Lock()


def _trial_map_from_df(df) -> Tuple[Dict[tuple, np.ndarray], int]:
    """Inputs: sim player rows (Player, Team, Pos, iteration, dk_score).
    Output: ({(name, team, pos): np.ndarray[n_iter]}, n_iter) -- see
    _build_week_trial_scores for the key conventions (DST aliases) and why arrays
    are filled by the iteration column rather than row order."""
    n_iter = int(df["iteration"].max()) + 1
    trial_map: Dict[tuple, np.ndarray] = {}
    for (player_name, team_name, pos_name), group in df.groupby(["Player", "Team", "Pos"]):
        arr = np.zeros(n_iter, dtype=float)
        arr[group["iteration"].values.astype(int)] = group["dk_score"].values
        if pos_name == "DST":
            trial_map[(f"{team_name} DST", team_name, pos_name)] = arr
            trial_map[("Defense", team_name, pos_name)] = arr
        else:
            trial_map[(player_name, team_name, pos_name)] = arr
    return trial_map, n_iter


def _dfs_week_input_mtime(week: int, year: int) -> float:
    """Max mtime across this week's DFS-specific sim parquet + every current
    roster file, for staleness-checking an IN-MEMORY response cache (as
    opposed to _get_dfs_week_players' own mtime check, which only protects
    its own DataFrame cache -- a downstream response cache keyed by
    (week, year, ...) that never re-consults that DataFrame after its first
    populate would otherwise keep serving pre-rerun numbers, e.g. an injury
    update, for the life of the server process. Same signal
    _compute_week_sim_results' disk-JSON path already checks; this extends
    the same check to the in-memory cache-hit path, which previously skipped
    it entirely (found 2026-09-16 -- a rerun after marking players out
    correctly regenerated the parquet but the site kept serving the old
    numbers until the process was restarted)."""
    paths = [
        os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet"),
        os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_games.parquet"),
        # compute_optimal_pct_2026.py's output -- feeds optimal_pct into this
        # same response (see get_week_projections), so a batch rerun of that
        # script must invalidate this cache too, not just the sim parquets.
        os.path.join(BASE_DIR, "data", "interim", f"week_{week}_optimal_pct.json"),
    ]
    roster_glob = os.path.join(BASE_DIR, "data", "current_rosters", "**", f"*_traits_{year}.json")
    mtimes = [os.path.getmtime(p) for p in paths if os.path.exists(p)]
    mtimes += [os.path.getmtime(p) for p in glob.glob(roster_glob, recursive=True)]
    return max(mtimes, default=0.0)


def _get_dfs_week_by_game_id(week: int) -> Optional[Dict[str, Tuple[Any, Any]]]:
    """{game_id: (games_df_slice, players_df_slice)} for a week's DFS-specific
    sim, or None if either parquet is missing. mtime-reloaded like the others.
    Same column schema as GAMES_BY_GAME_ID / PLAYERS_BY_GAME_ID, so a slice
    drops straight into run_simulation()'s cache-hit path."""
    p_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet")
    g_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_games.parquet")
    if not (os.path.exists(p_path) and os.path.exists(g_path)):
        return None
    p_mtime, g_mtime = os.path.getmtime(p_path), os.path.getmtime(g_path)
    cached = DFS_WEEK_BY_GAME_ID.get(week)
    if cached is not None and cached[0] == p_mtime and cached[1] == g_mtime:
        return cached[2]
    players = pd.read_parquet(p_path)
    games = pd.read_parquet(g_path)
    g_by_id = {gid: df for gid, df in games.groupby("game_id")}
    p_by_id = {gid: df for gid, df in players.groupby("game_id")}
    by_game = {gid: (g_by_id[gid], p_by_id.get(gid, pd.DataFrame())) for gid in g_by_id}
    DFS_WEEK_BY_GAME_ID[week] = (p_mtime, g_mtime, by_game)
    return by_game

# In-memory cache of built field samples (see src/nfl_sim/field_simulator.py),
# keyed by (week, draft_group_id). Built once inside get_week_sim_results()
# (expensive -- K archetype-weighted lineups), then reused by both
# /api/field_sample (inspection) and /api/optimize (scoring against it) so
# repeated small optimizer edits don't pay the field-construction cost again
# -- see the implementation plan's "build/score cache split".
FIELD_SAMPLE_CACHE: Dict[Tuple[int, Optional[int]], Dict[str, Any]] = {}

# Synthetic field size for both optimizers' EV/ITM/Top% math. Comparing against
# an actual 50k+-entry field isn't tractable per request, so lineups are ranked
# against this sample and lineup_stats.rank_value_tables works out where that
# lands in the real `total_entries` contest.
# Benchmarked on this machine: field CONSTRUCTION (one-time per week, then
# cached in FIELD_SAMPLE_CACHE) scales ~2.6ms/lineup for the archetype
# builder (K=5,000 -> ~13s once). RANKING takes ~3s for 500 lineups at K=5,000
# (2026-12-08). The older ranking code hit a memory cliff at K=20,000; the
# current one has not been timed there.
FIELD_SAMPLE_K = 5000

# Full-response cache for /api/simulate, keyed on the exact request parameters
# (see build_simulate_cache_key). The expensive part of this endpoint isn't the
# Monte Carlo simulation itself (that's already served from ALL_GAMES_CACHED/
# ALL_PLAYERS_CACHED when available) — it's the per-iteration DFS optimal-lineup
# solve that runs unconditionally afterward, once per simulated iteration
# (up to 10,000 times). That reran identically every time a user just switched
# back to a game with unchanged settings. This cache makes repeat requests with
# identical inputs instant; any actual change to inputs produces a new key and
# computes fresh. Cleared whenever the underlying simulation cache reloads.
SIMULATE_RESPONSE_CACHE = {}


def build_simulate_cache_key(req: "SimulationRequest") -> str:
    """Canonical, order-independent key for the full simulate request — used to
    cache the complete computed response (see SIMULATE_RESPONSE_CACHE)."""
    team_overrides_sorted = {
        team: req.team_overrides[team].dict() for team in sorted(req.team_overrides.keys())
    }
    player_overrides_sorted = sorted(
        (po.dict() for po in req.player_overrides),
        key=lambda d: (d.get("team", ""), d.get("name", ""))
    )
    payload = {
        "away_team": req.away_team,
        "home_team": req.home_team,
        "year": req.year,
        "iterations": req.iterations,
        "spread_override": req.spread_override,
        "total_override": req.total_override,
        "apply_weighting": req.apply_weighting,
        "team_overrides": team_overrides_sorted,
        "player_overrides": player_overrides_sorted,
        "use_dfs_week": req.use_dfs_week,
        # Version of the DFS week's sim inputs (parquet + optimal_pct + roster
        # files). This cache is otherwise only cleared when the SEASON-LONG
        # parquet reloads, and the player overrides above come from
        # season-long shares -- so an injury toggle + resim_games_2026.py
        # rerun produced an identical key and served the pre-resim response
        # (2026-09-27: DJ Moore flipped to active, BUF resimmed, but
        # week_sim_results kept the Moore-out projections -- Moore missing,
        # Shakir inflated -- and baked them into week_3_sim_results.json).
        "dfs_week_version": (_dfs_week_input_mtime(req.use_dfs_week, req.year)
                             if req.use_dfs_week else None),
    }
    return json.dumps(payload, sort_keys=True, default=str)

def reload_cache_if_changed():
    global ALL_GAMES_CACHED, ALL_PLAYERS_CACHED, LAST_LOADED_TIME_GAMES, LAST_LOADED_TIME_PLAYERS, WEEK_PROJECTIONS_CACHE, WEEK_SIM_RESULTS_CACHE, GAMES_BY_GAME_ID, PLAYERS_BY_GAME_ID
    reloaded = False
    
    if os.path.exists(GAMES_CACHE_PATH):
        mtime = os.path.getmtime(GAMES_CACHE_PATH)
        if ALL_GAMES_CACHED is None or mtime > LAST_LOADED_TIME_GAMES:
            try:
                print(f"Reloading games cache from disk (mtime={mtime})...")
                ALL_GAMES_CACHED = pd.read_parquet(GAMES_CACHE_PATH)
                LAST_LOADED_TIME_GAMES = mtime
                reloaded = True
            except Exception as e:
                print(f"Error reloading games cache: {e}")
                
    if os.path.exists(PLAYERS_CACHE_PATH):
        mtime = os.path.getmtime(PLAYERS_CACHE_PATH)
        if ALL_PLAYERS_CACHED is None or mtime > LAST_LOADED_TIME_PLAYERS:
            try:
                print(f"Reloading players cache from disk (mtime={mtime})...")
                ALL_PLAYERS_CACHED = pd.read_parquet(PLAYERS_CACHE_PATH)
                LAST_LOADED_TIME_PLAYERS = mtime
                reloaded = True
            except Exception as e:
                print(f"Error reloading players cache: {e}")

    if reloaded:
        WEEK_PROJECTIONS_CACHE.clear()
        WEEK_PROJECTIONS_CACHE_FRESHNESS.clear()
        SIMULATE_RESPONSE_CACHE.clear()
        WEEK_SIM_RESULTS_CACHE.clear()
        WEEK_SIM_RESULTS_CACHE_FRESHNESS.clear()
        if ALL_GAMES_CACHED is not None:
            GAMES_BY_GAME_ID = {gid: df for gid, df in ALL_GAMES_CACHED.groupby("game_id")}
        if ALL_PLAYERS_CACHED is not None:
            PLAYERS_BY_GAME_ID = {gid: df for gid, df in ALL_PLAYERS_CACHED.groupby("game_id")}
        print("Cleared week projections, simulate response, and week sim results caches due to data reload.")

# Initial load on startup
reload_cache_if_changed()

# -------------------------------------------------------------------------
# 2026 SEASON REPORTS (frontend_analysis Season2026 page)
# -------------------------------------------------------------------------
# Read-only pass-through of the report files scripts/simulation_runners/
# generate_*_2026.py and run_full_season_sim_2026.py already produce --
# no new computation here, same mtime-gated reload pattern as
# reload_cache_if_changed() above, kept in its own cache/globals so a 2025
# cache reload never has to know about 2026 report files or vice versa.
SEASON2026_DIR = os.path.join(BASE_DIR, "docs", "reports")
SEASON2026_PATHS = {
    "standings": os.path.join(SEASON2026_DIR, "season_summaries_2026.csv"),
    "team_stats": os.path.join(SEASON2026_DIR, "team_stats_2026.csv"),
    "leaders": os.path.join(SEASON2026_DIR, "season_leaders_2026.json"),
    "matchups": os.path.join(SEASON2026_DIR, "matchup_win_probabilities_2026.json"),
    "teams": os.path.join(SEASON2026_DIR, "2026", "teams_data.json"),
    # Projected seeding / draft odds from N whole-season Monte Carlos with the NFL.com tiebreakers
    # (scripts/simulation_runners/build_rest_of_season_picture_2026.py).
    "picture": os.path.join(SEASON2026_DIR, "rest_of_season_picture_2026.json"),
}
SEASON2026_CACHE: Dict[str, Any] = {}
SEASON2026_MTIMES: Dict[str, float] = {}


def reload_season2026_cache_if_changed():
    for key, path in SEASON2026_PATHS.items():
        if not os.path.exists(path):
            continue
        mtime = os.path.getmtime(path)
        if key in SEASON2026_MTIMES and mtime <= SEASON2026_MTIMES[key]:
            continue
        try:
            if path.endswith(".csv"):
                SEASON2026_CACHE[key] = pd.read_csv(path).to_dict("records")
            else:
                with open(path, "r", encoding="utf-8") as f:
                    SEASON2026_CACHE[key] = json.load(f)
            SEASON2026_MTIMES[key] = mtime
            print(f"Loaded 2026 season report '{key}' from {path} (mtime={mtime})")
        except Exception as e:
            print(f"Error loading 2026 season report '{key}': {e}")


reload_season2026_cache_if_changed()


@app.get("/api/season2026/standings")
def get_season2026_standings():
    reload_season2026_cache_if_changed()
    if "standings" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="season_summaries_2026.csv not found -- run run_full_season_sim_2026.py first.")
    return SEASON2026_CACHE["standings"]


@app.get("/api/season2026/team-stats")
def get_season2026_team_stats():
    reload_season2026_cache_if_changed()
    if "team_stats" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="team_stats_2026.csv not found -- run generate_team_stats_2026.py first.")
    return SEASON2026_CACHE["team_stats"]


@app.get("/api/season2026/leaders")
def get_season2026_leaders():
    reload_season2026_cache_if_changed()
    if "leaders" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="season_leaders_2026.json not found -- run generate_season_leaders_2026.py first.")
    return SEASON2026_CACHE["leaders"]


@app.get("/api/season2026/matchups")
def get_season2026_matchups():
    reload_season2026_cache_if_changed()
    if "matchups" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="matchup_win_probabilities_2026.json not found -- run generate_matchup_win_probabilities_2026.py first.")
    return SEASON2026_CACHE["matchups"]


@app.get("/api/season2026/teams")
def get_season2026_teams():
    reload_season2026_cache_if_changed()
    if "teams" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="teams_data.json not found -- run run_full_season_sim_2026.py first.")
    return SEASON2026_CACHE["teams"]


@app.get("/api/season2026/picture")
def get_season2026_picture():
    """Projected playoff picture + draft order (odds per team, most likely field, projected
    draft) for the Rest of Season page's Playoff Picture / Draft Order tabs."""
    reload_season2026_cache_if_changed()
    if "picture" not in SEASON2026_CACHE:
        raise HTTPException(status_code=404, detail="rest_of_season_picture_2026.json not found -- run refresh_rest_of_season_2026.py first.")
    return SEASON2026_CACHE["picture"]


# -------------------------------------------------------------------------
# 2026 CURRENT SEASON (frontend_analysis "Current Season" page) -- real,
# actual stats to date, as opposed to SEASON2026_* above (fully hypothetical
# / additive-projected "Rest of Season" reports). Same read-only pass-
# through + mtime-gated reload pattern, pointed at the report files
# scripts/simulation_runners/build_actual_season_stats_2026.py writes.
# -------------------------------------------------------------------------
SEASON2026_CURRENT_DIR = os.path.join(BASE_DIR, "docs", "reports", "season_actuals_2026")
SEASON2026_CURRENT_PATHS = {
    "standings": os.path.join(SEASON2026_CURRENT_DIR, "standings.csv"),
    "team_stats": os.path.join(SEASON2026_CURRENT_DIR, "team_stats.csv"),
    "leaders": os.path.join(SEASON2026_CURRENT_DIR, "leaders.json"),
    "teams": os.path.join(SEASON2026_CURRENT_DIR, "teams_data.json"),
    "playoff_picture": os.path.join(SEASON2026_CURRENT_DIR, "playoff_picture.json"),
    "draft_order": os.path.join(SEASON2026_CURRENT_DIR, "draft_order.json"),
}
SEASON2026_CURRENT_CACHE: Dict[str, Any] = {}
SEASON2026_CURRENT_MTIMES: Dict[str, float] = {}


def reload_season2026_current_cache_if_changed():
    for key, path in SEASON2026_CURRENT_PATHS.items():
        if not os.path.exists(path):
            continue
        mtime = os.path.getmtime(path)
        if key in SEASON2026_CURRENT_MTIMES and mtime <= SEASON2026_CURRENT_MTIMES[key]:
            continue
        try:
            if path.endswith(".csv"):
                SEASON2026_CURRENT_CACHE[key] = pd.read_csv(path).to_dict("records")
            else:
                with open(path, "r", encoding="utf-8") as f:
                    SEASON2026_CURRENT_CACHE[key] = json.load(f)
            SEASON2026_CURRENT_MTIMES[key] = mtime
            print(f"Loaded Current Season report '{key}' from {path} (mtime={mtime})")
        except Exception as e:
            print(f"Error loading Current Season report '{key}': {e}")


reload_season2026_current_cache_if_changed()


@app.get("/api/season2026/current/standings")
def get_season2026_current_standings():
    reload_season2026_current_cache_if_changed()
    if "standings" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="standings.csv not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["standings"]


@app.get("/api/season2026/current/team-stats")
def get_season2026_current_team_stats():
    reload_season2026_current_cache_if_changed()
    if "team_stats" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="team_stats.csv not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["team_stats"]


@app.get("/api/season2026/current/leaders")
def get_season2026_current_leaders():
    reload_season2026_current_cache_if_changed()
    if "leaders" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="leaders.json not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["leaders"]


@app.get("/api/season2026/current/teams")
def get_season2026_current_teams():
    reload_season2026_current_cache_if_changed()
    if "teams" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="teams_data.json not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["teams"]


_CURRENT_SEASON_REFRESH_LOCK = threading.Lock()


def _current_season_updated_at() -> Optional[float]:
    """Epoch seconds the Current Season reports were last rebuilt (standings.csv mtime)."""
    p = SEASON2026_CURRENT_PATHS["standings"]
    return os.path.getmtime(p) if os.path.exists(p) else None


@app.get("/api/season2026/current/status")
def get_season2026_current_status():
    """Current NFL week (shown in both season pages' headers), when the Current Season
    reports were last rebuilt, when the Rest of Season sim reports were last written
    (`sim_updated_at`), and whether a rebuild is running."""
    sim_path = SEASON2026_PATHS["standings"]
    return {
        "current_week": get_current_week(2026),
        "updated_at": _current_season_updated_at(),
        "sim_updated_at": os.path.getmtime(sim_path) if os.path.exists(sim_path) else None,
        "running": _CURRENT_SEASON_REFRESH_LOCK.locked(),
    }


@app.post("/api/season2026/current/refresh")
def post_season2026_current_refresh():
    """Rebuild every Current Season report from real results (standings + form columns,
    playoff picture, draft order, leaders, team stats, teams) -- the button on the
    Current Season page. Runs scripts/simulation_runners/build_actual_season_stats_2026.py
    in-process (~5 s: re-downloads nflverse weekly stats, falls back to the cached
    copy offline). One rebuild at a time; a second click while one runs gets 409."""
    if not _CURRENT_SEASON_REFRESH_LOCK.acquire(blocking=False):
        raise HTTPException(status_code=409, detail="A Current Season rebuild is already running.")
    try:
        import importlib
        builder = importlib.import_module("build_actual_season_stats_2026")
        builder.build()
        reload_season2026_current_cache_if_changed()
        return {"updated_at": _current_season_updated_at(), "running": False}
    except Exception as e:  # noqa: BLE001 -- surface source/network failures to the UI
        raise HTTPException(status_code=502, detail=f"Current Season rebuild failed: {e}")
    finally:
        _CURRENT_SEASON_REFRESH_LOCK.release()


@app.get("/api/season2026/current/playoff-picture")
def get_season2026_current_playoff_picture():
    """Seeds 1-7 per conference "if the season ended today" (NFL.com tiebreakers,
    src/standings/tiebreakers.py), built by build_actual_season_stats_2026.py."""
    reload_season2026_current_cache_if_changed()
    if "playoff_picture" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="playoff_picture.json not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["playoff_picture"]


@app.get("/api/season2026/current/draft-order")
def get_season2026_current_draft_order():
    """Draft order "if the season ended today" (worst record first, NFL.com tiebreakers)."""
    reload_season2026_current_cache_if_changed()
    if "draft_order" not in SEASON2026_CURRENT_CACHE:
        raise HTTPException(status_code=404, detail="draft_order.json not found -- run build_actual_season_stats_2026.py first.")
    return SEASON2026_CURRENT_CACHE["draft_order"]


@app.get("/api/season2026/current/matchups")
def get_season2026_current_matchups():
    """Current week's matchup(s), simmed via the same per-week DFS roster
    tree the DFS site uses (run_week_sim_2026.py's dfs_week_{week}_games
    parquet) -- NOT the season-long file, since the current week's real
    injury/availability news isn't reflected in the season-long "everyone
    healthy" cache the way it is in the DFS-specific weekly sim."""
    week = get_current_week(2026)
    games_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_games.parquet")
    if not os.path.exists(games_path):
        raise HTTPException(
            status_code=404,
            detail=(f"No DFS week sim found for week {week} -- run "
                    f"apply_team_week_overrides_v_0_1_0.py {week} then run_week_sim_2026.py {week} first."),
        )
    games_df = pd.read_parquet(games_path)
    sched = pd.read_csv(SCHEDULE_CSV_PATH)
    sched = sched[sched["game_type"] == "REG"][["game_id", "week", "spread_line", "total_line", "away_moneyline", "home_moneyline"]]

    win_pct = games_df.groupby("game_id").apply(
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

    merged = win_pct.merge(sched, on="game_id", how="left").round(2)
    for col in ("away_moneyline", "home_moneyline"):
        merged[col] = merged[col].astype("Int64")
    # NaN (e.g. no posted line yet) isn't valid JSON -- convert to null.
    merged = merged.astype(object).where(merged.notna(), None)
    return {"weeks": {str(week): merged.to_dict("records")}}


@functools.lru_cache(maxsize=None)
def load_json(path: str) -> Dict[str, Any]:
    """Memoized — these DNA/roster JSON files are static for a server's
    lifetime (a restart is already required to pick up data changes, same as
    BatchSimulator's own per-instance _json_cache). get_rosters() was calling
    this ~7 times per game with zero caching (~2.3s/call from re-parsing the
    same league-wide DNA files from disk), which dominated /api/week_sim_results'
    per-game cost. Callers must not mutate the returned dict in place — the
    same cached object is returned on every call (see get_rosters()'s
    dict(...) copy before deleting backup-QB keys, for example)."""
    if os.path.exists(path):
        with open(path, "r") as f:
            return json.load(f)
    return {}

# -------------------------------------------------------------------------
# PYDANTIC SCHEMAS
# -------------------------------------------------------------------------
class TeamOverride(BaseModel):
    plays_per_game: float
    def_pressure_rate: float
    proe: float

class PlayerOverride(BaseModel):
    name: str
    team: str
    target_share: float  # Percentage (e.g. 20.5)
    carry_share: float   # Percentage (e.g. 45.0)
    catch_rate: float    # Percentage (e.g. 72.0)
    rush_td_share: Optional[float] = 0.0
    rec_td_share: Optional[float] = 0.0
    ownership_proj: Optional[float] = None  # None = no override; caller (e.g. _compute_one_game) fills it in
    pos: Optional[str] = "WR/TE"
    salary: Optional[int] = 3000


class SimulationRequest(BaseModel):
    away_team: str
    home_team: str
    year: int = 2026
    iterations: int = 10000
    spread_override: Optional[float] = None
    total_override: Optional[float] = None
    apply_weighting: Optional[bool] = True
    team_overrides: Dict[str, TeamOverride]  # Keyed by team name
    player_overrides: List[PlayerOverride]
    # Set by /api/week_sim_results: the caller built team_overrides/player_overrides
    # from get_rosters()'s *rounded* percentages, which will almost never exactly
    # equal the unrounded internal roster values within the override-detection
    # tolerance below — so trust the caller instead of float-comparing and let the
    # request take the fast cache-hit path unconditionally.
    use_cached_defaults: Optional[bool] = False
    # How many iterations the DFS optimal-lineup branch-and-bound solve
    # samples from (see the "solve_iterations" subsampling below). Defaults to
    # 1,000 for direct user-facing "Run Engine" requests (Cam's call,
    # 2026-09-17: fast enough for an interactive single-game rerun — ~20-25s
    # on a real Showdown-sized pool, ~15-25ms/iteration on real, naturally
    # skewed DK scores — while still high enough to capture a slate's real
    # variance, unlike the old default of 50). /api/week_sim_results sets
    # this to the FULL 1,000 iterations available (no sub-sampling at all)
    # since it's a once-per-week batch precompute, not a live request — a
    # few extra minutes there is fine per Cam, in exchange for the optimal-
    # lineup rates baked into the weekly sim being exact rather than sampled.
    optimizer_sample_cap: Optional[int] = 1000
    # When set, serve this game straight from data/interim/dfs_week_{N}_*.parquet
    # (simulated from data/current_rosters/dfs/, so its starters already reflect
    # the week's real availability) instead of the season-long parquet + a
    # starter-mismatch bypass that would otherwise live-re-sim. Set by
    # _compute_week_sim_results; ignored if the DFS-week parquet is absent.
    use_dfs_week: Optional[int] = None

class OptimizerPlayer(BaseModel):
    name: str
    team: str
    pos: str  # QB, RB, WR, TE, DST
    salary: int
    projection: float          # Always P50/median — used for simulation & display
    gpp_projection: Optional[float] = None  # Blended ceiling value — used only by ILP objective
    locked: bool = False
    excluded: bool = False
    ownership_pct: Optional[float] = None
    dk_pcts_all: Optional[List[float]] = None  # 101-element array [p0..p100]
    dk_id: Optional[int] = None  # DK's per-slate draftableId, for a real lineup-upload CSV export
    dk_name: Optional[str] = None  # DST only: DK's real display name (e.g. "Buccaneers") for a lineup-upload CSV -- `name` stays the generic "Defense" the sim engine keys on (see get_week_dk_names())

class PayoutTier(BaseModel):
    rank_start: int
    rank_end: int
    payout: float

class ManualLineup(BaseModel):
    """A hand-built classic lineup to score instead of solving for one --
    the classic-optimizer analogue of ManualShowdownLineup. Names are matched
    against the pool case/punctuation-insensitively; append '|TEAM' to
    disambiguate a shared name. Slots are the player's own declared role
    (not re-derived), so a RB you put at FLEX is scored/labelled as FLEX."""
    qb: str
    rb: List[str]    # exactly 2
    wr: List[str]    # exactly 3
    te: str
    flex: str        # RB, WR, or TE
    dst: str
    label: Optional[str] = None


class OptimizeRequest(BaseModel):
    players: List[OptimizerPlayer]
    n_lineups: int = 20
    salary_cap: int = 50000
    contest_type: str = 'top_heavy'  # cash, flat, top_heavy, extreme_top_heavy
    contest_size: int = 11000
    min_unique_players: int = 2
    include_dst_in_unique: bool = False
    max_exposure: float = 0.40
    payout_structure: Optional[List[PayoutTier]] = None
    entry_fee: float = 18.0
    total_entries: int = 11000
    paying_positions: int = 2200
    # Max entries per user for the target contest ("Nmax") -- not sourced
    # from anywhere in the frontend yet (no UI field sets it today), so this
    # stays None in practice until that's built. Accepted here so the
    # ownership model's segmentation features (2026-09-22) can use it the
    # moment a caller does supply it, without another API contract change.
    max_entries: Optional[float] = None
    week: Optional[int] = None  # looks up the cached archetype field sample (FIELD_SAMPLE_CACHE) built by get_week_sim_results(); falls back to a uniform-random field if omitted or not yet built
    # The DK Slate dropdown's draft group. Only changes anything for a smaller
    # Classic slate: its own field sample, and DK's 2-game rule.
    draft_group_id: Optional[int] = None
    # 'etr' (ETR mode, main slate): build the contest field so its ownership
    # matches the players' ownership_pct, instead of using the cached field
    # built on our own ownership model.
    field_ownership: Optional[str] = None
    # When set, skip lineup generation entirely and just run these hand-built
    # lineups through the same field sim + EV/ITM/Top%/portfolio scoring --
    # the classic-optimizer "Lineup Lab" (see ManualShowdownLineup for the
    # showdown version, added first).
    manual_lineups: Optional[List[ManualLineup]] = None
    # Conditional re-scoring: the raw 0-999 iteration ids a GameDistribution
    # box-select on ONE game resolved to (see game_distribution.raw.iteration
    # from GET /api/game_distribution). Every game on the slate shares one
    # full-slate iteration index, so this conditions the WHOLE field + our
    # lineups on that one game landing in the selected range. Same mechanism
    # as ShowdownOptimizeRequest.iteration_filter.
    iteration_filter: Optional[List[int]] = None
    # Approximate target mix for which position fills FLEX across the
    # generated set, e.g. {"RB": 30, "WR": 40, "TE": 10, "ANY": 20} -- raw
    # slider values, any non-negative scale, normalized into weights server-
    # side (see optimize_lineups). "ANY" leaves that share of lineups fully
    # unconstrained (today's default: solver picks FLEX purely on score).
    # None/empty/all-zero -> unconstrained for every lineup, unchanged from
    # before this existed.
    flex_position_weights: Optional[Dict[str, float]] = None
    # Per-position exposure caps, e.g. {"QB": 0.5, "RB": 0.4, "WR": 0.3, "TE": 0.4, "DST": 0.6}
    # (fractions 0-1). Takes over from the single `max_exposure` scalar above
    # when provided (classic optimizer's Settings sliders always send this);
    # `max_exposure` stays as the fallback for any caller that doesn't (and
    # as the value used when this is omitted entirely).
    max_exposure_by_pos: Optional[Dict[str, float]] = None
    # Where each lineup's ILP score draw comes from (2026-09-23):
    #   'sim'      -- one REAL slate-wide sim iteration per lineup: every
    #                 player's deviation from his own sim mean in that same
    #                 iteration, so booms, duds and stack correlation come
    #                 straight from the game engine.
    #   'gaussian' -- the original correlated-normal draw (IQR-sized sigma,
    #                 hand-set _build_correlation_matrix). DEFAULT: the
    #                 2026-09-23 week-3 A/B (scripts/eda/compare_optimizer_
    #                 draw_sources.py) had 'sim' at ~100-106% portfolio EV vs.
    #                 ~177-187% for 'gaussian', well outside rep-to-rep noise.
    #   'sim_corr' -- the gaussian draw (same IQR-sized sigmas), but the
    #                 correlation matrix is MEASURED from the week's sims
    #                 (every pair, same game or not) instead of the hand-set
    #                 table. Players with no sim rows keep hand-set entries.
    # 'sim'/'sim_corr' silently degrade to 'gaussian' when the week has no
    # sim data; the response's portfolio.draw_source says which one ran.
    draw_source: Literal['sim', 'gaussian', 'sim_corr'] = 'gaussian'
    # Forced QB stack for every generated lineup: 0 = off, 1 = skinny (QB + 1
    # same-team RB/WR/TE), 2 = double, 3 = onslaught (QB + 3+). See
    # _solve_lineup_ilp's stack_min.
    qb_stack_min: int = Field(0, ge=0, le=3)
    # Three-step flow (2026-10-22), same contract as ShowdownOptimizeRequest:
    # 'full' = legacy one-shot (and the Lineup Lab); 'generate' = lineups only,
    # no contest / field sim; 'portfolio' = `manual_lineups` is the step-1
    # pool, scored against the contest, then `portfolio_size` of them are
    # picked for `portfolio_objective` and the picked set is graded.
    stage: str = 'full'
    randomness: float = 1.0                  # step-1 draw width multiplier (0 = deterministic)
    portfolio_size: int = 20
    portfolio_objective: str = 'top1'        # top1 | top01 | itm | ev

# -------------------------------------------------------------------------
# ENDPOINTS
# -------------------------------------------------------------------------

@app.get("/")
def read_root():
    """Returns API status, version, and link to docs and health check."""
    return {
        "status": "online",
        "service": "NFLSims Week-to-Week Simulator API",
        "version": "0.2.0",
        "documentation": {
            "swagger_ui": "/docs",
            "redoc": "/redoc"
        },
        "diagnostics": {
            "health_check": "/health"
        }
    }

@app.get("/health")
@app.get("/api/health")
def health_check():
    """Verifies that parquet data and schedule files are loaded in RAM and disk."""
    db_loaded = (ALL_GAMES_CACHED is not None) and (ALL_PLAYERS_CACHED is not None)
    return {
        "status": "healthy" if db_loaded else "degraded",
        "cache_loaded": db_loaded,
        "schedule_exists": os.path.exists(SCHEDULE_CSV_PATH),
        "games_parquet_exists": os.path.exists(GAMES_CACHE_PATH),
        "players_parquet_exists": os.path.exists(PLAYERS_CACHE_PATH)
    }

@app.get("/api/weeks")
def get_weeks():
    """Returns the weeks the DFS site offers: every week N with BOTH
    data/interim/dfs_week_{N}_games.parquet and _players.parquet on disk, i.e.
    a week appears the moment its DFS week sim (run_week_sim_2026.py N) lands.
    No code edit per week (was a hardcoded list through Week 5, 2026-10-13).
    The frontend defaults to max(weeks). Falls back to [1] if none exist."""
    import re
    interim = os.path.join(BASE_DIR, "data", "interim")
    weeks = []
    for name in os.listdir(interim) if os.path.isdir(interim) else []:
        m = re.fullmatch(r"dfs_week_(\d+)_games\.parquet", name)
        if m and os.path.exists(os.path.join(interim, f"dfs_week_{m.group(1)}_players.parquet")):
            weeks.append(int(m.group(1)))
    return {"weeks": sorted(weeks) or [1]}

@app.get("/api/dk/slates")
def get_dk_slates_endpoint(week: Optional[int] = None, year: int = 2026, force_refresh: bool = False):
    """The Classic optimizer's DK Slate dropdown: CLASSIC slates only (main
    slate first, then the week's smaller slates -- see
    src/scrapers/dk_classic_slates.py). Showdown has its own page
    (/api/dk/showdown_slates); Madden, Single Stat, Snake, Tiers and Best Ball
    are not salary-cap Classic formats. dk_scraper.get_dk_slates() itself still
    returns everything (the injury report scrapes Showdown slates from it).

    When `week` is given, `default_draft_group_id` is the sticky per-week
    main-slate pin (see dk_scraper.resolve_main_slate_draft_group_id) instead
    of DK's raw live "most open contests" pick, which flips to a small leftover
    slate once the real main slate's contests lock. Omit `week` to get the
    unpinned live view."""
    result = dict(get_dk_slates(force_refresh=force_refresh))
    lobby = result.get("slates", [])
    classic = [s for s in lobby if s.get("game_type") == "Classic"]
    if week is None:
        result["slates"] = classic
        return result
    main_dg = resolve_main_slate_draft_group_id(year, week, force_refresh=force_refresh)
    if main_dg is None:
        main_dg = result.get("default_draft_group_id")
    if main_dg is None:
        result["slates"] = classic
        return result
    result["default_draft_group_id"] = main_dg

    main_row = next((s for s in lobby if s["draft_group_id"] == main_dg), None)
    if main_row is None:
        # The pinned draft group has no currently-open contests, so it dropped
        # out of the live lobby -- synthesize its row from the pin record.
        # A manual/backfilled pin stores an effectively-infinite contest_count
        # so it can't be outvoted -- don't surface that number.
        raw_count = (get_main_slate_pin(year, week) or {}).get("contest_count", 0)
        main_row = {"draft_group_id": main_dg, "game_type": "Classic",
                    "contest_count": raw_count if raw_count < 10**6 else None,
                    "total_entries": None, "game_count": None}
    n_games = main_row.get("game_count")
    main_row = {**main_row, "is_default": True,
                "label": "Main Slate" + (f" \u00b7 {n_games} games" if n_games else "")}
    result["slates"] = [main_row] + dk_classic_slates.list_for_week(year, week, lobby, main_dg)
    return result

@app.get("/api/dk/salaries")
def get_dk_salaries_endpoint(draft_group_id: Optional[int] = None, force_refresh: bool = False):
    """Debug/visibility endpoint for the live DraftKings salary feed (see
    src/scrapers/dk_scraper.py). Returns metadata plus counts rather than the
    full player dict, which isn't JSON-tuple-key-friendly."""
    dk = get_dk_salaries(draft_group_id=draft_group_id, force_refresh=force_refresh)
    return {
        "is_live": dk["is_live"],
        "draft_group_id": dk["draft_group_id"],
        "fetched_at": dk["fetched_at"],
        "player_count": len(dk["players"]),
        "defense_count": len(dk["defense"]),
        "main_slate_teams": sorted(dk["main_slate_teams"]),
    }

@app.get("/api/dk/showdown_slates")
def get_dk_showdown_slates_endpoint(force_refresh: bool = False):
    """Every live DK Showdown Captain Mode slate with its two teams resolved
    to internal abbreviations (see dk_scraper.get_dk_showdown_slates()).
    Powers the Showdown optimizer's "which DK slate is this game" lookup."""
    return get_dk_showdown_slates(force_refresh=force_refresh)


@app.get("/api/dk/showdown_salaries")
def get_dk_showdown_salaries_endpoint(
    draft_group_id: Optional[int] = None,
    away: Optional[str] = None,
    home: Optional[str] = None,
    force_refresh: bool = False,
):
    """DK Showdown salary pool for one game -- by explicit draft_group_id, or
    found by matching the away/home team pair against every live showdown
    slate. Each player carries the base (FLEX) salary, the captain salary,
    and both DK draftableIds (for a real upload CSV). Includes kickers;
    defenses are in a separate `defense` list. See
    dk_scraper.get_dk_showdown_salaries()."""
    return get_dk_showdown_salaries(
        draft_group_id=draft_group_id, away_team=away, home_team=home, force_refresh=force_refresh
    )


@app.get("/api/dk/contests")
def get_dk_contests_endpoint(draft_group_id: Optional[int] = None, force_refresh: bool = False):
    """Live DraftKings contest list for one slate (Main Slate by default) --
    entry fee, prize pool, size, and current entries per contest (see
    dk_scraper.get_dk_contests() for the exact field mapping). Powers the
    Optimizer's contest picker so entry fee/payout settings can be
    auto-populated instead of hand-typed."""
    dk = get_dk_contests(draft_group_id=draft_group_id, force_refresh=force_refresh)
    return dk

@app.get("/api/dk/contest_payout")
def get_dk_contest_payout_endpoint(contest_id: int):
    """Real rank-by-rank $ payout table for one specific live DK contest
    (see dk_scraper.get_dk_contest_payout()). No caching here -- this is
    only called when a user actively selects a contest in the Optimizer, so
    hitting DK live each time is both rare and gives the freshest entries
    count."""
    return get_dk_contest_payout(contest_id)

@app.get("/api/dk/contest_lookup")
def get_dk_contest_lookup_endpoint(contest_id: int):
    """One contest by ID, for contests already full and gone from the lobby
    (see dk_scraper.lookup_dk_contest())."""
    return lookup_dk_contest(contest_id)

def _resolve_main_slate_dg_for(week_games_df, year: int, draft_group_id: Optional[int]) -> Optional[int]:
    """draft_group_id if the caller picked one explicitly; otherwise the
    sticky per-(year, week) main-slate pin (see
    dk_scraper.resolve_main_slate_draft_group_id) rather than leaving it None
    and letting get_dk_salaries() fall back to DK's live "default," which
    silently flips to a small leftover slate once the real main slate's
    contests lock and drop out of the lobby."""
    if draft_group_id is not None:
        return draft_group_id
    if week_games_df.empty:
        return None
    week = int(week_games_df["week"].iloc[0])
    return resolve_main_slate_draft_group_id(year, week)


def _resolve_dk_pool(week_games_df, year: int, draft_group_id: Optional[int]) -> Dict[str, Any]:
    """Which salary source to trust for this week: a pre-lock snapshot
    (dk_scraper.load_prelock_salary_snapshot) when one exists, a live
    draftables fetch (get_dk_salaries) otherwise. The snapshot wins whenever
    present -- not just as a fallback -- because a live fetch by
    draft_group_id can't be trusted for a week whose slate has already
    closed: DK reuses/repoints old ids, so the fetch can return 200 OK with
    an entirely wrong, unrelated player pool instead of failing (see
    load_prelock_salary_snapshot's docstring for the confirmed 2026-09-16
    case on week 1's own pin). A live fetch is only actually correct for the
    current, still-open week, which is exactly the case with no snapshot
    written yet.

    A remembered SMALLER Classic slate (Thanksgiving, Afternoon...) follows the
    same rule with its OWN snapshot (classic_<name>/) and its own draft
    group -- never the main slate's snapshot, since DK prices each slate
    separately."""
    if week_games_df.empty:
        return get_dk_salaries(draft_group_id=draft_group_id)
    week = int(week_games_df["week"].iloc[0])
    if dk_classic_slates.get_secondary(year, week, draft_group_id) is not None:
        own = load_prelock_salary_snapshot(
            year, week, dk_classic_slates.folder_name(year, week, draft_group_id))
        return own if own is not None else dk_classic_slates.slate_salaries(year, week, draft_group_id)
    if dk_classic_slates.is_registered(year, draft_group_id):
        draft_group_id = None  # a smaller slate of a different week -- stale id
    snapshot = load_prelock_salary_snapshot(year, week)
    if snapshot is not None:
        return snapshot
    return get_dk_salaries(draft_group_id=_resolve_main_slate_dg_for(week_games_df, year, draft_group_id))


def _week_roster_names(team: str, year: int = 2026) -> List[str]:
    """Inputs: team (str, internal abbr), year (int).
    Output: player names (list[str]) from the season-long traits file plus the
    DFS-week tree (data/current_rosters/dfs/), season-long order first, deduped.
    Purpose: salary/dk_id lookups used to walk only the season-long file, so a
    mid-week signing that exists only in the DFS-week roster (2026-09-29: Zach
    Ertz/PHI) was simulated and projected but never priced or given a dk_id."""
    names: Dict[str, None] = {}
    for roster_path in (
        os.path.join(BASE_DIR, "data", "current_rosters", f"{team}_traits_{year}.json"),
        os.path.join(BASE_DIR, "data", "current_rosters", "dfs", f"{team}_traits_{year}.json"),
    ):
        if os.path.exists(roster_path):
            for name in load_json(roster_path).get("traits", {}):
                names.setdefault(name, None)
    return list(names)


def _week_out_keys(week_games_df, teams, year: int = 2026) -> set:
    """Inputs: the week's games frame (needs a `week` column), team abbrs.
    Output: {(name_key, team)} the week sheets say will not play (out toggle,
    IR, cut/left team). Purpose: Classic pricing/ids read the same availability
    truth as the sim and the Showdown pool (src/data_pipeline/week_availability.py)."""
    try:
        week = int(week_games_df["week"].iloc[0])
    except (KeyError, IndexError, ValueError, TypeError):
        return set()
    return unavailable_players(week, teams, BASE_DIR, year)


def get_week_salaries(week_games_df, year=2026, draft_group_id: Optional[int] = None) -> Dict[Tuple[str, str], Optional[int]]:
    """Real DraftKings salaries only -- None (not a fabricated placeholder)
    for a defense or player DK's live board doesn't currently price, e.g. a
    team whose game hasn't been posted to the slate yet. Callers must treat
    None as "can't be priced," not "missing data to estimate.\""""
    salaries: Dict[Tuple[str, str], Optional[int]] = {}
    teams = set(week_games_df["away_team"].unique()).union(set(week_games_df["home_team"].unique()))
    dk = _resolve_dk_pool(week_games_df, year, draft_group_id)
    out_keys = _week_out_keys(week_games_df, teams, year)

    for team in teams:
        salaries[("Defense", team)] = dk["defense"].get(team)

        for name in _week_roster_names(team, year):
            dk_salary, _ = resolve_dk_salary(name, team, dk)
            # Out/cut/IR per the week sheet -> unpriced, same as the Showdown pool.
            if (name_key(name), team) in out_keys:
                dk_salary = None
            salaries[(name, team)] = dk_salary
    return salaries

def get_week_dk_ids(week_games_df, year=2026, draft_group_id: Optional[int] = None) -> Dict[Tuple[str, str], Optional[int]]:
    """DK's per-slate draftableId for each player/defense on the selected
    slate -- keyed the same way as get_week_salaries() so callers can zip
    them together. Unlike salary, there's no synthetic fallback for a player
    DK doesn't list: None means "can't be put in a real DK-upload lineup,"
    not "missing data to estimate." See dk_scraper.get_dk_salaries()'s
    docstring for what draftableId is used for."""
    ids: Dict[Tuple[str, str], Optional[int]] = {}
    teams = set(week_games_df["away_team"].unique()).union(set(week_games_df["home_team"].unique()))
    dk = _resolve_dk_pool(week_games_df, year, draft_group_id)
    out_keys = _week_out_keys(week_games_df, teams, year)

    for team in teams:
        ids[("Defense", team)] = dk["defense_ids"].get(team)
        for name in _week_roster_names(team, year):
            _, dk_id = resolve_dk_salary(name, team, dk)
            if (name_key(name), team) in out_keys:
                dk_id = None
            ids[(name, team)] = dk_id
    return ids

def get_week_dk_names(week_games_df, year=2026, draft_group_id: Optional[int] = None) -> Dict[str, str]:
    """DK's real per-team defense display name (e.g. "Buccaneers"), keyed by
    team abbreviation only -- offense players don't need this, their `name`
    is already correct. Used solely to label the DST slot in a real
    lineup-upload CSV export; every other DST-identifying lookup in this file
    (salaries, ids, ownership, correlation) intentionally keeps keying on the
    sim engine's generic "Defense" name (see get_week_salaries's
    defense_salary_by_team comment for why), so this is looked up separately
    rather than replacing that name outright."""
    names: Dict[str, str] = {}
    teams = set(week_games_df["away_team"].unique()).union(set(week_games_df["home_team"].unique()))
    dk = _resolve_dk_pool(week_games_df, year, draft_group_id)
    for team in teams:
        nm = dk.get("defense_names", {}).get(team)
        if nm:
            names[team] = nm
    return names

def _overlay_live_salaries(players_list: List[Dict[str, Any]], week: int, year: int, draft_group_id: Optional[int]) -> None:
    """DK salaries move continuously; the sim/percentile stats they're
    bundled with in a week_projections response do not, which is exactly
    why that response gets cached in memory and snapshotted to disk (see
    get_week_projections()). Without this, a cache/snapshot hit would keep
    serving whatever salary happened to be live at the moment it was written
    (or None, for a player DK hadn't priced yet) -- salary is cheap to
    recompute (dict lookups only, no percentile/rank math), so
    it's refreshed in place on every read regardless of which of the three
    response sources (memory cache, disk snapshot, fresh live solve) served
    the rest of the payload.

    Skipped entirely when DK has never successfully served this slate this
    process lifetime AND no pre-lock snapshot exists for the week (see
    _resolve_dk_pool -- a snapshot, when present, is always trusted over a
    live fetch, so this guard only needs to protect the no-snapshot case).
    Without this guard, a backend restart wipes the in-memory salary cache
    and every later read of a JSON-snapshotted past week with no snapshot
    file either gets its real, baked-in salaries silently overwritten with
    None across the whole player pool (surfaces as "half my roster
    disappears" in the optimizer -- the response snapshot itself is
    untouched, only the served response was clobbered)."""
    if not os.path.exists(SCHEDULE_CSV_PATH):
        return
    sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
    week_games_df = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]
    if week_games_df.empty:
        return
    has_snapshot = not week_games_df.empty and load_prelock_salary_snapshot(year, int(week_games_df["week"].iloc[0])) is not None
    dg = _resolve_main_slate_dg_for(week_games_df, year, draft_group_id)
    if not has_snapshot and not get_dk_salaries(draft_group_id=dg)["is_live"]:
        return
    salaries = get_week_salaries(week_games_df, year, draft_group_id)
    dk_ids = get_week_dk_ids(week_games_df, year, draft_group_id)
    dk_names = get_week_dk_names(week_games_df, year, draft_group_id)
    for p in players_list:
        key = (p.get("name"), p.get("team"))
        if key in salaries:
            p["salary"] = salaries[key]
        if key in dk_ids:
            p["dk_id"] = dk_ids[key]
        if p.get("pos") == "DST" and p.get("team") in dk_names:
            p["dk_name"] = dk_names[p["team"]]

@app.get("/api/week_projections")
def get_week_projections(week: int = 1, year: int = 2026, draft_group_id: Optional[int] = None):
    """Live computation, except that each game that has already kicked off is
    served from its frozen entries (data/frozen/, per-game freeze -- see
    src/api/week_freeze.py). Older whole-week snapshots are served verbatim.

    A smaller Classic slate is built on top of the main-slate payload and is
    never written to the freeze or the main slate's disk caches."""
    if dk_classic_slates.get_secondary(year, week, draft_group_id) is not None:
        return _get_secondary_week_projections(week, year, draft_group_id)
    if dk_classic_slates.is_registered(year, draft_group_id):
        draft_group_id = None  # a smaller slate of a different week -- stale id
    return week_freeze.serve(year, week, "projections",
                             lambda: _get_week_projections_live(week, year, draft_group_id),
                             SCHEDULE_CSV_PATH, draft_group_id=draft_group_id)


def _get_week_projections_live(week: int = 1, year: int = 2026, draft_group_id: Optional[int] = None):
    """Aggregates all player simulations for the given week from the pre-loaded parquet cache."""
    global ALL_PLAYERS_CACHED
    reload_cache_if_changed()

    if ALL_PLAYERS_CACHED is None:
        raise HTTPException(
            status_code=503,
            detail="Pre-loaded simulation cache not available. Check server startup logs."
        )

    cache_key = (week, year, draft_group_id)
    fresh_token = _dfs_week_input_mtime(week, year)
    if cache_key in WEEK_PROJECTIONS_CACHE and WEEK_PROJECTIONS_CACHE_FRESHNESS.get(cache_key) == fresh_token:
        cached = WEEK_PROJECTIONS_CACHE[cache_key]
        _overlay_live_salaries(cached.get("players", []), week, year, draft_group_id)
        return cached

    # Serialise the expensive path: one caller computes (JSON-disk-cache load or
    # a full live optimal-lineup solve), the rest wait and then read the cache
    # it populated, instead of each independently kicking off the same brute-
    # force search (see the lock declaration above for why that's dangerous).
    with _week_projections_locks_guard:
        compute_lock = _WEEK_PROJECTIONS_LOCKS.setdefault(cache_key, threading.Lock())
    with compute_lock:
        if cache_key in WEEK_PROJECTIONS_CACHE and WEEK_PROJECTIONS_CACHE_FRESHNESS.get(cache_key) == fresh_token:
            cached = WEEK_PROJECTIONS_CACHE[cache_key]
            _overlay_live_salaries(cached.get("players", []), week, year, draft_group_id)
            return cached
        return _compute_week_projections(week, year, draft_group_id, cache_key, fresh_token)


def _compute_week_projections(week: int, year: int, draft_group_id: Optional[int], cache_key: tuple, fresh_token: float = 0.0):
    # Check if a precomputed JSON cache exists on disk -- only safe to use
    # when the requested slate is the Main Slate this snapshot was baked
    # against (no slate specified, or explicitly the current default -- the
    # frontend always sends an explicit id once it has loaded the slate
    # list, even for the default slate, so comparing only to None here would
    # silently force every request onto the much slower live-compute path
    # below as soon as slate selection is wired up). The snapshot's salaries
    # are refreshed below regardless -- see _overlay_live_salaries().
    json_cache_path = os.path.join(BASE_DIR, "data", "interim", f"week_{week}_full_projections.json")
    is_default_slate = draft_group_id is None or draft_group_id == get_dk_slates().get("default_draft_group_id")
    if is_default_slate and os.path.exists(json_cache_path):
        try:
            print(f"Loading precomputed projections for week {week} from JSON cache...")
            with open(json_cache_path, "r") as f:
                res = json.load(f)
            _overlay_live_salaries(res.get("players", []), week, year, draft_group_id)
            WEEK_PROJECTIONS_CACHE[cache_key] = res
            WEEK_PROJECTIONS_CACHE_FRESHNESS[cache_key] = fresh_token
            return res
        except Exception as e:
            print(f"Error loading projections JSON cache: {e}")

    # Get all game IDs for the specified week from the schedule
    if not os.path.exists(SCHEDULE_CSV_PATH):
        raise HTTPException(status_code=404, detail="Schedule CSV file not found.")
        
    sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
    week_games_df = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]
    
    if week_games_df.empty:
        return {"week": week, "players": [], "games": []}
        
    week_game_ids = week_games_df["game_id"].unique().tolist()

    # Prefer a dedicated DFS-week simulation (reflects this week's real
    # injuries/roster moves) over slicing the season-long "everyone healthy"
    # cache by game_id. Falls back to the season slice when no DFS-specific
    # sim has been run for this week yet (see run_week_sim_2026.py).
    dfs_wp = _get_dfs_week_players(week)
    if dfs_wp is not None:
        wp = dfs_wp.copy()
    else:
        wp = ALL_PLAYERS_CACHED[ALL_PLAYERS_CACHED["game_id"].isin(week_game_ids)].copy()
    if wp.empty:
        return {"week": week, "players": [], "games": []}
        
    # Generate salaries lookup
    salaries = get_week_salaries(week_games_df, year, draft_group_id)
    dk_ids = get_week_dk_ids(week_games_df, year, draft_group_id)
    dk_names = get_week_dk_names(week_games_df, year, draft_group_id)

    # Group and aggregate averages
    summary = wp.groupby(["Player", "Team", "Pos"]).agg({
        "rAtt": "mean", "rYds": "mean", "rTD": "mean",
        "targets": "mean", "rec": "mean", "recYds": "mean", "recTD": "mean",
        "pAtt": "mean", "pCmp": "mean", "pYds": "mean", "pTD": "mean",
        "int": "mean", "fumbles": "mean",
        "dk_score": "mean", "fd_score": "mean"
    }).reset_index()
    
    # Group and aggregate percentiles
    dk_quantiles = wp.groupby(["Player", "Team", "Pos"])["dk_score"].quantile([0.05, 0.25, 0.50, 0.75, 0.95]).unstack().reset_index()
    dk_quantiles.columns = ["Player", "Team", "Pos", "dk_p5", "dk_p25", "dk_p50", "dk_p75", "dk_p95"]
    
    fd_quantiles = wp.groupby(["Player", "Team", "Pos"])["fd_score"].quantile([0.05, 0.25, 0.50, 0.75, 0.95]).unstack().reset_index()
    fd_quantiles.columns = ["Player", "Team", "Pos", "fd_p5", "fd_p25", "fd_p50", "fd_p75", "fd_p95"]
    
    merged = summary.merge(dk_quantiles, on=["Player", "Team", "Pos"]).merge(fd_quantiles, on=["Player", "Team", "Pos"])

    # Calculate full 101 percentiles (0 to 100) for slider support
    dk_pcts_lookup = {}
    fd_pcts_lookup = {}
    pcts = np.linspace(0, 100, 101)
    for (player_name, team_name, pos_name), group in wp.groupby(["Player", "Team", "Pos"]):
        dk_pcts_lookup[(player_name, team_name, pos_name)] = np.percentile(group["dk_score"].values, pcts).round(2).tolist()
        fd_pcts_lookup[(player_name, team_name, pos_name)] = np.percentile(group["fd_score"].values, pcts).round(2).tolist()

    # Vectorized calculation of Top 12 and Top 1 probabilities across all simulation iterations
    formats = ["4_ppr", "4_half", "4_std", "6_ppr", "6_half", "6_std"]
    wp_scoring = wp[["Player", "Team", "Pos", "iteration", "pYds", "pTD", "int", "rYds", "rTD", "rec", "recYds", "recTD", "fumbles", "dk_score", "fd_score"]].copy()
    
    dst_mask = wp_scoring["Pos"] == "DST"
    agg_dict = {}
    
    for fmt in formats:
        is_6pt_td = fmt.startswith("6")
        ppr_val = 1.0 if "ppr" in fmt else (0.5 if "half" in fmt else 0.0)
        pass_td_val = 6.0 if is_6pt_td else 4.0
        
        # Season-long scoring formula
        scores = (
            wp_scoring["pYds"] * 0.04 +
            wp_scoring["pTD"] * pass_td_val +
            wp_scoring["int"] * -2.0 +
            wp_scoring["rYds"] * 0.1 +
            wp_scoring["rTD"] * 6.0 +
            wp_scoring["rec"] * ppr_val +
            wp_scoring["recYds"] * 0.1 +
            wp_scoring["recTD"] * 6.0 +
            wp_scoring["fumbles"] * -1.0
        )
        
        dst_scores = wp_scoring["dk_score"] if "ppr" in fmt else wp_scoring["fd_score"]
        wp_scoring[f"score_{fmt}"] = np.where(dst_mask, dst_scores, scores)
        
        # Rank within Pos group and iteration
        wp_scoring[f"rank_{fmt}"] = wp_scoring.groupby(["Pos", "iteration"])[f"score_{fmt}"].rank(ascending=False, method="min")
        
        # Top 12 and Top 1 finish markers
        wp_scoring[f"top12_{fmt}"] = (wp_scoring[f"rank_{fmt}"] <= 12).astype(int)
        wp_scoring[f"top1_{fmt}"] = (wp_scoring[f"rank_{fmt}"] == 1).astype(int)
        
        agg_dict[f"top12_{fmt}"] = "mean"
        agg_dict[f"top1_{fmt}"] = "mean"
        
    prob_summary = wp_scoring.groupby(["Player", "Team", "Pos"]).agg(agg_dict).reset_index()
    
    # Save the aggregated rank probabilities to a CSV file in data/interim/
    try:
        rank_output_path = os.path.join(BASE_DIR, "data", "interim", f"week_{week}_rank_probabilities.csv")
        prob_summary.to_csv(rank_output_path, index=False)
    except Exception as e:
        print(f"Error saving rank probabilities CSV: {e}")
        
    # Merge with the main player DataFrame
    merged = merged.merge(prob_summary, on=["Player", "Team", "Pos"])
    
    # Map game information (opponent, game_id, slate information) -- is_main
    # must agree with dk["main_slate_teams"] (same source /api/games uses)
    # rather than a weekday/time guess: a game can be a normal Sunday-
    # afternoon slot yet still not be on DK's live Main Slate yet (salaries
    # not posted), and a synthetic-formula salary silently standing in for
    # that team's players is exactly the "fake DK price" this endpoint must
    # not produce. Falls back to the weekday/time heuristic only when the
    # live feed itself isn't available. Routed through _resolve_dk_pool (not
    # a direct get_dk_salaries(draft_group_id=...) call) for the same reason
    # as run_simulation()'s salary lookup -- even a caller-supplied, once-
    # correct draft_group_id can't be trusted for a past week's own pin once
    # DK repoints it (see load_prelock_salary_snapshot's docstring).
    dk_for_slate = _resolve_dk_pool(week_games_df, year, draft_group_id)
    dk_live_slate = dk_for_slate["is_live"] and dk_for_slate["main_slate_teams"]
    team_info_lookup = {}
    for _, row in week_games_df.iterrows():
        away = row["away_team"]
        home = row["home_team"]
        game_id = row["game_id"]

        if dk_live_slate:
            is_main = away in dk_for_slate["main_slate_teams"] and home in dk_for_slate["main_slate_teams"]
        else:
            weekday = str(row.get("weekday", "Sunday"))
            gametime = str(row.get("gametime", "13:00"))
            is_main = True
            if weekday in ["Thursday", "Monday", "Friday", "Saturday"]:
                is_main = False
            elif weekday == "Sunday" and gametime >= "20:00":
                is_main = False

        team_info_lookup[away] = {"opponent": f"@{home}", "game_id": game_id, "is_main": is_main}
        team_info_lookup[home] = {"opponent": f"vs {away}", "game_id": game_id, "is_main": is_main}
        
    # Calculate DFS Optimal, Boom, and Value rates trial-by-trial for traditional
    # slate -- scoped to players with a real DK salary only: a player DK hasn't
    # priced can't actually be in a real lineup, so they must not enter the
    # optimal-lineup solve below (a None or fabricated salary there would
    # either crash the solve or bias it with a fake cheap/expensive price).
    priced_keys = [pk for pk in salaries if salaries[pk] is not None]
    optimal_counts = {p: 0 for p in priced_keys}
    boom_counts = {p: 0 for p in priced_keys}
    value_counts = {p: 0 for p in priced_keys}

    unique_iterations = wp["iteration"].unique()
    num_iterations = len(unique_iterations) if len(unique_iterations) > 0 else 1

    player_keys = priced_keys
    player_salaries = np.array([salaries[pk] for pk in player_keys])
    
    # Get clean positions mapping
    player_positions = {}
    for (p, t, pos), _ in wp.groupby(["Player", "Team", "Pos"]):
        player_positions[(p, t)] = pos

    player_positions_list = [player_positions.get(pk, "WR") for pk in player_keys]
    clean_positions = [pos.replace("1", "").replace("2", "").replace("3", "").replace("4", "").replace("5", "").replace("6", "") for pos in player_positions_list]
    
    # High-performance arrays extract to map score iterations
    wp_players = wp["Player"].values
    wp_teams = wp["Team"].values
    wp_iterations = wp["iteration"].values
    wp_dk_scores = wp["dk_score"].values
    
    iter_scores = {it: {} for it in unique_iterations}
    for i in range(len(wp_players)):
        p = wp_players[i]
        t = wp_teams[i]
        it = wp_iterations[i]
        score = wp_dk_scores[i]
        iter_scores[it][(p, t)] = score
        
        # Calculate Boom % (score >= 30) and Value % (score >= 3x salary) --
        # value % is undefined (not zero) without a real salary, so it's
        # simply skipped rather than measured against a fabricated price.
        sal = salaries.get((p, t))
        if score >= 30.0:
            boom_counts[(p, t)] = boom_counts.get((p, t), 0) + 1
        if sal is not None and score >= 3.0 * (sal / 1000.0):
            value_counts[(p, t)] = value_counts.get((p, t), 0) + 1
            
    # optimal_pct wants "how often is this player in the TRUE optimal lineup,
    # across every one of the week's sim iterations" -- prefer a batch-
    # precomputed file (scripts/simulation_runners/compute_optimal_pct_2026.py),
    # which solves genuinely every iteration via the exact MILP solver
    # (solve_optimal_lineup_milp) offline, over doing a small live sample here.
    # See WORKLOG 2026-09-15 -- the former live-only approach sampled just
    # OPTIMAL_LINEUP_SAMPLE_ITERATIONS iterations (still true today for a week
    # the batch script hasn't been run for yet), which is what produced the
    # lumpy "only ever 50% or 100%" percentages Cam flagged.
    precomputed_path = os.path.join(BASE_DIR, "data", "interim", f"week_{week}_optimal_pct.json")
    if os.path.exists(precomputed_path):
        with open(precomputed_path, "r") as f:
            precomputed = json.load(f)
        num_solve_iterations = precomputed.get("iterations") or 1
        for row in precomputed.get("counts", []):
            optimal_counts[(row["name"], row["team"])] = row["count"]
    else:
        from src.nfl_sim.optimizer import solve_optimal_lineup_milp
        # Sub-sample iterations to bound worst-case cost for a week that
        # hasn't had the batch pass run yet. solve_optimal_lineup_milp is a
        # real, exact MILP solve (~0.05-0.2s here vs. the old branch-and-
        # bound's ~1.5s/call) but still too slow to run across all ~10,000
        # iterations synchronously on a request; the lock above ensures that
        # cost is only ever paid once per (week,year,slate).
        solve_iterations = unique_iterations
        if len(unique_iterations) > OPTIMAL_LINEUP_SAMPLE_ITERATIONS:
            step = len(unique_iterations) // OPTIMAL_LINEUP_SAMPLE_ITERATIONS
            solve_iterations = unique_iterations[::step][:OPTIMAL_LINEUP_SAMPLE_ITERATIONS]

        num_solve_iterations = len(solve_iterations) if len(solve_iterations) > 0 else 1

        for it in solve_iterations:
            scores_arr = np.array([iter_scores[it].get(pk, 0.0) for pk in player_keys])
            opt_lineup = solve_optimal_lineup_milp(player_keys, player_salaries, clean_positions, scores_arr)
            for pk in opt_lineup:
                optimal_counts[pk] = optimal_counts.get(pk, 0) + 1

    players_list = []
    for _, row in merged.iterrows():
        name = row["Player"]
        team = row["Team"]
        pos = row["Pos"]
        
        t_info = team_info_lookup.get(team, {"opponent": "BYE", "game_id": "", "is_main": False})
        salary = salaries.get((name, team))
        dk_id = dk_ids.get((name, team))

        # Build rank probabilities lookup for each format
        rank_probs = {}
        for fmt in formats:
            rank_probs[f"top12_{fmt}"] = round(float(row[f"top12_{fmt}"]) * 100, 1)
            rank_probs[f"top1_{fmt}"] = round(float(row[f"top1_{fmt}"]) * 100, 1)
            
        players_list.append({
            "name": name,
            "team": team,
            "pos": pos,
            "opponent": t_info["opponent"],
            "game_id": t_info["game_id"],
            "is_main": t_info["is_main"],
            "salary": salary,
            "dk_id": dk_id,
            "dk_name": dk_names.get(team) if pos == "DST" else None,
            "rAtt": round(row["rAtt"], 2),
            "rYds": round(row["rYds"], 1),
            "rTD": round(row["rTD"], 2),
            "targets": round(row["targets"], 2),
            "rec": round(row["rec"], 2),
            "recYds": round(row["recYds"], 1),
            "recTD": round(row["recTD"], 2),
            "pAtt": round(row["pAtt"], 2),
            "pCmp": round(row["pCmp"], 2),
            "pYds": round(row["pYds"], 1),
            "pTD": round(row["pTD"], 2),
            "int": round(row["int"], 2),
            "fumbles": round(row["fumbles"], 2),
            "dk_score": round(row["dk_score"], 2),
            "fd_score": round(row["fd_score"], 2),
            "dk_p5": round(row["dk_p5"], 2),
            "dk_p25": round(row["dk_p25"], 2),
            "dk_p50": round(row["dk_p50"], 2),
            "dk_p75": round(row["dk_p75"], 2),
            "dk_p95": round(row["dk_p95"], 2),
            "fd_p5": round(row["fd_p5"], 2),
            "fd_p25": round(row["fd_p25"], 2),
            "fd_p50": round(row["fd_p50"], 2),
            "fd_p75": round(row["fd_p75"], 2),
            "fd_p95": round(row["fd_p95"], 2),
            "dk_pcts_all": dk_pcts_lookup.get((name, team, pos), [row["dk_score"]]*101),
            "fd_pcts_all": fd_pcts_lookup.get((name, team, pos), [row["fd_score"]]*101),
            "rank_probs": rank_probs,
            "optimal_pct": round((optimal_counts.get((name, team), 0) / num_solve_iterations) * 100.0, 2),
            "boom_pct": round((boom_counts.get((name, team), 0) / num_iterations) * 100.0, 2),
            "value_pct": round((value_counts.get((name, team), 0) / num_iterations) * 100.0, 2)
        })
        
    games_list = []
    for _, row in week_games_df.iterrows():
        games_list.append({
            "game_id": row["game_id"],
            "away_team": row["away_team"],
            "home_team": row["home_team"],
            "dk_main": team_info_lookup[row["away_team"]]["is_main"]
        })
        
    result = {
        "week": week,
        "players": players_list,
        "games": games_list
    }
    
    # Save results to a JSON cache to avoid future solver latency
    try:
        json_cache_path = os.path.join(BASE_DIR, "data", "interim", f"week_{week}_full_projections.json")
        os.makedirs(os.path.dirname(json_cache_path), exist_ok=True)
        with open(json_cache_path, "w") as f:
            json.dump(result, f)
        print(f"Saved projections for week {week} to JSON cache.")
    except Exception as e:
        print(f"Error saving projections JSON cache: {e}")

    WEEK_PROJECTIONS_CACHE[cache_key] = result
    WEEK_PROJECTIONS_CACHE_FRESHNESS[cache_key] = fresh_token
    return result

# (week, year, draft_group_id) -> (input token, payload). Memory only: a
# smaller slate is cheap enough to rebuild (~30s) and must never share the main
# slate's disk caches.
SECONDARY_PROJECTIONS_CACHE: Dict[tuple, tuple] = {}
_secondary_projections_lock = threading.Lock()
SECONDARY_OPTIMAL_ITERATIONS = 300
# From this many games up, ownership is handled like the main slate (field
# sample, then the soft cap). Below it, the field builder's softmax-on-points
# piles onto the top projection (seen: one WR in 99% of 2-game field lineups)
# and the cap would flatten real short-slate chalk to ~40%, so the displayed
# number is the average of the model prior and the field. Both sum to DK's
# roster totals, so the average does too. NOT calibrated: no short-slate
# contest results exist yet. The field itself is left as built.
SHORT_SLATE_BELOW_GAMES = 5


def _get_secondary_week_projections(week: int, year: int, draft_group_id: int) -> Dict[str, Any]:
    """Inputs: week, year, draft_group_id of a remembered smaller Classic slate.
    Output: the /api/week_projections payload re-priced for that slate. Every
    player row from the main payload is kept (off-slate players get salary
    None), and each carries slate_priced=True so the frontend takes salary,
    ownership_proj and optimal_pct from THIS payload rather than from the
    main-slate week_sim_results. Also builds the slate's own field sample at
    FIELD_SAMPLE_CACHE[(week, draft_group_id)] for /api/optimize.
    Reads the main payload; writes only in-memory caches."""
    base = get_week_projections(week=week, year=year, draft_group_id=None)
    if not base.get("players"):
        return base
    sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
    week_games_df = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]
    salaries = get_week_salaries(week_games_df, year, draft_group_id)
    dk_ids = get_week_dk_ids(week_games_df, year, draft_group_id)
    dk_names = get_week_dk_names(week_games_df, year, draft_group_id)
    dk = _resolve_dk_pool(week_games_df, year, draft_group_id)
    rec = dk_classic_slates.get_secondary(year, week, draft_group_id) or {}
    slate_teams = set(dk["main_slate_teams"] if dk["is_live"] else rec.get("teams") or [])

    token = (
        _dfs_week_input_mtime(week, year),
        hash(tuple(sorted((k, v) for k, v in salaries.items() if v is not None))),
        len(base["players"]),
        round(sum(p.get("dk_score") or 0.0 for p in base["players"]), 1),
    )
    cache_key = (week, year, draft_group_id)
    with _secondary_projections_lock:
        hit = SECONDARY_PROJECTIONS_CACHE.get(cache_key)
        if hit and hit[0] == token and (week, draft_group_id) in FIELD_SAMPLE_CACHE:
            return hit[1]
        result = _build_secondary_payload(week, week_games_df, base, salaries, dk_ids, dk_names,
                                          slate_teams, draft_group_id)
        SECONDARY_PROJECTIONS_CACHE[cache_key] = (token, result)
        return result


def _build_secondary_payload(week, week_games_df, base, salaries, dk_ids, dk_names,
                             slate_teams, draft_group_id) -> Dict[str, Any]:
    """The compute half of _get_secondary_week_projections (see there). Never
    mutates `base`."""
    games = [{**g, "dk_main": g["away_team"] in slate_teams and g["home_team"] in slate_teams}
             for g in base.get("games", [])]
    n_games = sum(1 for g in games if g["dk_main"])

    players = []
    for row in base["players"]:
        key = (row.get("name"), row.get("team"))
        players.append({
            **row,
            "salary": salaries.get(key), "dk_id": dk_ids.get(key),
            "dk_name": dk_names.get(row.get("team")) if row.get("pos") == "DST" else None,
            "is_main": row.get("team") in slate_teams,
            "slate_priced": True,
            "ownership_proj": None, "ownership_leverage": 0.0,
            "optimal_pct": 0.0, "value_pct": 0.0,
        })
    result = {**base, "week": week, "players": players, "games": games,
              "slate": {"draft_group_id": draft_group_id, "secondary": True, "n_games": n_games,
                        "priced": any(p["salary"] is not None for p in players)}}

    priced = [p for p in players if p["salary"] is not None]
    if not priced:
        return result
    shaped = [{"name": p["name"], "team": p["team"], "pos": p["pos"], "salary": p["salary"],
               "projection": p["dk_score"], "dk_pcts_all": p.get("dk_pcts_all"),
               "game": p.get("game_id")} for p in priced]

    # Value % and Optimal % from this week's real sim iterations at THIS
    # slate's prices.
    trial_map, n_iter, _ = _build_week_trial_scores(week, {p["team"] for p in priced})
    if n_iter:
        zeros = np.zeros(n_iter)
        matrix = np.array([trial_map.get((p["name"], p["team"], p["pos"]), zeros) for p in priced])
        for i, p in enumerate(priced):
            p["value_pct"] = round(float(np.mean(matrix[i] >= 3.0 * p["salary"] / 1000.0)) * 100.0, 2)
        sample = np.linspace(0, n_iter - 1, min(n_iter, SECONDARY_OPTIMAL_ITERATIONS)).astype(int)
        counts = np.zeros(len(priced))
        solved = 0
        for it in sample:
            picked = _solve_lineup_milp(shaped, matrix[:, it], 50000, [], 1, True, 1.0, 1, set(), set())
            if picked:
                counts[picked] += 1
                solved += 1
        if solved:
            for i, p in enumerate(priced):
                p["optimal_pct"] = round(float(counts[i]) / solved * 100.0, 2)

    # Ownership: the same pipeline as the main slate (cash consensus -> model
    # prior -> field sample), run on this slate's pool alone.
    implied: Dict[str, float] = {}
    for _, row in week_games_df.iterrows():
        spread, total = row.get("spread_line"), row.get("total_line")
        if pd.isna(spread) or pd.isna(total):
            continue
        implied[str(row["home_team"])] = (float(total) + float(spread)) / 2.0
        implied[str(row["away_team"])] = (float(total) - float(spread)) / 2.0
    cash_counts, n_cash, _ = _generate_cash_consensus_lineups(
        shaped, salary_cap=50000, pos_max_exposure={"DST": 0.5})
    ownership_input = [{
        "name": p["name"], "team": p["team"], "pos": p["pos"], "salary": p["salary"],
        "projection": p["projection"], "dk_pcts_all": p["dk_pcts_all"], "ownership_pct": None,
        "implied_total": implied.get(p["team"]),
        "cash_consensus_frac": cash_counts.get((p["name"], p["team"]), 0) / n_cash if n_cash else 0.0,
    } for p in shaped]
    predict_classic_ownership(ownership_input, week=week, seed=week, n_games=n_games or None)
    prior_own = {(p["name"], p["team"]): p["ownership_pct"]
                 for p in ownership_input if p["ownership_pct"] is not None}
    field = _drop_single_game_lineups(
        build_field_sample(shaped, prior_own, salary_cap=50000, K=FIELD_SAMPLE_K, seed=week))
    FIELD_SAMPLE_CACHE[(week, draft_group_id)] = {**field, "built_at": time.time(), "week": week}

    short = n_games < SHORT_SLATE_BELOW_GAMES
    for p in priced:
        key = (p["name"], p["team"])
        own = field["ownership_pct"].get(key, 0.0)
        if short:
            own = round((own + prior_own.get(key, own)) / 2.0, 1)
        p["ownership_proj"] = own
    if not short:
        _apply_ownership_cap(priced, own_key="ownership_proj", proj_key="dk_score")
    result["slate"]["short"] = short
    for p in priced:
        own = p["ownership_proj"]
        p["ownership_leverage"] = round(p["dk_score"] / own, 2) if own else 0.0
    return result


# ETR-mode fields (2026-12-20): stored as WHO is in each lineup, keyed by the
# pool's (name, team, salary, target ownership) -- NOT by projection -- and kept
# on disk so a server reload doesn't repeat the ~26 s build. See etr_field_cache.
ETR_FIELD_CACHE = etr_field_cache.EtrFieldCache(
    os.path.join(BASE_DIR, "data", "interim", "etr_field_cache"), memory_size=4, disk_keep=8)
_etr_field_build_lock = threading.Lock()  # concurrent cold requests wait for one build


def _etr_matched_field(all_players: list, filled_players: list, salary_cap: int,
                       week: Optional[int]) -> Optional[list]:
    """The contest field for ETR mode: lineups whose ownership matches the
    players' ownership_pct (ETR's numbers, hand edits on top).
    Inputs: all_players (every request player), filled_players (the same
    request's players after missing ownership was modelled in), cap, week (seed).
    Output: lineup list of THIS request's player dicts, or None if none could be
    built (caller falls back).
    Purpose: a stored field is reused across projection edits (membership is
    unchanged; scoring still reads the request's current projections through the
    re-attached dicts) and across server restarts; only a changed pool, salary,
    ownership, cap, K or builder code rebuilds it."""
    filled = {(p["name"], p["team"]): p.get("ownership_pct") for p in filled_players}
    pool, target = [], {}
    for p in all_players:
        if p.get("salary") is None or not (p.get("projection") or 0) > 0:
            continue
        key = (p["name"], p["team"])
        own = p.get("ownership_pct")
        own = filled.get(key) if own is None else own
        if own:
            pool.append(p)
            target[key] = float(own)
    by_key = {(p["name"], p["team"]): p for p in pool}
    code_sig = etr_field_cache.code_signature(field_simulator_module.__file__, load_archetype_params())
    cache_key = ETR_FIELD_CACHE.key(
        week, salary_cap, FIELD_SAMPLE_K,
        [(p["name"], p["team"], p["salary"], target[(p["name"], p["team"])]) for p in pool], code_sig)
    stored = ETR_FIELD_CACHE.get(cache_key)
    if stored is None:
        with _etr_field_build_lock:
            stored = ETR_FIELD_CACHE.get(cache_key)  # another request may have just built it
            if stored is None:
                field = build_field_sample_matched(pool, target, salary_cap=salary_cap, K=FIELD_SAMPLE_K, seed=week)
                print(f"ETR field: {field['k_built']} lineups, ownership off by {field['ownership_error']} pts (5%+ players)")
                if not field["lineups"]:
                    return None
                ETR_FIELD_CACHE.put(cache_key, etr_field_cache.to_keys(field["lineups"]))
                return field["lineups"]  # already this request's own dicts
    return etr_field_cache.hydrate(stored, by_key) or None


def _drop_single_game_lineups(field: Dict[str, Any]) -> Dict[str, Any]:
    """DK requires players from 2+ games. The field builder doesn't know that
    (it only matters on very small slates), so remove violating lineups and
    recount ownership. Players need a 'game' key. Returns a field dict."""
    lineups = field.get("lineups") or []
    keep = [lu for lu in lineups if len({p.get("game") for p in lu}) > 1]
    if len(keep) == len(lineups):
        return field
    counts: Dict[Tuple[str, str], int] = {}
    for lu in keep:
        for p in lu:
            counts[(p["name"], p["team"])] = counts.get((p["name"], p["team"]), 0) + 1
    own = {k: round(100.0 * c / len(keep), 1) for k, c in counts.items()} if keep else {}
    return {**field, "lineups": keep, "k_built": len(keep), "ownership_pct": own}


# Parquet mtime -> sims-per-game, so /api/sim_status stays cheap (read only
# the parquet footer, once per new run).
_SIM_ITERATIONS_BY_MTIME: Dict[tuple, int] = {}


@app.post("/api/freeze_week")
def freeze_week_endpoint(week: int, year: int = 2026, force: bool = False,
                         draft_group_id: Optional[int] = None):
    """Manual freeze / backfill: snapshots the CURRENT live payloads for a week
    regardless of lock time (source='backfill'). Skips kinds already frozen
    unless force=True. Use for weeks that locked before auto-freeze existed.
    WARNING: force=True overwrites EVERY game, including ones that already
    kicked off (their live data degrades after kickoff) -- normal updates need
    no manual freeze, the per-game freeze in week_freeze.serve handles them."""
    if dk_classic_slates.is_registered(year, draft_group_id):
        draft_group_id = None  # only the main slate is ever frozen
    if not draft_group_id and os.path.exists(SCHEDULE_CSV_PATH):
        sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
        wk = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]
        if not wk.empty:
            draft_group_id = _resolve_main_slate_dg_for(wk, year, None)
    lock = week_freeze.lock_ts(week, year, SCHEDULE_CSV_PATH)
    out = {}
    for kind, fn in (("projections", lambda: _get_week_projections_live(week, year, draft_group_id)),
                     ("sim_results", lambda: _get_week_sim_results_live(week, year))):
        if week_freeze.load(year, week, kind) is not None and not force:
            out[kind] = "already_frozen"
            continue
        res = fn()
        ok = bool(res and res.get("players" if kind == "projections" else "games"))
        if not ok:
            out[kind] = "empty_not_frozen"
            continue
        week_freeze.save(year, week, kind, res, source="backfill", lock=lock,
                         draft_group_id=draft_group_id, force=force, per_game=True)
        out[kind] = "frozen"
    return {"week": week, "draft_group_id": draft_group_id, **out}


@app.get("/api/sim_status")
def get_sim_status(week: int, year: int = 2026):
    """Cheap poll target (2026-09-23) so the Game Explorer / Showdown pages can
    auto-refresh when a new sim run lands, instead of serving whatever they
    loaded at page open until a manual reload.

    Inputs: week (int), year (int).
    Output: {
      week, version      -- _dfs_week_input_mtime: changes whenever the DFS
                            parquet, a roster file, or optimal_pct changes
                            (the same token week_sim_results' cache keys on)
      sims_updated_at    -- mtime of dfs_week_{week}_games.parquet (null if none)
      iterations         -- sims per game in that parquet (footer row count / week's games)
      running            -- sim_run_status marker dict while run_week_sim_2026 /
                            resim_games is writing a new run, else null
      results_ready      -- week_sim_results already computed for `version`
                            (false = the next /api/week_sim_results call rebuilds,
                            which takes minutes at 10K sims)
    }
    Reads no parquet data -- file mtimes, the parquet footer, and in-memory
    cache state only."""
    g_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_games.parquet")
    sims_updated_at, iterations = None, None
    if os.path.exists(g_path):
        sims_updated_at = os.path.getmtime(g_path)
        key = (week, sims_updated_at)
        if key not in _SIM_ITERATIONS_BY_MTIME:
            try:
                import pyarrow.parquet as pq
                rows = pq.read_metadata(g_path).num_rows
                n_games = 0
                if os.path.exists(SCHEDULE_CSV_PATH):
                    sched = pd.read_csv(SCHEDULE_CSV_PATH, usecols=["season", "week", "game_type"])
                    n_games = int(((sched["season"] == year) & (sched["week"] == week)
                                   & (sched["game_type"] == "REG")).sum())
                _SIM_ITERATIONS_BY_MTIME[key] = int(round(rows / n_games)) if n_games else None
            except Exception as e:  # noqa: BLE001 -- status is best-effort, never fail the poll
                print(f"sim_status: couldn't read {g_path} footer: {e}")
                _SIM_ITERATIONS_BY_MTIME[key] = None
        iterations = _SIM_ITERATIONS_BY_MTIME[key]
    version = _dfs_week_input_mtime(week, year)
    cache_key = (week, year)
    return {
        "week": week,
        "version": version,
        "sims_updated_at": sims_updated_at,
        "iterations": iterations,
        "running": read_sim_run_marker(week, BASE_DIR),
        "results_ready": bool(cache_key in WEEK_SIM_RESULTS_CACHE
                              and WEEK_SIM_RESULTS_CACHE_FRESHNESS.get(cache_key) == version),
    }


@app.get("/api/week_sim_results")
def get_week_sim_results(week: int = 1, year: int = 2026):
    """Per-game frozen results (see get_week_projections)."""
    return week_freeze.serve(year, week, "sim_results",
                             lambda: _get_week_sim_results_live(week, year),
                             SCHEDULE_CSV_PATH)


def _get_week_sim_results_live(week: int = 1, year: int = 2026):
    """Prepopulates every game in the week from the cached parquet sim data
    via run_simulation()'s own baseline cache-hit path, so the DFS site can
    show results immediately on load instead of requiring a per-game
    'Run Engine' click. Reuses get_rosters() for baseline overrides and
    run_simulation() for the actual computation — no new sim logic here."""
    reload_cache_if_changed()

    cache_key = (week, year)
    fresh_token = _dfs_week_input_mtime(week, year)
    if cache_key in WEEK_SIM_RESULTS_CACHE and WEEK_SIM_RESULTS_CACHE_FRESHNESS.get(cache_key) == fresh_token:
        return WEEK_SIM_RESULTS_CACHE[cache_key]

    # Serialise the expensive path: one caller computes, the rest wait and then
    # read the cache it populated.
    with _week_sim_locks_guard:
        compute_lock = _WEEK_SIM_LOCKS.setdefault(cache_key, threading.Lock())
    with compute_lock:
        if cache_key in WEEK_SIM_RESULTS_CACHE and WEEK_SIM_RESULTS_CACHE_FRESHNESS.get(cache_key) == fresh_token:
            return WEEK_SIM_RESULTS_CACHE[cache_key]
        # Recompute (bounded) if a resim landed mid-compute -- see the
        # input-change guard at the end of _compute_week_sim_results.
        for _ in range(3):
            result = _compute_week_sim_results(week, year, cache_key, fresh_token)
            new_token = _dfs_week_input_mtime(week, year)
            if new_token == fresh_token:
                return result
            fresh_token = new_token
        return result


def _compute_week_sim_results(week: int, year: int, cache_key: tuple, fresh_token: float = 0.0):
    json_cache_path = os.path.join(BASE_DIR, "data", "interim", f"week_{week}_sim_results.json")
    if not os.path.exists(SCHEDULE_CSV_PATH):
        raise HTTPException(status_code=404, detail="Schedule CSV file not found.")
    sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
    week_games_df = sched_df[(sched_df["week"] == week) & (sched_df["game_type"] == "REG")]
    expected_game_ids = set(week_games_df["game_id"].astype(str))
    if os.path.exists(json_cache_path):
        # Stale-cache guard: this file used to be trusted unconditionally
        # once written, so a roster/starter edit after it was generated
        # (e.g. a depth-chart change) never showed up here even though
        # run_simulation()'s own starter-mismatch check would have caught
        # it on a fresh compute -- this is exactly what caused the DFS
        # site and the analytics site to disagree on 2026-08-22 (see
        # WORKLOG.md). Treat it as stale if any input it was built from
        # (the games/players parquet, or that year's roster files) is
        # newer than the cache file itself.
        json_mtime = os.path.getmtime(json_cache_path)
        roster_glob = os.path.join(BASE_DIR, "data", "current_rosters", "**", f"*_traits_{year}.json")
        newest_roster_mtime = max(
            (os.path.getmtime(p) for p in glob.glob(roster_glob, recursive=True)), default=0.0
        )
        # The DFS-week parquet (data/interim/dfs_week_{N}_*.parquet) is now this
        # endpoint's real data source (see _compute_one_game's use_dfs_week) --
        # a re-run of run_week_sim_2026.py must invalidate this cache.
        dfs_week_mtime = max(
            (os.path.getmtime(os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_{kind}.parquet"))
             for kind in ("players", "games")
             if os.path.exists(os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_{kind}.parquet"))),
            default=0.0,
        )
        newest_input_mtime = max(LAST_LOADED_TIME_GAMES, LAST_LOADED_TIME_PLAYERS, newest_roster_mtime, dfs_week_mtime)
        if json_mtime >= newest_input_mtime:
            try:
                with open(json_cache_path, "r") as f:
                    res = json.load(f)
                # A per-game exception during the original compute (e.g. a
                # transient race writing dk_main_slate_pins.json) silently
                # drops that one game_id from `res["games"]` -- see the
                # per-game try/except below. The mtime check above can't
                # catch that (the file is genuinely newer than its inputs,
                # just incomplete), so a missing game_id would otherwise be
                # served forever until something else invalidates the cache.
                # Confirmed live 2026-09-17: week_2_sim_results.json was
                # missing 2026_02_CLE_TB this way. Treat an incomplete cache
                # as stale instead.
                cached_game_ids = set(res.get("games", {}).keys())
                missing = expected_game_ids - cached_game_ids
                if not missing:
                    WEEK_SIM_RESULTS_CACHE[cache_key] = res
                    WEEK_SIM_RESULTS_CACHE_FRESHNESS[cache_key] = fresh_token
                    return res
                print(f"week_{week}_sim_results.json cache is missing game(s) {sorted(missing)} -- recomputing.")
            except Exception as e:
                print(f"Error loading week sim results JSON cache: {e}")
        else:
            print(f"week_{week}_sim_results.json cache is stale (older than parquet/roster inputs) -- recomputing.")

    def _compute_one_game(away: str, home: str, game_id: str):
        roster_data = get_rosters(away, home, year)

        team_overrides = {}
        player_overrides = []
        for team in [away, home]:
            settings = roster_data[team]["team_settings"]
            team_overrides[team] = TeamOverride(
                plays_per_game=settings["plays_per_game"],
                def_pressure_rate=settings["def_pressure_rate"],
                proe=settings["proe"],
            )
            for p in roster_data[team]["roster"]:
                player_overrides.append(PlayerOverride(
                    name=p["name"],
                    team=team,
                    target_share=p["target_share"],
                    carry_share=p["carry_share"],
                    catch_rate=p["catch_rate"],
                    rush_td_share=p.get("rush_td_share", 0.0),
                    rec_td_share=p.get("rec_td_share", 0.0),
                    # Always None here regardless of get_rosters()'s own
                    # "ownership_proj" field (that one's a flat display
                    # default for the separate single-game Simulator page,
                    # not a real per-player value) -- the actual slate-wide
                    # deterministic ownership gets filled in below, in
                    # get_week_sim_results(), where the full player pool
                    # for the softmax is available.
                    ownership_proj=None,
                    pos=p["pos"],
                    salary=p["salary"],
                ))

        # Baseline values match each team's cached defaults exactly, so
        # run_simulation() takes its existing fast cache-hit path. use_dfs_week
        # steers it to this week's DFS parquet (real availability baked in) so
        # it doesn't live-re-sim every game with an injury/depth-chart move.
        req = SimulationRequest(
            away_team=away,
            home_team=home,
            year=year,
            iterations=1000,
            apply_weighting=False,
            team_overrides=team_overrides,
            player_overrides=player_overrides,
            use_cached_defaults=True,
            # Full 1,000-iteration solve, no sub-sampling -- Cam's call
            # (2026-09-17): this bulk prepopulation runs once per week (then
            # cached), so a few extra minutes across the whole slate is a
            # fine trade for the showdown optimal-captain/FLEX rates
            # (optimal_cpt_pct/optimal_flex_pct) baked into it being exact
            # rather than sampled from just 2 iterations. Measured ~20-25s
            # per game on a real Showdown-sized pool -- see
            # _compute_showdown_optimal_rates' docstring for the per-
            # iteration cost this scales from.
            optimizer_sample_cap=1000,
            use_dfs_week=week,
        )
        sim_res = run_simulation(req)
        return {
            "game_id": game_id,
            "away_team": away,
            "home_team": home,
            "summary": sim_res["summary"],
            "projections": sim_res["projections"],
            # binned distribution only -- drop the per-iteration `raw` arrays
            # (16 games x 1000 iters would bloat this cached payload)
            "game_distribution": ({k: v for k, v in sim_res["game_distribution"].items() if k != "raw"}
                                  if sim_res.get("game_distribution") else None),
        }

    # Each game's cache-hit computation is CPU-bound, GIL-bound pure-Python
    # work (the branch-and-bound optimizer solve) — a thread pool was tried
    # here and measured *slower* than plain serial (GIL contention/context-
    # switching overhead with no real concurrency to offset it), so this is
    # a straightforward loop.
    games_results = {}
    for _, row in week_games_df.iterrows():
        away = str(row["away_team"])
        home = str(row["home_team"])
        game_id = str(row["game_id"])
        try:
            games_results[game_id] = _compute_one_game(away, home, game_id)
        except Exception as e:
            print(f"Error prepopulating sim results for {game_id} ({away}@{home}): {e}")

    # Ownership is inherently relative to the WHOLE slate's player pool (a
    # softmax over ~300 players), not just the two teams in one game, so it
    # can't be computed inside _compute_one_game() above -- one pass here,
    # across every game's players combined, gets the right relative
    # scoring. Deterministic (seeded by week) since this feeds contest-
    # EV/portfolio metrics that need to be comparable run-to-run, not a
    # fresh random draw on every page load -- next week naturally gets a
    # different seed.
    all_players_flat = [p for g in games_results.values() for p in g["projections"]]

    # Vegas implied team total (spread_line here is home-team-favored-by;
    # positive spread_line correlates positively with home margin in this
    # schedule data -- verified against 10 seasons of actual results).
    implied_total_by_team: Dict[str, float] = {}
    for _, row in week_games_df.iterrows():
        spread = row.get("spread_line")
        total = row.get("total_line")
        if pd.isna(spread) or pd.isna(total):
            continue
        implied_total_by_team[str(row["home_team"])] = (float(total) + float(spread)) / 2.0
        implied_total_by_team[str(row["away_team"])] = (float(total) - float(spread)) / 2.0

    # Cash-lineup consensus: this slate's own top cash-optimal builds (see
    # _generate_cash_consensus_lineups' docstring for why this is a useful
    # ownership signal). Uses the same players_list shape _solve_lineup_ilp
    # expects -- only priced players can be in a real lineup at all.
    priced_for_ilp = [p for p in all_players_flat if p.get('salary') is not None]
    # Shared shape for both the cash-consensus generator and the field
    # simulator below -- dk_pcts_all is only used by the latter (pet-player
    # misread targeting needs the P25-P95 spread), harmless extra key for
    # the former.
    priced_shaped = [
        {'name': p['name'], 'team': p['team'], 'pos': p['pos'], 'salary': p['salary'],
         'projection': p['dk_points'], 'dk_pcts_all': p.get('dk_pcts_all')}
        for p in priced_for_ilp
    ]
    cash_counts, n_cash_generated, cash_consensus_lineups = _generate_cash_consensus_lineups(
        priced_shaped,
        salary_cap=50000,
        pos_max_exposure={'DST': 0.5},  # no single DST monopolizes every build -- see docstring
    )

    ownership_input = [
        {
            'name': p['name'], 'team': p['team'],
            'pos': p['pos'], 'salary': p['salary'], 'projection': p['dk_points'],
            'ownership_pct': p.get('ownership_proj'),
            'implied_total': implied_total_by_team.get(p['team']),
            'cash_consensus_frac': (cash_counts.get((p['name'], p['team']), 0) / n_cash_generated) if n_cash_generated else 0.0,
        }
        for p in all_players_flat
    ]
    # Ownership PRIOR (salary/Vegas/cash-consensus-blended) -- seeds field
    # construction below (leverage fading, additive-ownership steering; see
    # field_simulator.py's module docstring for the chicken-and-egg
    # rationale) AND, via field_sample['ownership_pct'] a few lines down,
    # ends up as the actual displayed/exported ownership_proj for every
    # player on the week_projections response -- despite what the "no
    # longer the displayed number" phrasing above used to say, tracing
    # p['ownership_proj'] = field_sample['ownership_pct'].get(...) shows the
    # field's own realized rates come directly off whichever prior seeded
    # its archetype composition. So this IS worth the trained model, not
    # just the heuristic.
    predict_classic_ownership(ownership_input, week=week, seed=week)
    prior_own = {
        (p['name'], p['team']): own_p['ownership_pct']
        for p, own_p in zip(all_players_flat, ownership_input)
        if own_p['ownership_pct'] is not None
    }

    # Build the actual tournament field sample -- archetype-composed (sharp
    # / fake_sharp / casual / toilet, see field_simulator.py and
    # docs/implementation_plans/field_simulation_implementation_plan.md).
    # Cached (keyed by week; this endpoint only ever operates on the
    # default/main slate today, same as _compute_one_game()) so
    # /api/optimize and /api/field_sample reuse this build instead of
    # repeating it on every request -- the "build/score cache split" the
    # plan calls out as the actual fix for optimizer-edit latency.
    field_sample = build_field_sample(
        priced_shaped, prior_own, salary_cap=50000, K=FIELD_SAMPLE_K, seed=week,
    )
    FIELD_SAMPLE_CACHE[(week, None)] = {**field_sample, 'built_at': time.time(), 'week': week}

    # Final, DISPLAYED ownership is the field sample's own observed per-player
    # frequency, then soft-capped: the archetype builder over-rosters the top
    # value plays (chalk WR/RB come out 60-80%), unrealistic for a large NFL
    # field -- see _apply_ownership_cap / _ownership_soft_cap.
    for p in all_players_flat:
        p['ownership_proj'] = field_sample['ownership_pct'].get((p['name'], p['team']))
    _apply_ownership_cap(all_players_flat, own_key='ownership_proj', proj_key='dk_points')
    for p in all_players_flat:
        fo = p.get('ownership_proj')
        p['ownership_leverage'] = round(p['dk_points'] / fo, 2) if fo else 0.0

    result = {"week": week, "games": games_results, "cash_consensus_lineups": cash_consensus_lineups}

    # Mid-compute input change guard (2026-09-29): this compute takes ~20 min,
    # and _get_dfs_week_by_game_id() mtime-reloads per game -- so a
    # resim_games_2026.py run landing mid-compute gives games processed before
    # it the OLD sim and games after it the NEW one. Persisting that mixed
    # result would mark it fresh (the JSON ends up newer than the parquet).
    # Seen live: NYJ@CHI kept pre-injury Breece Hall projections while
    # MIA@MIN got the post-injury ones. Don't cache; the caller recomputes.
    if fresh_token and _dfs_week_input_mtime(week, year) != fresh_token:
        print(f"Week {week} sim inputs changed during compute -- not caching this (mixed) result.")
        return result

    try:
        os.makedirs(os.path.dirname(json_cache_path), exist_ok=True)
        with open(json_cache_path, "w") as f:
            json.dump(result, f)
        print(f"Saved week {week} sim results to JSON cache.")
    except Exception as e:
        print(f"Error saving week sim results JSON cache: {e}")

    WEEK_SIM_RESULTS_CACHE[cache_key] = result
    WEEK_SIM_RESULTS_CACHE_FRESHNESS[cache_key] = fresh_token
    return result

def _priced_pool_for_week(week: int, year: int) -> List[Dict[str, Any]]:
    """Rebuilds the priced player pool (the shape _generate_cash_consensus_lineups
    expects) from get_week_sim_results' cached per-game projections. A short,
    deliberate re-derivation of the same ~6 lines get_week_sim_results uses to
    build its own priced_shaped -- that function can't call itself, and this
    only runs on the exclusion path (rare, user-triggered), so it's cheaper to
    duplicate than to restructure the heavy pipeline function around it."""
    week_data = get_week_sim_results(week=week, year=year)
    all_players_flat = [p for g in week_data.get("games", {}).values() for p in g.get("projections", [])]
    return [
        {'name': p['name'], 'team': p['team'], 'pos': p['pos'], 'salary': p['salary'],
         'projection': p['dk_points'], 'dk_pcts_all': p.get('dk_pcts_all')}
        for p in all_players_flat if p.get('salary') is not None
    ]


def _cash_source(source: str) -> str:
    """Validate the Cash Lineups projection-source param ("sim" or "etr")."""
    if source not in cash_pool_store.SOURCES:
        raise HTTPException(status_code=400, detail=f"unknown projection source {source!r}")
    return source


def _etr_cash_pool(week: int, year: int) -> Tuple[List[Dict[str, Any]], Dict[str, Any]]:
    """(ETR player pool, file info) for the Cash Lineups page. The pool is empty,
    with info["available"] False and a reason, when there is no usable export --
    including a file that mostly lists another week's games, which would build
    and later grade the wrong lineups."""
    payload = get_etr_projections(week=week, year=year)
    if not payload.get("available"):
        return [], {"available": False, "reason": payload.get("reason")}
    share = (payload.get("week_check") or {}).get("share", 0.0)
    if share < etr_projections.WEEK_OK_SHARE:
        return [], {"available": False,
                    "reason": f"{payload['file']} does not look like week {week} "
                              f"(only {share:.0%} of its games match)."}
    rows = get_week_projections(week=week, year=year).get("players", [])
    pool = etr_projections.build_cash_pool(payload, rows)
    info = {"available": True, "file": payload["file"], "file_mtime": payload["file_mtime"],
            "n_omitted": sum(1 for p in pool if p["etr_omitted"]),
            "n_added": sum(1 for p in pool if p["etr_only"]),
            "n_sim_fallback": sum(1 for p in pool if not p["etr"])}
    return pool, info


def _etr_cash_lineups(week: int, year: int, excluded: list, locked: list) -> Dict[str, Any]:
    """The ETR version of _cash_lineups_with_pool: same 10-build solve and
    exposure rules, ETR projections. Players ETR omits stay out unless locked.
    The response also carries the pool (the page's table) and the file info."""
    pool, info = _etr_cash_pool(week, year)
    excluded_keys = {(e.get('name'), e.get('team')) for e in (excluded or [])}
    locked_keys = {(e.get('name'), e.get('team')) for e in (locked or [])}
    solve_pool = [p for p in pool if (p['name'], p['team']) not in excluded_keys
                  and (not p['etr_omitted'] or (p['name'], p['team']) in locked_keys)]
    _, n_generated, lineups = _generate_cash_consensus_lineups(
        solve_pool, salary_cap=50000, pos_max_exposure={'DST': 0.5}, locked_keys=locked_keys,
    )
    return {
        "week": week, "source": "etr", "lineups": lineups, "n_generated": n_generated,
        "excluded": excluded or [], "locked": locked or [], "pool": pool, "etr": info,
    }


def _cash_lineups_with_pool(
    week: int, year: int, excluded: List[Dict[str, str]], locked: List[Dict[str, str]]
) -> Dict[str, Any]:
    """Re-solves this slate's top cash-optimal builds with `excluded` players
    hard-removed from the pool and `locked` players forced into every build
    (see _generate_cash_consensus_lineups' locked_keys). Cheap: the week's
    sims/projections are already cached (see _priced_pool_for_week), so this
    only re-runs the ILP consensus loop (~10 solves), not the sims."""
    pool = _priced_pool_for_week(week, year)
    excluded_keys = {(e.get('name'), e.get('team')) for e in (excluded or [])}
    locked_keys = {(e.get('name'), e.get('team')) for e in (locked or [])}
    filtered_pool = [p for p in pool if (p['name'], p['team']) not in excluded_keys]
    _, n_generated, lineups = _generate_cash_consensus_lineups(
        filtered_pool, salary_cap=50000, pos_max_exposure={'DST': 0.5}, locked_keys=locked_keys,
    )
    return {
        "week": week, "lineups": lineups, "n_generated": n_generated,
        "excluded": excluded or [], "locked": locked or [],
    }


@app.get("/api/week_cash_lineups")
def get_week_cash_lineups(week: int = 1, year: int = 2026, source: str = "sim"):
    """This slate's own top-10 cash-optimal (pure median, zero-variance)
    lineups for the Cash Lineups page -- the same builds
    _generate_cash_consensus_lineups() already produces as an ownership
    signal inside get_week_sim_results(), just surfaced directly instead of
    only feeding the softmax.

    Applies this week's saved player-pool overrides (cash_pool_store), if
    any, so a previously hand-excluded/locked player stays that way on every
    plain reload, not just right after clicking Rerun. With no overrides
    saved, this is a cheap thin wrapper reusing get_week_sim_results' cache;
    with overrides, it re-solves the consensus builds (see
    _cash_lineups_with_pool).

    source="etr" solves the same way on ETR's projections, with its own saved
    pool overrides (see _etr_cash_lineups)."""
    source = _cash_source(source)
    pool = cash_pool_store.read_pool(year, week, source)
    if source == "etr":
        return _etr_cash_lineups(week, year, pool["excluded"], pool["locked"])
    if not pool["excluded"] and not pool["locked"]:
        week_data = get_week_sim_results(week=week, year=year)
        return {
            "week": week, "lineups": week_data.get("cash_consensus_lineups", []),
            "excluded": [], "locked": [],
        }
    return _cash_lineups_with_pool(week, year, pool["excluded"], pool["locked"])


@app.post("/api/week_cash_lineups")
def regenerate_week_cash_lineups(
    week: int = 1, year: int = 2026,
    excluded: List[Dict[str, str]] = Body(default=[]),
    locked: List[Dict[str, str]] = Body(default=[]),
    source: str = "sim",
):
    """Button-triggered rerun for the Cash Lineups page: re-solves the
    consensus builds with `excluded` players removed and `locked` players
    forced in, and persists both lists (cash_pool_store) so they're still
    applied the next time this week is loaded via the GET above -- these
    calls don't need to be re-made every visit."""
    source = _cash_source(source)
    cash_pool_store.write_pool(year, week, excluded, locked, source)
    if source == "etr":
        return _etr_cash_lineups(week, year, excluded, locked)
    return _cash_lineups_with_pool(week, year, excluded, locked)

@app.get("/api/field_sample")
def get_field_sample(week: int = 1, year: int = 2026, sample_lineups: int = 20):
    """Inspection endpoint for the archetype-composed tournament field
    sample built inside get_week_sim_results() (see field_simulator.py and
    docs/implementation_plans/field_simulation_implementation_plan.md) --
    lets us look at what the field actually looks like without needing the
    full Optimizer UI. Triggers a week_sim_results compute (which populates
    FIELD_SAMPLE_CACHE as a side effect) if this week hasn't been built yet
    this process lifetime; otherwise this is a cheap cache read.

    `sample_lineups` caps how many of the built field's actual lineups are
    returned in full (the field can be 1000+ lineups; returning all of them
    on every request is wasteful when you usually just want to eyeball a
    handful plus the aggregate composition/ownership).
    """
    cache_key = (week, None)
    if cache_key not in FIELD_SAMPLE_CACHE:
        get_week_sim_results(week=week, year=year)  # populates FIELD_SAMPLE_CACHE as a side effect
    field = FIELD_SAMPLE_CACHE.get(cache_key)
    if field is None:
        raise HTTPException(status_code=404, detail=f"No field sample available for week {week}.")

    lineups = field.get('lineups', [])
    return {
        "week": week,
        "built_at": field.get('built_at'),
        "k_built": field.get('k_built'),
        "archetype_counts": field.get('archetype_counts'),
        "ownership_pct": {f"{name}|{team}": pct for (name, team), pct in field.get('ownership_pct', {}).items()},
        "sample_lineups": [
            [{"name": p["name"], "team": p["team"], "pos": p["pos"], "salary": p["salary"], "projection": p["projection"]} for p in lu]
            for lu in lineups[:sample_lineups]
        ],
    }

@app.get("/api/games")
def get_games(week: int = 1, draft_group_id: Optional[int] = None):
    """Returns schedule, Vegas lines, dynamic team records, and DFS slate tags for a week."""
    if not os.path.exists(SCHEDULE_CSV_PATH):
        raise HTTPException(status_code=404, detail="Schedule CSV file not found.")

    df = pd.read_csv(SCHEDULE_CSV_PATH)
    # Routed through _resolve_dk_pool (prelock snapshot first) rather than a
    # direct get_dk_salaries(draft_group_id=...) call -- see run_simulation's
    # salary lookup fix for why even a caller-supplied, once-correct
    # draft_group_id can't be trusted for a past week once DK repoints it.
    dk = _resolve_dk_pool(df[(df["week"] == week) & (df["game_type"] == "REG")], 2026, draft_group_id)
    secondary = dk_classic_slates.get_secondary(2026, week, draft_group_id)

    # Calculate records for all teams prior to the selected week
    records = {} # Team name -> [wins, losses, ties]
    past_games = df[(df["week"] < week) & (df["game_type"] == "REG")]
    
    all_teams = set(df["away_team"].unique()).union(set(df["home_team"].unique()))
    for team in all_teams:
        records[team] = [0, 0, 0]
        
    for _, row in past_games.iterrows():
        away = row["away_team"]
        home = row["home_team"]
        a_score = row.get("away_score")
        h_score = row.get("home_score")
        
        if pd.notna(a_score) and pd.notna(h_score):
            if a_score > h_score:
                records[away][0] += 1
                records[home][1] += 1
            elif h_score > a_score:
                records[home][0] += 1
                records[away][1] += 1
            else:
                records[away][2] += 1
                records[home][2] += 1
                
    week_df = df[(df["week"] == week) & (df["game_type"] == "REG")]
    
    games = []
    for _, row in week_df.iterrows():
        # Parse Vegas spread from home team perspective
        home_spread = row.get("spread_line", 0.0)
        total_line = row.get("total_line", 45.0)
        away_ml = row.get("away_moneyline")
        home_ml = row.get("home_moneyline")
        
        away_team = str(row["away_team"])
        home_team = str(row["home_team"])
        weekday = str(row.get("weekday", "Sunday"))
        gametime = str(row.get("gametime", "13:00"))

        # Slate tagging: prefer the real DraftKings Main Slate roster
        # (dk["main_slate_teams"], from get_dk_salaries()) when live -- it's
        # ground truth for which games DK actually bundles into its flagship
        # contests. Falls back to a weekday/time heuristic (Thu/Fri/Sat/Mon
        # and Sun games at/after 20:00 are night games, not on Main) when the
        # live feed hasn't been fetched successfully yet.
        if secondary is not None and not dk["is_live"]:
            teams = set(secondary.get("teams") or [])
            is_main = away_team in teams and home_team in teams
        elif dk["is_live"] and dk["main_slate_teams"]:
            is_main = away_team in dk["main_slate_teams"] and home_team in dk["main_slate_teams"]
        else:
            is_main = True
            if weekday in ["Thursday", "Monday", "Friday", "Saturday"]:
                is_main = False
            elif weekday == "Sunday" and gametime >= "20:00":
                is_main = False

        away_rec = records.get(away_team, [0, 0, 0])
        home_rec = records.get(home_team, [0, 0, 0])
        
        away_rec_str = f"{away_rec[0]}-{away_rec[1]}" + (f"-{away_rec[2]}" if away_rec[2] > 0 else "")
        home_rec_str = f"{home_rec[0]}-{home_rec[1]}" + (f"-{home_rec[2]}" if home_rec[2] > 0 else "")
            
        games.append({
            "game_id": str(row["game_id"]),
            "away_team": away_team,
            "home_team": home_team,
            "away_record": away_rec_str,
            "home_record": home_rec_str,
            "gameday": str(row["gameday"]),
            "gametime": gametime,
            "weekday": weekday,
            # NaN (a game the books haven't posted yet) is not valid JSON and
            # used to 500 the whole route -> frontend fell back to MOCK games.
            "spread_line": None if pd.isna(home_spread) else float(home_spread),
            "total_line": None if pd.isna(total_line) else float(total_line),
            "away_moneyline": None if pd.isna(away_ml) else int(away_ml),
            "home_moneyline": None if pd.isna(home_ml) else int(home_ml),
            "dk_main": is_main,
            "fd_main": is_main
        })
        
    return {"week": week, "games": games}


@app.post("/api/refresh_vegas_lines")
def post_refresh_vegas_lines(year: int = 2026):
    """Button-triggered refresh: re-pulls the nflverse schedule feed (spread,
    total, moneylines, odds) via nfl_data_py and overwrites
    data/external/schedule_{year}.csv in place. Every endpoint that reads
    Vegas lines (get_games above, run_simulation, etc.) reads that CSV fresh
    on each request, so the new lines apply immediately -- no cache to bust,
    no server restart needed. Note: pre-simulated game/player caches
    (data/interim/sim_results_2026_*.parquet) were baked with whatever lines
    were live at sim time and are NOT retroactively updated by this -- only a
    fresh /api/simulate call picks up the new baseline.
    """
    try:
        return refresh_vegas_lines(year)
    except Exception as e:
        raise HTTPException(status_code=502, detail=f"Vegas line refresh failed: {e}")


# -------------------------------------------------------------------------
# DK INJURY REPORT (2026-11-05) -- see docs/injury_report/README.md.
# 2026-11-12: a finished run now also pushes the report into the ledger + week
# sheets and resims games whose lineup changed (scripts/roster_management/
# injury_apply.py); the hook below registers it with the background job.
# -------------------------------------------------------------------------
def _injury_apply_hook():
    """Runs in the injury-report thread after a good report write: ledger + sheets + compile +
    resim of material, unkicked games. Records its own result/errors (never raises)."""
    injury_apply.apply_and_resim()


injury_report_job.set_post_run_hook(_injury_apply_hook)


@app.get("/api/injury_report")
def get_injury_report():
    """The last good injury report plus the state of any run in progress:
    {"report": {...} | null, "run": {state, phase, done, total, error, ...}}.
    `report` is null until the first run has finished."""
    return {"report": injury_report_job.read_latest(), "run": injury_report_job.get_status(),
            "apply": injury_apply.read_apply()}


_ROSTER_CHECK_CACHE: Dict[str, Any] = {"key": None, "value": None}


def _roster_check_key(week: int) -> tuple:
    """Inputs: week. Output: mtimes of everything the roster check reads, so the cached result
    is reused until a report, sheet, compiled roster or sim changes."""
    paths = [injury_apply.sync.REPORT_PATH,
             os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet"),
             os.path.join(BASE_DIR, "data", "external", "schedule_2026.csv")]
    for folder in (os.path.join(BASE_DIR, "data", "overrides", "2026", f"week_{week:02d}"),
                   os.path.join(BASE_DIR, "data", "current_rosters", "dfs")):
        if os.path.isdir(folder):
            paths += [os.path.join(folder, f) for f in sorted(os.listdir(folder))]
    return (week,) + tuple(os.path.getmtime(p) if os.path.exists(p) else 0 for p in paths)


@app.get("/api/roster_check")
def get_roster_check(week: Optional[int] = Query(None, ge=1, le=22)):
    """DraftKings rosters vs our week sheets (starting QB, membership, availability) plus games
    whose cached sim disagrees with the sheets. Read-only; DK data is from the last injury
    report run. See src/data_pipeline/dk_roster_check.py."""
    week = week or injury_apply.sync.current_week()
    if week is None:
        raise HTTPException(status_code=404, detail="No unkicked week left in the schedule.")
    report = injury_report_job.read_latest()
    if report is None:
        raise HTTPException(status_code=404, detail="No injury report yet -- run it first.")
    key = _roster_check_key(week)
    if _ROSTER_CHECK_CACHE["key"] != key:
        _ROSTER_CHECK_CACHE.update(key=key, value=run_roster_check(week, report, BASE_DIR))
    return _ROSTER_CHECK_CACHE["value"]


@app.post("/api/injury_report/refresh")
def post_injury_report_refresh():
    """Button-triggered run (like the Vegas lines button, but ~2 minutes, so it
    runs in a background thread and the page polls GET /api/injury_report for
    progress). Starting while a run is already going is harmless: it returns the
    running status with started=false."""
    return injury_report_job.start_run()


# -------------------------------------------------------------------------
# OPTIMIZER PERSISTENCE (DFS Optimizer weekly working state -- see
# src/api/optimizer_store.py and docs/implementation_plans/optimizer_persistence_plan.md)
# -------------------------------------------------------------------------
def _optimizer_variant(variant: str) -> str:
    """Validate the optimizer-store variant query param ("" = sim, "etr")."""
    try:
        return optimizer_store.clean_variant(variant)
    except ValueError as e:
        raise HTTPException(status_code=400, detail=str(e))


@app.exception_handler(optimizer_store.SaveUnreadableError)
def _save_unreadable(request, exc):
    """Optimizer state / save slots: tell the page, so it doesn't autosave over the file."""
    return JSONResponse(status_code=500, content={"detail": str(exc)})


@app.get("/api/optimizer/state")
def get_optimizer_state(week: int = Query(..., ge=1, le=22), season: int = 2026, variant: str = ""):
    """The DFS Optimizer's saved working state for a week (settings + manual
    overlay + slate). Empty object when nothing has been saved yet.
    `variant="etr"` reads the ETR-mode optimizer's separate store."""
    return optimizer_store.read_state(season, week, _optimizer_variant(variant))


@app.put("/api/optimizer/state")
def put_optimizer_state(
    state: Dict[str, Any] = Body(...),
    week: int = Query(..., ge=1, le=22),
    season: int = 2026,
    variant: str = "",
):
    """Persist the Optimizer's working state for a week (debounced autosave from
    the frontend). The body is stored as-is."""
    return optimizer_store.write_state(season, week, state, _optimizer_variant(variant))


@app.get("/api/optimizer/builds")
def list_optimizer_builds(week: int = Query(..., ge=1, le=22), season: int = 2026, variant: str = ""):
    """Summaries of every saved Optimize run for a week, newest first."""
    return optimizer_store.list_builds(season, week, _optimizer_variant(variant))


@app.get("/api/optimizer/builds/{build_id}")
def get_optimizer_build(build_id: str, week: int = Query(..., ge=1, le=22), season: int = 2026, variant: str = ""):
    b = optimizer_store.read_build(season, week, build_id, _optimizer_variant(variant))
    if b is None:
        raise HTTPException(status_code=404, detail="build not found")
    return b


@app.post("/api/optimizer/builds")
def create_optimizer_build(
    build: Dict[str, Any] = Body(...),
    week: int = Query(..., ge=1, le=22),
    season: int = 2026,
    variant: str = "",
):
    """Save one Optimize run (lineups + the frozen inputs that produced them).

    A build made on a smaller Classic slate is tagged here (slate.secondary), so
    main-slate grading and paper entries can tell it apart. Main-slate builds
    are saved exactly as sent."""
    slate = build.get("slate") or {}
    rec = dk_classic_slates.get_secondary(season, week, slate.get("draft_group_id"))
    if rec is not None:
        build = {**build, "slate": {**slate, "secondary": True, "label": rec.get("label")}}
    return optimizer_store.write_build(season, week, build, _optimizer_variant(variant))


def _live_build_contest(settings: Dict[str, Any]) -> Dict[str, Any]:
    """`settings["contest"]` (the DK Contest Picker's selection), or {} if
    it's stale. The picker sets `contest` and the plain `entryFee` field
    together (see Optimizer.jsx's ContestPicker.applyContest), but only
    `entryFee` has any other edit path after that -- so once the two
    disagree, `contest`'s name/prize_pool/payout table no longer describes
    the fee this build actually carries, and trusting it silently attaches
    the wrong contest to the lineups (bit two High Stakes batches
    2026-09-16, both stuck on a stale Screen Pass selection from an earlier
    run). Treating that disagreement as "no contest attached" instead falls
    back to the same label-based contest_name/plain-entryFee path a build
    that never had one goes through."""
    contest = settings.get("contest") or {}
    manual_fee = settings.get("entryFee")
    if contest and manual_fee is not None and contest.get("entry_fee") is not None \
            and float(contest["entry_fee"]) != float(manual_fee):
        return {}
    return contest


def _bulk_register_paper_entries(build: Dict[str, Any], account_id: str) -> int:
    """When a Build gets tagged to a bankroll account, register each of its
    lineups as a paper_entries.json row (see paper_store.py) so
    scripts/dfs_ownership/score_paper_entries.py can settle them exactly like
    any individually-flagged paper entry -- no changes needed to that script.
    Carries prize_pool/paying_positions/contest_type through on each entry so
    a later payout estimate (get_default_payout_structure) has what it needs
    without re-reading the build file. Classic-only for now (Builds are a
    classic-optimizer concept; Showdown has its own per-lineup 📝 flag flow
    straight into paper_store, which this doesn't touch)."""
    settings = build.get("settings") or {}
    contest = _live_build_contest(settings)
    contest_name = contest.get("name") or build.get("label") or build.get("build_id")
    entry_fee = contest.get("entry_fee", settings.get("entryFee")) or 0
    max_entries = contest.get("field_size") or settings.get("contestSize") or 1
    week = build.get("week")
    season = build.get("season", 2026)

    slate = build.get("slate") or {}
    slate_id = (dk_classic_slates.folder_name(season, week, slate.get("draft_group_id"))
                if slate.get("secondary") else "main_slate")

    n = 0
    for lineup in build.get("lineups") or []:
        entry = {
            "slate_format": "classic",
            "source": "optimize",
            "label": build.get("label"),
            "contest_name": contest_name,
            "entry_fee": entry_fee,
            "max_entries": max_entries,
            "players": lineup.get("players", []),
            "model": lineup,
            "build_id": build.get("build_id"),
            "account_id": account_id,
            "projection_source": build.get("projection_source") or "sim",
            "prize_pool": contest.get("prize_pool"),
            "paying_positions": contest.get("paying_positions"),
            "contest_type": settings.get("contestType"),
            # DK's own real rank-by-rank payout table, when the attached
            # contest carries one (dk_scraper.get_dk_contest_payout) -- lets
            # score_paper_entries.py's _estimated_payout skip the generic
            # curve approximation entirely. None on a contest attached only
            # via prize_pool/paying_positions (the /api/dk/contests summary
            # shape, not the per-contest payout endpoint).
            "payout_tiers": contest.get("payout_tiers"),
        }
        paper_store.add_entry(season, week, slate_id, entry)
        n += 1
    return n


@app.patch("/api/optimizer/builds/{build_id}")
def patch_optimizer_build(
    build_id: str,
    patch: Dict[str, Any] = Body(...),
    week: int = Query(..., ge=1, le=22),
    season: int = 2026,
    variant: str = "",
):
    """Update a build's label / pinned / submitted / submission / account_id
    fields. Setting account_id to a NEW value (first tag, or a change from
    whatever it was) bulk-registers every one of the build's lineups as a
    paper entry under that account -- see _bulk_register_paper_entries."""
    variant = _optimizer_variant(variant)
    prior = optimizer_store.read_build(season, week, build_id, variant)
    prior_account_id = prior.get("account_id") if prior else None

    b = optimizer_store.patch_build(season, week, build_id, patch, variant)
    if b is None:
        raise HTTPException(status_code=404, detail="build not found")

    new_account_id = patch.get("account_id")
    if new_account_id and new_account_id != prior_account_id:
        _bulk_register_paper_entries(b, new_account_id)

    return b


@app.delete("/api/optimizer/builds/{build_id}")
def delete_optimizer_build(build_id: str, week: int = Query(..., ge=1, le=22), season: int = 2026, variant: str = ""):
    return {"deleted": optimizer_store.delete_build(season, week, build_id, _optimizer_variant(variant))}


@app.post("/api/optimizer/prune")
def prune_optimizer_builds(week: int = Query(..., ge=1, le=22), season: int = 2026, variant: str = ""):
    """Delete a week's throwaway autosave builds (not pinned / labeled / submitted)."""
    return {"removed": optimizer_store.prune_builds(season, week, _optimizer_variant(variant))}


@app.get("/api/etr/projections")
def get_etr_projections(week: int = Query(..., ge=1, le=22), year: int = 2026):
    """ETR (Establish The Run) projections joined to this week's DFS player pool
    -- see src/api/etr_projections.py. Reads the newest CSV in data/etr/ (a
    gitignored, hand-dropped export). `available: false` when there is no file."""
    pool = get_week_projections(week=week, year=year)
    pool_rows = pool.get("players", []) if isinstance(pool, dict) else (pool or [])
    sched = pd.read_csv(SCHEDULE_CSV_PATH)
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    games = list(zip(wk["away_team"], wk["home_team"]))
    return etr_projections.build_payload(week, pool_rows, games)


class EtrShowdownPlayer(BaseModel):
    name: str
    team: str
    pos: str


class EtrShowdownRequest(BaseModel):
    away_team: str
    home_team: str
    week: Optional[int] = None
    players: List[EtrShowdownPlayer]


@app.post("/api/etr/showdown")
def get_etr_showdown(req: EtrShowdownRequest):
    """ETR projections for ONE Showdown game, matched to the posted pool
    (kickers included) -- see etr_projections.build_showdown_payload."""
    return etr_projections.build_showdown_payload(
        req.away_team, req.home_team, [p.dict() for p in req.players], week=req.week)


class ShowdownFieldPlayer(BaseModel):
    name: str
    team: str
    pos: str
    salary: float
    projection: Optional[float] = None
    ownership_pct: Optional[float] = None        # FLEX ownership %
    cpt_ownership_pct: Optional[float] = None    # CPT ownership %
    excluded: Optional[bool] = False


class ShowdownFieldLineup(BaseModel):
    cpt: str
    flex: List[str]


class ShowdownFieldRequest(BaseModel):
    players: List[ShowdownFieldPlayer]
    field_size: int
    cpt: Optional[str] = None                    # core: captain (optional)
    flex: List[str] = []                         # core: flex players already chosen
    top_partners: int = 14
    top_lineups: int = 10
    lineups: List[ShowdownFieldLineup] = []      # lineups to check for crowding


@app.post("/api/showdown/field")
def showdown_field(req: ShowdownFieldRequest):
    """Showdown field model (src/nfl_sim/showdown_field_model.py): for a core (captain and/or flex players) the share
    of the field holding it, its most common partners and completions with calibrated expected copies, plus the
    expected copies / crowdedness of any lineups posted in `lineups`. Display only: no optimizer state is read or
    written. 400 for a bad pool or unknown player name; 503 if the learned parameters are missing."""
    from src.nfl_sim import showdown_field_model as sf
    try:
        field = sf.build_field([p.dict() for p in req.players], req.field_size)
        out = sf.partner_view(field, req.cpt, req.flex, req.top_partners, req.top_lineups)
        out["lineup_crowding"] = sf.crowding(field, [l.dict() for l in req.lineups]) if req.lineups else []
        out["pool_size"] = int(len(field.pool))
        out["params"] = {"tier": field.tier, "gamma": round(field.gamma, 3), "kappa": round(field.kappa, 3)}
        return out
    except FileNotFoundError:
        raise HTTPException(status_code=503, detail="showdown field parameters not generated (phase7_params.py)")
    except (ValueError, KeyError) as e:
        raise HTTPException(status_code=400, detail=f"showdown field: {e}")


class TippingPointsRequest(BaseModel):
    away_team: str
    home_team: str
    week: Optional[int] = None
    retry: bool = False                          # clear a failed run and start again


@app.post("/api/tipping_points")
def tipping_points(req: TippingPointsRequest):
    """Tipping points for one Showdown game from its ETR export (src/api/tipping_points_job.py, plan:
    docs/implementation_plans/lineup_conditions_plan.md). For each player: the score that makes him the optimal captain / optimal
    flex / a piece of a lineup within the top-1% line, and his own chance of getting there. Takes ~100 s the first time per ETR
    file, so this starts a detached job and returns {status: 'running'} until the cache exists; poll the same call. Statuses:
    ready | running | unavailable (no one-game ETR file) | failed. Display only: no optimizer state is read or written."""
    from src.api import tipping_points_job as tp
    return tp.get_payload(req.away_team, req.home_team, req.week, retry=req.retry)


class LineupNeedsRequest(BaseModel):
    away_team: str
    home_team: str
    week: Optional[int] = None
    lineups: List[List[Union[str, Dict[str, Any]]]]   # each: six players, CAPTAIN FIRST; a name or {name, team, pos}
    retry: bool = False


@app.post("/api/lineup_needs")
def lineup_needs_endpoint(req: LineupNeedsRequest):
    """What each given Showdown lineup needs to win and what sinks it (src/api/lineup_needs_job.py + lineup_needs.py, plan Phase 5).
    Same ETR one-game file as /api/tipping_points. First call per file starts a detached job (~20 s: 10,000 draws and one optimum
    per draw) and returns {status: 'running'}; poll the same call. Ready payload: per lineup its odds of reaching the top-1% line /
    missing the cash line, a per-player needs table, ranked ways to win / bust, plain-English lines. Display only; independent draws
    (no stack correlation) -- see the payload's `limits`. At most 25 lineups per request."""
    from src.api import lineup_needs_job as lj
    return lj.get_payload(req.away_team, req.home_team, req.week, req.lineups, retry=req.retry)


# -------------------------------------------------------------------------
# BANKROLL ACCOUNTS -- named paper/real buckets a Build (or, for Showdown,
# a directly-flagged paper entry) tags itself into via account_id, so
# /api/bankroll can roll up cost/winnings per account. See account_store.py.
# -------------------------------------------------------------------------
@app.get("/api/accounts")
def list_accounts():
    return {"accounts": account_store.list_accounts()}


@app.post("/api/accounts")
def create_account(payload: Dict[str, Any] = Body(...)):
    try:
        return account_store.create_account(
            payload.get("label", ""), payload.get("kind", ""),
            payload.get("starting_bankroll", 0.0))
    except ValueError as e:
        raise HTTPException(status_code=400, detail=str(e))


@app.patch("/api/accounts/{account_id}")
def patch_account(account_id: str, patch: Dict[str, Any] = Body(...)):
    a = account_store.patch_account(account_id, patch)
    if a is None:
        raise HTTPException(status_code=404, detail="account not found")
    return a


@app.delete("/api/accounts/{account_id}")
def delete_account(account_id: str):
    return {"deleted": account_store.delete_account(account_id)}


@app.get("/api/bankroll/actual")
def get_actual_bankroll():
    """The real-money account, graded from the standings files -- see
    actual_bankroll.py. The first call after new files can take a minute."""
    return actual_bankroll.load_account()


@app.get("/api/bankroll/actual/week/{week}")
def get_actual_bankroll_week(week: int):
    """That week's contests with my lineups, ownership and leverage."""
    return actual_bankroll.load_week(week)


@app.get("/api/bankroll/actual/charts")
def get_actual_bankroll_charts(format: str = "all", weeks: str = ""):
    """Chart figures for a format and a comma-separated list of weeks."""
    picked = [int(w) for w in weeks.split(",") if w.strip().isdigit()]
    return actual_bankroll_charts.load_charts(format, picked)


@app.patch("/api/bankroll/actual")
def patch_actual_bankroll(patch: Dict[str, Any] = Body(...)):
    try:
        return actual_bankroll.save_starting_bankroll(patch.get("starting_bankroll"))
    except (TypeError, ValueError) as e:
        raise HTTPException(status_code=400, detail=str(e))


@app.get("/api/bankroll")
def get_bankroll():
    """Per-account roll-up across every week: cost (entry_fee x lineups,
    charged the moment a build is tagged to an account -- see
    _bulk_register_paper_entries) vs. settled real winnings (from
    scripts/dfs_ownership/score_paper_entries.py's estimated_payout, joined
    by build_id/account_id -- see that script's _estimated_payout for what
    "estimated" means: a real backtested score against a generic payout
    curve, not DK's own curve, which isn't observable). An entry with no
    settled row yet counts toward `pending`, not `net_pnl` -- money
    committed but not yet won or lost. Classic-only for now, same scope as
    the Builds system this reads (see _bulk_register_paper_entries)."""
    accounts = account_store.list_accounts()
    by_id = {a["account_id"]: {
        **a,
        "n_builds": 0, "n_lineups_total": 0,
        "cost_total": 0.0, "cost_settled": 0.0, "cost_pending": 0.0,
        "winnings_settled": 0.0, "n_lineups_settled": 0, "n_lineups_pending": 0,
        # Settled-entry finish counts (2026-09-29) -- rates are these over
        # n_lineups_settled. Top 1% / 0.1% read the grader's
        # finish_percentile (rank as % of field; lower = better), ITM = any
        # positive estimated_payout.
        "n_top1": 0, "n_top01": 0, "n_itm": 0,
        "weeks": {},
    } for a in accounts}

    build_paths = sorted(glob.glob(os.path.join(BASE_DIR, "data", "optimizer", "*", "week_*", "builds", "*.json")))
    build_by_id: Dict[str, Dict[str, Any]] = {}
    # Every build_id with a file on disk, tagged or not -- the paper-entries
    # pass below only defers to a build file that actually exists.
    existing_build_ids: set = set()
    for path in build_paths:
        try:
            with open(path, "r") as f:
                b = json.load(f)
        except (json.JSONDecodeError, OSError):
            continue
        existing_build_ids.add(b.get("build_id"))
        acc = by_id.get(b.get("account_id"))
        if acc is None:
            continue
        n_lineups = len(b.get("lineups") or [])
        entry_fee = _live_build_contest(b.get("settings") or {}).get("entry_fee")
        if entry_fee is None:
            entry_fee = (b.get("settings") or {}).get("entryFee") or 0
        cost = n_lineups * entry_fee
        week = b.get("week")
        acc["n_builds"] += 1
        acc["n_lineups_total"] += n_lineups
        acc["cost_total"] += cost
        wk = acc["weeks"].setdefault(week, {"week": week, "n_lineups": 0, "cost": 0.0,
                                            "winnings_settled": 0.0, "n_settled": 0,
                                            "n_top1": 0, "n_top01": 0, "n_itm": 0})
        wk["n_lineups"] += n_lineups
        wk["cost"] += cost
        build_by_id[b.get("build_id")] = {"account_id": b.get("account_id"), "week": week, "entry_fee": entry_fee}

    # Paper entries not backed by a build file on disk: (a) no build_id --
    # never came from an Optimizer Build, e.g. a real DK entry pulled in
    # from a settled contest's standings CSV (see the Bankroll "Real"
    # account's import flow); (b) a build_id whose build file is gone
    # (builds/ is gitignored and deletable -- the Prune button wiped every
    # week 3 paper build on 2026-09-29, which silently dropped the whole
    # week from every paper account). The entry itself carries account_id /
    # entry_fee / week, so it stands in for the missing build. Each is its
    # own one-lineup cost line, joined to its settled result below by
    # entry_id. Builds are counted per distinct build_id (or, with no
    # build_id, per contest) to match the "one row per submitted batch"
    # meaning n_builds has everywhere else.
    entry_info: Dict[str, Dict[str, Any]] = {}
    entries_paths = sorted(glob.glob(os.path.join(BASE_DIR, "data", "dfs_ownership", "*", "week_*", "*", "paper_entries.json")))
    seen_contests: set = set()
    for path in entries_paths:
        try:
            with open(path, "r") as f:
                doc = json.load(f)
        except (json.JSONDecodeError, OSError):
            continue
        for e in doc.get("entries", []):
            if e.get("build_id") in existing_build_ids:
                continue  # counted (or deliberately untagged) via its Build file above
            acc = by_id.get(e.get("account_id"))
            if acc is None:
                continue
            entry_fee = e.get("entry_fee") or 0
            week = e.get("week")
            acc["n_lineups_total"] += 1
            acc["cost_total"] += entry_fee
            contest_key = (e.get("account_id"), week, e.get("build_id") or e.get("contest_name"))
            if contest_key not in seen_contests:
                seen_contests.add(contest_key)
                acc["n_builds"] += 1
            wk = acc["weeks"].setdefault(week, {"week": week, "n_lineups": 0, "cost": 0.0,
                                                "winnings_settled": 0.0, "n_settled": 0,
                                                "n_top1": 0, "n_top01": 0, "n_itm": 0})
            wk["n_lineups"] += 1
            wk["cost"] += entry_fee
            entry_info[e.get("entry_id")] = {"account_id": e.get("account_id"), "week": week, "entry_fee": entry_fee}

    paper_results_path = os.path.join(BASE_DIR, "data", "dfs_ownership", "_processed", "paper_results.parquet")
    if os.path.exists(paper_results_path):
        results_df = pd.read_parquet(paper_results_path)
        for _, row in results_df.iterrows():
            # A parquet round-trip can leave a missing build_id as something
            # still truthy in Python (e.g. a float NaN), so this looks it up
            # rather than branching on `if build_id` -- a real DK entry (no
            # build_id at all) falls through to the entry_id-keyed lookup
            # either way.
            info = build_by_id.get(row.get("build_id"))
            if info is None:
                info = entry_info.get(row.get("entry_id"))
            if info is None:
                continue  # not a Bankroll-tracked entry (older/individually-flagged, or unknown account)
            acc = by_id.get(info["account_id"])
            if acc is None:
                continue
            # Graded for information only (e.g. 25 of the Wk5 Slant entries,
            # trimmed to the 125-max Wildcat proxy field): drop from the
            # account's P&L entirely -- cost and count too, not just winnings.
            pnl_ex = row.get("pnl_excluded")
            if pnl_ex is not None and not pd.isna(pnl_ex) and bool(pnl_ex):
                acc["cost_total"] -= info["entry_fee"]
                acc["n_lineups_total"] -= 1
                wk_ex = acc["weeks"].get(info["week"])
                if wk_ex is not None:
                    wk_ex["n_lineups"] -= 1
                    wk_ex["cost"] -= info["entry_fee"]
                continue
            # A proxy-graded row was priced as a DIFFERENT contest (e.g. Slant
            # lineups graded as if entered in Wildcat), so it is charged that
            # contest's fee -- swap the build-file fee already in cost_total.
            fee = info["entry_fee"]
            fs = row.get("field_source")
            if isinstance(fs, str) and fs.startswith("proxy:") and not pd.isna(row.get("entry_fee")):
                fee = float(row["entry_fee"])
                acc["cost_total"] += fee - info["entry_fee"]
                wk_px = acc["weeks"].get(info["week"])
                if wk_px is not None:
                    wk_px["cost"] += fee - info["entry_fee"]
            payout = row.get("estimated_payout")
            settled = payout is not None and not pd.isna(payout)
            if not settled:
                continue
            payout = float(payout)
            fp = row.get("finish_percentile")
            flags = {"n_top1": fp is not None and not pd.isna(fp) and fp <= 1,
                     "n_top01": fp is not None and not pd.isna(fp) and fp <= 0.1,
                     "n_itm": payout > 0}
            acc["winnings_settled"] += payout
            acc["cost_settled"] += fee
            acc["n_lineups_settled"] += 1
            wk = acc["weeks"].get(info["week"])
            for k, hit in flags.items():
                acc[k] += int(hit)
                if wk is not None:
                    wk[k] += int(hit)
            if wk is not None:
                wk["winnings_settled"] += payout
                wk["n_settled"] += 1

    out = []
    for acc in by_id.values():
        acc["cost_pending"] = round(acc["cost_total"] - acc["cost_settled"], 2)
        acc["n_lineups_pending"] = acc["n_lineups_total"] - acc["n_lineups_settled"]
        net_pnl = acc["winnings_settled"] - acc["cost_settled"]
        acc["net_pnl_settled"] = round(net_pnl, 2)
        acc["roi_settled_pct"] = round(100.0 * net_pnl / acc["cost_settled"], 1) if acc["cost_settled"] else None
        acc["current_bankroll"] = round(acc["starting_bankroll"] + net_pnl, 2)
        n_set = acc["n_lineups_settled"]
        for k in ("top1", "top01", "itm"):
            acc[f"{k}_rate_pct"] = round(100.0 * acc[f"n_{k}"] / n_set, 2) if n_set else None
        acc["cost_total"] = round(acc["cost_total"], 2)
        acc["cost_settled"] = round(acc["cost_settled"], 2)
        acc["winnings_settled"] = round(acc["winnings_settled"], 2)
        acc["weeks"] = sorted(
            [{**w, "cost": round(w["cost"], 2), "winnings_settled": round(w["winnings_settled"], 2)}
             for w in acc["weeks"].values()],
            key=lambda w: w["week"])
        out.append(acc)
    return {"accounts": out}


@app.get("/api/bankroll/{account_id}/entries")
def get_bankroll_account_entries(account_id: str):
    """Drill-down for one account: every paper entry tagged to it (across
    every week/slate), grouped by the Build that produced it -- contest,
    lineup composition, predicted vs. settled-real result, and the notes/
    late_swap annotation (see paper_store.update_entry). Reads every
    paper_entries.json in the archive rather than joining through the Build
    files (unlike /api/bankroll's roll-up) since an entry already carries
    everything needed (players/model/contest_name) and this is a per-entry,
    not per-build-cost, view."""
    entries_paths = sorted(glob.glob(os.path.join(BASE_DIR, "data", "dfs_ownership", "*", "week_*", "*", "paper_entries.json")))

    results_by_entry: Dict[str, Dict[str, Any]] = {}
    paper_results_path = os.path.join(BASE_DIR, "data", "dfs_ownership", "_processed", "paper_results.parquet")
    if os.path.exists(paper_results_path):
        results_df = pd.read_parquet(paper_results_path).replace({np.nan: None})
        for _, row in results_df.iterrows():
            eid = row.get("entry_id")
            if eid:
                results_by_entry[eid] = row.to_dict()

    builds: Dict[str, Dict[str, Any]] = {}
    for path in entries_paths:
        try:
            with open(path, "r") as f:
                doc = json.load(f)
        except (json.JSONDecodeError, OSError):
            continue
        for e in doc.get("entries", []):
            if e.get("account_id") != account_id:
                continue
            # No build_id (a real DK entry, not from an Optimizer Build) --
            # group by contest instead of collapsing every such entry into
            # one indiscriminate bucket, which used to silently mix e.g.
            # First Down and Screen Pass entries under the same "untagged"
            # row. Keyed by week + slate too (2026-09-29): keyed by contest
            # alone, every week's real First Down entries collapsed into
            # one group labeled with the first week seen, so weeks 2+ were
            # unreachable in the drill-down.
            build_id = e.get("build_id") or (
                f"entry-contest:{e.get('year')}-w{e.get('week')}:{e.get('slate_id')}:{e.get('contest_name')}")
            b = builds.setdefault(build_id, {
                "build_id": build_id,
                # A grouped (no-build) row holds many DK entries -- one
                # entry's "Real firstdown (DK entry N)" label would mislabel it.
                # An unlabeled optimizer build would otherwise display its raw
                # build_id timestamp (e.g. "20260920T163035Z").
                "label": (e.get("label") or f"{e.get('contest_name')} build · Wk {e.get('week')}")
                         if e.get("build_id")
                         else f"Real {e.get('contest_name')} (DK entries)" if account_id == "real"
                         else f"{e.get('contest_name')} entries · Wk {e.get('week')}",
                "week": e.get("week"),
                "contest_name": e.get("contest_name"), "entry_fee": e.get("entry_fee"),
                "slate_id": e.get("slate_id"), "entries": [],
            })
            result = results_by_entry.get(e.get("entry_id"))
            model = e.get("model") or {}
            b["entries"].append({
                "entry_id": e.get("entry_id"),
                "created_at": e.get("created_at"),
                "players": e.get("players", []),
                "predicted_score": model.get("projected_score"),
                "actual_score": result.get("actual_score") if result else None,
                "actual_rank": result.get("actual_rank") if result else None,
                "field_size": result.get("field_size") if result else None,
                "beat_field_pct": result.get("beat_field_pct") if result else None,
                "finish_percentile": result.get("finish_percentile") if result else None,
                "estimated_payout": result.get("estimated_payout") if result else None,
                "settled": result is not None,
                "notes": e.get("notes"),
                "late_swap": bool(e.get("late_swap")),
            })

    out = sorted(builds.values(), key=lambda b: (b["week"] or 0, b["label"] or ""))
    return {"account_id": account_id, "builds": out}


@app.post("/api/bankroll/{account_id}/clear")
def clear_bankroll_account(account_id: str):
    """Resets one account to empty, across every week: un-tags every Build
    currently pointed at it (account_id -> None -- the lineups themselves
    are NOT deleted, still visible/manageable from the Optimizer's own
    Builds panel, just no longer counted on the Bankroll page) and deletes
    every paper_entries.json row tagged to it (those exist only as a
    bankroll-tracking artifact of the tagging -- see
    _bulk_register_paper_entries -- so once untagged they serve no purpose).
    For rebuilding a contaminated account from scratch (e.g. lineups run
    against a since-fixed bad salary feed) without losing the old lineups
    entirely or hand-clicking through every row."""
    n_builds = 0
    build_paths = glob.glob(os.path.join(BASE_DIR, "data", "optimizer", "*", "week_*", "builds", "*.json"))
    for path in build_paths:
        try:
            with open(path, "r") as f:
                b = json.load(f)
        except (json.JSONDecodeError, OSError):
            continue
        if b.get("account_id") != account_id:
            continue
        season_str = os.path.basename(os.path.dirname(os.path.dirname(os.path.dirname(path))))
        week_str = os.path.basename(os.path.dirname(os.path.dirname(path)))
        try:
            season, week = int(season_str), int(week_str.replace("week_", ""))
        except ValueError:
            continue
        optimizer_store.patch_build(season, week, b.get("build_id"), {"account_id": None})
        n_builds += 1

    n_entries = paper_store.clear_account_entries(account_id)
    return {"account_id": account_id, "builds_untagged": n_builds, "entries_removed": n_entries}


@app.patch("/api/paper/entries/{entry_id}")
def patch_paper_entry(entry_id: str, slate_id: str, patch: Dict[str, Any] = Body(...),
                       week: int = Query(..., ge=1, le=22), year: int = 2026):
    """Annotate one paper entry -- notes / late_swap only, see
    paper_store.update_entry. Used by the Bankroll account-detail view."""
    e = paper_store.update_entry(year, week, slate_id, entry_id, patch)
    if e is None:
        raise HTTPException(status_code=404, detail="entry not found")
    return e


# -------------------------------------------------------------------------
# WORKSPACE SAVE SLOTS (3 switchable, autosaved workspace snapshots per
# slate -- see src/api/workspace_store.py). Shared by the classic and
# showdown optimizer pages so a pool build / lineup set / Game-Read scenario
# survives a page or tab switch, and up to 3 different takes on the same
# slate can be kept side by side (like save files). Additive to -- not a
# replacement for -- optimizer_store's per-week state/builds above.
# -------------------------------------------------------------------------
@app.get("/api/workspace/slots")
def get_workspace_slots(slate_key: str, week: int = Query(..., ge=1, le=22), season: int = 2026):
    """Lightweight metadata for all 3 slots + which one is active -- labels
    and timestamps only, no lineup payloads, so a slot-switcher UI can render
    without fetching all three full blobs."""
    return workspace_store.list_slots(season, week, slate_key)


@app.get("/api/workspace/slot")
def get_workspace_slot(slate_key: str, slot: int = Query(..., ge=1, le=3),
                        week: int = Query(..., ge=1, le=22), season: int = 2026):
    """The full saved blob for one slot (or an empty shell if never saved)."""
    return workspace_store.read_slot(season, week, slate_key, slot)


@app.put("/api/workspace/slot")
def put_workspace_slot(slate_key: str, slot: int = Query(..., ge=1, le=3),
                        week: int = Query(..., ge=1, le=22), season: int = 2026,
                        body: Dict[str, Any] = Body(...)):
    """Autosave target: persists ``body.data`` into one slot. ``body.label``
    is optional -- omit it on a routine autosave tick so a name Cam typed
    doesn't get clobbered back to "Slot N"."""
    return workspace_store.write_slot(season, week, slate_key, slot, body.get("data"), body.get("label"))


@app.post("/api/workspace/active")
def set_workspace_active(payload: Dict[str, Any] = Body(...)):
    """Switch which slot is "current" for a slate -- the slot the page loads
    from and autosaves into until switched again."""
    try:
        return workspace_store.set_active(int(payload["season"]), int(payload["week"]),
                                          str(payload["slate_key"]), int(payload["slot"]))
    except (KeyError, ValueError) as e:
        raise HTTPException(status_code=400, detail=str(e))


@app.patch("/api/workspace/slot")
def rename_workspace_slot(slate_key: str, slot: int = Query(..., ge=1, le=3),
                           week: int = Query(..., ge=1, le=22), season: int = 2026,
                           payload: Dict[str, Any] = Body(...)):
    """Rename a slot (e.g. "Slot 1" -> "Chalk build") without touching its data."""
    return workspace_store.rename_slot(season, week, slate_key, slot, payload.get("label", ""))


@app.delete("/api/workspace/slot")
def clear_workspace_slot(slate_key: str, slot: int = Query(..., ge=1, le=3),
                          week: int = Query(..., ge=1, le=22), season: int = 2026):
    """"Start fresh": wipe a slot's saved data (keeps its label)."""
    return workspace_store.clear_slot(season, week, slate_key, slot)


# -------------------------------------------------------------------------
# PAPER TRADING (Phase 3) -- flag a lineup as "I'm actually entering this";
# scripts/dfs_ownership/score_paper_entries.py settles it later against a
# dropped-in standings CSV. See src/api/paper_store.py. `slate_id` here is
# the ownership-archive folder name (`showdown_<AWAY>_<HOME>` / `main_slate`),
# NOT the workspace-slot `slate_key` above (game_id-based) -- paper entries
# live alongside that slate's salaries/standings, not the UI session state.
# -------------------------------------------------------------------------
@app.get("/api/paper/entries")
def list_paper_entries(slate_id: str, week: int = Query(..., ge=1, le=22), year: int = 2026):
    return {"entries": paper_store.list_entries(year, week, slate_id)}


@app.post("/api/paper/entries")
def create_paper_entry(slate_id: str, entry: Dict[str, Any] = Body(...),
                        week: int = Query(..., ge=1, le=22), year: int = 2026):
    return paper_store.add_entry(year, week, slate_id, entry)


@app.delete("/api/paper/entries/{entry_id}")
def remove_paper_entry(entry_id: str, slate_id: str,
                        week: int = Query(..., ge=1, le=22), year: int = 2026):
    return {"deleted": paper_store.delete_entry(year, week, slate_id, entry_id)}


@app.post("/api/paper/grade")
def grade_paper_entries(week: Optional[int] = Query(None, ge=1, le=22), year: Optional[int] = None):
    """UI-triggered equivalent of running scripts/dfs_ownership/score_paper_entries.py
    by hand -- rescans every paper_entries.json for a dropped-in standings CSV
    and rewrites _processed/paper_results.parquet. Cheap and idempotent (no
    CSV yet just means nothing new settles), so the Bankroll/Evaluation pages
    call this on load; the "Grade Now" button is the same call on demand."""
    from scripts.dfs_ownership.score_paper_entries import run_grading
    return run_grading(year, week)


def _read_parquet_rows(rel_path: str, slate_id: Optional[str] = None) -> list:
    """One parquet -> JSON-safe list of row dicts, optionally filtered to one
    slate. NaN (common in these evaluation tables -- e.g. a paper entry with
    no settled contest yet) is replaced with None first: Python's json module
    happily emits a bare `NaN` token, which is not valid JSON and several
    strict parsers (including some browsers' fetch().json()) reject."""
    path = os.path.join(BASE_DIR, "data", "dfs_ownership", "_processed", rel_path)
    if not os.path.exists(path):
        return []
    df = pd.read_parquet(path)
    if slate_id and "slate_id" in df.columns:
        df = df[df["slate_id"] == slate_id]
    return df.replace({np.nan: None}).to_dict("records")


@app.get("/api/eval/paper")
def get_paper_eval(slate_id: Optional[str] = None):
    """Settled paper-trade results -- see scripts/dfs_ownership/score_paper_entries.py
    (predicted vs actual score/ownership/rank for lineups you flagged as
    "actually entering"). Offline-built; empty until that script has run."""
    return {"rows": _read_parquet_rows("paper_results.parquet", slate_id)}


_GAME_LINES_EVAL_CACHE: Dict[Any, Any] = {}


def _game_lines_input_token(year: int):
    """mtimes of every input build_eval() reads -- the cache key, so a new sim
    run, a Vegas refresh, a results update or an override edit all rebuild."""
    paths = [SCHEDULE_CSV_PATH,
             os.path.join(BASE_DIR, "data", "eval", str(year), "line_history.csv"),
             os.path.join(BASE_DIR, "data", "eval", str(year), "line_overrides.csv")]
    paths += [os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{w}_games.parquet") for w in range(1, 19)]
    return tuple(os.path.getmtime(p) if os.path.exists(p) else None for p in paths)


def _json_safe(v):
    """NaN/inf/numpy scalars -> JSON-safe Python values."""
    if isinstance(v, (np.floating, float)):
        return None if not np.isfinite(v) else float(v)
    if isinstance(v, np.integer):
        return int(v)
    if isinstance(v, np.bool_):
        return bool(v)
    return v


@app.get("/api/eval/game_lines")
def get_game_lines_eval(year: int = 2026, week: Optional[int] = None):
    """Sim vs. Vegas (opening + closing) vs. actual for game spreads, totals
    and winners -- see src/evaluation/game_line_eval.py for every metric.

    Response:
      games   -- per-game rows (filtered to `week` if given, else all weeks)
      summary -- season-to-date aggregates (all played games, ignores `week`)
      running -- cumulative metrics after each week (for the trend chart)
      weeks   -- weeks that have a sim file
    Computed live (cheap: ~16 games x 10K sims per week), cached on the
    mtimes of every input so it refreshes itself after a new sim/line pull."""
    token = _game_lines_input_token(year)
    cached = _GAME_LINES_EVAL_CACHE.get(year)
    if not cached or cached[0] != token:
        df = build_game_lines_eval(year)
        rows = [{k: _json_safe(v) for k, v in r.items()} for r in df.to_dict(orient="records")] if len(df) else []
        payload = {
            "rows": rows,
            "summary": json.loads(json.dumps(summarize_game_lines(df) if len(df) else {}, default=_json_safe)),
            "running": running_game_lines(df) if len(df) else [],
            "weeks": sorted({r["week"] for r in rows}),
        }
        _GAME_LINES_EVAL_CACHE[year] = (token, payload)
        cached = _GAME_LINES_EVAL_CACHE[year]
    payload = cached[1]
    games = [r for r in payload["rows"] if week is None or r["week"] == week]
    return {"games": games, "summary": payload["summary"], "running": payload["running"],
            "weeks": payload["weeks"]}


@app.get("/api/sim_thinking")
def get_sim_thinking(year: int = 2026, week: Optional[int] = None):
    """'What the sims are thinking' payload (src/evaluation/sim_thinking.py): per-game unit attribution for `week`
    (latest available if omitted) plus the engine's input-sensitivity tornado. Read straight from small JSON files
    each call -- no caching needed."""
    return sim_thinking.build_payload(year, week)


_PLAYER_EVAL_CACHE: Dict[Any, Any] = {}
# Per-row fields sent to the UI (the full frame has q25/q75 etc. too).
_PLAYER_ROW_SUFFIXES = ("_mean", "_q10", "_q50", "_q90", "_actual", "_pit", "_miss")


def _player_eval_input_token(year: int):
    """mtimes of the player-eval inputs (week sim parquets + actuals cache)."""
    paths = [player_actuals_cache_path(year)]
    paths += [os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{w}_players.parquet") for w in range(1, 19)]
    return tuple(os.path.getmtime(p) if os.path.exists(p) else None for p in paths)


def _df_records(df, cols=None):
    if df is None or len(df) == 0:
        return []
    d = df[cols] if cols else df
    return [{k: _json_safe(v) for k, v in r.items()} for r in d.to_dict(orient="records")]


@app.get("/api/eval/player_projections")
def get_player_projections_eval(year: int = 2026, min_dk: float = 5.0):
    """Sim player projections vs. real stat lines -- see src/evaluation/player_proj_eval.py.

    Response:
      rows          -- graded QB/RB/WR/TE player-games (ALL projections; the UI
                       filters by week/position/min projection itself)
      summary       -- coverage/bias/MAE/PIT by position+stat, projection
                       bucket, week, repeat offenders -- for proj_dk >= min_dk
      no_stat_line  -- projected >= min_dk but no real stat line (inactive / no touches)
      unprojected   -- real lines (>= 5 DK) for players we never simmed
      weeks, actuals_updated_at, stale_games (final per the schedule but no
      stat lines in the actuals cache -> hit refresh)
    The expensive build (~20s for 3 weeks of 10K sims) is cached on input mtimes."""
    token = _player_eval_input_token(year)
    cached = _PLAYER_EVAL_CACHE.get(year)
    if not cached or cached[0] != token:
        graded, missing, unproj = build_player_eval(year)
        _PLAYER_EVAL_CACHE[year] = (token, (graded, missing, unproj))
        cached = _PLAYER_EVAL_CACHE[year]
    graded, missing, unproj = cached[1]

    stat_cols = [f"{s}{suf}" for s in PLAYER_EVAL_STATS for suf in _PLAYER_ROW_SUFFIXES]
    id_cols = ["week", "game_id", "Team", "Player", "Pos", "proj_dk", "matched_by"]
    rows = _df_records(graded, [c for c in id_cols + stat_cols if c in graded.columns]) if len(graded) else []

    ap = player_actuals_cache_path(year)
    have = set(pd.read_parquet(ap, columns=["game_id"])["game_id"]) if os.path.exists(ap) else set()
    stale = []
    if os.path.exists(SCHEDULE_CSV_PATH):
        sched = pd.read_csv(SCHEDULE_CSV_PATH)
        final = sched[(sched["game_type"] == "REG") & sched["result"].notna()]
        stale = sorted(set(final["game_id"]) - have)
    return {
        "rows": rows,
        "summary": json.loads(json.dumps(summarize_players(graded, min_dk), default=_json_safe)),
        "no_stat_line": _df_records(missing[missing["proj_dk"] >= min_dk].sort_values("proj_dk", ascending=False)
                                    if len(missing) else missing),
        "unprojected": _df_records(unproj),
        "weeks": sorted({r["week"] for r in rows}),
        "stat_labels": PLAYER_STAT_LABELS, "pos_stats": PLAYER_POS_STATS,
        "actuals_updated_at": os.path.getmtime(ap) if os.path.exists(ap) else None,
        "stale_games": stale,
    }


_RANKINGS_EVAL_CACHE: Dict[Any, Any] = {}


@app.get("/api/eval/rankings")
def get_rankings_eval(year: int = 2026, fmt: str = "4_ppr"):
    """Our weekly positional rankings (Slate Leaders) vs. actual finishes, in
    season-long scoring -- see src/evaluation/rankings_eval.py.

    Response (for one format; switch formats client-side by refetching):
      summary   -- by_pos {QB..TE: {mean, median, prob}}, winner (which basis
                   ranked better), by_week, prob, misses, repeat
      rows      -- graded player-weeks for this format (for the table)
      absent    -- projected inside the relevance pool but no stat line
      formats, completed_weeks, pending_weeks (have sims but not every game final),
      season_snapshots -- status of the season-long rankings ledger
    Completed weeks are cached on disk per week; ~30s per NEW week cold."""
    if fmt not in RANKING_FORMATS:
        raise HTTPException(status_code=400, detail=f"fmt must be one of {list(RANKING_FORMATS)}")
    token = _player_eval_input_token(year)
    cached = _RANKINGS_EVAL_CACHE.get(year)
    if not cached or cached[0] != token:
        _RANKINGS_EVAL_CACHE[year] = (token, build_rankings_eval(year))
        cached = _RANKINGS_EVAL_CACHE[year]
    rows, absent = cached[1]
    done = sorted(int(w) for w in rows["week"].unique()) if len(rows) else []
    simmed = sorted(int(re.search(r"week_(\d+)_", p).group(1))
                    for p in glob.glob(os.path.join(BASE_DIR, "data", "interim", "dfs_week_*_players.parquet")))
    sched = pd.read_csv(SCHEDULE_CSV_PATH) if os.path.exists(SCHEDULE_CSV_PATH) else pd.DataFrame()
    first_ko = None
    if len(sched):
        reg = sched[sched["game_type"] == "REG"].sort_values(["gameday", "gametime"])
        if len(reg):
            first_ko = kickoff_ts_eval(reg.iloc[0])
    keep = ["week", "Player", "Team", "Pos", "proj_mean", "proj_median", "rank_mean", "rank_median",
            "p_top12", "p_top1", "actual_score", "actual_rank"]
    f_rows = rows[rows["fmt"] == fmt] if len(rows) else rows
    f_abs = absent[absent["fmt"] == fmt] if len(absent) else absent
    return {
        "fmt": fmt,
        "formats": RANKING_FORMAT_LABELS,
        "summary": json.loads(json.dumps(summarize_rankings(rows, fmt), default=_json_safe)),
        "rows": _df_records(f_rows, keep) if len(f_rows) else [],
        "absent": _df_records(f_abs.sort_values(["week", "rank_mean"])) if len(f_abs) else [],
        "completed_weeks": done,
        "pending_weeks": [w for w in simmed if w not in done],
        "season_snapshots": season_snapshot_summary(year, first_ko),
    }


@app.post("/api/eval/refresh_player_actuals")
def post_refresh_player_actuals(year: int = 2026):
    """Re-download nflverse's weekly player stats into the actuals cache
    (src/evaluation/player_actuals.py). Button-triggered from the Evaluation
    tab after games finish -- not scheduled."""
    try:
        return refresh_player_actuals(year)
    except Exception as e:  # noqa: BLE001 -- surface network/source failures to the UI
        raise HTTPException(status_code=502, detail=f"nflverse fetch failed: {e}")


_CASH_EVAL_CACHE: Dict[Any, Any] = {}


def _cash_eval_input_token(week: int, year: int, source: str = "sim"):
    """mtimes of everything the cash-lineup grade reads -- the week's archived
    main-slate CSVs, the benchmark file, the week's sims, the nflverse
    fallback cache and the saved cash-pool overrides -- so a newly dropped
    standings CSV or benchmark edit invalidates the cached grade."""
    folder = cash_lineup_eval.main_slate_dir(year, week)
    paths = sorted(glob.glob(os.path.join(folder, "*.csv")))
    paths += [cash_lineup_eval.benchmark_path(year), player_actuals_cache_path(year),
              os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet"),
              cash_pool_store._pool_path(year, week, source),
              cash_lineup_eval.cash_line_path(year)]
    if source == "etr":
        paths += sorted(etr_projections.list_csvs(etr_projections.ETR_DIR, week))
    return tuple((p, os.path.getmtime(p) if os.path.exists(p) else None) for p in paths)


@app.get("/api/eval/cash_lineups")
def get_cash_lineups_eval(week: int = 1, year: int = 2026, source: str = "sim"):
    """Grades this week's cash lineups (the same builds GET /api/week_cash_lineups
    serves, saved pool overrides applied) and any hand-entered benchmark cash
    lineups (data/eval/{year}/benchmark_cash_lineups.json) against real DK
    scores -- see src/evaluation/cash_lineup_eval.py.

    Response: {"week", "gradable", "ours": [graded builds], "benchmarks":
    [graded benchmark lineups], "summary"}. gradable=False until a main-slate
    standings CSV is archived for the week. Cached on input mtimes."""
    source = _cash_source(source)
    token = _cash_eval_input_token(week, year, source)
    cached = _CASH_EVAL_CACHE.get((week, year, source))
    if not cached or cached[0] != token:
        built = get_week_cash_lineups(week=week, year=year, source=source)
        sim_means = None
        if source == "etr":
            pool = built["pool"]
            sim_means = {cash_lineup_eval.player_key(p["name"], p["team"], p["pos"],
                                                     cash_lineup_eval.normalize_player_name): p["projection"]
                         for p in pool}
        else:
            pool = _priced_pool_for_week(week, year)
        if source == "etr" and not built["etr"]["available"]:
            result = {"gradable": False, "ours": [], "benchmarks": [], "summary": {}}
        else:
            result = cash_lineup_eval.build_cash_eval(year, week, built.get("lineups", []), pool,
                                                      sim_means=sim_means)
        _CASH_EVAL_CACHE[(week, year, source)] = (token, {"week": week, "source": source, **result})
        cached = _CASH_EVAL_CACHE[(week, year, source)]
    return cached[1]


_CASH_SEASON_CACHE: Dict[Any, Any] = {}


@app.get("/api/eval/cash_season")
def get_cash_season(year: int = 2026, source: str = "sim"):
    """Week-by-week real points: our cash builds vs the benchmark lineup, for
    every week with archived standings (ETR source: only weeks with an ETR file).

    Response: {"source", "rows": [season_row + "rebuilt"], "totals", "errors"}.
    "rebuilt" marks weeks whose sim snapshot was assembled after the games. A
    week that fails to load is listed in "errors", never silently dropped.
    The first call reads every week's standings files and takes a while."""
    source = _cash_source(source)
    weeks = [w for w in range(1, 23)
             if cash_lineup_eval._standings_csvs(cash_lineup_eval.main_slate_dir(year, w))
             and (source == "sim" or etr_projections.list_csvs(etr_projections.ETR_DIR, w))]
    token = tuple((w, _cash_eval_input_token(w, year, source)) for w in weeks)
    cached = _CASH_SEASON_CACHE.get((year, source))
    if cached and cached[0] == token:
        return cached[1]
    rows, errors = [], []
    for week in weeks:
        try:
            built = get_week_cash_lineups(week=week, year=year, source=source)
            row = cash_lineup_eval.season_row(year, week, built.get("lineups", []))
        except Exception as e:  # noqa: BLE001 -- reported to the page below
            errors.append({"week": week, "error": str(getattr(e, "detail", e))})
            continue
        if row is None:
            continue
        meta = week_freeze.load_meta(year, week) or {}
        kind = (meta.get("kinds") or {}).get("sim_results") or {}
        row["rebuilt"] = source == "sim" and kind.get("source") == "backfill"
        rows.append(row)
    result = {"source": source, "rows": rows, "totals": cash_lineup_eval.season_totals(rows),
              "errors": errors}
    if not errors:
        _CASH_SEASON_CACHE[(year, source)] = (token, result)
    return result


class CashLineRequest(BaseModel):
    score: Optional[float] = None  # None clears the week's line


@app.put("/api/eval/cash_line")
def put_cash_line(req: CashLineRequest, week: int = Query(..., ge=1, le=22), year: int = 2026):
    """Save (or clear) the lowest score that cashed in a week's cash contest,
    typed in on the Cash Lineups page. One per week, used by both sources."""
    if req.score is not None and not 0 <= req.score <= 400:
        raise HTTPException(status_code=400, detail="cash line must be between 0 and 400 points")
    return {"week": week, "cash_line": cash_lineup_eval.save_cash_line(year, week, req.score)}


@app.get("/api/eval/tournament_pool")
def get_tournament_pool_eval(week: int = 4, year: int = 2026):
    """Grades EVERY lineup the Optimizer generated pre-lock for a week -- played
    or not -- against the real $1 First Down field. See
    src/evaluation/tournament_pool_eval.py for the method (stale-lineup
    handling, calibration, exposure gaps).

    Response: {"week", "gradable", "reason"?, "available_weeks", "field",
    "summary", "stale", "by_age", "calibration", "ownership", "projection",
    "exposure_gaps", "finish_hist", "by_build", "by_inputs_hash",
    "top_lineups", "most_regenerated"}. The first call after a new build or
    standings file takes ~20-40s, then it is cached on input mtimes."""
    return tournament_pool_eval.web_payload(year, week)


# Post Mortem: one slate's contests for me, my paper lineups and the players in
# config.json's tracked_users -- see src/api/post_mortem.py. Local pages only.
@app.get("/api/postmortem/slates")
def get_postmortem_slates():
    return {"slates": post_mortem.list_slates(),
            "people": [{k: p[k] for k in ("key", "label", "kind")} for p in post_mortem.people()]}


@app.get("/api/postmortem/report")
def get_postmortem_report(week: int, slate: str, view: str = "me", projections: str = "etr",
                          min_fee: float = 0.0, bench_fee: float = 100.0):
    """The slate view. The first call after new files takes about half a minute."""
    try:
        return post_mortem.report(week, slate, view, "sim" if projections == "sim" else "etr", min_fee, bench_fee)
    except ValueError as e:
        raise HTTPException(status_code=400, detail=str(e))


@app.get("/api/postmortem/habits")
def get_postmortem_habits(format: str = "showdown", min_fee: float = 100.0):
    """Construction and results across every downloaded slate of one format."""
    return post_mortem.habits("classic" if format == "classic" else "showdown", min_fee)


def _csv_list(text: str) -> List[str]:
    return [x.strip() for x in (text or "").split(",") if x.strip()]


@app.get("/api/postmortem/leaderboard")
def get_postmortem_leaderboard(format: str = "all", min_fee: float = 0.0, exclude_millionaire: bool = False,
                               exclude: str = "", drop_best: bool = False, min_contests: int = 5,
                               min_spent: float = 100.0, week_from: int = 1, week_to: int = 99,
                               sort: str = "net", desc: bool = True, limit: int = 100, q: str = ""):
    """Everyone who played a downloaded contest, ranked by profit, with a luck
    check. The first call after new files starts a background scan (status.scan)."""
    return player_leaderboard.leaderboard(
        fmt=format, min_fee=min_fee, exclude_millionaire=exclude_millionaire, exclude=_csv_list(exclude),
        drop_best=drop_best, min_contests=min_contests, min_spent=min_spent, week_from=week_from,
        week_to=week_to, sort=sort, descending=desc, limit=min(max(limit, 1), 500), query=q,
        known=post_mortem.known_usernames())


@app.get("/api/postmortem/player")
def get_postmortem_player(user: str, format: str = "all", min_fee: float = 0.0, exclude_millionaire: bool = False,
                          exclude: str = "", drop_best: bool = False, week_from: int = 1, week_to: int = 99):
    """One player's season, week by week and contest by contest."""
    return player_leaderboard.player_history(
        user, fmt=format, min_fee=min_fee, exclude_millionaire=exclude_millionaire, exclude=_csv_list(exclude),
        drop_best=drop_best, week_from=week_from, week_to=week_to)


@app.post("/api/postmortem/track")
def post_postmortem_track(user: str, on: bool = True):
    """Add (or remove) a player to the Post Mortem's people list."""
    player_leaderboard.set_tracked(user, on)
    return {"people": [{k: p[k] for k in ("key", "label", "kind")} for p in post_mortem.people()]}


@app.put("/api/postmortem/notes")
def put_postmortem_notes(week: int, slate: str, body: Dict[str, Any] = Body(...)):
    return post_mortem.save_notes(week, slate, body.get("text") or "")


@app.post("/api/postmortem/payouts")
def post_postmortem_payouts(week: int):
    """DK payout tables for the contests whose zips are in ~/Downloads."""
    return post_mortem.fetch_payouts(week)


@app.get("/api/eval/contest_structures")
def get_contest_structures(week: int = 5, year: int = 2026):
    """Payout-structure analytics for every contest with a saved DK payout
    table that week (src/evaluation/contest_structure.py): money per payout
    window, cash %, rake %, overlay, and top-1 / top-10 / top-1% share of the
    pool -- each on the PRE-LOCK field (capacity) and the POST-LOCK field (real
    entries, when the standings CSV is downloaded).

    Response: {"year", "week", "available_weeks", "slates": [{"slate_id",
    "contests": [{name, stem, entry_fee, prize_pool, capacity, actual_field,
    pre, post, tiers[]}]}], "history": {stem: [per-week pre-lock stats]}}.
    The first call reads each standings CSV's Rank column once (a few seconds,
    cached by file mtime in data/eval/<year>/contest_field_sizes.json)."""
    return contest_structure.web_payload(year, week)


@app.get("/api/eval/rake_payers")
def get_rake_payers(week: int = 0, year: int = 2026):
    """Sim-based "rake payer" shares per contest (src/evaluation/rake_payers.py):
    the share of a contest's field that essentially never reaches the top of the
    field in any of the week's 10,000 sims. week=0 returns every computed week
    (rows tagged with their week) for the across-stakes view. Read-only: the
    numbers come from data/eval/<year>/rake_payers/week_NN.json, produced by
    scripts/evaluation/run_rake_payers.py (a few minutes of compute)."""
    if not week:
        return rake_payers.web_payload_all(year)
    return rake_payers.web_payload(year, week)


# -------------------------------------------------------------------------
# PREDICTION-MARKET PROPS (draft 2026-09-26) -- Polymarket US player-prop
# ladders vs. our week sims, live and read-only. Public endpoints, no API
# key. See src/evaluation/prop_markets.py and
# docs/implementation_plans/prediction_market_props_plan.md (capture ledger + grading are the
# next phase; nothing here writes to disk).
# -------------------------------------------------------------------------
_PROP_MARKETS_CACHE: Dict[Any, Any] = {}   # (year, week) -> (fetched_at, sims_token, payload)
PROP_MARKETS_TTL_S = 300                   # re-pull the books at most every 5 min unless refresh=true


class PickemGradeRequest(BaseModel):
    text: str
    week: int


@app.post("/api/pickems/grade")
def grade_pickem_board(req: PickemGradeRequest):
    """Grade a pasted Underdog Pick'em board against the week's sims.

    Request: text (the raw pasted board), week.
    Response: rows (ranked by EV; sim_prob, market_prob, multiplier,
    min_multiplier, ev_pct, flag per leg), unmatched, unsupported (markets we
    cannot price yet, with leg counts), parsed (leg count), week,
    sims_updated_at. Each paste is also saved under data/pickems/raw/ so
    lines and our picks can be graded later. See src/pickems/."""
    from src.pickems.service import submit_paste
    try:
        out = submit_paste(req.text, req.week)
    except ValueError as e:
        raise HTTPException(status_code=400, detail=str(e))
    if out is None:
        raise HTTPException(status_code=404, detail=f"No sim player parquet for week {req.week}.")
    return out


@app.get("/api/pickems/results")
def get_pickem_results(week: Optional[int] = None, min_usage: float = 3.0, close_max_age_h: float = 6.0):
    """Underdog board graded against real results -- see src/pickems/grade_results.py.

    week: one week, or omitted for every week on the ledger. min_usage: thin-player
    cutoff for the summary. close_max_age_h: a closing multiplier only counts when
    the leg was re-pasted this many hours or fewer before kickoff.
    Response: rows (settled legs, open + close multipliers/returns/market probs),
    summary (+EV legs at open vs close, EV buckets, Brier sim-vs-market, by market/
    side, calibration), pending, void, no_stat_line, unmatched, late, weeks."""
    from src.pickems.grade_results import grade_results
    return grade_results([week] if week else None, min_usage=min_usage, close_max_age_h=close_max_age_h)


@app.get("/api/pickems/board")
def get_pickem_board(week: int):
    """The accumulated Underdog board for a week (every leg pasted so far, latest
    multiplier each), graded against the week's sims -- same shape as the POST
    response minus `paste`. 404 when the week has no sims."""
    from src.pickems.service import graded_board
    out = graded_board(week)
    if out is None:
        raise HTTPException(status_code=404, detail=f"No sim player parquet for week {week}.")
    return out


@app.get("/api/pickems/ladder")
def get_pickem_ladder(week: int, team: str, player: str, market: str, line: float):
    """Our probability + break-even multiplier for Higher and Lower at lines around
    one board leg's line (the Underdog Lines page's click-a-player panel).
    Response: mean, median, lines[{line, p_higher, p_lower, min_mult_higher, min_mult_lower}]."""
    from src.pickems.service import leg_ladder
    out = leg_ladder(week, team, player, market, line)
    if out is None:
        raise HTTPException(status_code=404, detail="No sim data for that leg.")
    return out


class PickemSlipLeg(BaseModel):
    team: str
    player: str
    market: str
    line: float
    side: str


class PickemSlipRequest(BaseModel):
    week: int
    legs: List[PickemSlipLeg]


@app.post("/api/pickems/slip")
def post_pickem_slip(req: PickemSlipRequest):
    """Joint probability that every leg of a slip hits (same-game legs share sim iterations,
    so correlation is real; different games are independent). Response: joint, independent
    (plain product), singles, games. Used by the Underdog Lines entry calculators."""
    from src.pickems.service import slip_probability
    if not req.legs:
        raise HTTPException(status_code=400, detail="Empty slip.")
    out = slip_probability(req.week, [l.dict() for l in req.legs])
    if out is None:
        raise HTTPException(status_code=404, detail="Could not price every leg (no sims, unknown player or market).")
    return out


@app.get("/api/props/polymarket")
def get_polymarket_props(week: Optional[int] = None, year: int = 2026, refresh: bool = False):
    """Every Polymarket US player-prop ladder rung for a week's games, with our
    sim's P(YES) and the after-fee edge of each side (pre-kickoff games only).

    Response: rows (one per ladder rung), summary (coverage + disagreement by
    stat, unmatched players, unpriced market types), games (per-game found /
    phase / market count), week, fetched_at, sims_updated_at (null = no week
    sim parquet, rows then carry market prices only), errors, ttl_s.
    Live book pulls are cached PROP_MARKETS_TTL_S; refresh=true forces one.
    The sim side re-prices whenever the week parquet changes."""
    week = week or get_current_week(year)
    if not os.path.exists(SCHEDULE_CSV_PATH):
        raise HTTPException(status_code=404, detail="schedule CSV missing")
    sched = pd.read_csv(SCHEDULE_CSV_PATH)
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    games = wk[["game_id", "week", "away_team", "home_team", "gameday"]].to_dict("records")

    p_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_players.parquet")
    g_path = os.path.join(BASE_DIR, "data", "interim", f"dfs_week_{week}_games.parquet")
    have_sims = os.path.exists(p_path) and os.path.exists(g_path)
    sims_token = (os.path.getmtime(p_path), os.path.getmtime(g_path)) if have_sims else None

    key = (year, week)
    cached = _PROP_MARKETS_CACHE.get(key)
    fresh = cached and not refresh and (time.time() - cached[0] < PROP_MARKETS_TTL_S) and cached[1] == sims_token
    if not fresh:
        try:
            events, meta = fetch_events_for_games(games)
        except Exception as e:  # noqa: BLE001 -- network failure -> tell the UI, never fake data
            raise HTTPException(status_code=502, detail=f"Polymarket US fetch failed: {e}")
        players, n_iter = None, {}
        if have_sims:
            players = pd.read_parquet(p_path, columns=PROP_SIM_COLUMNS)
            g = pd.read_parquet(g_path, columns=["away_team", "home_team"])
            n_iter = pd.concat([g["away_team"], g["home_team"]]).value_counts().to_dict()
        payload = build_week_props(games, events, players, n_iter)
        payload.update({"week": week, "fetched_at": meta["fetched_at"], "errors": meta["errors"],
                        "sims_updated_at": sims_token[0] if sims_token else None,
                        "ttl_s": PROP_MARKETS_TTL_S, "venue": "Polymarket US"})
        payload = json.loads(json.dumps(payload, default=_json_safe))
        _PROP_MARKETS_CACHE[key] = (time.time(), sims_token, payload)
        cached = _PROP_MARKETS_CACHE[key]
    return cached[2]


# -------------------------------------------------------------------------
# SIM REPLAYS (2026-09-15) -- "how did MY submitted lineups do against what
# our sim projected for them." It reads your own rows straight out of the
# archived standings CSVs (matched by EntryName, see
# src/api/sim_replay_store.py), which already carry both your real lineup and
# its real scored Points, then compares each entry against our sim's own
# projected distribution for that exact lineup. Configure your DK username(s)
# in data/dfs_ownership/config.json.
# -------------------------------------------------------------------------
@app.get("/api/sim_replay/contests")
def list_sim_replay_contests(year: Optional[int] = None, week: Optional[int] = None):
    """Every contest with at least one of your entries. See
    sim_replay_store.list_my_contests -- cached by file mtime."""
    return {"contests": sim_replay_store.list_my_contests(year, week)}


@app.get("/api/sim_replay/entries")
def get_sim_replay_entries(year: int, week: int, slate_id: str, contest_name: str):
    """Your entries in one contest: real lineup + actual points/rank plus
    our sim's projected score distribution for that exact lineup."""
    return sim_replay_store.get_contest_entries(year, week, slate_id, contest_name)


@app.get("/api/sim_replay/field_stats")
def get_sim_replay_field_stats(
    year: int, week: int, slate_id: str, contest_name: str,
    contest_type: str = "top_heavy", paying_positions: Optional[int] = None, top_pct: float = 1.0,
):
    """Solver-style Sim ROI/Cash Rate/Ceiling/Floor/Top1%/histogram for your
    entries plus the real top `top_pct`% of the field -- rescores every real
    entrant's real roster with our sim and ranks them against each other (the
    field this contest actually had, not a synthetic one). Capped at
    sim_replay_store.MAX_FIELD_SIZE_FOR_RESCORE entries for now."""
    return sim_replay_store.get_contest_field_stats(
        year, week, slate_id, contest_name, contest_type, paying_positions, top_pct)


@app.get("/api/rosters")
def get_rosters(away: str, home: str, year: int = 2026, week: Optional[int] = None,
                 draft_group_id: Optional[int] = None):
    """Serves team rosters, base DNA, and live DraftKings (or synthetic
    fallback) salaries for a matchup. Pass `week` to read the DFS-week
    traits tree (data/current_rosters/dfs/, gameday-adjusted usage) instead
    of the season-long one -- see POST /api/dfs/roster_status."""
    away = away.strip().upper()
    home = home.strip().upper()
    reload_cache_if_changed()
    team_coaches = load_json(TEAM_COACHES_PATH)
    coach_dna_atlas = load_json(COACH_DNA_PATH)

    # Find game_id (and this matchup's week, for salary resolution below)
    # from schedule to query cached sims
    game_id = None
    match = None
    if os.path.exists(SCHEDULE_CSV_PATH):
        try:
            sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
            match = sched_df[((sched_df["away_team"] == away) & (sched_df["home_team"] == home)) |
                             ((sched_df["away_team"] == home) & (sched_df["home_team"] == away))]
            if not match.empty:
                game_id = match.iloc[0]["game_id"]
        except Exception as e:
            print(f"Error finding game_id for rosters: {e}")

    # Routed through _resolve_dk_pool (prelock snapshot first) rather than a
    # direct get_dk_salaries(draft_group_id=...) call -- see run_simulation's
    # salary lookup fix for why even a caller-supplied, once-correct
    # draft_group_id can't be trusted for a past week once DK repoints it.
    dk = _resolve_dk_pool(match if match is not None else pd.DataFrame(), year, draft_group_id)

    result = {}
    for team in [away, home]:
        dfs_week_path = os.path.join(BASE_DIR, "data", "current_rosters", "dfs", f"{team}_traits_{year}.json")
        season_path = os.path.join(BASE_DIR, "data", "current_rosters", f"{team}_traits_{year}.json")
        use_dfs_week = week is not None and os.path.exists(dfs_week_path)
        roster_path = dfs_week_path if use_dfs_week else season_path
        if not os.path.exists(roster_path):
            raise HTTPException(status_code=404, detail=f"Roster traits not found for team {team}.")

        roster_data = load_json(roster_path)
        # Shallow copy — load_json() is memoized (see its docstring), so this
        # must not mutate the shared cached dict via the del below.
        traits = dict(roster_data.get("traits", {}))

        # Keep only the starting QB and discard backups to prevent UI clutter and
        # split stats -- skipped in DFS-week mode (week= passed) so the gameday
        # injury-toggle UI can see every QB to pick a starter from. See
        # POST /api/dfs/roster_status and game_engine.py's _get_starter_static,
        # which already prefers a `starter_override` flag over this same
        # total_attempts heuristic at sim time.
        if not use_dfs_week:
            qbs = [p for p, t in traits.items() if t.get("pos") == "QB"]
            if len(qbs) > 1:
                qb_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "qb_dna.json"))
                starter_qb = max(qbs, key=lambda p: qb_dna.get(p, {}).get("total_attempts", 0))
                for qb in qbs:
                    if qb != starter_qb:
                        del traits[qb]
        
        # Load coach baseline details
        coach_name = team_coaches.get(team, "Unknown")
        coach_proe = coach_dna_atlas.get(coach_name, {}).get("proe", 0.0)

        # Load trench baseline pressure rate from trench_dna.json for year 2024
        pressure_rate = 0.30
        try:
            trench_dna_path = os.path.join(BASE_DIR, "data", "dna", "trench_dna.json")
            if os.path.exists(trench_dna_path):
                trench_dna_data = load_json(trench_dna_path)
                pressure_rate = trench_dna_data.get("2024", {}).get(team, {}).get("def_pressure_rate", 0.30)
        except Exception as e:
            print(f"Error loading pressure rate from trench_dna.json: {e}")
        
        # Load plays per game from the cached simulations (the sims) if available.
        # O(1) lookup via PLAYERS_BY_GAME_ID instead of scanning the full
        # ~11M-row players cache with a linear == comparison (this was the
        # dominant cost in get_rosters(), same anti-pattern as run_simulation's
        # cache-hit path — see PLAYERS_BY_GAME_ID's definition for details).
        team_plays = 63.5
        if game_id and game_id in PLAYERS_BY_GAME_ID:
            try:
                game_players = PLAYERS_BY_GAME_ID[game_id]
                gp = game_players[game_players["Team"] == team]
                if not gp.empty:
                    qb_patt = gp[gp["Pos"] == "QB"].groupby("Player")["pAtt"].mean().sum()
                    if pd.isna(qb_patt): qb_patt = 0.0
                    r_att_sum = gp.groupby("Player")["rAtt"].mean().sum()
                    if pd.isna(r_att_sum): r_att_sum = 0.0
                    sacks = gp[gp["Pos"] == "QB"].groupby("Player")["sacks_taken"].mean().sum() if "sacks_taken" in gp.columns else 0.0
                    if pd.isna(sacks): sacks = 0.0
                    team_plays = round(float(qb_patt + r_att_sum + sacks), 1)
                    if team_plays <= 0:
                        team_plays = 63.5
            except Exception as e:
                print(f"Error calculating team plays from cached sims: {e}")
        
        # Build team info
        team_info = {
            "coach": coach_name,
            "plays_per_game": team_plays,
            "def_pressure_rate": pressure_rate,
            "proe": coach_proe
        }
        
        # Load skill DNA catch rates
        rb_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "rb_dna.json"))
        wr_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "wr_dna.json"))
        te_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "te_dna.json"))
        skill_dna = {}
        skill_dna.update(rb_dna)
        skill_dna.update(wr_dna)
        skill_dna.update(te_dna)
        if not skill_dna:
            skill_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "skill_dna.json"))
        qb_dna = load_json(os.path.join(BASE_DIR, "data", "dna", "qb_dna.json"))
        
        players_list = []
        for name, p_traits in traits.items():
            pos = p_traits.get("pos", "WR/TE")
            target_share = p_traits.get("target_share", 0.0)
            carry_share = p_traits.get("carry_share", 0.0)
            
            # Fetch CPOE for QB salary scaling
            cpoe = 0.0
            if pos == "QB":
                cpoe = qb_dna.get(name, {}).get("cpoe", 0.0)
                
            catch_rate = skill_dna.get(name, {}).get("catch_rate", 0.65)
            
            # Generate baseline TD shares proportional to workloads
            rush_td_share = 0.0
            rec_td_share = 0.0
            
            if pos == "QB":
                # QBs can score rushing TDs baseline proportional to their carry share
                rush_td_share = carry_share
            elif pos == "RB":
                rush_td_share = carry_share
                rec_td_share = target_share
            elif pos in ["WR", "TE", "WR/TE"]:
                rec_td_share = target_share
            
            salary, _ = resolve_dk_salary(name, team, dk)

            players_list.append({
                "name": name,
                "pos": pos,
                "status": p_traits.get("status", "active"),
                "starter_override": bool(p_traits.get("starter_override", False)),
                "target_share": round(target_share * 100, 1),
                "carry_share": round(carry_share * 100, 1),
                "catch_rate": round(catch_rate * 100, 1),
                "td_share": round((rush_td_share + rec_td_share) * 100, 1),
                "rush_td_share": round(rush_td_share * 100, 1),
                "rec_td_share": round(rec_td_share * 100, 1),
                "salary": salary,
                "ownership_proj": 12.5
            })
            
        # NORMALIZE shares to sum to 100% (target_share, carry_share, rush_td_share, rec_td_share)
        non_dst_players = [p for p in players_list if p["pos"] != "DST"]
        
        tgt_sum = sum(p["target_share"] for p in non_dst_players if p["pos"] != "QB")
        rush_sum = sum(p["carry_share"] for p in non_dst_players)
        rush_td_sum = sum(p["rush_td_share"] for p in non_dst_players)
        rec_td_sum = sum(p["rec_td_share"] for p in non_dst_players)

        for p in players_list:
            if p["pos"] != "DST":
                if tgt_sum > 0 and p["pos"] != "QB":
                    p["target_share"] = round((p["target_share"] / tgt_sum) * 100, 1)
                if rush_sum > 0:
                    p["carry_share"] = round((p["carry_share"] / rush_sum) * 100, 1)
                if rush_td_sum > 0:
                    p["rush_td_share"] = round((p["rush_td_share"] / rush_td_sum) * 100, 1)
                if rec_td_sum > 0:
                    p["rec_td_share"] = round((p["rec_td_share"] / rec_td_sum) * 100, 1)
                
                # Keep legacy td_share as sum of both
                p["td_share"] = round(p["rush_td_share"] + p["rec_td_share"], 1)

        result[team] = {
            "team_settings": team_info,
            "roster": sorted(players_list, key=lambda x: x["salary"] if x["salary"] is not None else -1, reverse=True)
        }

    return result

# -------------------------------------------------------------------------
# DFS GAMEDAY INJURY / STARTER TOGGLE (2026-09-19)
#
# Lets the Simulator page mark a player active/inactive, or flip which QB is
# starting, for one specific week/game -- without Cam hand-editing a CSV or
# running scripts from a terminal. Scope is DFS-week-only: writes go to
# data/overrides/2026/week_NN/{TEAM}.csv's dfs_status/starter_override
# columns (see week_roster_v_0_1_0.py), never season_long/{TEAM}.csv, so a
# gameday toggle can never be confused with a real season-long injury move.
#
# Flow: POST persists the toggle + recomputes that team's week sheet
# (synchronous, fast -- CSV I/O only), then kicks off a BackgroundTasks job
# that recompiles the DFS traits JSON and re-simulates just the affected
# game (10,000 iterations, ~2 min per Cam's preference -- no speed/fidelity
# tradeoff wanted). The frontend polls the GET job-status endpoint. In-memory
# job dict is fine here: single-user local tool, and a job lost to a server
# restart is self-evident (poll returns "idle", Cam just retries) -- but
# that assumes start_backend_api.bat's uvicorn --reload doesn't itself
# restart mid-job from the CSV/JSON/parquet writes below, hence
# --reload-dir src there.
# -------------------------------------------------------------------------
DFS_ROSTER_TOGGLE_JOBS: Dict[str, dict] = {}


class RosterStatusChange(BaseModel):
    player_name: str
    action: Literal["set_active", "set_inactive", "set_starter"]


class RosterStatusRequest(BaseModel):
    game_id: str
    # Keyed by team abbreviation -- both away and home may carry changes in
    # one request (e.g. a full inactives list touching both sides of a game)
    # so they compile and resim together as ONE job instead of two racing,
    # 409-colliding POSTs for the same game_id.
    changes: Dict[str, List[RosterStatusChange]]


def _week_sheet_path(week: int, team: str) -> str:
    return os.path.join(BASE_DIR, "data", "overrides", "2026", f"week_{week:02d}", f"{team}.csv")


def _apply_roster_toggle_changes(week: int, team: str, changes: List[RosterStatusChange]) -> list:
    """Inputs: week (int, the DFS week being toggled), team (str abbr),
    changes (list of RosterStatusChange from the Game Explorer UI).
    Output: resolve_week_rows' report list for `week` (share redistribution).

    Purpose: persist the toggles and recompute that team's week sheet FRESH
    from season_long/{team}.csv -- not from the already-redistributed
    week-sheet numbers, so toggling a player back to Active is a clean undo
    instead of compounding a previous redistribution bump (confirmed with
    Cam 2026-09-19: season_long is the sole baseline for a toggle-triggered
    recompute).

    2026-09-22 -- sticky toggles: set_active/set_inactive are recorded in
    the persistent ledger (scripts/roster_management/dfs_status_ledger.py)
    at `week`, so they carry forward to later weeks and survive sheet
    rebuilds. set_active on a player sitting on a reserve slot (IR/PUP/...)
    now overrides that slot ("force_active"); cut/left_team/retired players
    stay out. set_starter stays week-only, as before. Any LATER week sheet
    that already exists for this team is rebuilt too, so it picks up the
    new sticky status instead of holding a stale one."""
    season_path = os.path.join(BASE_DIR, "data", "overrides", "2026", "season_long", f"{team}.csv")
    if not os.path.exists(season_path):
        raise HTTPException(status_code=404, detail=f"No season-long override sheet for {team}.")
    season_cols, season_rows = roster_read_rows(season_path)
    season_by_key = {roster_match_key(r["player_name"]): r for r in season_rows if r.get("player_name")}
    out_cols = list(season_cols) + [c for c in ("dfs_status", "starter_override") if c not in season_cols]

    # 1. Active/inactive -> sticky ledger (the source of truth for these).
    ledger = load_dfs_ledger(2026, BASE_DIR)
    for change in changes:
        if change.action in ("set_active", "set_inactive"):
            record_dfs_toggle(ledger, team, change.player_name, week,
                              "active" if change.action == "set_active" else "out",
                              season_by_key.get(roster_match_key(change.player_name)))
    save_dfs_ledger(ledger, 2026, BASE_DIR)

    # 2. Rebuild this week's sheet: season_long base + existing week-only
    #    columns + ledger statuses, then resolve redistribution.
    week_path = _week_sheet_path(week, team)
    new_rows, report = build_team_week_rows(
        season_rows, week, existing_week_path=week_path if os.path.exists(week_path) else None,
        ledger=ledger, team=team)

    # 3. Starter flips are week-only. At most one starter per team -- clear
    #    every other player's flag first (mirrors set_qb_starter_overrides'
    #    clear-then-set convention). resolve_week_rows never touches this
    #    column, so applying it after the resolve is equivalent.
    starter_keys = [roster_match_key(c.player_name) for c in changes if c.action == "set_starter"]
    if starter_keys:
        for r in new_rows:
            if r.get("player_name"):
                r["starter_override"] = "TRUE" if roster_match_key(r["player_name"]) == starter_keys[-1] else ""

    os.makedirs(os.path.dirname(week_path), exist_ok=True)
    roster_write_rows(week_path, out_cols, new_rows)

    # 4. Propagate the sticky status into any later week sheet already built.
    for later in range(week + 1, 19):
        later_path = _week_sheet_path(later, team)
        if os.path.exists(later_path):
            later_rows, _ = build_team_week_rows(season_rows, later, existing_week_path=later_path,
                                                 ledger=ledger, team=team)
            roster_write_rows(later_path, out_cols, later_rows)
    return report


def _run_roster_toggle_job(week: int, teams: List[str], away: str, home: str, game_id: str):
    try:
        # The whole job runs under the sim-run marker (2026-09-23), not just
        # resim_games' own: the roster compile below bumps the week's version
        # token first, and without the marker the site's sim-status poll would
        # start a multi-minute week_sim_results rebuild on half-updated inputs.
        with sim_run_marker(week, iterations=10000, games=[f"{away}@{home}"], base_dir=BASE_DIR):
            for team in teams:
                apply_team_week_overrides(week, team)
            resim_games(week, [(away, home)], iterations=10000)
        DFS_ROSTER_TOGGLE_JOBS[game_id] = {
            "status": "done",
            "finished_at": time.time(),
        }
    except Exception as e:  # noqa: BLE001 -- surface any failure to the poller, don't crash the background task silently
        DFS_ROSTER_TOGGLE_JOBS[game_id] = {"status": "error", "message": str(e)}


@app.post("/api/dfs/roster_status")
def post_roster_status(req: RosterStatusRequest, background_tasks: BackgroundTasks):
    """Toggle one or more players active/inactive/starter for `req.game_id`
    (on either or both teams -- see RosterStatusRequest), then re-simulate
    just that game in the background as ONE job. Poll
    GET /api/dfs/roster_status/job?game_id=... for completion."""
    if not os.path.exists(SCHEDULE_CSV_PATH):
        raise HTTPException(status_code=404, detail="Schedule not found.")
    sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
    match = sched_df[sched_df["game_id"] == req.game_id]
    if match.empty:
        raise HTTPException(status_code=404, detail=f"No schedule entry for game_id {req.game_id}.")
    row = match.iloc[0]
    week, away, home = int(row["week"]), row["away_team"], row["home_team"]

    teams = [t.strip().upper() for t in req.changes.keys()]
    for team in teams:
        if team not in (away, home):
            raise HTTPException(status_code=400, detail=f"{team} is not in game {req.game_id} ({away} @ {home}).")
    if not teams:
        raise HTTPException(status_code=400, detail="No changes provided.")

    existing = DFS_ROSTER_TOGGLE_JOBS.get(req.game_id)
    if existing and existing.get("status") == "running":
        raise HTTPException(status_code=409, detail="A resim is already running for this game.")

    for team, changes in req.changes.items():
        _apply_roster_toggle_changes(week, team.strip().upper(), changes)

    DFS_ROSTER_TOGGLE_JOBS[req.game_id] = {"status": "running", "week": week, "teams": teams, "started_at": time.time()}
    background_tasks.add_task(_run_roster_toggle_job, week, teams, away, home, req.game_id)
    return {"game_id": req.game_id, "status": "running"}


@app.get("/api/dfs/roster_status/job")
def get_roster_status_job(game_id: str):
    return DFS_ROSTER_TOGGLE_JOBS.get(game_id, {"status": "idle"})


# -------------------------------------------------------------------------
# POSITIONAL EVALUATOR (Chess-style KEP / EP)
# -------------------------------------------------------------------------
@app.get("/api/positional-evaluator")
def positional_evaluator(
    down: int = Query(1, ge=1, le=4),
    distance: int = Query(10, ge=1, le=99),
    yardline_100: int = Query(75, ge=1, le=99),
    clock: int = Query(1800, ge=0, le=3600, description="Game seconds remaining"),
    score_differential: int = Query(0, description="Offense score - defense score"),
    posteam_timeouts: int = Query(3, ge=0, le=3),
    defteam_timeouts: int = Query(3, ge=0, le=3),
    off_team: str = Query(DEFAULT_OFF_TEAM),
    def_team: str = Query(DEFAULT_DEF_TEAM),
    n_sims: int = Query(1000, ge=100, le=5000),
):
    """
    Evaluates a single live game state and ranks first-play tactical concepts.

    Returns ep (situational Expected Points), kep (Kickoff-Equivalent Points), and
    a per-concept (Run/Screen/Short/Medium/Deep) KEP delta from a drive-long rollout.
    """
    game_state = {
        "down": down,
        "ydstogo": distance,
        "yardline_100": yardline_100,
        "game_seconds_remaining": clock,
        "score_differential": score_differential,
        "posteam_timeouts_remaining": posteam_timeouts,
        "defteam_timeouts_remaining": defteam_timeouts,
    }
    try:
        evaluator = get_positional_evaluator()
        res = evaluator.evaluate(
            game_state,
            off_team=off_team.strip().upper(),
            def_team=def_team.strip().upper(),
            n_sims=n_sims,
        )
    except FileNotFoundError as e:
        # Roster/DNA file missing for a requested team.
        raise HTTPException(status_code=400, detail=str(e))
    except Exception as e:
        raise HTTPException(status_code=500, detail=f"Positional evaluation failed: {e}")

    return {
        "state": game_state,
        "off_team": off_team.strip().upper(),
        "def_team": def_team.strip().upper(),
        "ep": round(res["ep_start"], 3),
        "kep": round(res["kep_start"], 3),
        "efsd": round(res["efsd_start"], 3),
        "n_sims": res["n_sims"],
        "drive_end_rate": round(res["drive_end_rate"], 3),
        "concepts": [
            {
                "concept": c,
                "mean_kep": None if res["concepts"][c]["mean_kep"] is None else round(res["concepts"][c]["mean_kep"], 3),
                "delta_kep": None if res["concepts"][c]["delta_kep"] is None else round(res["concepts"][c]["delta_kep"], 3),
                "mean_efsd": None if res["concepts"][c]["mean_efsd"] is None else round(res["concepts"][c]["mean_efsd"], 3),
                "delta_efsd": None if res["concepts"][c]["delta_efsd"] is None else round(res["concepts"][c]["delta_efsd"], 3),
                "n": res["concepts"][c]["n"],
            }
            for c in ["Run", "Screen", "Short", "Medium", "Deep"]
        ],
        "excluded": res["excluded"],
    }


@app.get("/api/games/{game_id}/positional-eval")
def game_positional_eval(game_id: str):
    """
    Returns the sequence of per-play KEP/EFSD/EP evaluations for a live or recent game.

    Fetches the ESPN play-by-play stream, parses every scrimmage play into a game
    state, and computes KEP (clock-aware positional security), EFSD (expected final
    score differential), and EP (situational field value) for each. This is a
    lightweight per-play lookup — NOT a per-play drive simulation — so it stays
    fast across a full game.
    """
    from src.live.main import get_game_pbp
    from src.live.espn_adapter import parse_plays_to_states

    pbp = get_game_pbp(game_id)
    if not pbp:
        raise HTTPException(status_code=502, detail=f"Could not fetch play-by-play for game {game_id} from ESPN.")

    home_abbr, away_abbr = _extract_team_abbrs(pbp)
    states = parse_plays_to_states(_flatten_pbp_plays(pbp), home_abbr=home_abbr, away_abbr=away_abbr, team_id_map=_extract_team_id_map(pbp))

    evaluator = get_positional_evaluator()
    evals = []
    for s in states:
        wp_state = {
            "score_differential": s["score_differential"],
            "game_seconds_remaining": s["game_seconds_remaining"],
            "down": s["down"],
            "ydstogo": s["ydstogo"],
            "yardline_100": s["yardline_100"],
            "posteam_timeouts_remaining": 3,  # ESPN pbp does not expose timeouts; assume full
            "defteam_timeouts_remaining": 3,
            "receive_2h_ko": 0.0,
        }
        kep = evaluator.kep.kep_from_state(wp_state)
        efsd = evaluator.efsd_model.predict_efsd(wp_state)
        goal_to_go = 1 if s["ydstogo"] >= s["yardline_100"] else 0
        ep = evaluator.ep_model.predict_expected_points(
            yardline_100=int(s["yardline_100"]),
            down=s["down"],
            ydstogo=s["ydstogo"],
            goal_to_go=goal_to_go,
        )
        evals.append({
            "play_id": s["play_id"],
            "qtr": s["qtr"],
            "clock": s["clock"],
            "game_seconds_remaining": s["game_seconds_remaining"],
            "off": s["off"],
            "def": s["def"],
            "down": s["down"],
            "ydstogo": s["ydstogo"],
            "yardline_100": s["yardline_100"],
            "score_differential": s["score_differential"],
            "kep": round(kep, 3),
            "efsd": round(efsd, 3),
            "ep": round(ep, 3),
            "text": s["text"],
        })

    return {
        "game_id": game_id,
        "home_team": home_abbr,
        "away_team": away_abbr,
        "n_plays": len(evals),
        "evaluations": evals,
    }


def _yardline_display(yardline_100, posteam):
    if yardline_100 is None:
        return "Own 25"
    y100 = int(float(yardline_100))
    return f"Opp {y100}" if y100 <= 50 else f"Own {100 - y100}"


def _leverage_label(home_wp, quarter):
    spread = abs(home_wp - 50.0)
    if quarter is not None and quarter >= 4 and spread < 15:
        return "Critical"
    if (quarter is not None and quarter >= 4) or spread < 15:
        return "High"
    if quarter == 3:
        return "Medium"
    return "Low"


def _extract_team_abbrs(pbp):
    """Pulls home/away team abbreviations from an ESPN summary payload's header."""
    home_abbr, away_abbr = "", ""
    try:
        competitions = (pbp.get("header", {}) or {}).get("competitions", []) or []
        if competitions:
            for c in competitions[0].get("competitors", []) or []:
                side = c.get("homeAway")
                abbr = (c.get("team", {}) or {}).get("abbreviation", "")
                if side == "home":
                    home_abbr = abbr
                elif side == "away":
                    away_abbr = abbr
    except Exception as e:
        print(f"Error extracting team abbreviations: {e}")
    return home_abbr, away_abbr


def _extract_team_id_map(pbp):
    """{ESPN numeric team id: abbreviation} from an ESPN summary payload's
    header -- see espn_adapter.build_team_id_map / resolve_posteam_id for
    why this is needed (no-snap plays like Timeout/FG-good omit the
    play-level `team` field, but carry a reliable `start.team.id`)."""
    from src.live.espn_adapter import build_team_id_map
    try:
        competitions = (pbp.get("header", {}) or {}).get("competitions", []) or []
        competitors = competitions[0].get("competitors", []) if competitions else []
        return build_team_id_map(competitors)
    except Exception as e:
        print(f"Error extracting team id map: {e}")
        return {}


def _flatten_pbp_plays(pbp):
    """
    Flattens an ESPN summary payload's previous + current drives into one play
    list, deduplicated by play id.

    On a truly live game, ESPN can momentarily list the drive-boundary play in
    both "previous" (the drive that just ended) and "current" (before the feed
    has rolled the pointer to the new drive) -- confirmed 2026-08-20 against a
    real in-progress game. Dedup here so every consumer downstream (positional
    eval, play-by-play, stats, fourth-downs) gets a clean, unique play list.
    """
    drives = pbp.get("drives", {}) or {}
    plays = []
    seen_ids = set()
    for d in drives.get("previous", []) or []:
        plays.extend(d.get("plays", []) or [])
    current = drives.get("current", {}) or {}
    if current.get("plays"):
        plays.extend(current.get("plays", []) or [])

    deduped = []
    for p in plays:
        pid = p.get("id")
        if pid in seen_ids:
            continue
        seen_ids.add(pid)
        deduped.append(p)
    return deduped


@app.get("/api/games/{game_id}/play-by-play")
def game_play_by_play(game_id: str):
    """
    Returns per-play win probability for a live or recent game, driving the
    Game Center tab's WP graph and play log.

    Reuses the same ESPN pbp fetch + play-state parser as the positional-eval
    endpoint above, then runs each state through the shared WP model (the
    same model /api/live-games and the 4th-down bot use) to get home/away WP.
    """
    from src.live.main import get_game_pbp
    from src.live.espn_adapter import parse_plays_to_states
    from src.live.decision_engine import predict_win_probability

    pbp = get_game_pbp(game_id)
    if not pbp:
        raise HTTPException(status_code=502, detail=f"Could not fetch play-by-play for game {game_id} from ESPN.")

    home_abbr, away_abbr = _extract_team_abbrs(pbp)
    states = parse_plays_to_states(_flatten_pbp_plays(pbp), home_abbr=home_abbr, away_abbr=away_abbr, team_id_map=_extract_team_id_map(pbp))

    result = []
    for s in states:
        wp_state = {
            "down": s["down"],
            "ydstogo": s["ydstogo"],
            "yardline_100": s["yardline_100"],
            "game_seconds_remaining": s["game_seconds_remaining"],
            "score_differential": s["score_differential"],
            "posteam_timeouts_remaining": 3,  # ESPN pbp does not expose timeouts; assume full
            "defteam_timeouts_remaining": 3,
        }
        posteam_wp = predict_win_probability(wp_state) * 100.0
        if s["off"] == home_abbr:
            home_wp, away_wp = posteam_wp, 100.0 - posteam_wp
        else:
            away_wp, home_wp = posteam_wp, 100.0 - posteam_wp

        result.append({
            "play_id": s["play_id"],
            "qtr": s["qtr"],
            "time": s["clock"],
            "game_seconds_remaining": s["game_seconds_remaining"],
            "desc": s["text"],
            "possession": s["off"],
            "home_wp": round(home_wp, 1),
            "away_wp": round(away_wp, 1),
        })

    _clamp_final_play_wp(result, pbp)
    return result


def _clamp_final_play_wp(result: List[Dict[str, Any]], pbp: Dict[str, Any]) -> None:
    """Overwrites the LAST play's home_wp/away_wp to 100/0 (winner) or
    50/50 (tie) when the game is actually final. The WP model's own
    end-of-game special case (win_probability_v_0_1_0/inference.py) is
    gated on game_seconds_remaining <= 0, but ESPN's per-play `clock` is
    the clock at the START of that play, not after it resolves -- so the
    final play almost never has exactly 0 seconds left and the raw
    (uncapped) model probability is what would otherwise display, e.g.
    95.6% instead of 100% for a team that already won. Mutates `result`
    in place; a no-op if the game isn't final or scores are missing."""
    if not result:
        return
    try:
        competitions = (pbp.get("header", {}) or {}).get("competitions", []) or []
        if not competitions:
            return
        status = (competitions[0].get("status", {}) or {}).get("type", {}) or {}
        if not status.get("completed"):
            return
        home_score = away_score = None
        for c in competitions[0].get("competitors", []) or []:
            side = c.get("homeAway")
            score = c.get("score")
            if side == "home":
                home_score = score
            elif side == "away":
                away_score = score
        home_score, away_score = int(home_score), int(away_score)
    except (TypeError, ValueError, KeyError):
        return

    if home_score > away_score:
        result[-1]["home_wp"], result[-1]["away_wp"] = 100.0, 0.0
    elif away_score > home_score:
        result[-1]["home_wp"], result[-1]["away_wp"] = 0.0, 100.0
    else:
        result[-1]["home_wp"], result[-1]["away_wp"] = 50.0, 50.0


@app.get("/api/games/{game_id}/stats")
def game_stats(game_id: str):
    """
    Returns team-level box score stats for the Game Center tab's stat table.

    First downs, total/pass/rush yards, and turnovers come straight from
    ESPN's boxscore (already fetched for the play-by-play endpoints above).
    EPA/play is NOT part of ESPN's boxscore -- there's no real per-play EPA
    source wired into this app -- so it's approximated here as the average
    per-play change in our own field-position EP model (positional_ep_v_0_1_0),
    attributed to whichever team ran each play. This is not the same figure
    nflfastR calls EPA; it's a same-app-primitives stand-in until a real
    play-level EPA source is wired in.
    """
    from src.live.main import get_game_pbp
    from src.live.espn_adapter import parse_plays_to_states

    pbp = get_game_pbp(game_id)
    if not pbp:
        raise HTTPException(status_code=502, detail=f"Could not fetch stats for game {game_id} from ESPN.")

    boxscore = pbp.get("boxscore", {}) or {}
    teams = boxscore.get("teams", []) or []
    if len(teams) < 2:
        raise HTTPException(status_code=404, detail=f"No boxscore stats available yet for game {game_id}.")

    def _stat(stats_list, name, default="0"):
        for s in stats_list:
            if s.get("name") == name:
                return s.get("displayValue", default)
        return default

    home_abbr, away_abbr = _extract_team_abbrs(pbp)
    states = parse_plays_to_states(_flatten_pbp_plays(pbp), home_abbr=home_abbr, away_abbr=away_abbr, team_id_map=_extract_team_id_map(pbp))

    evaluator = get_positional_evaluator()
    epa_sums = {home_abbr: 0.0, away_abbr: 0.0}
    epa_counts = {home_abbr: 0, away_abbr: 0}
    prev_ep, prev_off = None, None
    for s in states:
        goal_to_go = 1 if s["ydstogo"] >= s["yardline_100"] else 0
        ep = evaluator.ep_model.predict_expected_points(
            yardline_100=int(s["yardline_100"]), down=s["down"], ydstogo=s["ydstogo"], goal_to_go=goal_to_go,
        )
        if prev_ep is not None:
            # EP is always from the current play's offense perspective; flip the
            # prior play's "end" value if possession changed hands between plays.
            end_ep_prev_off = ep if s["off"] == prev_off else -ep
            if prev_off in epa_sums:
                epa_sums[prev_off] += end_ep_prev_off - prev_ep
                epa_counts[prev_off] += 1
        prev_ep, prev_off = ep, s["off"]

    def _epa_play(abbr):
        n = epa_counts.get(abbr, 0)
        return round(epa_sums[abbr] / n, 2) if n else 0.0

    def _team_row(team_bx, abbr):
        stats_list = team_bx.get("statistics", []) or []
        return {
            "team": abbr,
            "first_downs": _stat(stats_list, "firstDowns"),
            "total_yds": _stat(stats_list, "totalYards"),
            "pass_yds": _stat(stats_list, "netPassingYards"),
            "rush_yds": _stat(stats_list, "rushingYards"),
            "turnovers": _stat(stats_list, "turnovers"),
            "epa_play": _epa_play(abbr),
        }

    home_bx = next((t for t in teams if t.get("team", {}).get("abbreviation") == home_abbr), teams[0])
    away_bx = next((t for t in teams if t.get("team", {}).get("abbreviation") == away_abbr), teams[1])

    return {
        "home": _team_row(home_bx, home_abbr),
        "away": _team_row(away_bx, away_abbr),
    }


def _build_fourth_down_cards(game_id, pbp):
    """
    Inputs : game_id (str), pbp (an ESPN /summary payload for that game).
    Outputs: list of 4th-down "cards" (dicts): situation, what the coach did, the engine's options,
             verdict / break-even, coach grade. Same shape the Game Center tab and the Explorer use.
    Purpose: ONE place that turns a game into graded 4th downs, shared by GET /api/games/{id}/fourth-downs
             and the season-wide index (src/api/fourth_down_index.py), so the two can never disagree.
    """
    from src.live.espn_adapter import parse_plays_to_fd_rows
    from src.live.decision_engine import evaluate_fourth_down

    home_abbr, away_abbr = _extract_team_abbrs(pbp)
    team_map = {"home": home_abbr, "away": away_abbr}
    fd_rows = parse_plays_to_fd_rows(game_id, _flatten_pbp_plays(pbp), team_map, team_id_map=_extract_team_id_map(pbp))

    # ESPN header date (ISO string) so flags can be browsed across games/weeks; best effort only.
    try:
        game_date = ((pbp.get("header") or {}).get("competitions") or [{}])[0].get("date")
    except Exception:
        game_date = None

    result = []
    for row in fd_rows:
        # Administrative entries ESPN files under the same down ("Timeout #1 by BLT", a penalty that
        # erased the snap) are not decisions -- listing them showed one 4th down 3-4 times. The
        # parser still counts the timeouts they record.
        if "timeout" in (row.get("play_type") or "").lower() or "no play" in (row.get("text") or "").lower():
            continue
        # The two-minute warning is also filed under the current down (27 phantom "4th downs" in 2026).
        if "two-minute warning" in (row.get("text") or "").lower() or "two-minute warning" in (row.get("play_type") or "").lower():
            continue
        try:
            sim = evaluate_fourth_down(row)
        except Exception as e:
            print(f"Skipping 4th down eval for play {row['play_id']}: {e}")
            continue

        home_score = row["off_score"] if row["off"] == home_abbr else row["def_score"]
        away_score = row["off_score"] if row["off"] == away_abbr else row["def_score"]
        options = _fourth_down_options(sim)

        # What the coach actually did, graded on the same scale. Kneels/spikes are not decisions,
        # and a choice the engine deliberately does not model (e.g. a punt from the opp 33) is
        # left ungraded rather than guessed.
        ptxt = (row.get("play_type") or "").lower()
        called = row.get("called_action")
        if "kneel" in ptxt or "spike" in ptxt:
            called = None
        coach = (sim.get("grades") or {}).get(called) if called else None

        result.append({
            "game_id": game_id,
            "game_date": game_date,
            "away_team": away_abbr,
            "home_team": home_abbr,
            "called_action": called.upper() if called else None,
            "coach_grade": coach["grade"] if coach else None,
            "coach_regret": coach["regret"] if coach else None,
            "play_id": row["play_id"],
            "desc": f"4th & {row['ydstogo']} at {_yardline_display(row['yardline_100'], row['off'])} | Q{row['qtr']} {row['clock']}",
            "actual": row["text"],
            "possession": row["off"],
            "opponent": row["def"],
            "qtr": row["qtr"],
            "clock": row["clock"],
            "ydstogo": row["ydstogo"],
            "yardline_100": row["yardline_100"],
            "score_diff": row["score_differential"],      # offense minus defense, before the snap
            "home_score": home_score,
            "away_score": away_score,
            "posteam_timeouts_remaining": row.get("posteam_timeouts_remaining"),
            "defteam_timeouts_remaining": row.get("defteam_timeouts_remaining"),
            **options,
        })

    return result


@app.get("/api/games/{game_id}/fourth-downs")
def game_fourth_downs(game_id: str):
    """
    Returns Go/Punt/FG win-probability analysis for every 4th down in a live
    or recent game, driving the Game Center tab's 4th Down Decisions view.

    Reuses the exact same parser (parse_plays_to_fd_rows) and decision engine
    (evaluate_fourth_down) as the live bot in src/live/main.py -- this is a
    read-only view of that same production pipeline, not a new model.
    """
    from src.live.main import get_game_pbp

    pbp = get_game_pbp(game_id)
    if not pbp:
        raise HTTPException(status_code=502, detail=f"Could not fetch play-by-play for game {game_id} from ESPN.")
    return _build_fourth_down_cards(game_id, pbp)


def _fourth_down_options(sim):
    """
    Inputs : sim -- the dict returned by src.live.decision_engine.evaluate_fourth_down.
    Outputs: {"recommendation": "GO"|"PUNT"|"FG"|None, "recharts_data": [GO, PUNT, FG rows]} where
             each row is {name, label, wp, success_rate, suppressed, note} in PERCENT.
    Purpose: one place that shapes engine output for the UI, shared by the live-game list and the
             manual calculator. A suppressed option (punt inside the opp 35, FG over the max kick
             distance) has no WP at all and must reach the UI as null, never 0 -- "0% win
             probability" reads as a computed result, not "not modeled".
    """
    from src.live.decision_engine import NO_PUNT_INSIDE, NO_FG_MAXDIST, TOSSUP_PTS, ACCEPTABLE_PTS

    def _pct(x):
        return None if x is None else round(float(x) * 100, 1)

    punt_off = bool(sim.get("punt_suppressed")) or sim.get("punt_wp") is None
    fg_off = bool(sim.get("fg_suppressed")) or sim.get("field_goal_ev") is None
    rec = (sim.get("recommendation") or {}).get("action")
    grades = sim.get("grades") or {}
    be = sim.get("break_even")

    def _grade(key):
        g = grades.get(key) or {}
        return {"grade": g.get("grade"), "regret": g.get("regret")}

    # Headline: the leader's grade ("best" = clear call, "toss_up" = options indistinguishable).
    leader = grades.get((rec or "").lower()) or {}
    # Gap between the best option and the runner-up (win-prob points): how decisive the call is.
    regrets = sorted(g.get("regret") for g in grades.values() if g.get("regret") is not None)
    margin = regrets[1] if len(regrets) > 1 else None
    return {
        "recommendation": rec.upper() if rec else None,
        "verdict": leader.get("grade"),
        "margin": margin,
        "bands": {"toss_up_pts": TOSSUP_PTS, "acceptable_pts": ACCEPTABLE_PTS},
        "toss_up_options": [k.upper() for k, g in grades.items() if g.get("grade") == "toss_up"],
        # Pot-odds view: conversion % at which Go equals the best kick, the model's cushion over it,
        # and the conversion range inside which Go and that kick are a toss-up.
        "break_even": None if not be else {
            "break_even_pct": round(be["break_even"] * 100, 1),
            "model_pct": _pct(sim.get("fd_prob")),
            "cushion_pts": round(be["cushion_pts"], 1),
            "band_low_pct": round(be["band_low"] * 100, 1),
            "band_high_pct": round(be["band_high"] * 100, 1),
        },
        "recharts_data": [
            {"name": "GO", "wp": _pct(sim.get("go_for_it_ev")),
             "success_rate": _pct(sim.get("fd_prob")), "label": "Go For It",
             "suppressed": False, "note": None, **_grade("go")},
            {"name": "PUNT", "wp": None if punt_off else _pct(sim.get("punt_wp")),
             "success_rate": None if punt_off else 100.0, "label": "Punt",
             "suppressed": punt_off,
             "note": f"Not modeled: inside the opponent's {int(NO_PUNT_INSIDE)}" if punt_off else None,
             **_grade("punt")},
            {"name": "FG", "wp": None if fg_off else _pct(sim.get("field_goal_ev")),
             "success_rate": None if fg_off else _pct(sim.get("fg_prob")), "label": "Field Goal",
             "suppressed": fg_off,
             "note": f"Not modeled: kick over {int(NO_FG_MAXDIST)} yards" if fg_off else None,
             **_grade("fg")},
        ],
    }


class FourthDownEvalRequest(BaseModel):
    """Manual 4th-down calculator input (all from the offense's point of view)."""
    distance: int = Field(..., ge=1, le=99, description="yards to go for a first down")
    yardline: int = Field(..., ge=1, le=99, description="yards from the offense to the goal line it attacks (1 = opp 1, 99 = own 1)")
    offenseScore: int = Field(..., ge=0)
    defenseScore: int = Field(..., ge=0)
    quarter: int = Field(..., ge=1, le=4)
    timeRemaining: str = Field(..., description="clock left in the quarter, M:SS")
    offenseTimeouts: int = Field(3, ge=0, le=3)
    defenseTimeouts: int = Field(3, ge=0, le=3)
    receive2hKickoff: Optional[bool] = Field(None, description="first half only: does the offense get the 2nd-half kickoff? None = unknown (WP averaged over both)")


@app.post("/api/fourth-down-evaluate")
def fourth_down_evaluate(req: FourthDownEvalRequest):
    """
    Manual 4th-down calculator: runs the SAME engine the live explorer uses on a hand-entered
    situation. (Until 2026-11-07 this route did not exist and the sandbox silently showed
    invented numbers from a frontend mock.)
    """
    from src.live.decision_engine import evaluate_fourth_down
    from src.live.espn_adapter import get_game_seconds_remaining

    if req.distance > req.yardline:
        raise HTTPException(status_code=422, detail="Yards to go cannot exceed the distance to the goal line.")
    try:
        mm, ss = req.timeRemaining.strip().split(":")
        qtr_seconds = int(mm) * 60 + int(ss)
    except ValueError:
        raise HTTPException(status_code=422, detail="Time remaining must look like 2:15.")
    if not 0 <= qtr_seconds <= 900:
        raise HTTPException(status_code=422, detail="Time remaining must be between 0:00 and 15:00.")

    state = {
        "down": 4, "yardline_100": req.yardline, "ydstogo": req.distance,
        "game_seconds_remaining": get_game_seconds_remaining(req.quarter, req.timeRemaining.strip()),
        "score_differential": req.offenseScore - req.defenseScore,
        "posteam_timeouts_remaining": req.offenseTimeouts, "defteam_timeouts_remaining": req.defenseTimeouts,
        "receive_2h_ko": None if req.receive2hKickoff is None else (1.0 if req.receive2hKickoff else 0.0),
    }
    sim = evaluate_fourth_down(state)
    out = _fourth_down_options(sim)
    out.update({
        "base_wp": round(sim["base_wp"] * 100, 1),
        "go_success_wp": round(sim["go_for_it_success_wp"] * 100, 1),
        "go_failure_wp": round(sim["go_for_it_failure_wp"] * 100, 1),
        "go_td_prob": round(sim["go_td_prob"] * 100, 1),
    })
    return out


@app.get("/api/fourth-down-index")
def fourth_down_index(season: int = 2026):
    """
    Every graded 4th down of every COMPLETED game this season (cached; see src/api/fourth_down_index.py),
    for the Explorer's "Browse all" tab. `stale` = the engine changed since the cache was built.
    """
    from src.api import fourth_down_index as fdi
    return {"summary": fdi.summary(season), "job": fdi.status(), "rows": fdi.flat_rows(fdi.load(season))}


@app.get("/api/fourth-down-index/status")
def fourth_down_index_status(season: int = 2026):
    """Lightweight poll for the build job + index summary (no rows)."""
    from src.api import fourth_down_index as fdi
    return {"summary": fdi.summary(season), "job": fdi.status()}


@app.post("/api/fourth-down-index/refresh")
def fourth_down_index_refresh(season: int = 2026, rebuild: bool = False):
    """
    Starts the background build: adds games completed since the last build (rebuild=false), or
    re-evaluates every game (rebuild=true, use after an engine change). Poll GET /api/fourth-down-index
    (its `job` field) for progress.
    """
    from src.api import fourth_down_index as fdi
    return fdi.start_job(season, rebuild)


class FourthDownFlagRequest(BaseModel):
    """Create / edit a 4th-down review flag. `snapshot` is the play card as shown (see fourth_down_flags.py)."""
    game_id: str
    play_id: str
    snapshot: Optional[Dict[str, Any]] = None
    note: Optional[str] = Field(None, max_length=4000)
    reviewed: Optional[bool] = None


@app.get("/api/fourth-down-flags")
def fourth_down_flags_list():
    """Every flagged 4th down, across all games and weeks, newest first."""
    from src.api import fourth_down_flags
    return fourth_down_flags.list_flags()


@app.put("/api/fourth-down-flags")
def fourth_down_flags_upsert(req: FourthDownFlagRequest):
    """Flag a 4th down (first call) or edit its note / reviewed state (later calls)."""
    from src.api import fourth_down_flags
    return fourth_down_flags.upsert_flag(req.game_id, req.play_id, snapshot=req.snapshot,
                                         note=req.note, reviewed=req.reviewed)


@app.delete("/api/fourth-down-flags/{game_id}/{play_id}")
def fourth_down_flags_delete(game_id: str, play_id: str):
    """Un-flag a 4th down."""
    from src.api import fourth_down_flags
    return {"deleted": fourth_down_flags.delete_flag(game_id, play_id)}


@app.get("/api/games/{game_id}/player-stats")
def game_player_stats(game_id: str):
    """
    Returns individual player box score stats (passing/rushing/receiving) for
    a live or recent game, split by team, for the Game Center tab's
    individual stats table.

    Straight from ESPN's boxscore.players -- no computation, just filtered
    down to the categories relevant here and reshaped to {labels, rows}.
    """
    from src.live.main import get_game_pbp

    pbp = get_game_pbp(game_id)
    if not pbp:
        raise HTTPException(status_code=502, detail=f"Could not fetch player stats for game {game_id} from ESPN.")

    boxscore = pbp.get("boxscore", {}) or {}
    players = boxscore.get("players", []) or []
    if len(players) < 2:
        raise HTTPException(status_code=404, detail=f"No player stats available yet for game {game_id}.")

    home_abbr, away_abbr = _extract_team_abbrs(pbp)
    keep_categories = ("passing", "rushing", "receiving")

    def _team_players(block):
        abbr = block.get("team", {}).get("abbreviation", "")
        categories = {}
        for cat in block.get("statistics", []) or []:
            name = cat.get("name")
            if name not in keep_categories:
                continue
            rows = []
            for a in cat.get("athletes", []) or []:
                athlete = a.get("athlete", {}) or {}
                rows.append({
                    "name": athlete.get("displayName", ""),
                    "jersey": athlete.get("jersey", ""),
                    "stats": a.get("stats", []),
                })
            categories[name] = {"labels": cat.get("labels", []), "rows": rows}
        return {"team": abbr, "categories": categories}

    home_block = next((t for t in players if t.get("team", {}).get("abbreviation") == home_abbr), players[0])
    away_block = next((t for t in players if t.get("team", {}).get("abbreviation") == away_abbr), players[1])

    return {
        "home": _team_players(home_block),
        "away": _team_players(away_block),
    }


def _fetch_games_for_date(date_str, target_ct):
    """
    Fetches and shapes one date's ESPN scoreboard into the live-games schema.

    Inputs: date_str (YYYYMMDD or None for ESPN's default/today), target_ct
        (the Central-time date those games should fall on -- used to filter
        the scoreboard's rolling multi-day window down to just that day).
    Returns: None if the ESPN fetch itself failed, otherwise a list (possibly
        empty if that date had no games).
    """
    from src.live.main import fetch_scoreboard, get_game_pbp
    from src.live.espn_adapter import parse_plays_to_states
    from src.live.decision_engine import predict_win_probability
    from datetime import datetime as _dt
    from zoneinfo import ZoneInfo

    sb = fetch_scoreboard(dates=date_str)
    if not sb:
        return None

    games = []
    for ev in sb.get("events", []) or []:
        comp = (ev.get("competitions") or [{}])[0]
        status_state = ((comp.get("status") or {}).get("type") or {}).get("state", "").lower()

        # Scoreboard spans a rolling window (past + future days), not just
        # the requested day -- only surface games actually happening on
        # target_ct (Central time, matching the rest of the live-bot's
        # scheduling), unless one is already in progress (keep showing it
        # even if it crossed midnight UTC).
        ev_date_str = ev.get("date") or ""
        try:
            ev_date_utc = _dt.fromisoformat(ev_date_str.replace("Z", "+00:00"))
            try:
                ev_date_ct = ev_date_utc.astimezone(ZoneInfo("America/Chicago")).date()
            except Exception:
                ev_date_ct = ev_date_utc.date()
        except Exception:
            ev_date_ct = None
        if status_state != "in" and ev_date_ct != target_ct:
            continue

        home_abbr = away_abbr = ""
        home_score = away_score = 0
        for c in comp.get("competitors", []) or []:
            side = c.get("homeAway")
            abbr = (c.get("team") or {}).get("abbreviation", "")
            score = int(c.get("score") or 0)
            if side == "home":
                home_abbr, home_score = abbr, score
            elif side == "away":
                away_abbr, away_score = abbr, score

        quarter = None
        time_remaining = "Pregame"
        possession = None
        down = 1
        distance = 10
        yardline_100 = None
        home_wp = away_wp = 50.0

        if status_state == "in":
            quarter = int((comp.get("status", {}).get("period")) or 0) or None
            time_remaining = ((comp.get("status") or {}).get("displayClock")) or "?:??"
            pbp = get_game_pbp(str(ev.get("id")))
            if pbp:
                drives = pbp.get("drives", {}) or {}
                plays = []
                for d in drives.get("previous", []) or []:
                    plays.extend(d.get("plays", []) or [])
                current = drives.get("current", {}) or {}
                if current.get("plays"):
                    plays.extend(current.get("plays", []) or [])
                from src.live.espn_adapter import build_team_id_map
                team_id_map = build_team_id_map(comp.get("competitors", []) or [])
                states = parse_plays_to_states(plays, home_abbr=home_abbr, away_abbr=away_abbr, team_id_map=team_id_map)
                if states:
                    last = states[-1]
                    possession = last["off"]
                    down = last["down"]
                    distance = last["ydstogo"]
                    yardline_100 = last["yardline_100"]
                    try:
                        wp_state = {
                            "score_differential": last["score_differential"],
                            "game_seconds_remaining": last["game_seconds_remaining"],
                            "down": last["down"],
                            "ydstogo": last["ydstogo"],
                            "yardline_100": last["yardline_100"],
                            "posteam_timeouts_remaining": 3,
                            "defteam_timeouts_remaining": 3,
                        }
                        posteam_wp = predict_win_probability(wp_state) * 100.0
                        if possession == home_abbr:
                            home_wp, away_wp = posteam_wp, 100.0 - posteam_wp
                        else:
                            away_wp, home_wp = posteam_wp, 100.0 - posteam_wp
                    except Exception as e:
                        print(f"WP calc failed for {ev.get('id')}: {e}")
        elif status_state == "post":
            time_remaining = "Final"
            # A completed game's outcome is deterministic -- show 100% for
            # the actual winner (50/50 on a tie) instead of leaving the
            # pre-game default 50/50, which the "in" branch above never
            # overwrites for a game that's already final by the time this
            # endpoint is hit (e.g. the Home page's "Most Recent Games"
            # card after the fact).
            if home_score > away_score:
                home_wp, away_wp = 100.0, 0.0
            elif away_score > home_score:
                home_wp, away_wp = 0.0, 100.0
            else:
                home_wp, away_wp = 50.0, 50.0

        games.append({
            "game_id": str(ev.get("id")),
            "away_team": away_abbr,
            "home_team": home_abbr,
            "away_score": away_score,
            "home_score": home_score,
            "quarter": quarter,
            "time_remaining": time_remaining,
            "possession": possession,
            "down": down,
            "distance": distance,
            "yardline": _yardline_display(yardline_100, possession),
            "away_wp": round(away_wp, 1),
            "home_wp": round(home_wp, 1),
            "leverage": _leverage_label(home_wp, quarter),
        })

    return games


@app.get("/api/live-games")
def live_games(date: Optional[str] = None):
    """
    Returns real ESPN games for the homepage's "Live Matchup Feeds" section.

    Defaults to today. Pass ?date=YYYYMMDD (e.g. 20260814) to review a past
    day's slate instead -- lets us troubleshoot the bot's output against a
    completed day's games without waiting for the next live window.

    Pregame ("scheduled") games get sane placeholder situational fields
    (1st & 10, own 25, 50/50 WP) rather than nulls, so the frontend needs no
    changes to render them cleanly alongside in-progress games.

    No mock-data fallback: when ?date is omitted and today has no games
    (offseason day, bye gap between preseason slates, etc.), walks backward
    up to 21 days for the most recent date that actually had games and
    returns that day's slate instead, with is_fallback/fallback_date set on
    every entry so the frontend can label them honestly rather than passing
    stale games off as live. An explicit ?date with no games just returns []
    -- only the default "today" call auto-falls-back.
    """
    from datetime import datetime as _dt, timedelta

    if date:
        try:
            target_ct = _dt.strptime(date, "%Y%m%d").date()
        except ValueError:
            raise HTTPException(status_code=400, detail="date must be in YYYYMMDD format.")
    else:
        try:
            from zoneinfo import ZoneInfo
            target_ct = _dt.now(ZoneInfo("America/Chicago")).date()
        except Exception:
            target_ct = _dt.utcnow().date()

    games = _fetch_games_for_date(date, target_ct)
    if games is None:
        raise HTTPException(status_code=502, detail="Could not fetch scoreboard from ESPN.")

    if games or date:
        return games

    for days_back in range(1, 22):
        search_date = target_ct - timedelta(days=days_back)
        search_str = search_date.strftime("%Y%m%d")
        fallback_games = _fetch_games_for_date(search_str, search_date)
        if fallback_games:
            for g in fallback_games:
                g["is_fallback"] = True
                g["fallback_date"] = search_str
            return fallback_games

    return []


@app.get("/api/live-bot-feed")
def live_bot_feed(limit: int = 100):
    """
    Returns the live 4th-down bot's full evaluation history (posted and
    skipped alike) from src/live/state_store.py's evaluated_plays table —
    the review/testing surface for the bot's social-post decisions and
    underlying model outputs, independent of whether DRY_RUN posting
    actually reached Bluesky/Mastodon.
    """
    from src.live.state_store import get_recent_evaluated_plays

    rows = get_recent_evaluated_plays(limit=min(max(limit, 1), 500))
    return {"count": len(rows), "plays": rows}

# -------------------------------------------------------------------------
# -------------------------------------------------------------------------
# HISTORICAL TESTING LAB — Week 1 2025 endpoints
# -------------------------------------------------------------------------
_WEEK1_MODULE = None

def _get_week1():
    """Lazy-import the week1 module so nfl_data_py download happens on first request."""
    global _WEEK1_MODULE
    if _WEEK1_MODULE is None:
        from src.nfl_sim.week1_2025 import get_game_list, get_game_plays
        _WEEK1_MODULE = (get_game_list, get_game_plays)
    return _WEEK1_MODULE


@app.get("/api/historical/week1-2025")
def historical_week1_games():
    """Returns the 16 Week 1 2025 game records (metadata only, no play data)."""
    try:
        get_game_list, _ = _get_week1()
        return {"games": get_game_list()}
    except Exception as e:
        raise HTTPException(status_code=500, detail=f"Failed to load schedule: {e}")


@app.get("/api/historical/plays/{game_id}")
def historical_game_plays(game_id: str):
    """
    Returns all scrimmage plays for a Week 1 2025 game with pre-computed home-KEP values.

    home_kep is positive when the home team has the positional advantage and negative
    when the away team leads — never flips sign based on possession (chess evaluation frame).
    """
    try:
        get_game_list, get_game_plays = _get_week1()
        evaluator = get_positional_evaluator()
        plays = get_game_plays(game_id, evaluator)
        if not plays:
            raise HTTPException(status_code=404, detail=f"No plays found for {game_id}")
        return {
            "game_id":   game_id,
            "home_team": plays[0]["home_team"],
            "away_team": plays[0]["away_team"],
            "n_plays":   len(plays),
            "plays":     plays,
        }
    except HTTPException:
        raise
    except Exception as e:
        raise HTTPException(status_code=500, detail=f"Failed to load plays: {e}")


@app.get("/api/historical/suggest-lines")
def historical_suggest_lines(
    down:               int   = Query(1, ge=1, le=4),
    distance:           int   = Query(10, ge=1, le=99),
    yardline_100:       int   = Query(75, ge=1, le=99),
    clock:              int   = Query(1800, ge=0, le=3600),
    score_differential: float = Query(0.0),
    posteam_timeouts:   int   = Query(3, ge=0, le=3),
    defteam_timeouts:   int   = Query(3, ge=0, le=3),
    off_team:           str   = Query(DEFAULT_OFF_TEAM),
    def_team:           str   = Query(DEFAULT_DEF_TEAM),
    n_sims:             int   = Query(150, ge=50, le=1000),
    depth:              int   = Query(2, ge=1, le=3),
    n_lines:            int   = Query(3, ge=1, le=5),
    metric:             str   = Query("kep", regex="^(kep|efsd)$"),
):
    """
    Returns n_lines suggested play sequences of the given depth (principal variations).
    Each line shows the best-concept call at each step and the expected trajectory
    (KEP or EFSD, selected by the metric parameter).

    metric: "kep" (default, Kickoff-Equivalent Points) or "efsd" (Expected Final Score Differential).
    """
    game_state = {
        "down": down, "ydstogo": distance, "yardline_100": yardline_100,
        "game_seconds_remaining": float(clock),
        "score_differential": float(score_differential),
        "posteam_timeouts_remaining": float(posteam_timeouts),
        "defteam_timeouts_remaining": float(defteam_timeouts),
        "receive_2h_ko": 0.0,
    }
    try:
        evaluator = get_positional_evaluator()
        result = evaluator.suggest_lines(
            game_state,
            off_team=off_team.strip().upper(),
            def_team=def_team.strip().upper(),
            n_sims=n_sims, depth=depth, n_lines=n_lines,
            metric=metric.lower(),
        )
        return result
    except Exception as e:
        raise HTTPException(status_code=500, detail=f"suggest_lines failed: {e}")


# -------------------------------------------------------------------------
# MULTIPROCESSING INITIALIZER
# -------------------------------------------------------------------------
def worker_init(proe_overrides: Dict[str, float]):
    """Runs inside spawned child processes to inject coach PROE overrides."""
    from src.nfl_sim import proe_overlay_v_0_1_0
    proe_overlay_v_0_1_0._HISTORICAL_PROE.update(proe_overrides)

def _salary_sort_key(po: "PlayerOverride") -> int:
    """Sort key for picking a roster's highest-salary (presumed starter)
    PlayerOverride. A player with no live DK salary is either off the Main
    Slate or -- more often at this point in the preseason -- has already
    been cut and our roster traits files just haven't caught up yet (see
    data/dna/preseason_overrides_2026_notes.md); either way they were never
    going to be the real starter, so they sort lowest instead of raising
    when compared against a real salary via plain max(key=lambda x: x.salary).
    Self-resolving once rosters catch up before the season starts -- not a
    fix to the roster data itself, just a guard so a stale/cut entry can't
    crash starter detection."""
    return po.salary if po.salary is not None else -1


def _build_game_distribution(game_df: pd.DataFrame, away_team: str, home_team: str,
                              ref_total: Optional[float], ref_spread: Optional[float]) -> dict:
    """Per-iteration game-outcome distribution for the Simulator's "Score
    Distribution" panel (total-points histogram, score-differential histogram,
    a sparse joint grid for the heatmap) AND for conditional lineup re-scoring
    (GameDistribution.jsx's box-select -> ShowdownOptimizeRequest /
    OptimizeRequest `iteration_filter`, which maps a selected total/margin box
    back to the `raw.iteration` ids here). `margin` = away - home (positive =
    away ahead); the UI flips it for display.

    Self-contained off `game_df` (needs away_score/home_score/total, iteration,
    optional weight columns -- the same per-iteration game-level frame
    GAMES_BY_GAME_ID / _get_dfs_week_by_game_id slices carry) so it can run
    WITHOUT the full player-projection simulation pipeline -- shared by
    run_simulation() (which already has game_df in hand) and the lightweight
    GET /api/game_distribution (just this, for a UI that only needs the read
    on the game, not projections).
    """
    away_scores = game_df["away_score"].values
    home_scores = game_df["home_score"].values
    totals = game_df["total"].values
    away_diff = away_scores - home_scores
    weights = game_df["weight"].values if "weight" in game_df.columns else np.ones(len(game_df))

    _iters = game_df["iteration"].values if "iteration" in game_df.columns else np.arange(len(game_df))
    _weighted = bool("weight" in game_df.columns and not np.allclose(weights, 1.0))
    _w = weights if _weighted else np.ones(len(totals))
    _wsum = _w.sum() or 1.0

    # Fixed ranges with catch-all end buckets (Cam, 2026-09-22): past ~4
    # scores the tail is noise -- a 52-17 and a 41-14 are functionally the
    # same game -- and auto-ranging to the single most extreme sim squashed
    # the useful middle of every chart. Geometry stays uniform {lo, step, nb}
    # so the frontend maps value -> pixel the same way; the first/last bin
    # simply absorbs everything beyond it (`under_label`/`over_label`).
    #   total : "<10" | 10-11 | 12-13 | ... | 78-79 | "80+"   (2-pt bins)
    #   margin: "<=-28" | -27 | ... | +27 | ">=+28"           (1-pt bins, so
    #           the 3/7/10 key numbers show up as spikes instead of being
    #           blurred inside 4-6-pt bins)
    _t_lo, _t_step, _t_nb = 8.0, 2.0, 37          # bin 0 = [8,10) = "<10", bin 36 = [80,82) = "80+"
    _t_idx = np.clip(np.floor((totals - _t_lo) / _t_step).astype(int), 0, _t_nb - 1)
    _t_p = np.bincount(_t_idx, weights=_w, minlength=_t_nb) / _wsum

    MARGIN_CAP = 28
    _m_lo, _m_step, _m_nb = -MARGIN_CAP - 0.5, 1.0, 2 * MARGIN_CAP + 1   # bins centred on integers
    _m_idx = np.clip(np.rint(away_diff).astype(int), -MARGIN_CAP, MARGIN_CAP) + MARGIN_CAP
    _m_p = np.bincount(_m_idx, weights=_w, minlength=_m_nb) / _wsum

    # Joint heatmap uses COARSER 5x5-pt cells (Cam, 2026-09-22): the 1-pt x
    # 2-pt 1D bins spread ~1,000 sims over ~2,100 cells (mostly 0-3 sims
    # each -- unreadable confetti). 5 is the step that lines up with the same
    # catch-alls AND keeps 0 centred: total "<10" | 10-14 | ... | 75-79 |
    # "80+"; margin "<=-28" | ... | -7..-3 | -2..+2 | +3..+7 | ... | ">=+28".
    # Mirrored in GameDistribution.jsx's normalizeDist -- keep in sync.
    _jt_lo, _jt_step, _jt_nb = 5.0, 5.0, 16      # [5,10) = "<10", [80,85) = "80+"
    _jt_idx = np.clip(np.floor((totals - _jt_lo) / _jt_step).astype(int), 0, _jt_nb - 1)
    _jm_lo, _jm_step, _jm_nb = -MARGIN_CAP - 4.5, 5.0, 13   # [-32.5,-27.5) = "<=-28", [27.5,32.5) = ">=+28"
    _jm_idx = np.clip(np.floor((np.clip(np.rint(away_diff), -MARGIN_CAP, MARGIN_CAP) - _jm_lo) / _jm_step).astype(int),
                      0, _jm_nb - 1)
    _joint = np.zeros((_jm_nb, _jt_nb))
    np.add.at(_joint, (_jm_idx, _jt_idx), _w)
    _joint /= _wsum
    _cells = [[int(mi), int(ti), round(float(_joint[mi, ti]), 5)]
              for mi, ti in zip(*np.nonzero(_joint))]

    return {
        "n": int(len(game_df)),
        # Bin-layout version: 2 = catch-all ends + 5x5 joint (2026-09-22).
        # GameDistribution.jsx's normalizeDist rebins anything older from `raw`.
        "layout": 2,
        "away_team": away_team,
        "home_team": home_team,
        # NaN = line not posted yet; NaN is invalid JSON (500'd the whole route)
        "ref_total": round(float(ref_total), 1) if ref_total is not None and not pd.isna(ref_total) else None,
        "ref_spread_home": round(float(ref_spread), 1) if ref_spread is not None and not pd.isna(ref_spread) else None,
        "mean_total": round(float(np.average(totals, weights=_w)), 1),
        "mean_margin_away": round(float(np.average(away_diff, weights=_w)), 1),
        "total": {"lo": _t_lo, "step": _t_step, "nb": _t_nb, "p": [round(float(x), 5) for x in _t_p],
                  "under_label": "<10", "over_label": "80+"},
        "margin": {"lo": _m_lo, "step": _m_step, "nb": _m_nb, "p": [round(float(x), 5) for x in _m_p],
                   "under_label": f"≤−{MARGIN_CAP}", "over_label": f"≥+{MARGIN_CAP}"},
        "joint": {"t_lo": _jt_lo, "t_step": _jt_step, "t_nb": _jt_nb,
                  "m_lo": _jm_lo, "m_step": _jm_step, "m_nb": _jm_nb, "cells": _cells,
                  "clamped": True},   # edge bins are open-ended -- see GameDistribution.jsx's selection
        "raw": {
            "iteration": [int(x) for x in _iters],
            "total": [int(round(x)) for x in totals],
            "margin": [int(round(x)) for x in away_diff],
            "weight": [round(float(x), 4) for x in _w] if _weighted else None,
        },
    }


@app.get("/api/game_distribution")
def get_game_distribution(away_team: str, home_team: str, week: Optional[int] = None, year: int = 2026):
    """Lightweight standalone game-outcome read: just _build_game_distribution
    off the cached per-iteration game data, no player-projection simulation.
    For embedding the Score Distribution panel somewhere that only has a
    game_id in hand (e.g. the showdown optimizer) without paying for a full
    /api/simulate call -- always returns the exact `raw` iteration arrays
    (unlike week_sim_results' binned-only game_distribution), so a box-select
    there gets real iteration ids for conditional lineup re-scoring immediately,
    no separate "run a fresh sim" step needed.

    Prefers the DFS-week parquet (data/interim/dfs_week_{N}_games.parquet) --
    reflects this week's real availability -- falling back to the season-long
    "everyone healthy" parquet (GAMES_BY_GAME_ID) when week is omitted or not
    yet DFS-simmed.
    """
    away_team, home_team = away_team.strip().upper(), home_team.strip().upper()
    game_id, ref_spread, ref_total = None, None, None
    if os.path.exists(SCHEDULE_CSV_PATH):
        sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
        match = sched_df[(sched_df["away_team"] == away_team) & (sched_df["home_team"] == home_team)
                          & (sched_df["season"] == year)]
        if not match.empty:
            game_id = match.iloc[0]["game_id"]
            ref_spread = float(match.iloc[0]["spread_line"])
            ref_total = float(match.iloc[0]["total_line"])
    if game_id is None:
        raise HTTPException(status_code=404, detail=f'No {year} schedule entry for {away_team} @ {home_team}.')

    game_df = None
    if week is not None:
        dfs_by_game = _get_dfs_week_by_game_id(week)
        if dfs_by_game and game_id in dfs_by_game:
            game_df = dfs_by_game[game_id][0]  # (games_df_slice, players_df_slice)
    if game_df is None:
        game_df = GAMES_BY_GAME_ID.get(game_id)
    if game_df is None or game_df.empty:
        raise HTTPException(status_code=404, detail=f'No simulated game data for {away_team} @ {home_team} yet.')

    return _build_game_distribution(game_df, away_team, home_team, ref_total, ref_spread)


@app.post("/api/simulate")
def run_simulation(req: SimulationRequest):
    """Executes parallelized game simulations applying dynamic overlays."""
    req.away_team = req.away_team.strip().upper()
    req.home_team = req.home_team.strip().upper()
    reload_cache_if_changed()

    # Full-response cache: if this exact request (same teams, lines, overrides,
    # iterations) has already been computed, return it instantly instead of
    # re-running the (expensive, see below) post-processing. Any real change to
    # inputs produces a different key and computes fresh.
    cache_key = build_simulate_cache_key(req)
    if cache_key in SIMULATE_RESPONSE_CACHE:
        print(f"Simulate response cache hit for {req.away_team}@{req.home_team}.")
        return SIMULATE_RESPONSE_CACHE[cache_key]

    # 1. Initialize simulator to load baseline DNA/traits
    sim = BatchSimulator(team_off=req.away_team, team_def=req.home_team, year=req.year)

    # Check whether any player workload override (target/carry share, catch
    # rate) or team override (pace, pressure, PROE, etc.) actually differs from
    # this team's baseline roster/DNA values. Previously only custom Vegas
    # lines and a starter-QB/RB mismatch forced a fresh live simulation —
    # adjusting a workload slider silently had no effect when the cache hit,
    # since the cached data was generated with baseline shares and this
    # endpoint never re-checked them. Fixed here: any real override now forces
    # a live recompute so the slider actually does something.
    has_workload_overrides = False
    if req.use_cached_defaults:
        # Caller (e.g. /api/week_sim_results) built overrides from get_rosters()'s
        # rounded percentages, which won't reliably float-compare equal to the
        # unrounded internal roster values below — trust the flag instead.
        pass
    else:
        for po in req.player_overrides:
            base = sim.rosters.get(po.team, {}).get(po.name)
            if base is None:
                continue
            if (
                abs(po.target_share / 100.0 - base.get("target_share", 0.0)) > 1e-4
                or abs(po.carry_share / 100.0 - base.get("carry_share", 0.0)) > 1e-4
                or abs(po.catch_rate / 100.0 - base.get("catch_rate", base.get("catch_rate", 0.0))) > 1e-4
            ):
                has_workload_overrides = True
                break
        if not has_workload_overrides:
            for team, settings in req.team_overrides.items():
                coach_name = sim.team_coaches.get(team)
                coach_dna = sim.dna["coach"].get(coach_name, {}) if coach_name else {}
                trench = sim.dna["trench"].get(str(req.year), {}).get(team, {})
                if (
                    abs(settings.proe - coach_dna.get("proe", settings.proe)) > 1e-4
                    or abs(settings.def_pressure_rate - trench.get("def_pressure_rate", settings.def_pressure_rate)) > 1e-4
                ):
                    has_workload_overrides = True
                    break

    # 2. Check if pre-simulated cache contains this game
    game_df = None
    player_df = None
    
    # Determine the game_id from schedule if possible
    game_id = None
    baseline_spread = 0.0
    baseline_total = 45.0
    if os.path.exists(SCHEDULE_CSV_PATH):
        try:
            sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
            match = sched_df[(sched_df["away_team"] == req.away_team) & 
                             (sched_df["home_team"] == req.home_team) & 
                             (sched_df["season"] == req.year)]
            if not match.empty:
                game_id = match.iloc[0]["game_id"]
                baseline_spread = float(match.iloc[0]["spread_line"])
                baseline_total = float(match.iloc[0]["total_line"])
        except Exception as e:
            print(f"Error checking schedule for game_id: {e}")

    # Check if lines are overridden (differing from schedule baselines)
    has_custom_lines = False
    if req.apply_weighting:
        if req.spread_override is not None and abs(req.spread_override - baseline_spread) > 1e-4:
            has_custom_lines = True
        if req.total_override is not None and abs(req.total_override - baseline_total) > 1e-4:
            has_custom_lines = True

    ref_spread = req.spread_override if req.spread_override is not None else baseline_spread
    ref_total = req.total_override if req.total_override is not None else baseline_total

    # Check if we should bypass cache (due to custom lines, starter mismatch,
    # or a genuine workload/team-setting override — see has_workload_overrides above)
    bypass_cache = has_custom_lines or has_workload_overrides

    # DFS-week fast path: serve straight from data/interim/dfs_week_{N}_*.parquet.
    # That sim already used this week's real availability (data/current_rosters/dfs/),
    # so it's authoritative by construction — skip the season-parquet
    # starter-mismatch check entirely (it would flag every injury/depth-chart
    # move and force a live re-sim, which is the whole cost we're avoiding).
    if req.use_dfs_week is not None and game_id and not has_custom_lines:
        dfs_by_game = _get_dfs_week_by_game_id(req.use_dfs_week)
        if dfs_by_game and game_id in dfs_by_game:
            g_slice, p_slice = dfs_by_game[game_id]
            game_df = g_slice.copy()
            player_df = p_slice.copy()
            bypass_cache = False
            print(f"Serving {game_id} from DFS-week {req.use_dfs_week} parquet (no live sim).")

    if game_df is None and not bypass_cache and game_id and ALL_PLAYERS_CACHED is not None:
        try:
            # O(1) lookup instead of scanning the full ~11M-row players cache
            cache_game_players = PLAYERS_BY_GAME_ID.get(game_id)
            if cache_game_players is not None and not cache_game_players.empty:
                for team in [req.away_team, req.home_team]:
                    team_qbs = cache_game_players[(cache_game_players["Team"] == team) & (cache_game_players["Pos"] == "QB")]
                    if not team_qbs.empty:
                        cache_starter = team_qbs.groupby("Player")["pAtt"].mean().idxmax()
                        req_team_qbs = [po for po in req.player_overrides if po.team == team and po.pos == "QB"]
                        if req_team_qbs:
                            req_starter = max(req_team_qbs, key=_salary_sort_key).name
                            def normalize_name(n):
                                return "".join(c for c in n.lower() if c.isalnum())
                            if normalize_name(cache_starter) != normalize_name(req_starter):
                                print(f"Starter QB mismatch for {team}: cache={cache_starter}, request={req_starter}. Bypassing cache.")
                                bypass_cache = True
                                break
                    team_rbs = cache_game_players[(cache_game_players["Team"] == team) & (cache_game_players["Pos"] == "RB")]
                    if not team_rbs.empty:
                        cache_starter_rb = team_rbs.groupby("Player")["rAtt"].mean().idxmax()
                        req_team_rbs = [po for po in req.player_overrides if po.team == team and po.pos == "RB"]
                        if req_team_rbs:
                            req_starter_rb = max(req_team_rbs, key=_salary_sort_key).name
                            def normalize_name(n):
                                return "".join(c for c in n.lower() if c.isalnum())
                            if normalize_name(cache_starter_rb) != normalize_name(req_starter_rb):
                                print(f"Starter RB mismatch for {team}: cache={cache_starter_rb}, request={req_starter_rb}. Bypassing cache.")
                                bypass_cache = True
                                break
        except Exception as e:
            print(f"Error validating cache starters: {e}")

    # Try loading from cache (skipped when the DFS-week fast path above already
    # populated game_df/player_df)
    if game_df is None and not bypass_cache and game_id and ALL_GAMES_CACHED is not None and ALL_PLAYERS_CACHED is not None:
        try:
            print(f"Attempting to load simulation data for {game_id} from memory cache...")
            if game_id in GAMES_BY_GAME_ID:
                # O(1) lookup instead of scanning the full games/players caches
                game_df = GAMES_BY_GAME_ID[game_id].copy()
                player_df = PLAYERS_BY_GAME_ID.get(game_id, pd.DataFrame()).copy()
                print(f"Successfully loaded simulation data for {game_id} from memory cache!")
        except Exception as e:
            print(f"Error querying memory cache: {e}. Falling back to live simulation.")
            game_df = None
            player_df = None

    if game_df is None or player_df is None:
        print(f"No cache hit for game_id: {game_id}. Running live simulations...")
        # 3. Apply team settings overrides in memory
        proe_overrides = {}
        for team, settings in req.team_overrides.items():
            coach_name = sim.team_coaches.get(team)
            if coach_name:
                proe_overrides[coach_name] = settings.proe

            # Pressure overrides
            if team in sim.dna["trench"].get(str(req.year), {}):
                sim.dna["trench"][str(req.year)][team]["def_pressure_rate"] = settings.def_pressure_rate
                sim.dna["trench"][str(req.year)][team]["sack_rate_allowed"] = settings.def_pressure_rate
                
        # 4. Apply player workload overrides in memory
        for po in req.player_overrides:
            team = po.team
            name = po.name
            
            if name in sim.rosters[team]:
                sim.rosters[team][name]["target_share"] = po.target_share / 100.0
                sim.rosters[team][name]["carry_share"] = po.carry_share / 100.0
                
            if name in sim.dna["skill"]:
                sim.dna["skill"][name]["catch_rate"] = po.catch_rate / 100.0

        # 4B. Dynamically override simulation starters based on active slate roster salaries
        for team in [req.away_team, req.home_team]:
            team_qbs = [po for po in req.player_overrides if po.team == team and po.pos == "QB"]
            if team_qbs:
                starter_qb = max(team_qbs, key=_salary_sort_key).name
                # Set starter QB's status to active and others on the roster to inactive
                for p_name, p_traits in sim.rosters[team].items():
                    if p_traits.get("pos") == "QB":
                        p_traits["status"] = "active" if p_name == starter_qb else "inactive"
                
            team_rbs = [po for po in req.player_overrides if po.team == team and po.pos == "RB"]
            if team_rbs:
                starter_rb = max(team_rbs, key=_salary_sort_key).name
                # Set starter RB's status to active and others on the roster to inactive
                for p_name, p_traits in sim.rosters[team].items():
                    if p_traits.get("pos") == "RB":
                        # We don't want to make all other RBs inactive since they might take carries, 
                        # but we can ensure they are marked appropriately. The engine selects starter 
                        # by carry share or total targets.
                        pass

        # 5. Set up multiprocessing initializer for PROE overrides
        import concurrent.futures
        max_workers = max(1, os.cpu_count() - 1)
        
        # Temporarily set the global executor with our custom initializer
        from src.nfl_sim import batch
        batch._GLOBAL_EXECUTOR = concurrent.futures.ProcessPoolExecutor(
            max_workers=max_workers,
            initializer=worker_init,
            initargs=(proe_overrides,)
        )

        try:
            # Run the batch simulation
            game_df, player_df = sim.run_batch(iterations=req.iterations)
        finally:
            # Shut down the temporary executor to release resources
            if getattr(batch, '_GLOBAL_EXECUTOR', None) is not None:
                batch._GLOBAL_EXECUTOR.shutdown()
                batch._GLOBAL_EXECUTOR = None

    # Unify live-sim and cache-sim column schemas (rename game_id -> iteration, add game_id, away_team, home_team, div_game)
    if game_df is not None and "iteration" not in game_df.columns:
        game_df = game_df.rename(columns={'game_id': 'iteration'})
        game_df['game_id'] = game_id
        game_df['away_team'] = req.away_team
        game_df['home_team'] = req.home_team
        game_df['div_game'] = 0
        
    if player_df is not None and "iteration" not in player_df.columns:
        player_df = player_df.rename(columns={'game_id': 'iteration'})
        player_df['game_id'] = game_id

    # -------------------------------------------------------------------------
    # DYNAMIC OVERLAY POST-PROCESSING (TD Share, Tempo/Pace)
    # -------------------------------------------------------------------------
    
    # Compute actual average simulated plays per team
    avg_plays = game_df["total_plays"].mean() / 2.0  # Apportioned plays per team
    if avg_plays <= 0 or np.isnan(avg_plays):
        avg_plays = 63.5
        
    # 5. Extract plays-per-game pace factors
    away_target_plays = req.team_overrides[req.away_team].plays_per_game if (req.team_overrides and req.away_team in req.team_overrides) else avg_plays
    home_target_plays = req.team_overrides[req.home_team].plays_per_game if (req.team_overrides and req.home_team in req.team_overrides) else avg_plays
    
    pace_factor_away = away_target_plays / avg_plays
    pace_factor_home = home_target_plays / avg_plays
    
    # Create player mappings for custom Rushing and Receiving TD shares
    rush_td_shares = {po.name: po.rush_td_share / 100.0 for po in req.player_overrides if po.rush_td_share is not None}
    rec_td_shares = {po.name: po.rec_td_share / 100.0 for po in req.player_overrides if po.rec_td_share is not None}

    # Vectorized pace and touchdown overlay processing
    # 1. Assign pace factors based on player team
    player_df["pace_factor"] = np.where(player_df["Team"] == req.away_team, pace_factor_away, pace_factor_home)
    
    # 2. Scale stats by pace factor
    vol_cols = ["pAtt", "pCmp", "pYds", "int", "rAtt", "rYds", "rTD", "recTD", "targets", "rec", "recYds", "fumbles", "sacks_taken"]
    for col in vol_cols:
        player_df[col] = player_df[col] * player_df["pace_factor"]
        
    player_df["is_qb"] = player_df["Pos"] == "QB"
    
    # 3. Handle Rushing TDs (QBs and skill players are eligible)
    team_game_r_tds = player_df.groupby(["iteration", "Team"])["rTD"].transform("sum")
    player_df["user_rush_td_share"] = player_df["Player"].map(rush_td_shares).fillna(0.0)
    team_user_rush_td_share_sum = player_df.groupby(["iteration", "Team"])["user_rush_td_share"].transform("sum")
    
    player_df["rush_workload"] = player_df["rAtt"]
    team_rush_workload_sum = player_df.groupby(["iteration", "Team"])["rush_workload"].transform("sum")
    
    player_df["final_rush_td_share"] = np.where(
        team_user_rush_td_share_sum > 0,
        player_df["user_rush_td_share"] / team_user_rush_td_share_sum,
        np.where(team_rush_workload_sum > 0, player_df["rush_workload"] / team_rush_workload_sum, 0.0)
    )
    # Reallocate rushing TDs
    player_df["rTD"] = team_game_r_tds * player_df["final_rush_td_share"]

    # 4. Handle Receiving TDs (Only non-QBs are eligible)
    player_df["rec_td_eligible"] = ~player_df["is_qb"]
    player_df["sim_rec_td"] = np.where(player_df["rec_td_eligible"], player_df["recTD"], 0.0)
    team_game_rec_tds_baseline = player_df.groupby(["iteration", "Team"])["sim_rec_td"].transform("sum")
    
    player_df["user_rec_td_share"] = np.where(player_df["rec_td_eligible"], player_df["Player"].map(rec_td_shares).fillna(0.0), 0.0)
    team_user_rec_td_share_sum = player_df.groupby(["iteration", "Team"])["user_rec_td_share"].transform("sum")
    
    player_df["rec_workload"] = np.where(player_df["rec_td_eligible"], player_df["targets"], 0.0)
    team_rec_workload_sum = player_df.groupby(["iteration", "Team"])["rec_workload"].transform("sum")
    
    player_df["final_rec_td_share"] = np.where(
        team_user_rec_td_share_sum > 0,
        player_df["user_rec_td_share"] / team_user_rec_td_share_sum,
        np.where(team_rec_workload_sum > 0, player_df["rec_workload"] / team_rec_workload_sum, 0.0)
    )
    # Reallocate receiving TDs
    player_df["recTD"] = team_game_rec_tds_baseline * player_df["final_rec_td_share"]
    
    player_df["touches"] = player_df["rAtt"] + player_df["rec"]
    
    # 8. Allocate passing touchdowns to QBs (sum of receiving TDs of all skill players on their team for that game)
    team_game_rec_tds = player_df.groupby(["iteration", "Team"])["recTD"].transform("sum")
    
    # Get total simulated passing attempts per team per game
    team_game_p_att = player_df.groupby(["iteration", "Team"])["pAtt"].transform("sum")
    
    # Allocate passing touchdowns to QBs proportional to their passing attempts (starter vs. backups)
    player_df["pTD"] = np.where(
        player_df["is_qb"] & (team_game_p_att > 0),
        team_game_rec_tds * (player_df["pAtt"] / team_game_p_att),
        np.where(player_df["is_qb"], 0.0, player_df["pTD"])
    )
    
    # 9. Vectorized calculation of DraftKings and FanDuel scores
    # DST's dk_score/fd_score already reflect its own sacks/INTs/fumble-
    # recoveries/defensive-TDs/points-allowed formula from game_engine.py
    # (see its "if pos == 'DST'" scoring block) -- saved off here so the
    # passing/rushing/receiving formula below (needed to reflect this
    # request's TD-share/pace overlays for skill players, applied just
    # above) doesn't overwrite it with a flat 0, since none of those
    # offensive categories apply to a Defense. Same fix as get_week_projections()'s
    # dst_mask for the identical reason.
    dst_mask = player_df["Pos"] == "DST"
    original_dst_dk_score = player_df["dk_score"].copy()
    original_dst_fd_score = player_df["fd_score"].copy()

    dk_p_yds = player_df["pYds"] * 0.04
    dk_p_td = player_df["pTD"] * 4
    dk_int = player_df["int"] * 1
    dk_p_bonus = np.where(player_df["pYds"] >= 300, 3.0, 0.0)
    dk_r_yds = player_df["rYds"] * 0.1
    dk_r_td = player_df["rTD"] * 6
    dk_r_bonus = np.where(player_df["rYds"] >= 100, 3.0, 0.0)
    dk_rec = player_df["rec"] * 1.0
    dk_rec_yds = player_df["recYds"] * 0.1
    dk_rec_td = player_df["recTD"] * 6
    dk_rec_bonus = np.where(player_df["recYds"] >= 100, 3.0, 0.0)
    dk_fumbles = player_df["fumbles"] * 1.0
    
    computed_dk_score = (dk_p_yds + dk_p_td - dk_int + dk_p_bonus +
                             dk_r_yds + dk_r_td + dk_r_bonus +
                             dk_rec + dk_rec_yds + dk_rec_td + dk_rec_bonus -
                             dk_fumbles).round(2)
    player_df["dk_score"] = np.where(dst_mask, original_dst_dk_score, computed_dk_score)
    
    fd_p_yds = player_df["pYds"] * 0.04
    fd_p_td = player_df["pTD"] * 4
    fd_int = player_df["int"] * 2
    fd_r_yds = player_df["rYds"] * 0.1
    fd_r_td = player_df["rTD"] * 6
    fd_rec = player_df["rec"] * 0.5
    fd_rec_yds = player_df["recYds"] * 0.1
    fd_rec_td = player_df["recTD"] * 6
    fd_fumbles = player_df["fumbles"] * 2.0
    
    computed_fd_score = (fd_p_yds + fd_p_td - fd_int +
                             fd_r_yds + fd_r_td +
                             fd_rec + fd_rec_yds + fd_rec_td -
                             fd_fumbles).round(2)
    player_df["fd_score"] = np.where(dst_mask, original_dst_fd_score, computed_fd_score)
    
    # Look up the baseline lines to check if user has adjusted them
    baseline_spread = 0.0
    baseline_total = 45.0
    if game_id is not None:
        try:
            sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
            match = sched_df[sched_df["game_id"] == game_id]
            if not match.empty:
                baseline_spread = float(match.iloc[0]["spread_line"])
                baseline_total = float(match.iloc[0]["total_line"])
        except Exception as e:
            print(f"Error reading baseline lines: {e}")

    ref_spread = req.spread_override if req.spread_override is not None else baseline_spread
    ref_total = req.total_override if req.total_override is not None else baseline_total

    # Apply importance weights only if user has adjusted the lines from baseline
    has_custom_lines = False
    if req.apply_weighting:
        if req.spread_override is not None and abs(req.spread_override - baseline_spread) > 1e-4:
            has_custom_lines = True
        if req.total_override is not None and abs(req.total_override - baseline_total) > 1e-4:
            has_custom_lines = True

    if has_custom_lines:
        print(f"Calculating Importance Weights matching line: Spread {ref_spread}, Total {ref_total}")
        # ref_spread from schedule is home spread (home - away).
        # game_df["spread"] is away_score - home_score. So target for away is -ref_spread.
        margin_diff = game_df["spread"] - (-ref_spread)
        total_diff = game_df["total"] - ref_total
        
        sigma_spread = 6.0
        sigma_total = 10.0
        
        game_df["weight"] = np.exp(- (margin_diff**2) / (2 * sigma_spread**2) - (total_diff**2) / (2 * sigma_total**2))
        sum_weights = game_df["weight"].sum()
        if sum_weights > 0:
            game_df["weight"] = game_df["weight"] * (len(game_df) / sum_weights)
        else:
            game_df["weight"] = 1.0
    else:
        game_df["weight"] = 1.0

    weight_map = dict(zip(game_df["iteration"], game_df["weight"]))
    player_df["weight"] = player_df["iteration"].map(weight_map).fillna(1.0)
    updated_player_df = player_df

    # 6. Aggregate player results
    agg_player_df = StatAggregator.aggregate_player_stats(updated_player_df)

    # Build a lookup for salaries to include in the final response -- real DK
    # salary only (None when the player isn't live on the Main Slate), same
    # resolution as get_week_salaries()/get_rosters(), which this endpoint's
    # response is merged with client-side.
    #
    # Bug fixed 2026-09-16: this used to call get_dk_salaries() with no
    # draft_group_id, i.e. always DK's current live default slate -- correct
    # for a direct ad-hoc /api/simulate call (no week context at all), but
    # wrong for the /api/week_sim_results prepopulation path (req.use_dfs_week
    # set), which was resolving EVERY week's salaries against whatever slate
    # happens to be live right now. That's how Week 2's real prices (Chase
    # Brown, D.J. Moore, etc.) ended up in the Week 1 Optimizer's player pool
    # (allSimResults, which wins the salary merge over the correctly-resolved
    # /api/week_projections) even after _resolve_dk_pool was fixed elsewhere --
    # this call site never went through it. Now routes through the same
    # _resolve_dk_pool (prelock snapshot first, live fetch only as a fallback)
    # whenever a week is known.
    if req.use_dfs_week is not None:
        dk = _resolve_dk_pool(pd.DataFrame({"week": [req.use_dfs_week]}), req.year, None)
    else:
        dk = get_dk_salaries()
    salaries = {}
    for team in [req.away_team, req.home_team]:
        # Also price everyone the sim actually projected: on the DFS-week path
        # player_df comes from data/current_rosters/dfs/, which can hold a
        # player the season-long sim.rosters doesn't (a mid-week signing --
        # 2026-09-29 Zach Ertz/PHI went unpriced despite DK listing him).
        names = set(sim.rosters[team])
        if player_df is not None and "Team" in player_df.columns:
            names |= set(player_df.loc[player_df["Team"] == team, "Player"]) - {"Defense"}
        for name in names:
            dk_salary, _ = resolve_dk_salary(name, team, dk)
            salaries[name] = dk_salary

    # DST isn't in sim.rosters (it's synthesized by game_engine.py, not part
    # of the traits-file roster) and resolve_dk_salary() only matches against
    # dk["players"] (real skill-player names), so it can never resolve a
    # defense's price -- and both teams' defense rows share the literal
    # Player name "Defense" besides, so a plain salaries[name] lookup
    # couldn't tell them apart even if it could. Resolved separately here,
    # keyed by team, from the same dk["defense"] source get_week_salaries()
    # uses for /api/week_projections.
    defense_salary_by_team = {
        team: dk["defense"].get(team) for team in [req.away_team, req.home_team]
    }

    player_ownership = {po.name: po.ownership_proj for po in req.player_overrides if po.ownership_proj is not None}

    # Ground-truth position (from the traits file, via get_rosters() ->
    # PlayerOverride.pos) for the pos_clean fallback below -- the sim
    # engine's own "Slot" label (e.g. Harold Fannin, Tyler Warren, Greg
    # Dulcich all getting "WR1") is assigned by target-share/workload rank
    # among pass-catchers, not real position, so a true rookie/new TE who
    # leads a team's receiving snaps can get slotted as a "WR" even though
    # traits.json has always had them correctly as "TE". DST has no
    # PlayerOverride entry (see _compute_one_game), so it's absent here and
    # falls through to the Slot-derived guess, which is fine for DST.
    true_pos_by_name = {po.name: po.pos for po in req.player_overrides}
    
    # 5.5 Compute 101-value percentiles (0 to 100) for all player metrics
    pct_keys = [
        "dk_score", "fd_score", "rAtt", "rYds", "rTD", 
        "targets", "rec", "recYds", "recTD", 
        "pAtt", "pCmp", "pYds", "pTD", "int", "fumbles"
    ]
    pcts = np.linspace(0, 100, 101)
    player_percentiles = {}
    # Keyed by (Player, Team), NOT Player alone: both teams' DST units carry the
    # literal name "Defense", so a name-only groupby pooled the two defenses and
    # gave BOTH the same blended curve (found 2026-12-06: ARI's curve mean 7.43 vs
    # its own dk_points 4.45; every game's two DSTs had identical percentiles).
    for (player_name, player_team), group in updated_player_df.groupby(["Player", "Team"]):
        if has_custom_lines:
            w = group["weight"].values
            player_percentiles[(player_name, player_team)] = {
                col: [round(x, 2) for x in weighted_quantile(group[col].values, pcts / 100.0, sample_weight=w).tolist()]
                for col in pct_keys if col in group.columns
            }
        else:
            player_percentiles[(player_name, player_team)] = {
                col: np.percentile(group[col].values, pcts).round(2).tolist()
                for col in pct_keys if col in group.columns
            }

    # Calculate DFS Optimal, Boom, and Value rates trial-by-trial for simulated
    # game (Showdown) -- scoped to real-DK-priced players only, same reasoning
    # as the Classic-slate block in get_week_projections(). Boom/Value stay on
    # the Classic `salaries` resolved above (they're Classic-DK-value
    # concepts); the optimal-lineup solve just below needs its own
    # Showdown-specific pricing -- see the comment there.
    priced_names = [p for p in salaries if salaries[p] is not None]
    boom_counts = {p: 0 for p in priced_names}
    value_counts = {p: 0 for p in priced_names}

    unique_iterations = updated_player_df["iteration"].unique()
    num_iterations = len(unique_iterations) if len(unique_iterations) > 0 else 1

    # The embedded showdown-optimal-lineup solve below needs THIS game's real
    # Showdown salaries specifically, not the Classic Main Slate prices
    # `salaries` above resolves -- a Thursday/Monday game's own real slate is
    # a separate Showdown-only DK draft group, so every one of its players
    # prices None on the Classic feed, silently zeroing optimal_cpt_pct/
    # optimal_flex_pct for the whole game no matter how high
    # optimizer_sample_cap is set (confirmed live 2026-09-17 on DET@BUF, a
    # Thursday game -- still 0% for everyone after raising the cap to 1,000,
    # because the real bug was upstream of the solve, not the sample size).
    # Falls back to the Classic `salaries` dict when no live Showdown slate
    # is found for this matchup yet, rather than leaving the solve entirely
    # unpriced.
    showdown_dk = get_dk_showdown_salaries(away_team=req.away_team, home_team=req.home_team)
    if showdown_dk.get('found') and showdown_dk.get('players'):
        showdown_salaries = {p['name']: p['salary'] for p in showdown_dk['players'] if p.get('pos') != 'K'}
    else:
        showdown_salaries = salaries

    player_names = [p for p in showdown_salaries if showdown_salaries[p] is not None]
    # Team per name, for the solve's one-player-from-each-team rule.
    team_by_name = {name: team for team in [req.away_team, req.home_team] for name in sim.rosters[team]}
    if showdown_dk.get('found'):
        team_by_name.update({p['name']: p['team'] for p in showdown_dk.get('players', [])})
    player_teams = [team_by_name.get(p) for p in player_names]
    optimal_counts = {p: 0 for p in player_names}
    optimal_cpt_counts = {p: 0 for p in player_names}
    optimal_flex_counts = {p: 0 for p in player_names}
    player_salaries = np.array([showdown_salaries[p] for p in player_names])

    # High-performance arrays extract to map score iterations
    up_players = updated_player_df["Player"].values
    up_iterations = updated_player_df["iteration"].values
    up_dk_scores = updated_player_df["dk_score"].values
    
    iter_scores = {it: {} for it in unique_iterations}
    for i in range(len(up_players)):
        p = up_players[i]
        it = up_iterations[i]
        score = up_dk_scores[i]
        iter_scores[it][p] = score
        
        # Calculate Boom % (score >= 30) and Value % (score >= 3x salary) --
        # value % is skipped, not zeroed, without a real salary to measure against.
        sal = salaries.get(p)
        if score >= 30.0:
            boom_counts[p] = boom_counts.get(p, 0) + 1
        if sal is not None and score >= 3.0 * (sal / 1000.0):
            value_counts[p] = value_counts.get(p, 0) + 1
            
    from src.nfl_sim.optimizer import solve_showdown_iteration
    # Sub-sample iterations if they exceed the cap to reduce CPU stress and
    # latency (same pattern as get_week_projections' optimal-lineup sampling,
    # now solve_optimal_lineup_milp there) -- this per-iteration branch-and-
    # bound solve, not the Monte Carlo sim itself, is what made the first
    # /api/simulate hit for a game take up to minutes). req.optimizer_sample_cap
    # defaults to 1,000 for direct user requests (see SimulationRequest's own
    # docstring); /api/week_sim_results sets it to the full 1,000 for its
    # once-per-week bulk prepopulation (no sub-sampling there at all).
    sample_cap = max(1, req.optimizer_sample_cap or 1000)
    solve_iterations = unique_iterations
    if len(unique_iterations) > sample_cap:
        step = len(unique_iterations) // sample_cap
        solve_iterations = unique_iterations[::step][:sample_cap]
    num_solve_iterations = len(solve_iterations) if len(solve_iterations) > 0 else 1

    for it in solve_iterations:
        scores_arr = np.array([iter_scores[it].get(p, 0.0) for p in player_names])
        opt_lineup = solve_showdown_iteration(player_names, player_salaries, scores_arr, teams=player_teams)
        if opt_lineup:
            cpt = opt_lineup[0]
            optimal_cpt_counts[cpt] = optimal_cpt_counts.get(cpt, 0) + 1
            for flex_player in opt_lineup[1:]:
                optimal_flex_counts[flex_player] = optimal_flex_counts.get(flex_player, 0) + 1
            for player_in_lineup in opt_lineup:
                optimal_counts[player_in_lineup] = optimal_counts.get(player_in_lineup, 0) + 1

    final_projections = []
    for idx, row in agg_player_df.iterrows():
        name = row["Player"]
        slot_pos = row["Slot"]
        team = row["Team"]
        
        # Prefer the traits-file ground-truth position when we have one --
        # see true_pos_by_name's comment above for why the Slot-derived
        # guess below can mislabel a real TE as "WR". Only DST has no
        # override entry, so it always falls through to the Slot guess.
        true_pos = true_pos_by_name.get(name)
        if true_pos in ("QB", "RB", "WR", "TE"):
            pos_clean = true_pos
        else:
            # Clean slot position (e.g. WR1 -> WR, TE2 -> TE, RB1 -> RB) to match frontend filters
            pos_clean = slot_pos
            for base_pos in ["QB", "RB", "WR", "TE", "DST"]:
                if slot_pos.startswith(base_pos):
                    pos_clean = base_pos
                    break
                
        salary = defense_salary_by_team.get(team) if pos_clean == "DST" else salaries.get(name)

        dk_pts = row["dk_score_avg"]
        fd_pts = row["fd_score_avg"]

        # None here (no per-request override) -- get_week_sim_results()
        # fills in the real slate-wide deterministic ownership afterward,
        # across every game's players at once (the softmax needs the whole
        # pool, not just this one game's two teams, to be comparable).
        own_val = player_ownership.get(name)

        p_pcts = player_percentiles.get((name, team), {})

        final_projections.append({
            "name": name,
            "pos": pos_clean,
            "team": team,
            "salary": salary,
            "dk_points": dk_pts,
            "fd_points": fd_pts,
            "dk_value": round(dk_pts / (salary / 1000.0), 2) if salary else 0.0,
            "fd_value": round(fd_pts / (salary / 1000.0), 2) if salary else 0.0,
            "ownership_proj": own_val,
            "ownership_leverage": round(dk_pts / own_val, 2) if own_val else 0.0,
            "optimal_pct": round((optimal_counts.get(name, 0) / num_solve_iterations) * 100.0, 2),
            "optimal_cpt_pct": round((optimal_cpt_counts.get(name, 0) / num_solve_iterations) * 100.0, 2),
            "optimal_flex_pct": round((optimal_flex_counts.get(name, 0) / num_solve_iterations) * 100.0, 2),
            "boom_pct": round((boom_counts.get(name, 0) / num_iterations) * 100.0, 2),
            "value_pct": round((value_counts.get(name, 0) / num_iterations) * 100.0, 2),
            "floor_dk_points": round(dk_pts * 0.45, 1),
            "ceiling_dk_points": round(dk_pts * 1.65, 1),
            "floor_fd_points": round(fd_pts * 0.45, 1),
            "ceiling_fd_points": round(fd_pts * 1.65, 1),
            "rAtt": row["rAtt_avg"],
            "rYds": row["rYds_avg"],
            "rTD": row["rTD_avg"],
            "targets": row["targets_avg"],
            "rec": row["rec_avg"],
            "recYds": row["recYds_avg"],
            "recTD": row["recTD_avg"],
            "pAtt": row["pAtt_avg"],
            "pCmp": row["pCmp_avg"],
            "pYds": row["pYds_avg"],
            "pTD": row["pTD_avg"],
            "int": row["int_avg"],
            "fumbles": row["fumbles_avg"],
            "sacks_taken": row.get("sacks_taken_avg", 0.0),
            # Percentiles arrays (101 values)
            "dk_pcts_all": p_pcts.get("dk_score", [dk_pts]*101),
            "fd_pcts_all": p_pcts.get("fd_score", [fd_pts]*101),
            "rAtt_pcts_all": p_pcts.get("rAtt", [row["rAtt_avg"]]*101),
            "rYds_pcts_all": p_pcts.get("rYds", [row["rYds_avg"]]*101),
            "rTD_pcts_all": p_pcts.get("rTD", [row["rTD_avg"]]*101),
            "targets_pcts_all": p_pcts.get("targets", [row["targets_avg"]]*101),
            "rec_pcts_all": p_pcts.get("rec", [row["rec_avg"]]*101),
            "recYds_pcts_all": p_pcts.get("recYds", [row["recYds_avg"]]*101),
            "recTD_pcts_all": p_pcts.get("recTD", [row["recTD_avg"]]*101),
            "pAtt_pcts_all": p_pcts.get("pAtt", [row["pAtt_avg"]]*101),
            "pCmp_pcts_all": p_pcts.get("pCmp", [row["pCmp_avg"]]*101),
            "pYds_pcts_all": p_pcts.get("pYds", [row["pYds_avg"]]*101),
            "pTD_pcts_all": p_pcts.get("pTD", [row["pTD_avg"]]*101),
            "int_pcts_all": p_pcts.get("int", [row["int_avg"]]*101),
            "fumbles_pcts_all": p_pcts.get("fumbles", [row["fumbles_avg"]]*101)
        })

        
    # 7. Compile game outcomes & probability metrics
    # off_score/def_score renamed to away_score/home_score (2026-07-21) --
    # see AGENTS.md's off_score/def_score fragile-area note.
    away_scores = game_df["away_score"].values
    home_scores = game_df["home_score"].values
    totals = game_df["total"].values
    away_diff = away_scores - home_scores
    weights = game_df["weight"].values if "weight" in game_df.columns else np.ones(len(game_df))
    sum_w = weights.sum()
    
    avg_away = np.average(away_scores, weights=weights) if sum_w > 0 else away_scores.mean()
    avg_home = np.average(home_scores, weights=weights) if sum_w > 0 else home_scores.mean()
    
    # Vegas comparison values (use overrides if provided)
    ref_spread = req.spread_override if req.spread_override is not None else baseline_spread
    ref_total = req.total_override if req.total_override is not None else baseline_total
    
    # ref_spread from schedule is home spread. Away spread is -ref_spread.
    # Away covers if away_diff > -ref_spread.
    away_covers = np.average(away_diff > -ref_spread, weights=weights) if sum_w > 0 else (away_diff > -ref_spread).mean()
    over_hits = np.average(totals > ref_total, weights=weights) if sum_w > 0 else (totals > ref_total).mean()
    
    win_away = np.average(away_diff > 0, weights=weights) if sum_w > 0 else (away_diff > 0).mean()
    win_home = 1.0 - win_away
    
    # 8. Compile score density bins for UI chart
    # Create 15 total-score ranges to show score likelihood distribution
    bin_min = min(totals)
    bin_max = max(totals)
    bins = np.linspace(bin_min, bin_max, 16)
    counts, _ = np.histogram(totals, bins=bins, weights=weights)
    
    density_chart = []
    for i in range(15):
        density_chart.append({
            "range": f"{int(bins[i])}-{int(bins[i+1])}",
            "probability": round((counts[i] / sum_w) * 100, 1) if sum_w > 0 else 0.0
        })

    # 8b. Game-outcome distribution for the Simulator panel + conditional
    #     lineup re-scoring (see _build_game_distribution).
    game_distribution = _build_game_distribution(game_df, req.away_team, req.home_team, ref_total, ref_spread)

    # Aggregate team summary stats from player projections
    away_players = [p for p in final_projections if p["team"] == req.away_team]
    home_players = [p for p in final_projections if p["team"] == req.home_team]

    away_pass_yds = sum(p["pYds"] for p in away_players if p["pos"] == "QB")
    home_pass_yds = sum(p["pYds"] for p in home_players if p["pos"] == "QB")
    away_rush_yds = sum(p["rYds"] for p in away_players)
    home_rush_yds = sum(p["rYds"] for p in home_players)

    away_pass_att = sum(p["pAtt"] for p in away_players if p["pos"] == "QB")
    home_pass_att = sum(p["pAtt"] for p in home_players if p["pos"] == "QB")
    away_sacks = sum(p["sacks_taken"] for p in away_players if p["pos"] == "QB")
    home_sacks = sum(p["sacks_taken"] for p in home_players if p["pos"] == "QB")
    away_rush_att = sum(p["rAtt"] for p in away_players)
    home_rush_att = sum(p["rAtt"] for p in home_players)

    away_plays = away_pass_att + away_sacks + away_rush_att
    home_plays = home_pass_att + home_sacks + home_rush_att

    # Offensive TDs = Rushing + Receiving TDs
    away_projected_tds = sum(p["rTD"] + p["recTD"] for p in away_players)
    home_projected_tds = sum(p["rTD"] + p["recTD"] for p in home_players)

    # Turnovers = Interceptions + Fumbles
    away_turnovers = sum(p["int"] for p in away_players if p["pos"] == "QB") + sum(p["fumbles"] for p in away_players)
    home_turnovers = sum(p["int"] for p in home_players if p["pos"] == "QB") + sum(p["fumbles"] for p in home_players)
        
    response = {
        "summary": {
            "away_avg_score": round(avg_away, 1),
            "home_avg_score": round(avg_home, 1),
            "win_probability_away": round(win_away * 100, 1),
            "win_probability_home": round(win_home * 100, 1),
            "away_cover_rate": round(away_covers * 100, 1),
            "home_cover_rate": round((1.0 - away_covers) * 100, 1),
            "over_probability": round(over_hits * 100, 1),
            "under_probability": round((1.0 - over_hits) * 100, 1),
            "away_plays": round(away_plays, 1),
            "home_plays": round(home_plays, 1),
            "away_pass_yds": round(away_pass_yds, 1),
            "home_pass_yds": round(home_pass_yds, 1),
            "away_rush_yds": round(away_rush_yds, 1),
            "home_rush_yds": round(home_rush_yds, 1),
            "away_projected_tds": round(away_projected_tds, 1),
            "home_projected_tds": round(home_projected_tds, 1),
            "away_turnovers": round(away_turnovers, 1),
            "home_turnovers": round(home_turnovers, 1)
        },
        "projections": sorted(final_projections, key=lambda x: x["dk_points"], reverse=True),
        "score_density": density_chart,
        "game_distribution": game_distribution,
    }
    SIMULATE_RESPONSE_CACHE[cache_key] = response
    return response

# -------------------------------------------------------------------------
# DFS OPTIMIZER ENDPOINT
# -------------------------------------------------------------------------

def _nearest_positive_definite(A: np.ndarray) -> np.ndarray:
    """Find the nearest positive definite matrix to A using Higham's algorithm."""
    B = (A + A.T) / 2
    _, s, Vt = np.linalg.svd(B)
    H = Vt.T @ np.diag(s) @ Vt
    A2 = (B + H) / 2
    A3 = (A2 + A2.T) / 2
    try:
        np.linalg.cholesky(A3)
        return A3
    except np.linalg.LinAlgError:
        pass
    # Not PD: clip eigenvalues up to a floor RELATIVE to the matrix scale, then
    # re-check. This replaces an unbounded `while True` loop that added
    # (-min_eig*k**2 + machine_eps) to the diagonal -- when min_eig was exactly 0
    # (an exactly singular covariance, e.g. perfectly-correlated duplicate rows)
    # that added ~2e-16 per pass against entries ~100, never reached Cholesky,
    # and spun forever ON THE EVENT LOOP (optimize_lineups is `async def`),
    # freezing every endpoint on the server (2026-10-04 diagnosis).
    scale = max(float(np.abs(np.diag(A3)).max()), 1.0)
    w, V = np.linalg.eigh(A3)
    A4 = A3
    for floor in (1e-10, 1e-8, 1e-6, 1e-4):
        A4 = (V * np.maximum(w, floor * scale)) @ V.T
        A4 = (A4 + A4.T) / 2
        try:
            np.linalg.cholesky(A4)
            return A4
        except np.linalg.LinAlgError:
            continue
    # Last resort: a positive diagonal on top of a PSD matrix is always PD.
    return A4 + 1e-3 * scale * np.eye(A.shape[0])


def _build_correlation_matrix(players: list) -> np.ndarray:
    """Build structural correlation matrix based on team/position relationships."""
    n = len(players)
    rho = np.eye(n)

    for i in range(n):
        for j in range(i + 1, n):
            pi, pj = players[i], players[j]
            r = 0.0
            same_team = (pi['team'] == pj['team'])

            if same_team:
                pi_pos, pj_pos = pi['pos'], pj['pos']
                if 'QB' in [pi_pos, pj_pos]:
                    other_pos = pj_pos if pi_pos == 'QB' else pi_pos
                    if other_pos == 'WR':
                        r = 0.60
                    elif other_pos == 'TE':
                        r = 0.45
                    elif other_pos == 'RB':
                        r = 0.15
                    elif other_pos == 'DST':
                        r = 0.05
                elif {pi_pos, pj_pos} == {'WR', 'WR'} or {pi_pos, pj_pos} == {'WR', 'TE'}:
                    r = 0.28
                elif {pi_pos, pj_pos} == {'RB', 'WR'} or {pi_pos, pj_pos} == {'RB', 'TE'}:
                    r = 0.10
            else:
                # Opposing team: check if one is DST vs the other's offense
                if pi['pos'] == 'DST' and pj['pos'] != 'DST':
                    r = -0.38
                elif pj['pos'] == 'DST' and pi['pos'] != 'DST':
                    r = -0.38
                elif pi['pos'] == 'QB' and pj['pos'] == 'QB':
                    r = 0.12  # Same-game QBs mildly positive (high-scoring game lifts both)
                else:
                    r = 0.02  # Mild positive for same-game players

            rho[i, j] = r
            rho[j, i] = r

    return rho


def _apply_ownership_cap(players: list, own_key: str, proj_key: str) -> None:
    """In-place soft-cap of `own_key` on every priced player (see _ownership_soft_cap)."""
    priced = [p for p in players
              if p.get('salary') and p.get(own_key) is not None and p.get(proj_key) is not None]
    if len(priced) < 10:
        return
    vals = [p[proj_key] / (max(p['salary'], 1) / 1000.0) for p in priced]
    v_med, v_p90 = float(np.median(vals)), float(np.percentile(vals, 90))
    for p, val in zip(priced, vals):
        p[own_key] = _ownership_soft_cap(p[own_key], val, v_med, v_p90)


def _game_groups(players: list) -> List[list]:
    """Inputs: solver pool. Output: pool indices grouped by the optional 'game'
    key. DK requires a Classic lineup to use 2+ games, i.e. at most 8 of the 9
    from any one group. Pools without the key get no constraint (the main slate,
    where a one-game lineup never comes close to being optimal)."""
    groups: Dict[Any, list] = {}
    for i, p in enumerate(players):
        if p.get('game'):
            groups.setdefault(p['game'], []).append(i)
    return list(groups.values())


def _solve_lineup_ilp(
    players: list,
    draw_scores: np.ndarray,
    salary_cap: int,
    prior_lineups: list,
    min_unique: int,
    include_dst_unique: bool,
    max_exposure: Union[float, Dict[str, float]],
    n_total: int,
    locked_indices: set,
    excluded_indices: set,
    flex_position: Optional[str] = None,
    stack_min: int = 0,
) -> Optional[list]:
    """Solve a single ILP lineup given a draw of scores.

    stack_min (0 = off, 1 = skinny, 2 = double, 3 = onslaught) forces the
    lineup's QB to be paired with at least that many same-team offensive
    skill players (RB/WR/TE; DST and the QB himself don't count). Linear form,
    one constraint per team: sum(teammates) >= stack_min * x[that team's QB].
    Since exactly one QB is picked, only the chosen QB's team binds.

    flex_position ('RB'|'WR'|'TE'|None) pins WHICH position fills the FLEX
    slot, by forcing that position's count one above its mandatory minimum
    (RB==3, WR==4, or TE==2) -- with QB/DST fixed at 1 and total at 9, RB+WR+TE
    is always exactly 7, so pinning one position's count to minimum+1 forces
    the other two to their bare minimums, which is exactly "this position
    occupies FLEX, the rest are the required starters". None leaves the
    solver free to pick FLEX purely on score, today's default behavior.

    max_exposure is either a single fraction applied to every position (the
    original behavior -- still what cash consensus / showdown pass) or a
    {pos: fraction} dict (the classic optimizer's per-position Settings
    sliders) so e.g. a chalky QB can be capped tighter than a deep WR pool
    without also choking off legitimate RB/WR rotation. A position missing
    from the dict is left uncapped (1.0) rather than silently inheriting some
    other position's number."""
    n = len(players)

    prob = pulp.LpProblem('DFS_Lineup', pulp.LpMaximize)
    x = [pulp.LpVariable(f'x_{i}', cat='Binary') for i in range(n)]

    # Objective: maximize drawn scores
    prob += pulp.lpSum(draw_scores[i] * x[i] for i in range(n))

    # Salary cap
    prob += pulp.lpSum(players[i]['salary'] * x[i] for i in range(n)) <= salary_cap

    # Position constraints
    qb_idx = [i for i, p in enumerate(players) if p['pos'] == 'QB']
    rb_idx = [i for i, p in enumerate(players) if p['pos'] == 'RB']
    wr_idx = [i for i, p in enumerate(players) if p['pos'] == 'WR']
    te_idx = [i for i, p in enumerate(players) if p['pos'] == 'TE']
    dst_idx = [i for i, p in enumerate(players) if p['pos'] == 'DST']
    flex_idx = rb_idx + wr_idx + te_idx  # FLEX eligible

    if not qb_idx or len(rb_idx) < 2 or len(wr_idx) < 3 or not te_idx or not dst_idx:
        return None

    prob += pulp.lpSum(x[i] for i in qb_idx) == 1
    prob += pulp.lpSum(x[i] for i in rb_idx) >= 2
    prob += pulp.lpSum(x[i] for i in wr_idx) >= 3
    prob += pulp.lpSum(x[i] for i in te_idx) >= 1
    prob += pulp.lpSum(x[i] for i in dst_idx) == 1
    prob += pulp.lpSum(x[i] for i in flex_idx) >= 6  # 2 RB + 3 WR + 1 TE minimum in flex pool = at least 6
    prob += pulp.lpSum(x[i] for i in range(n)) == 9  # exactly 9 players

    # Pin FLEX to a specific position (see flex_position docstring above)
    if flex_position == 'RB':
        prob += pulp.lpSum(x[i] for i in rb_idx) == 3
    elif flex_position == 'WR':
        prob += pulp.lpSum(x[i] for i in wr_idx) == 4
    elif flex_position == 'TE':
        prob += pulp.lpSum(x[i] for i in te_idx) == 2

    # DK: players from at least 2 games (see _game_groups)
    for idxs in _game_groups(players):
        prob += pulp.lpSum(x[i] for i in idxs) <= 8

    # QB stack: chosen QB needs >= stack_min same-team RB/WR/TE
    if stack_min > 0:
        for team in {players[q]['team'] for q in qb_idx}:
            team_qbs = [q for q in qb_idx if players[q]['team'] == team]
            mates = [i for i in flex_idx if players[i]['team'] == team]
            prob += pulp.lpSum(x[i] for i in mates) >= stack_min * pulp.lpSum(x[q] for q in team_qbs)

    # Lock constraints
    for i in locked_indices:
        if i < n:
            prob += x[i] == 1

    # Exclude constraints
    for i in excluded_indices:
        if i < n:
            prob += x[i] == 0

    # Max exposure constraint (skip locked players)
    if n_total > 1:
        for i in range(n):
            if i in locked_indices:
                continue
            appearances = sum(1 for lu in prior_lineups if i in lu['indices'])
            pos_exposure = max_exposure.get(players[i]['pos'], 1.0) if isinstance(max_exposure, dict) else max_exposure
            max_apps = max(1, int(np.ceil(pos_exposure * n_total)))
            if appearances >= max_apps:
                prob += x[i] == 0

    # Min unique constraint against prior lineups
    for lu in prior_lineups:
        unique_indices = lu['indices']
        if not include_dst_unique:
            unique_indices = [i for i in unique_indices if players[i]['pos'] != 'DST']
        max_shared = 9 - min_unique
        prob += pulp.lpSum(x[i] for i in unique_indices) <= max_shared

    # Solve (silent mode)
    prob.solve(pulp.PULP_CBC_CMD(msg=0, timeLimit=5))

    if prob.status != 1:  # Not optimal
        return None

    selected = [i for i in range(n) if pulp.value(x[i]) and pulp.value(x[i]) > 0.5]
    if len(selected) != 9:
        return None

    return selected


def _solve_lineup_milp(
    players: list,
    draw_scores: np.ndarray,
    salary_cap: int,
    prior_lineups: list,
    min_unique: int,
    include_dst_unique: bool,
    max_exposure: Union[float, Dict[str, float]],
    n_total: int,
    locked_indices: set,
    excluded_indices: set,
    flex_position: Optional[str] = None,
    stack_min: int = 0,
) -> Optional[list]:
    """Drop-in for _solve_lineup_ilp (same arguments, same model) on SciPy's
    in-process HiGHS solver instead of PuLP + a CBC subprocess: ~17ms vs
    ~140ms per lineup on a 265-player pool, which is what makes a
    1,000-lineup step-1 pool affordable. Constraints are identical (salary
    cap, 1 QB / 2+ RB / 3+ WR / 1+ TE / 1 DST / 6+ flex-eligible / exactly 9,
    flex pin, QB stack, locks, per-player exposure caps vs prior lineups,
    min-unique vs prior lineups); exposure caps and exclusions are applied as
    variable bounds. Returns the 9 selected pool indices, or None."""
    from scipy.optimize import milp, LinearConstraint, Bounds
    from scipy.sparse import csr_matrix, vstack as sp_vstack

    n = len(players)
    pos = np.array([p['pos'] for p in players])
    sal = np.array([p['salary'] for p in players], dtype=float)
    is_qb, is_rb, is_wr, is_te, is_dst = (pos == 'QB'), (pos == 'RB'), (pos == 'WR'), (pos == 'TE'), (pos == 'DST')
    is_flex = is_rb | is_wr | is_te
    if not is_qb.any() or is_rb.sum() < 2 or is_wr.sum() < 3 or not is_te.any() or not is_dst.any():
        return None

    rows, lo, hi = [sal], [0.0], [float(salary_cap)]

    def add(mask, l, h):
        rows.append(mask.astype(float)); lo.append(l); hi.append(h)

    add(is_qb, 1, 1)
    add(is_rb, 3 if flex_position == 'RB' else 2, 3 if flex_position == 'RB' else np.inf)
    add(is_wr, 4 if flex_position == 'WR' else 3, 4 if flex_position == 'WR' else np.inf)
    add(is_te, 2 if flex_position == 'TE' else 1, 2 if flex_position == 'TE' else np.inf)
    add(is_dst, 1, 1)
    add(is_flex, 6, np.inf)
    add(np.ones(n, dtype=bool), 9, 9)
    for idxs in _game_groups(players):
        mask = np.zeros(n, dtype=bool)
        mask[idxs] = True
        add(mask, 0, 8)
    if stack_min > 0:
        for team in {players[q]['team'] for q in np.where(is_qb)[0]}:
            team_arr = np.array([p['team'] == team for p in players])
            row = (is_flex & team_arr).astype(float) - stack_min * (is_qb & team_arr).astype(float)
            rows.append(row); lo.append(0.0); hi.append(np.inf)
    A = csr_matrix(np.array(rows))

    # Min-unique vs prior lineups (only worth rows when it actually binds;
    # at min_unique 1 the caller rejects exact repeats instead).
    extra, extra_hi = [], []
    if min_unique >= 2 and prior_lineups:
        max_shared = 9 - min_unique
        for lu in prior_lineups:
            idxs = lu['indices']
            if not include_dst_unique:
                idxs = [i for i in idxs if pos[i] != 'DST']
            r = np.zeros(n)
            r[idxs] = 1.0
            extra.append(r); extra_hi.append(max_shared)
    cons = [LinearConstraint(A, lo, hi)]
    if extra:
        cons.append(LinearConstraint(csr_matrix(np.array(extra)), -np.inf, extra_hi))

    ub = np.ones(n)
    lb = np.zeros(n)
    for i in excluded_indices:
        if i < n:
            ub[i] = 0.0
    for i in locked_indices:
        if i < n:
            lb[i] = 1.0
            ub[i] = 1.0
    if n_total > 1 and prior_lineups:
        counts = np.zeros(n, dtype=np.int64)
        for lu in prior_lineups:
            counts[lu['indices']] += 1
        for i in range(n):
            if i in locked_indices:
                continue
            frac = max_exposure.get(players[i]['pos'], 1.0) if isinstance(max_exposure, dict) else max_exposure
            if counts[i] >= max(1, int(np.ceil(frac * n_total))):
                ub[i] = 0.0
    if np.any(lb > ub):
        return None
    try:
        res = milp(-np.asarray(draw_scores, dtype=float), constraints=cons, integrality=np.ones(n),
                   bounds=Bounds(lb, ub), options={'time_limit': 5.0})
    except Exception:
        return None
    if not res.success or res.x is None:
        return None
    selected = [int(i) for i in np.where(res.x > 0.5)[0]]
    return selected if len(selected) == 9 else None


def _generate_cash_consensus_lineups(
    players: list, salary_cap: int, n_lineups: int = 10, min_unique: int = 2,
    pos_max_exposure: Optional[Dict[str, float]] = None,
    locked_keys: Optional[set] = None,
) -> Tuple[Dict[Tuple[str, str], int], int, list]:
    """Approximates the public's cash-game consensus by generating this
    slate's own top-N cash-optimal lineups (pure median projection, zero
    variance -- exactly the objective /api/optimize itself uses for
    contest_type='cash') and counting how many of them each player lands
    in.

    Real-world DFS behavior this is modeling: the optimal cash lineup is
    largely "solved" across the industry by Thursday most weeks --
    normally one build with a couple of 2-for-2 or 3-for-3 swaps at a
    position or two, occasionally 3-5 genuinely distinct builds -- so
    players who recur across most of a slate's own top cash-optimal builds
    are a strong, cheap proxy for who the GPP field will also chalk, on
    top of (not instead of) the salary/value/Vegas signals below. The
    lineups themselves are also served directly by /api/week_cash_lineups
    for the Cash Lineups page.

    min_unique=2 (not 1) is deliberate here -- real cash consensus moves in
    2-for-2 or 3-for-3 swaps at a position or two, not single-player edits,
    so a min_unique of 1 was letting the solver make swaps looser than what
    actually happens industry-wide.

    pos_max_exposure ({pos: max_fraction}, e.g. {'DST': 0.5}) caps how often
    any ONE player at that position can appear across the N builds, forcing
    rotation to the next-best options once hit. This exists for exactly one
    reason: an early-preseason projection can run hot on a single player
    (e.g. one DST looking gaudy before sims settle down closer to the
    season) and otherwise monopolize every build, which is a temporary
    projection-noise artifact, not a real signal worth learning from.
    Positions not listed are deliberately left uncapped -- the players who
    recur through nearly every build ARE the real signal this whole
    function exists to surface; capping them too would defeat the point.

    locked_keys ({(name, team), ...}) force-includes those players in every
    generated build (x[i] == 1 in the ILP -- see _solve_lineup_ilp) instead
    of just leaving them free to be picked. Locked players are exempt from
    the pos_max_exposure capping below, same as _solve_lineup_ilp already
    exempts them from its own max_exposure constraint -- a lock is a
    deliberate override, not a rotation candidate.

    Returns (appearance_counts keyed by (name, team), the actual number of
    lineups generated -- may be less than n_lineups if the pool runs out
    of distinct valid builds -- and the assembled lineups themselves, each
    {'slots': [...], 'total_salary': int, 'projected_score': float}).
    """
    if len(players) < 9:
        return {}, 0, []

    pos_max_exposure = pos_max_exposure or {}
    locked_indices = {
        i for i, p in enumerate(players) if (p['name'], p['team']) in (locked_keys or set())
    }
    draw_scores = np.array([p['projection'] for p in players])
    prior_lineups: list = []
    appearance_counts: Dict[Tuple[str, str], int] = {}
    lineups: list = []
    max_attempts = n_lineups * 3
    attempts = 0

    while len(prior_lineups) < n_lineups and attempts < max_attempts:
        attempts += 1

        # Hard-exclude anyone who's already hit their position's exposure
        # cap, so the solver is forced onto the next-best option at that
        # position for the remaining builds.
        capped_out = set()
        for i, p in enumerate(players):
            if i in locked_indices:
                continue
            cap = pos_max_exposure.get(p['pos'])
            if cap is None:
                continue
            max_allowed = max(1, int(np.ceil(cap * n_lineups)))
            key = (p['name'], p['team'])
            if appearance_counts.get(key, 0) >= max_allowed:
                capped_out.add(i)

        selected_indices = _solve_lineup_ilp(
            players, draw_scores, salary_cap, prior_lineups,
            min_unique, True, 1.0, n_lineups, locked_indices, capped_out
        )
        if selected_indices is None:
            break  # exhausted the pool's distinct near-optimal builds
        prior_lineups.append({'indices': selected_indices})
        for i in selected_indices:
            key = (players[i]['name'], players[i]['team'])
            appearance_counts[key] = appearance_counts.get(key, 0) + 1
        slots = _assign_slots(selected_indices, players)
        lineups.append({
            'slots': slots,
            'total_salary': sum(players[i]['salary'] for i in selected_indices),
            'projected_score': round(sum(players[i]['projection'] for i in selected_indices), 2),
        })

    return appearance_counts, len(prior_lineups), lineups


def _assign_slots(selected_indices: list, players: list) -> list:
    """Assign players to canonical DK slots: QB, RB, RB, WR, WR, WR, TE, FLEX, DST."""
    selected = [(i, players[i]) for i in selected_indices]

    qbs = [(i, p) for i, p in selected if p['pos'] == 'QB']
    rbs = [(i, p) for i, p in selected if p['pos'] == 'RB']
    wrs = [(i, p) for i, p in selected if p['pos'] == 'WR']
    tes = [(i, p) for i, p in selected if p['pos'] == 'TE']
    dsts = [(i, p) for i, p in selected if p['pos'] == 'DST']

    slots = []
    used = set()

    # QB (1)
    if qbs:
        i, p = qbs[0]; slots.append({**p, 'slot': 'QB', 'player_idx': i}); used.add(i)

    # RB (2)
    rb_count = 0
    for i, p in rbs:
        if rb_count < 2 and i not in used:
            slots.append({**p, 'slot': 'RB', 'player_idx': i}); used.add(i); rb_count += 1

    # WR (3)
    wr_count = 0
    for i, p in wrs:
        if wr_count < 3 and i not in used:
            slots.append({**p, 'slot': 'WR', 'player_idx': i}); used.add(i); wr_count += 1

    # TE (1)
    for i, p in tes:
        if i not in used:
            slots.append({**p, 'slot': 'TE', 'player_idx': i}); used.add(i); break

    # FLEX: first remaining eligible player not yet used
    flex_eligible = rbs + wrs + tes
    for i, p in flex_eligible:
        if i not in used:
            slots.append({**p, 'slot': 'FLEX', 'player_idx': i}); used.add(i); break

    # DST (1)
    if dsts:
        i, p = dsts[0]; slots.append({**p, 'slot': 'DST', 'player_idx': i}); used.add(i)

    return slots


def _compute_lineup_stats(
    lineup_slots: list,
    field_scores: np.ndarray,
    payout_structure: list,
    entry_fee: float,
    total_entries: int,
    paying_positions: int,
    n_field_sims: int = 10000,
) -> dict:
    """Compute ITM%, Top1%, Top0.1%, EV%, and lineup percentile/volatility stats via Monte Carlo vs precomputed simulated field.

    Design decisions:
    - Our lineup is scored by sampling each player's dk_pcts_all distribution (empirical CDF).
    - Field lineups are precomputed to save massive execution time.
    - All player projections here are the MEDIAN (P50) values.
    """
    import random
    rng = np.random.default_rng()

    def sample_score_n(p: dict, n: int) -> np.ndarray:
        """Vectorised version for our lineup (n draws per player)."""
        pcts = p.get('dk_pcts_all')
        proj = p.get('projection', 10.0)
        if pcts and len(pcts) == 101:
            pct_arr = np.array(pcts, dtype=float)
            idxs = rng.integers(0, 101, size=n)
            return pct_arr[idxs]
        else:
            std = max(0.5, proj * 0.35)
            return np.maximum(0.0, rng.normal(proj, std, n))

    # ── Simulate our lineup scores (N draws) ──────────────────────────────────
    lineup_score_draws = np.zeros(n_field_sims)
    for p in lineup_slots:
        lineup_score_draws += sample_score_n(p, n_field_sims)

    # ── Compute percentile cutoffs ────────────────────────────────────────────
    paying_pct = paying_positions / max(total_entries, 1)
    cutoff_itm  = float(np.percentile(field_scores, (1 - paying_pct) * 100))
    cutoff_top1  = float(np.percentile(field_scores, 99))
    cutoff_top01 = float(np.percentile(field_scores, 99.9))

    itm_pct  = float(np.mean(lineup_score_draws > cutoff_itm)  * 100)
    top1_pct  = float(np.mean(lineup_score_draws > cutoff_top1)  * 100)
    top01_pct = float(np.mean(lineup_score_draws > cutoff_top01) * 100)

    # ── EV calculation ────────────────────────────────────────────────────────
    prize_pool = entry_fee * total_entries * 0.85  # ~15% rake
    ev = 0.0
    if payout_structure:
        for tier in payout_structure:
            r_start = tier['rank_start'] if isinstance(tier, dict) else tier.rank_start
            r_end   = tier['rank_end']   if isinstance(tier, dict) else tier.rank_end
            payout  = tier['payout']     if isinstance(tier, dict) else tier.payout
            p_rank  = (r_end - r_start + 1) / max(total_entries, 1)
            top001_thresh = max(1, int(total_entries * 0.001))
            top1_thresh   = max(1, int(total_entries * 0.01))
            if r_end <= top001_thresh:
                p_in_tier = top01_pct / 100.0 * (r_end - r_start + 1) / top001_thresh
            elif r_end <= top1_thresh:
                p_in_tier = top1_pct / 100.0 * (r_end - r_start + 1) / top1_thresh
            else:
                p_in_tier = itm_pct / 100.0 * p_rank / max(paying_pct, 1e-9)
            ev += p_in_tier * payout
    else:
        ev = itm_pct / 100.0 * (prize_pool / max(paying_positions, 1))

    ev_pct = ((ev / max(entry_fee, 1)) - 1) * 100

    # ── Lineup percentile and volatility metrics ──────────────────────────────
    lineup_p50 = float(np.percentile(lineup_score_draws, 50))
    lineup_p75 = float(np.percentile(lineup_score_draws, 75))
    lineup_p95 = float(np.percentile(lineup_score_draws, 95))
    lineup_std = float(np.std(lineup_score_draws))

    return {
        'itm_pct':    round(itm_pct, 2),
        'top1_pct':   round(top1_pct, 2),
        'top01_pct':  round(top01_pct, 2),
        'ev_pct':     round(ev_pct, 2),
        'lineup_p50': round(lineup_p50, 2),
        'lineup_p75': round(lineup_p75, 2),
        'lineup_p95': round(lineup_p95, 2),
        'lineup_std': round(lineup_std, 2),
    }


@app.post('/api/optimize')
def optimize_lineups(req: OptimizeRequest):
    """Generate N optimal DFS lineups using ILP + stochastic correlated draws.

    Plain `def` (not `async def`) on purpose: the body is minutes of CPU-bound
    numpy/solver work with no awaits, and FastAPI runs a sync endpoint in a
    worker thread. As `async def` it ran on the event loop and one slow/stuck
    request froze every endpoint (2026-10-04)."""

    # Filter excluded players. For the Lineup Lab, keep everyone -- an
    # excluded flag is a generation constraint, not "this player can't
    # score" -- so a hand lineup can reference anyone (same rationale as
    # showdown's optimize_showdown).
    manual = req.manual_lineups or None
    active_players = [p.dict() for p in req.players] if manual else [p.dict() for p in req.players if not p.excluded]
    all_players_dict = [p.dict() for p in req.players]  # keep all for field sims

    if len(active_players) < 9:
        raise HTTPException(status_code=400, detail='Not enough active players to build a lineup (need at least 9)')

    # Validate position availability
    pos_counts = {}
    for p in active_players:
        pos_counts[p['pos']] = pos_counts.get(p['pos'], 0) + 1

    required = {'QB': 1, 'RB': 2, 'WR': 3, 'TE': 1, 'DST': 1}
    for pos, min_count in required.items():
        if pos_counts.get(pos, 0) < min_count:
            raise HTTPException(
                status_code=400,
                detail=f'Not enough {pos} players (need at least {min_count}, have {pos_counts.get(pos, 0)})'
            )

    slate_dg = None  # set only for a smaller Classic slate
    slate_n_games = None
    if req.week is not None and dk_classic_slates.get_secondary(2026, req.week, req.draft_group_id) is not None:
        slate_dg = req.draft_group_id
        sched_df = pd.read_csv(SCHEDULE_CSV_PATH)
        week_games_df = sched_df[(sched_df["week"] == req.week) & (sched_df["game_type"] == "REG")]
        game_by_team = {row[side]: row["game_id"] for _, row in week_games_df.iterrows()
                        for side in ("away_team", "home_team")}
        for p in active_players:
            p['game'] = game_by_team.get(p['team'])
        slate_n_games = len({p['game'] for p in active_players if p['game']})
        if slate_n_games < 2:
            raise HTTPException(status_code=400, detail='DraftKings requires players from at least 2 games')

    # Fill in ownership for any player missing one (predict_classic_ownership
    # -- and the heuristic it falls back to -- both skip players that already
    # have a value, whether that's the Player Pool's computed per-week number
    # or a manual override typed into its Own% column). Seeded from the
    # pool's own content -- name, team, salary, projection -- so the exact
    # same optimize request always reproduces the exact same ownership, and
    # therefore the exact same EV/portfolio metrics below; a genuinely
    # different pool (edited projections, a new week) naturally gets a
    # different seed.
    ownership_seed_str = "|".join(
        f"{p['name']}:{p['team']}:{p['salary']}:{p['projection']}"
        for p in sorted(active_players, key=lambda p: (p['name'], p['team']))
    )
    ownership_seed = int(hashlib.md5(ownership_seed_str.encode()).hexdigest(), 16) % (2**32)
    # Cash-consensus signal for the trained model (same technique as
    # get_week_sim_results' bulk prepopulation, see _generate_cash_consensus_lineups) --
    # computed fresh off THIS request's pool so it reflects any live
    # projection edits, not a stale weekly precompute.
    cash_counts, n_cash_generated, _ = _generate_cash_consensus_lineups(
        active_players, salary_cap=req.salary_cap, pos_max_exposure={'DST': 0.5},
    )
    cash_consensus = {k: v / n_cash_generated for k, v in cash_counts.items()} if n_cash_generated else {}
    # Contest-aware segmentation (2026-09-22) -- entry_fee/total_entries are
    # real values the Settings panel already sends for the field-sim/payout
    # math below; reusing them here costs nothing and lets the ownership
    # model see the actual contest this optimize run targets. max_entries
    # has no frontend field yet (nothing in this app tracks "Nmax" today),
    # so it's always None here until that's built -- predict_classic_ownership
    # degrades gracefully when any contest key is missing.
    active_players = predict_classic_ownership(
        active_players, week=req.week, cash_consensus=cash_consensus, seed=ownership_seed,
        contest={"field_size": req.total_entries, "entry_fee": req.entry_fee, "max_entries": req.max_entries},
        n_games=slate_n_games)

    # Build correlation matrix and covariance
    n = len(active_players)
    # projection = P50/median — used for simulation evaluation and displayed score
    projections = np.array([p['projection'] for p in active_players])
    # ilp_scores = gpp_projection if provided (blended ceiling), else fall back to median
    # This is the objective the ILP maximises; it is NOT used for evaluation/EV.
    ilp_scores = np.array([
        p.get('gpp_projection') if p.get('gpp_projection') is not None else p['projection']
        for p in active_players
    ])

    # Estimate std devs from percentile data or projection (using median baseline)
    std_devs = []
    for p in active_players:
        pcts = p.get('dk_pcts_all')
        if pcts and len(pcts) == 101:
            p25 = pcts[25]
            p75 = pcts[75]
            sigma = max(0.5, (p75 - p25) / 1.35)
        else:
            sigma = max(0.5, p['projection'] * 0.35)
        std_devs.append(sigma)
    std_devs = np.array(std_devs)

    rho = _build_correlation_matrix(active_players)
    D = np.diag(std_devs)
    cov = D @ rho @ D
    cov = _nearest_positive_definite(cov)

    try:
        L = np.linalg.cholesky(cov)
    except np.linalg.LinAlgError:
        L = np.diag(std_devs)  # fallback to independent draws

    # Distribution width multiplier by contest type
    WIDTH = {'cash': 0.0, 'flat': 0.6, 'top_heavy': 1.0, 'extreme_top_heavy': 1.4}
    if req.stage == 'generate':
        # Step 1 has no contest yet: width is the user's randomness knob and
        # 'cash' no longer collapses the request to a single lineup.
        width_mult = max(0.0, float(req.randomness))
        req_n = max(1, min(req.n_lineups, CLASSIC_POOL_MAX))
    else:
        width_mult = WIDTH.get(req.contest_type, 1.0)
        # For cash games, use deterministic approach (single lineup)
        req_n = 1 if req.contest_type == 'cash' else min(req.n_lineups, 1000)

    # Iteration-aligned real sim scores for THIS week's slate (see
    # _build_week_trial_scores for why this no longer reads the season-long
    # parquet unfiltered). n_sim_iter comes from the data -- 10,000 for weeks
    # simmed at full size, 1,000 for older ones -- never a hardcoded 1000.
    trial_scores_map: Dict[tuple, np.ndarray] = {}
    n_sim_iter, trial_source = 0, 'none'
    try:
        trial_scores_map, n_sim_iter, trial_source = _build_week_trial_scores(
            req.week, {p['team'] for p in active_players})
    except Exception as e:
        print(f"Error loading trial aligned scores: {e}")
    # Synthetic fallback arrays (players with no sim rows) use the same length
    # so every player is indexed by the same iteration ids.
    n_index = n_sim_iter if n_sim_iter > 0 else 1000

    valid_filter = sorted({int(i) for i in req.iteration_filter if 0 <= int(i) < n_index}) if req.iteration_filter else None

    # ── 'sim' draw source: per-player deviations from real sim iterations ──
    # sim_dev[k, i] = player i's (projection-scaled) sim score in slate-wide
    # iteration k minus his own (scaled) sim mean. A lineup's ILP objective
    # is then ilp_scores + width_mult * sim_dev[k] -- the exact shape of the
    # gaussian path (ilp_scores + width_mult * L @ z), with the made-up
    # correlated normal swapped for one real simulated week. Centering on
    # the MEAN keeps the perturbation zero-mean like the gaussian's, so the
    # ceiling tilt still comes only from gpp_projection (no double count).
    # Scaling matches grading's get_player_trial_scores: an edited
    # projection rescales that player's whole sim distribution.
    # Players with no sim rows (custom adds) get an independent normal draw
    # sized by their std_dev, per lineup.
    sim_dev: Optional[np.ndarray] = None
    sim_missing = np.zeros(n, dtype=bool)
    iter_order = np.arange(0)
    draw_source = req.draw_source if (req.draw_source in ('sim', 'sim_corr') and n_sim_iter > 0) else 'gaussian'
    if draw_source in ('sim', 'sim_corr'):
        sim_dev = np.zeros((n_index, n), dtype=np.float32)
        for i, p in enumerate(active_players):
            arr = trial_scores_map.get((p['name'], p['team'], p['pos']))
            if arr is None:
                sim_missing[i] = True
                continue
            med = float(np.percentile(arr, 50))
            proj = p.get('projection', 10.0)
            scaled = arr * (proj / med) if (med > 1.0 and abs(proj - med) > 0.1) else arr
            sim_dev[:, i] = scaled - scaled.mean()
        # One distinct real iteration per lineup attempt where possible (a
        # permutation, cycled), restricted to the Game Distribution
        # box-select when one is set -- so a filtered optimize BUILDS for
        # that scenario, not just grades against it.
        iter_pool = np.array(valid_filter) if valid_filter else np.arange(n_index)
        iter_order = np.random.default_rng().permutation(iter_pool)

    if draw_source == 'sim_corr':
        # Replace the hand-set rho with the sims' own pairwise correlations
        # (over the box-selected iterations when a filter is set), then
        # rebuild the Cholesky factor the gaussian loop below draws from.
        # Sigmas are unchanged, so this isolates "real correlation" from
        # "real single-world draws" (the 'sim' source, which lost the
        # 2026-09-23 A/B). Cross-game pairs come out ~0 on their own --
        # games are simulated independently -- where the hand-set table
        # gives every DST -0.38 vs. every offensive player on the slate.
        # Zero-variance columns (a player who never scores) get corr 0.
        have = np.where(~sim_missing)[0]
        dev = sim_dev[np.asarray(valid_filter) if valid_filter else slice(None)][:, have].astype(np.float64)
        sd = dev.std(axis=0)
        live = sd > 1e-9
        c = np.zeros((len(have), len(have)))
        if live.sum() > 1:
            c_live = np.corrcoef(dev[:, live], rowvar=False)
            idx = np.where(live)[0]
            c[np.ix_(idx, idx)] = np.nan_to_num(c_live)
        np.fill_diagonal(c, 1.0)
        rho_sim = rho.copy()
        rho_sim[np.ix_(have, have)] = c
        cov = _nearest_positive_definite(D @ rho_sim @ D)
        try:
            L = np.linalg.cholesky(cov)
        except np.linalg.LinAlgError:
            L = np.diag(std_devs)

    # Lock/exclude index mapping
    locked_indices = {i for i, p in enumerate(active_players) if p.get('locked', False)}
    excluded_indices = set()  # already filtered out

    # Build payout structure
    prize_pool = req.entry_fee * req.total_entries * 0.85
    if req.payout_structure:
        payout_structure = [t.dict() for t in req.payout_structure]
    else:
        payout_structure = _get_default_payout_structure(
            req.contest_type, prize_pool, req.paying_positions, req.total_entries
        )

    rng = np.random.default_rng()
    generated_lineups = []
    prior_lineups = []  # track indices for uniqueness/exposure

    if manual:
        # ── Lineup Lab: score hand-built lineups, no ILP generation ──────
        def _key(s):
            return re.sub(r'[^a-z0-9]', '', str(s).lower())
        by_name: Dict[str, int] = {}
        for i, p in enumerate(active_players):
            by_name.setdefault(_key(p['name']), i)
            by_name[f"{_key(p['name'])}|{str(p['team']).upper()}"] = i

        def _resolve(tok: str) -> int:
            tok = str(tok).strip()
            if '|' in tok:
                nm, tm = tok.split('|', 1)
                hit = by_name.get(f"{_key(nm)}|{tm.strip().upper()}")
                if hit is not None:
                    return hit
                tok = nm
            return by_name.get(_key(tok), -1)

        for li, ml in enumerate(manual):
            rb, wr = list(ml.rb or []), list(ml.wr or [])
            if len(rb) != 2 or len(wr) != 3:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1} needs exactly 2 RB and 3 WR (got {len(rb)} RB, {len(wr)} WR).')
            picks = [('QB', ml.qb), ('RB', rb[0]), ('RB', rb[1]), ('WR', wr[0]), ('WR', wr[1]),
                     ('WR', wr[2]), ('TE', ml.te), ('FLEX', ml.flex), ('DST', ml.dst)]
            resolved = [(slot, _resolve(tok), tok) for slot, tok in picks]
            missing = [tok for _, idx, tok in resolved if idx < 0]
            if missing:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1}: player(s) not in pool: {", ".join(missing)}')
            idxs = [idx for _, idx, _ in resolved]
            if len(set(idxs)) != 9:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1}: a player is used twice.')
            # Each fixed slot must actually hold that position; FLEX just
            # needs to be flex-eligible (a mis-slotted player is a silent
            # scoring bug otherwise -- classic scoring has no CPT-style
            # multiplier to catch it visually like showdown does).
            for slot, idx, tok in resolved:
                actual = active_players[idx]['pos']
                ok = actual in ('RB', 'WR', 'TE') if slot == 'FLEX' else actual == slot
                if not ok:
                    raise HTTPException(status_code=400,
                                        detail=f"Lineup {li + 1}: {tok} is {actual}, not eligible for {slot}.")
            slots = [{**active_players[idx], 'slot': slot, 'player_idx': idx} for slot, idx, _ in resolved]
            total_salary = sum(s['salary'] for s in slots)
            median_score = sum(s['projection'] for s in slots)
            prior_lineups.append({'indices': idxs})
            generated_lineups.append({
                'slots': slots, 'indices': idxs, 'total_salary': total_salary,
                'projected_score': round(median_score, 2),
                'label': ml.label or f'Lineup {li + 1}',
                'over_salary_cap': total_salary > req.salary_cap,
            })
    else:
        max_attempts = req_n * 5  # allow extra attempts for failed ILP solves
        attempts = 0

        # FLEX position mix (Settings sliders, see OptimizeRequest.flex_position_weights):
        # normalize the raw slider values into a probability distribution over
        # ['RB', 'WR', 'TE', None] (None = 'ANY', unconstrained) once up front,
        # then draw a target from it per lineup below. This makes the REALIZED
        # mix across the req_n lineups approximate the slider ratios -- exact
        # per-lineup guarantees aren't meaningful here since a given score draw
        # + pool + locks can make a specific target infeasible (handled the
        # same way an infeasible score draw already is: solve returns None,
        # the attempt is skipped, the next draw tries again).
        flex_choices: Optional[List[Optional[str]]] = None
        flex_probs: Optional[np.ndarray] = None
        raw_weights = req.flex_position_weights or {}
        weight_total = sum(max(0.0, raw_weights.get(k, 0.0)) for k in ('RB', 'WR', 'TE', 'ANY'))
        if weight_total > 0:
            flex_choices = ['RB', 'WR', 'TE', None]
            flex_probs = np.array([
                max(0.0, raw_weights.get('RB', 0.0)),
                max(0.0, raw_weights.get('WR', 0.0)),
                max(0.0, raw_weights.get('TE', 0.0)),
                max(0.0, raw_weights.get('ANY', 0.0)),
            ]) / weight_total

        # Per-position exposure caps (Settings -> Max Exposure by Position)
        # take over from the single max_exposure scalar when provided -- see
        # OptimizeRequest.max_exposure_by_pos and _solve_lineup_ilp's docstring.
        exposure_arg = req.max_exposure_by_pos if req.max_exposure_by_pos else req.max_exposure

        gen_deadline = time.monotonic() + CLASSIC_GEN_SECONDS
        fast_gen = req.stage == 'generate'
        solve_fn = _solve_lineup_milp if fast_gen else _solve_lineup_ilp
        seen_lineups: set = set()
        miss_streak = 0
        if fast_gen:
            max_attempts = req_n * 12  # repeats of an earlier lineup are cheap redraws
        while len(generated_lineups) < req_n and attempts < max_attempts and time.monotonic() < gen_deadline:
            attempts += 1

            # Draw correlated scores for ILP — uses ilp_scores (gpp-blended ceiling)
            # NOT projections (P50), so the ILP picks players with real ceiling.
            if width_mult > 0 and draw_source == 'sim':
                k = int(iter_order[(attempts - 1) % len(iter_order)])
                perturbation = sim_dev[k].astype(float)
                if sim_missing.any():
                    perturbation[sim_missing] = std_devs[sim_missing] * rng.standard_normal(int(sim_missing.sum()))
                draw_scores = np.maximum(0, ilp_scores + width_mult * perturbation)
            elif width_mult > 0:
                z = rng.standard_normal(n)
                perturbation = L @ z
                # Wider while solves keep coming back as repeats (saturated pool).
                widen = 1.0 + min(2.0, miss_streak / 40.0) if fast_gen else 1.0
                draw_scores = np.maximum(0, ilp_scores + width_mult * widen * perturbation)
            else:
                draw_scores = ilp_scores.copy()

            flex_position = rng.choice(flex_choices, p=flex_probs) if flex_choices else None

            selected_indices = solve_fn(
                active_players, draw_scores,
                req.salary_cap, prior_lineups,
                req.min_unique_players, req.include_dst_in_unique,
                exposure_arg, req_n,
                locked_indices, excluded_indices,
                flex_position=flex_position,
                stack_min=req.qb_stack_min,
            )

            if selected_indices is None:
                miss_streak += 1
                continue
            if fast_gen:
                lineup_key = tuple(sorted(selected_indices))
                if lineup_key in seen_lineups:
                    miss_streak += 1
                    continue
                seen_lineups.add(lineup_key)
                miss_streak = 0

            slots = _assign_slots(selected_indices, active_players)

            total_salary = sum(p['salary'] for p in slots)
            median_score = sum(p['projection'] for p in slots)

            prior_lineups.append({'indices': selected_indices})
            generated_lineups.append({
                'slots': slots,
                'indices': selected_indices,
                'total_salary': total_salary,
                'projected_score': round(median_score, 2)
            })

    if not generated_lineups:
        raise HTTPException(
            status_code=500,
            detail='Could not generate any valid lineups. Check player pool and constraints.'
        )

    if req.stage == 'generate' and not manual:
        # Step 1 stops here: no field sim, no contest numbers.
        n_pool = len(generated_lineups)
        pool_rows = []
        for lu in generated_lineups:
            pool_rows.append({
                'players': [{
                    'name': p['name'], 'pos': p['pos'], 'team': p['team'], 'salary': p['salary'],
                    'projection': p['projection'], 'slot': p['slot'],
                    'ownership_pct': p.get('ownership_pct', 0.0),
                    'ownership_source': p.get('ownership_source'),
                    'dk_id': p.get('dk_id'), 'dk_name': p.get('dk_name'),
                } for p in lu['slots']],
                'total_salary': lu['total_salary'],
                'projected_score': lu['projected_score'],
                'objective_score': round(float(sum(ilp_scores[i] for i in lu['indices'])), 2),
                'over_salary_cap': lu['total_salary'] > req.salary_cap,
            })
        mem = np.zeros((n_pool, n), dtype=np.float32)
        for gi, lu in enumerate(generated_lineups):
            mem[gi, lu['indices']] = 1.0
        if n_pool > 1:
            ov = (mem @ mem.T) / 9.0
            avg_corr_g = float((ov.sum() - np.trace(ov)) / (n_pool * (n_pool - 1)))
        else:
            avg_corr_g = 0.0
        flex_counts = {'RB': 0, 'WR': 0, 'TE': 0}
        for lu in generated_lineups:
            fs = next((s_ for s_ in lu['slots'] if s_['slot'] == 'FLEX'), None)
            if fs and fs['pos'] in flex_counts:
                flex_counts[fs['pos']] += 1
        return {
            'mode': 'generate',
            'lineups': pool_rows,
            'portfolio': {
                'n_generated': n_pool, 'n_requested': req_n,
                'effective_lineup_count': round(n_pool * (1.0 - avg_corr_g), 1),
                'avg_correlation': round(avg_corr_g, 3),
                'coverage_score': round(float((mem.sum(axis=0) > 0).sum()) / max(n, 1), 3),
                'flex_mix_pct': {k: round(100.0 * v / n_pool, 1) for k, v in flex_counts.items()},
                'draw_source': draw_source,
            },
            'notes': ([] if n_pool >= req_n else
                      [f'Only {n_pool} of {req_n} lineups were generated within the limits (exposure / min-unique / salary / time). '
                       'Loosen them, or lower # Lineups.']),
        }

    # ── Precompute simulated field scores once for the entire request ─────────
    n_stat_sims = 10000

    # trial_scores_map / n_index / valid_filter are built above, before
    # lineup generation -- the 'sim' draw_source builds from the same arrays.
    rng = np.random.default_rng()
    # Sample aligned iteration indices (n_stat_sims draws, with replacement,
    # from 0..n_index-1). Every game on the slate was simulated together per
    # iteration (one full-slate scenario per index), so restricting which
    # indices get drawn from -- see OptimizeRequest.iteration_filter, fed by
    # GameDistribution.jsx's box-select on ONE game -- conditions the whole
    # slate's field AND our lineups on that game landing in the selected
    # total/margin range, same "cheap" mechanism as the showdown optimizer's
    # iteration_filter. The filter's upper bound is n_index, not 1000: a
    # 10,000-iteration week sends ids up to 9999, which the old `< 1000` check
    # silently dropped (~90% of a box-select thrown away).
    if valid_filter:
        aligned_indices = rng.choice(np.array(valid_filter), size=n_stat_sims, replace=True)
        iteration_filter_frac = round(len(valid_filter) / float(n_index), 4)
    else:
        aligned_indices = rng.integers(0, n_index, size=n_stat_sims)
        iteration_filter_frac = None

    # Both branches below get called once per (field-lineup, slot) pair --
    # with FIELD_SAMPLE_K in the thousands and ~9 slots per lineup, that's
    # tens of thousands of calls per request, many for the SAME player. Cache
    # each player's median (cheap but was being recomputed every call) and,
    # for the no-real-data fallback, the whole synthetic 1000-length trial
    # array (was instead constructing a brand-new np.random.default_rng
    # PER ITERATION PER CALL -- 10,000 RNG constructions each time a player
    # with no parquet trials got scored, which is what actually made a
    # large field sample unaffordable, not the field size itself).
    _median_cache: Dict[tuple, float] = {}
    _fallback_cache: Dict[tuple, np.ndarray] = {}

    def get_player_trial_scores(p: dict, indices: np.ndarray) -> np.ndarray:
        key = (p['name'], p['team'], p['pos'])
        if key in trial_scores_map:
            arr = trial_scores_map[key]
            safe_idxs = np.clip(indices, 0, len(arr) - 1)
            # If the user edited the projection, scale the trials proportionally
            original_median = _median_cache.get(key)
            if original_median is None:
                original_median = float(np.percentile(arr, 50))
                _median_cache[key] = original_median
            proj = p.get('projection', 10.0)
            if original_median > 1.0 and abs(proj - original_median) > 0.1:
                scale = proj / original_median
                return arr[safe_idxs] * scale
            return arr[safe_idxs]
        else:
            # Fallback: no real parquet trials for this player -- synthesize
            # a deterministic n_index-length trial array once (same convention
            # as trial_scores_map, indexed by iteration id) instead of a fresh
            # RNG per iteration per call.
            synth = _fallback_cache.get(key)
            if synth is None:
                proj = p.get('projection', 10.0)
                std = max(0.5, proj * 0.35)
                base_seed = hash(p['name']) % 10000
                # One seeded generator for the whole array (not one per
                # iteration) -- at 10,000 iterations the per-index RNG
                # construction was 10x the old 1000-length cost per player.
                synth = np.maximum(
                    0.0, np.random.default_rng(base_seed).normal(proj, std, n_index))
                _fallback_cache[key] = synth
            safe_idxs = np.clip(indices, 0, len(synth) - 1)
            return synth[safe_idxs]

    # ── Field: score EVERY field-sample lineup across ALL aligned iterations ──
    # (not one randomly-picked opponent per iteration, and not a cutoff blended
    # across every environment) so our lineup can be ranked against the actual
    # simulated field -- archetype-composed (sharp / fake_sharp / casual /
    # toilet, see field_simulator.py and
    # docs/implementation_plans/field_simulation_implementation_plan.md) --
    # in the SAME game-environment draw, iteration by iteration. See
    # _compute_lineup_field_stats for how this gets turned into ITM/Top1%/EV%.
    field_lineups_cached = None
    if req.field_ownership == 'etr' and slate_dg is None:
        # The public's lineups don't change with this user's exclusions, so the
        # field draws on the whole request pool (ETR-omitted players project 0).
        field_lineups_cached = _etr_matched_field(all_players_dict, active_players, req.salary_cap, req.week)
    if field_lineups_cached is None and req.week is not None:
        cached_field = FIELD_SAMPLE_CACHE.get((req.week, slate_dg))
        if cached_field and cached_field.get('lineups'):
            field_lineups_cached = cached_field['lineups']
        else:
            # Self-heal: FIELD_SAMPLE_CACHE is normally built as a side effect
            # of GET /api/week_sim_results -> get_week_sim_results(), but that
            # endpoint has its own disk-backed cache (data/interim/week_N_sim_
            # results.json) which, when fresh, returns early WITHOUT ever
            # reaching the code that builds the field sample -- so on a plain
            # backend restart, FIELD_SAMPLE_CACHE can stay empty indefinitely
            # even though that endpoint keeps responding instantly. Previously
            # this silently degraded /api/optimize to the crude uniform-random
            # fallback field below (no value/ownership weighting at all),
            # which is what was producing wildly inflated EV%/ITM% -- verified
            # live: that fallback field's mean score was roughly HALF of a
            # normal generated lineup's. Build the real field directly from
            # this request's own pool instead of depending on that other
            # endpoint's cache having taken its slow path.
            try:
                prior_own = {
                    (p['name'], p['team']): p['ownership_pct']
                    for p in active_players if p.get('ownership_pct') is not None
                }
                field_sample = build_field_sample(
                    active_players, prior_own, salary_cap=req.salary_cap, K=FIELD_SAMPLE_K, seed=req.week,
                )
                if slate_dg is not None:
                    field_sample = _drop_single_game_lineups(field_sample)
                if field_sample.get('lineups'):
                    FIELD_SAMPLE_CACHE[(req.week, slate_dg)] = {
                        **field_sample, 'built_at': time.time(), 'week': req.week,
                    }
                    field_lineups_cached = field_sample['lineups']
            except Exception as e:
                print(f"Error self-building field sample for week {req.week}: {e}")

    if field_lineups_cached:
        n_field = len(field_lineups_cached)
        field_matrix = np.zeros((n_field, n_stat_sims))
        for fi, lu in enumerate(field_lineups_cached):
            for p in lu:
                field_matrix[fi] += get_player_trial_scores(p, aligned_indices)
    else:
        # Fallback: no week given, or that week's field sample hasn't been
        # built yet this process lifetime -- build a modest uniform-random
        # field ourselves so this endpoint never hard-fails just because
        # week was omitted.
        by_pos: dict = {'QB': [], 'RB': [], 'WR': [], 'TE': [], 'DST': []}
        for p in active_players:
            pos = p.get('pos', '')
            if pos in by_pos:
                by_pos[pos].append(p)

        import random

        def _pick_one(pool: list) -> Optional[dict]:
            if not pool:
                return None
            return random.choice(pool)

        def build_field_lineup_fallback() -> Optional[list]:
            used = set()
            lineup = []
            remaining = req.salary_cap

            def pick_pos(pos: str, count: int) -> bool:
                nonlocal remaining
                for _ in range(count):
                    pool = [
                        p for p in by_pos.get(pos, [])
                        if p['name'] not in used and p.get('salary', 0) <= remaining
                    ]
                    if not pool:
                        pool = [p for p in by_pos.get(pos, []) if p['name'] not in used]
                    if not pool:
                        return False
                    player = _pick_one(pool)
                    if player is None:
                        return False
                    lineup.append(player)
                    used.add(player['name'])
                    remaining -= player.get('salary', 0)
                return True

            required = [('QB', 1), ('RB', 2), ('WR', 3), ('TE', 1), ('DST', 1)]
            for pos, cnt in required:
                if not pick_pos(pos, cnt):
                    return None

            flex_pool = [
                p for pos in ('RB', 'WR', 'TE')
                for p in by_pos.get(pos, [])
                if p['name'] not in used
            ]
            flex = _pick_one(flex_pool)
            if flex is None:
                return None
            lineup.append(flex)
            return lineup

        N_FIELD_FALLBACK = 300
        fallback_lineups = [lu for lu in (build_field_lineup_fallback() for _ in range(N_FIELD_FALLBACK)) if lu is not None]
        if fallback_lineups:
            field_matrix = np.zeros((len(fallback_lineups), n_stat_sims))
            for fi, lu in enumerate(fallback_lineups):
                for p in lu:
                    field_matrix[fi] += get_player_trial_scores(p, aligned_indices)
        else:
            avg_proj = float(np.mean([p.get('projection', 10.0) for p in active_players]))
            field_matrix = np.full((1, n_stat_sims), avg_proj * 9)

    # Evaluate each lineup using aligned simulations. All lineups' draws are
    # ranked against the field in ONE batched pass (see
    # _compute_lineup_field_stats_batch) rather than one comparison per
    # lineup -- required to make a field this large (FIELD_SAMPLE_K) affordable.
    all_lineup_draws = []
    for lu in generated_lineups:
        lineup_score_draws = np.zeros(n_stat_sims)
        for p in lu['slots']:
            lineup_score_draws += get_player_trial_scores(p, aligned_indices)
        all_lineup_draws.append(lineup_score_draws)

    is_portfolio_stage = req.stage == 'portfolio' and bool(manual)
    stat_out = _compute_lineup_field_stats_batch(
        all_lineup_draws, field_matrix, payout_structure,
        req.entry_fee, req.total_entries, req.paying_positions,
        return_ranks=is_portfolio_stage,
    )
    all_stats, pool_ranks = stat_out if is_portfolio_stage else (stat_out, None)

    lineup_results = []
    for lu, stats in zip(generated_lineups, all_stats):
        lineup_results.append({
            **stats,
            'players': [{
                'name': p['name'],
                'pos': p['pos'],
                'team': p['team'],
                'salary': p['salary'],
                'projection': p['projection'],
                'slot': p['slot'],
                'ownership_pct': p.get('ownership_pct', 0.0),
                'ownership_source': p.get('ownership_source'),  # "model" | "heuristic" -- which one produced this number
                'dk_pcts_all': p.get('dk_pcts_all'),
                'dk_id': p.get('dk_id'),
                'dk_name': p.get('dk_name'),
            } for p in lu['slots']],
            'total_salary': lu['total_salary'],
            'projected_score': lu['projected_score'],
            'label': lu.get('label'),
            'over_salary_cap': lu.get('over_salary_cap', lu['total_salary'] > req.salary_cap),
        })

    # ── Step 3: pick + grade a portfolio out of the scored pool ──────────
    portfolio_grade = None
    pool_summary = None
    portfolio_note = None
    if is_portfolio_stage:
        if req.portfolio_objective not in portfolio_select.OBJECTIVES:
            raise HTTPException(status_code=400,
                                detail=f'portfolio_objective must be one of {portfolio_select.OBJECTIVES}.')
        pool_pay = portfolio_select.payouts_from_ranks(pool_ranks, payout_structure)
        # Per-player exposure fractions from the per-position caps (or the scalar).
        caps_by_pos = req.max_exposure_by_pos or {}
        exp_caps = np.array([caps_by_pos.get(p['pos'], 1.0) if caps_by_pos else req.max_exposure
                             for p in active_players], dtype=float)
        locked_mask = np.array([bool(p.get('locked')) for p in active_players])
        exp_caps[locked_mask] = 1.0  # a lock is a deliberate override
        pick = portfolio_select.select_portfolio(
            pool_ranks, pool_pay, None,
            np.array([g['indices'] for g in generated_lineups]),
            n, max(1, req.portfolio_size), req.portfolio_objective,
            req.total_entries, req.paying_positions,
            min_unique=req.min_unique_players, exposure_caps=exp_caps, lineup_size=9)
        if not pick:
            raise HTTPException(status_code=400, detail='No lineups satisfy the portfolio exposure / min-unique limits.')
        portfolio_grade = portfolio_select.grade_portfolio(
            pool_ranks, pool_pay, pick, req.entry_fee, req.total_entries, req.paying_positions)
        base_pick = list(range(min(len(pick), len(generated_lineups))))
        portfolio_grade['baseline'] = portfolio_select.grade_portfolio(
            pool_ranks, pool_pay, base_pick, req.entry_fee, req.total_entries, req.paying_positions)
        pool_summary = {
            'pool_size': len(generated_lineups),
            'pool_avg_ev_pct': round(float(np.mean([r_['ev_pct'] for r_ in lineup_results])), 2),
            'pool_best_ev_pct': round(float(np.max([r_['ev_pct'] for r_ in lineup_results])), 2),
            'objective': req.portfolio_objective,
        }
        for rank_no, gi in enumerate(pick):
            lineup_results[gi]['pool_index'] = gi
            lineup_results[gi]['pick_order'] = rank_no + 1
        lineup_results = [lineup_results[gi] for gi in pick]
        generated_lineups = [generated_lineups[gi] for gi in pick]
        req_n = req.portfolio_size
        if len(pick) < req.portfolio_size:
            portfolio_note = (f'Only {len(pick)} of {req.portfolio_size} lineups fit the exposure / min-unique limits '
                              '(or the pool ran out). Loosen them, or generate a bigger pool.')

    # Compute portfolio metrics
    n_gen = len(generated_lineups)

    # Pairwise similarity
    similarities = []
    for i in range(n_gen):
        for j in range(i + 1, n_gen):
            shared = len(set(generated_lineups[i]['indices']) & set(generated_lineups[j]['indices']))
            similarities.append(shared / 9.0)
    avg_correlation = float(np.mean(similarities)) if similarities else 0.0

    # ELC (weight = 1/n for uniform)
    w = 1.0 / n_gen
    elc = 1.0 / (n_gen * w**2)  # = n_gen when all unique
    # Adjust by actual diversity: penalize for shared players
    diversity_factor = 1.0 - avg_correlation
    elc = round(n_gen * diversity_factor, 1)

    # Portfolio EV
    portfolio_ev = float(np.mean([lu['ev_pct'] for lu in lineup_results]))

    # Coverage score: fraction of players used at least once across all lineups
    all_used = set()
    for lu in generated_lineups:
        all_used.update(lu['indices'])
    coverage_score = round(len(all_used) / max(n, 1), 3)

    # Portfolio score per lineup: marginal contribution
    # Simplified: (lineup EV - avg EV) + (1 - similarity to rest of book)
    for i, lu_result in enumerate(lineup_results):
        if n_gen > 1:
            other_similarities = []
            for j in range(n_gen):
                if j != i:
                    shared = len(set(generated_lineups[i]['indices']) & set(generated_lineups[j]['indices']))
                    other_similarities.append(shared / 9.0)
            avg_sim_to_others = float(np.mean(other_similarities))
            portfolio_score = round((lu_result['ev_pct'] - portfolio_ev) * 0.7 + (1 - avg_sim_to_others) * 3.0, 2)
        else:
            portfolio_score = 0.0
        lu_result['portfolio_score'] = portfolio_score

    # Realized FLEX position mix -- what actually came out of the generated
    # set, as opposed to the requested flex_position_weights target. Lets the
    # Settings sliders show "here's what you asked for vs. what you got"
    # (a target can go unmet when the pool/salary cap/locks make it
    # infeasible for some share of lineups -- see flex_position's docstring).
    flex_mix_counts = {'RB': 0, 'WR': 0, 'TE': 0}
    for lu in generated_lineups:
        flex_slot = next((s for s in lu['slots'] if s['slot'] == 'FLEX'), None)
        if flex_slot and flex_slot['pos'] in flex_mix_counts:
            flex_mix_counts[flex_slot['pos']] += 1
    flex_mix_pct = (
        {k: round(100.0 * v / n_gen, 1) for k, v in flex_mix_counts.items()} if n_gen else None
    )

    return {
        'mode': 'manual' if manual else 'optimize',
        'lineups': lineup_results,
        'portfolio': {
            'total_ev_pct': round(portfolio_ev, 2),
            'effective_lineup_count': elc,
            'avg_correlation': round(avg_correlation, 3),
            'coverage_score': coverage_score,
            'n_generated': n_gen,
            'n_requested': req_n,
            'iteration_filter_frac': iteration_filter_frac,
            'iteration_filter_n': len(valid_filter) if valid_filter else None,
            'flex_mix_pct': flex_mix_pct,
            # Which sim the EV/ITM/Top% grading read, and how many iterations
            # it had -- same idea as showdown's field_source.
            'trial_source': trial_source,
            'n_sim_iterations': n_sim_iter,
            'draw_source': draw_source,
            'grade': portfolio_grade,
            'pool': pool_summary,
        },
        'notes': [portfolio_note] if portfolio_note else [],
    }


# -------------------------------------------------------------------------
# SHOWDOWN (SINGLE-GAME) OPTIMIZER ENDPOINT
# -------------------------------------------------------------------------
#
# Structure mirrors /api/optimize as closely as possible so the two tools
# stay legible side-by-side, with three deliberate differences driven by
# the showdown format and by what this tool is *for*:
#
#   1. Roster: 1 CPT (1.5x points AND 1.5x salary) + 5 FLEX, any position
#      (DK lets a DST captain; kickers would belong here too but the sim
#      engine doesn't produce them yet -- known gap, noted in the response).
#
#   2. Ownership is a first-class objective term, not just a post-hoc stat.
#      Showdown fields are small and top-heavy, and the single biggest edge
#      is captaining someone the field isn't. The ILP objective subtracts
#      `leverage_lambda * projected_ownership` from each player's drawn
#      score, so raising lambda trades raw ceiling for a lower total-owned
#      lineup continuously (penalty-only knob -- see the Sept 2026 build
#      decision; a hard cap can come later).
#
#   3. Ownership model is showdown-specific: CPT ownership concentrates on
#      ceiling/name plays far more than FLEX ownership does, so the two are
#      modelled separately (_compute_showdown_ownership) rather than reusing
#      the 9-slot classic softmax.
#
# The field-sim EV/ITM/Top% machinery is shared with the classic path
# (_compute_lineup_field_stats_batch) -- the only new field-side code is a
# showdown lineup constructor (_build_showdown_field) and iteration-aligned
# scoring off this game's slice of the season parquet so a shared game
# environment lifts our lineup and the field together (same
# correlation-preserving trick /api/optimize uses).

class ShowdownOptimizerPlayer(BaseModel):
    name: str
    team: str
    pos: str                                    # QB, RB, WR, TE, DST
    salary: int                                 # base FLEX salary; CPT costs 1.5x
    projection: float                           # P50/median at FLEX scoring; CPT scores 1.5x
    gpp_projection: Optional[float] = None       # blended ceiling -- ILP objective only
    locked: bool = False                        # force into every lineup (CPT or FLEX)
    locked_cpt: bool = False                    # force in specifically as the captain
    cpt_eligible: bool = True                   # False -> never considered as captain (still FLEX-eligible)
    excluded: bool = False
    ownership_pct: Optional[float] = None        # FLEX ownership % override (None -> modelled)
    cpt_ownership_pct: Optional[float] = None    # CPT ownership % override (None -> modelled)
    optimal_cpt_pct: Optional[float] = None      # sim's optimal-captain rate (0-100), feeds the ownership model
    optimal_flex_pct: Optional[float] = None     # sim's optimal-flex rate (0-100), feeds the ownership model
    implied_total: Optional[float] = None        # team's Vegas/sim implied points, feeds the ownership model
    dk_pcts_all: Optional[List[float]] = None    # 101-element [p0..p100] FLEX-scoring dist
    dk_id: Optional[int] = None                 # DK draftableId for the FLEX slot (CSV export)
    dk_cpt_id: Optional[int] = None             # DK draftableId for the CPT slot (CSV export)


class ShowdownPrepPlayer(BaseModel):
    name: str
    team: str
    pos: str
    salary: Optional[int] = None
    projection: Optional[float] = None
    optimal_cpt_pct: Optional[float] = None
    optimal_flex_pct: Optional[float] = None
    ownership_pct: Optional[float] = None        # a hand override, left untouched
    cpt_ownership_pct: Optional[float] = None


class ShowdownPrepRequest(BaseModel):
    players: List[ShowdownPrepPlayer]
    game_id: Optional[str] = None
    away_team: Optional[str] = None
    home_team: Optional[str] = None
    # A Game-Read box-select's iteration subset (same convention as
    # ShowdownOptimizeRequest.iteration_filter) -- when given,
    # _compute_showdown_optimal_rates() scopes its solve to just these
    # iterations, so re-picking a scenario yields real optimal-lineup rates
    # for that conditioned subset instead of the whole season.
    iteration_filter: Optional[List[int]] = None
    # Contest-aware segmentation (2026-09-22) -- unlike /api/optimize and
    # /api/showdown_optimize, this endpoint runs BEFORE a contest is chosen
    # (it pre-populates the pool right after picking a game), so the
    # frontend has nothing to send here yet -- these stay None until that
    # flow changes. Accepted now so the backend is ready the moment it does,
    # without yet another API contract change.
    entry_fee: Optional[float] = None
    field_size: Optional[float] = None
    max_entries: Optional[float] = None


class ManualShowdownLineup(BaseModel):
    """A hand-built showdown lineup to score instead of solving for one.
    `cpt` / `flex` are player names (matched against the pool, case- and
    punctuation-insensitive; append '|TEAM' to disambiguate a shared name)."""
    cpt: str
    flex: List[str]
    label: Optional[str] = None


class ShowdownOptimizeRequest(BaseModel):
    players: List[ShowdownOptimizerPlayer]
    game_id: Optional[str] = None               # locates this game's parquet slice for aligned field scoring
    week: Optional[int] = None
    n_lineups: int = 20
    # When set, skip lineup generation entirely and just run these hand-built
    # lineups through the same field sim + EV/ITM/Top%/1st% scoring. The
    # "Lineup Lab" -- paste a lineup, see how it does.
    manual_lineups: Optional[List[ManualShowdownLineup]] = None
    # Max salary OUR lineups may use (2026-09-29: user-settable, <= DK's
    # $50k). Only constrains generation -- the synthetic field and the
    # over-cap flag always use DK's real SHOWDOWN_DK_SALARY_CAP.
    salary_cap: int = 50000
    # Min salary OUR lineups must spend (2026-10-04: user-settable, 0 = no
    # floor). Only constrains generation, same as salary_cap.
    min_salary: int = 0
    contest_type: str = 'top_heavy'             # cash, flat, top_heavy, extreme_top_heavy
    min_unique_players: int = 2                 # min differing players between any two of our lineups (of 6)
    # Ownership/dupe limits applied BEFORE portfolio selection (portfolio stage only): pool lineups
    # that break any of them are never eligible. None = limit off.
    max_dupe: Optional[float] = None            # max dupe_est (field size x product ownership)
    max_sum_own: Optional[float] = None         # max summed ownership % (CPT + 5 FLEX)
    min_one_in: Optional[float] = None          # product ownership must be rarer than 1 in X
    max_exposure: float = 0.5                   # cap on any player's total appearance rate
    cpt_max_exposure: float = 0.4              # tighter cap on any player's *captain* rate
    leverage_lambda: float = 0.0               # ownership penalty weight in the ILP objective
    entry_fee: float = 5.0
    total_entries: int = 50000
    paying_positions: int = 12000
    # See OptimizeRequest.max_entries -- same "not sourced from the frontend
    # yet, accepted so the ownership model can use it once it is" story.
    max_entries: Optional[float] = None
    payout_structure: Optional[List[PayoutTier]] = None
    # Conditional lineup re-scoring ("cheap" mode of the game-distribution
    # box-select): the raw 0-999 iteration ids GameDistribution.jsx's
    # drag-selection resolved to (see game_distribution.raw.iteration). When
    # set, both our lineup(s) AND the synthetic field are scored ONLY on
    # iterations from this set -- i.e. "given the game lands in this total /
    # margin box, how does this lineup do" -- by restricting where the aligned
    # trial draws come from, not by re-solving anything. Works with both
    # generated and manual_lineups.
    iteration_filter: Optional[List[int]] = None
    # Build minimums (2026-09-29): {away-team player count (1-5, captain
    # included): minimum FRACTION of lineups (0-1)}, e.g. {1: 0.15, 4: 0.30}
    # = at least 15% "1-5" and 30% "4-2" builds, the rest unconstrained.
    # Minimums only, never caps; lineups that land on a build naturally count
    # toward it. See _build_quotas / _pick_forced_build. Needs away_team to
    # know which side is "away". Ignored by the Lineup Lab.
    build_minimums: Optional[Dict[int, float]] = None
    away_team: Optional[str] = None
    # Per-lineup position caps (2026-10-05): the most defenses / kickers any
    # ONE of our lineups may hold, across all 6 slots (captain included).
    # max_dst_k caps DST + K together; max_dst / max_k cap each position on its
    # own (all three apply at once). None = no cap. Only constrains generation,
    # like salary_cap -- the Lineup Lab and the synthetic field are unaffected.
    max_dst_k: Optional[int] = None
    max_dst: Optional[int] = None
    max_k: Optional[int] = None
    # Three-step flow (2026-10-22): 'full' = legacy one-shot generate+grade
    # (also what the Lineup Lab uses); 'generate' = step 1, lineups only (no
    # contest, no field sim -- fast); 'portfolio' = step 3, `manual_lineups` is
    # the step-1 pool, scored against the picked contest, then
    # `portfolio_size` of them are chosen by `portfolio_objective`
    # (see portfolio_select.py) and the chosen set is graded as a portfolio.
    stage: str = 'full'
    # Step 1 draw width: multiplier on the correlated-noise draws that perturb
    # the objective before every solve. 0 = deterministic, 1 = the old
    # top-heavy width, higher = more varied cores.
    randomness: float = 1.0
    portfolio_size: int = 20
    portfolio_objective: str = 'top1'          # top1 | top01 | itm | ev


# DK's real Showdown salary cap. ShowdownOptimizeRequest.salary_cap is the
# user's (possibly lower) max for OUR lineups; the synthetic field is built at
# this real cap, since the field isn't bound by our self-imposed limit.
SHOWDOWN_DK_SALARY_CAP = 50000
# Most lineups a step-1 'generate' call may ask for.
SHOWDOWN_POOL_MAX = 3000
# Classic step-1 pool: max lineups per request, and the wall-clock budget for generating them.
CLASSIC_POOL_MAX = 3000
CLASSIC_GEN_SECONDS = 60.0
# Wall-clock cap on lineup generation (the rest of the request is cheap by comparison).
SHOWDOWN_GEN_SECONDS = 25.0


# Consecutive failed solves (for one forced build) before optimize_showdown
# gives up on that build's minimum and reports the shortfall -- a forced build
# can be genuinely infeasible (e.g. locks already put 3 players on one team, or
# exposure caps have used up that team's players).
BUILD_FORCE_MAX_FAILS = 6


def _build_quotas(build_minimums: Optional[Dict[int, float]], n_total: int) -> Dict[int, int]:
    """Turn build-minimum fractions into lineup counts.

    Inputs:  build_minimums -- {away_count (1-5): min fraction 0-1} from the
               request (None/empty -> no minimums); n_total -- lineups requested.
    Output:  {away_count: min lineup count}, zero entries dropped.
    Purpose: a minimum rounds UP (15% of 150 = 22.5 -> 23), since it's a
             floor. Raises ValueError on a bad key/fraction or when the
             rounded minimums need more lineups than requested (caller -> 400).
    """
    quotas: Dict[int, int] = {}
    for k, frac in (build_minimums or {}).items():
        k = int(k)
        if k < 1 or k > 5:
            raise ValueError(f'Build {k}-{6 - k} is not a legal showdown build (1-5 away players).')
        if frac is None or frac <= 0:
            continue
        if frac > 1:
            raise ValueError(f'Build {k}-{6 - k} minimum must be 0-100%.')
        # -1e-9 so float noise (0.3 * 10 = 3.0000000000000004) doesn't round up a whole lineup.
        q = int(math.ceil(frac * n_total - 1e-9))
        if q > 0:
            quotas[k] = q
    if sum(quotas.values()) > n_total:
        need = ', '.join(f'{k}-{6 - k}: {q}' for k, q in sorted(quotas.items(), reverse=True))
        raise ValueError(f'Build minimums need {sum(quotas.values())} lineups ({need}) '
                         f'but only {n_total} were requested.')
    return quotas


def _pick_forced_build(quotas: Dict[int, int], have: Dict[int, int], n_done: int,
                       n_total: int, given_up: set) -> Optional[int]:
    """Which build (if any) the NEXT lineup must be forced into.

    Inputs:  quotas   -- {away_count: min count} from _build_quotas;
             have     -- {away_count: lineups of that build generated so far}
                         (natural hits count, not just forced ones);
             n_done   -- lineups generated so far; n_total -- lineups requested;
             given_up -- builds abandoned as infeasible (never forced again).
    Output:  an away_count to force, or None = unconstrained solve.
    Purpose: spread forced lineups EVENLY through the run instead of
             front/back-loading them (the tail of a run has the tightest
             exposure caps + min-unique pressure, so a back-loaded quota gets
             the worst lineups). Build b "should" have quota_b * (n_done+1) /
             n_total lineups by the end of this step; if it's a full lineup
             behind that pace it gets forced (largest lag first). Separately,
             if the outstanding deficit has used up every remaining slot, the
             biggest deficit is forced regardless of pace -- guaranteeing the
             minimums are met whenever they're feasible.
    """
    open_def = {b: q - have.get(b, 0) for b, q in quotas.items()
                if b not in given_up and q - have.get(b, 0) > 0}
    if not open_def:
        return None
    remaining = n_total - n_done
    if sum(open_def.values()) >= remaining:
        return max(open_def, key=lambda b: (open_def[b], b))
    lag = {b: quotas[b] * (n_done + 1) / n_total - have.get(b, 0) for b in open_def}
    behind = {b: v for b, v in lag.items() if v >= 1.0}
    if behind:
        return max(behind, key=lambda b: (behind[b], b))
    return None


_DST_POS = frozenset({'DST', 'DEF', 'D/ST'})


def _dst_k_flags(players: list):
    """Inputs: players (showdown pool dicts with a 'pos'). Output: (is_dst, is_k),
    two parallel 0/1 int lists. Purpose: lets the solvers count defenses and
    kickers in a lineup without re-reading position strings in the hot loop."""
    is_dst = [1 if str(p.get('pos', '')).upper() in _DST_POS else 0 for p in players]
    is_k = [1 if str(p.get('pos', '')).upper() == 'K' else 0 for p in players]
    return is_dst, is_k


def _dst_k_within_caps(n_dst: int, n_k: int, max_dst_k: Optional[int],
                       max_dst: Optional[int], max_k: Optional[int]) -> bool:
    """True when a lineup holding n_dst defenses and n_k kickers respects all
    three caps (None = that cap is off)."""
    return ((max_dst_k is None or n_dst + n_k <= max_dst_k)
            and (max_dst is None or n_dst <= max_dst)
            and (max_k is None or n_k <= max_k))


_POPCNT16 = np.array([bin(i).count('1') for i in range(1 << 16)], dtype=np.uint8)


class _PriorTracker(list):
    """List of prior showdown lineups ({'cpt', 'flex'}) that also keeps running
    exposure counts and per-lineup player bitmasks, so _solve_showdown_fast
    doesn't rescan every prior lineup per player / per candidate on each of
    the (up to thousands of) solves in a pool build. Append as a normal list;
    sync() folds in whatever was appended since the last call."""

    def __init__(self, n_players: int):
        super().__init__()
        self.n_players = n_players
        self._seen = 0
        self.cnt_any = np.zeros(n_players, dtype=np.int64)
        self.cnt_cpt = np.zeros(n_players, dtype=np.int64)
        self._masks = np.zeros(64, dtype=np.uint64)

    def sync(self):
        for lu in self[self._seen:]:
            self.cnt_any[lu['cpt']] += 1
            self.cnt_cpt[lu['cpt']] += 1
            m = 1 << int(lu['cpt'])
            for i in lu['flex']:
                self.cnt_any[i] += 1
                m |= 1 << int(i)
            if self._seen >= len(self._masks):
                self._masks = np.concatenate([self._masks, np.zeros(len(self._masks), dtype=np.uint64)])
            self._masks[self._seen] = np.uint64(m)
            self._seen += 1

    def max_overlap(self, members) -> int:
        """Most players `members` (a set of pool indices) shares with any prior lineup."""
        if not self._seen:
            return 0
        m = np.uint64(sum(1 << int(i) for i in members))
        x = self._masks[:self._seen] & m
        pc = (_POPCNT16[x & np.uint64(0xFFFF)] + _POPCNT16[(x >> np.uint64(16)) & np.uint64(0xFFFF)]
              + _POPCNT16[(x >> np.uint64(32)) & np.uint64(0xFFFF)]
              + _POPCNT16[(x >> np.uint64(48)) & np.uint64(0xFFFF)])
        return int(pc.max())


def _solve_showdown_fast(
    players: list,
    draw_scores: np.ndarray,
    own_flex: np.ndarray,
    own_cpt: np.ndarray,
    leverage_lambda: float,
    salary_cap: int,
    prior_lineups: list,
    min_unique: int,
    max_exposure: float,
    cpt_max_exposure: float,
    n_total: int,
    locked_indices: set,
    locked_cpt_indices: set,
    excluded_indices: set,
    cpt_ineligible_indices: set = frozenset(),
    required_away: Optional[int] = None,
    away_team: Optional[str] = None,
    min_salary: int = 0,
    max_dst_k: Optional[int] = None,
    max_dst: Optional[int] = None,
    max_k: Optional[int] = None,
) -> Optional[dict]:
    """Pure-Python showdown solve (1 CPT + 5 FLEX). Replaces the per-draw CBC
    ILP: for a 12-26 player single-game pool the ILP's subprocess spawn +
    solve was 50ms-5s each and occasionally hung, dominating the endpoint.
    Per captain, an exact branch-and-bound over the 5 FLEX slots with a
    suffix-sum upper-bound prune (the same shape as
    solve_showdown_iteration) -- sub-millisecond for a pool this size, and
    it's the true optimum for the drawn objective, not an approximation.

    Objective per player: FLEX = draw - lambda*own_flex ; CPT = 1.5*draw -
    lambda*own_cpt (values may be negative when the leverage penalty bites).
    Honours lock / lock-as-captain / exclude, per-player and per-captain
    exposure caps vs `prior_lineups`, and min-unique (a player counts once
    whether CPT or FLEX). Also enforces DK's Showdown roster rule: the 6
    players must include at least one from EACH team (2026-09-28 -- was
    unenforced, so blowout-leaning draws could return an illegal one-team
    lineup). Returns {'cpt': idx, 'flex': [idx x5]} or None.

    `required_away` (2026-09-29, build minimums): when set, the lineup must
    have EXACTLY that many `away_team` players across all 6 slots (captain
    included) -- e.g. 4 forces a "4-2" build. Enforced as a count-feasibility
    prune inside the branch-and-bound (a partial pick that already has too
    many away players, or can't reach enough with the slots left, is cut).
    The value bound stays valid (it's a relaxation), so the result is still
    the exact optimum among lineups of that build. None = any build.

    `min_salary` (2026-10-04): the lineup's total salary (captain at 1.5x)
    must be at least this. Enforced as a leaf reject (the value bound stays a
    valid relaxation, so the result is still the exact optimum among legal
    lineups) plus a salary-reachability prune so a tight floor doesn't blow
    up to full enumeration. 0 = no floor.

    `max_dst_k` / `max_dst` / `max_k` (2026-10-05): per-lineup caps on how many
    defenses + kickers (combined), defenses, and kickers the 6 players may
    hold (captain included). Enforced as a feasibility cut on the captain +
    forced picks, then on every FLEX inclusion inside the branch-and-bound --
    the value bound stays a valid relaxation, so the result is still the exact
    optimum among legal lineups. None = that cap is off.
    """
    n = len(players)
    sal = np.array([p['salary'] for p in players], dtype=float)
    team = [p.get('team') for p in players]
    caps_on = max_dst_k is not None or max_dst is not None or max_k is not None
    is_dst, is_k = _dst_k_flags(players) if caps_on else (None, None)
    # A tiny salary term in the objective so that, all else near-equal, the
    # solver spends the cap (real showdown lineups do) -- ~0.5 value per $1k,
    # far below a real projection gap, just a tie-breaker toward studs. Keeps
    # the branch-and-bound's value-based pruning strong (a hard min-salary
    # leaf reject would gut the prune and blow up to full enumeration).
    flex_val = draw_scores - leverage_lambda * own_flex + 0.0005 * sal
    cpt_val = 1.5 * draw_scores - leverage_lambda * own_cpt + 0.00075 * sal

    tracker = prior_lineups if isinstance(prior_lineups, _PriorTracker) else None
    if tracker is not None:
        tracker.sync()
    over_total, over_cpt = set(), set()
    if n_total > 1:
        max_apps = max(1, int(np.ceil(max_exposure * n_total)))
        max_cpt_apps = max(1, int(np.ceil(cpt_max_exposure * n_total)))
        for i in range(n):
            if i in locked_indices or i in locked_cpt_indices:
                continue
            if tracker is not None:
                t, c = int(tracker.cnt_any[i]), int(tracker.cnt_cpt[i])
            else:
                t = sum(1 for lu in prior_lineups if i == lu['cpt'] or i in lu['flex'])
                c = sum(1 for lu in prior_lineups if i == lu['cpt'])
            if t >= max_apps:
                over_total.add(i)
            if c >= max_cpt_apps:
                over_cpt.add(i)

    is_away = [t == away_team for t in team] if required_away is not None else None

    prior_members = [] if tracker is not None else [{lu['cpt'], *lu['flex']} for lu in prior_lineups]
    max_shared = 6 - min_unique

    def _max_overlap(members):
        if tracker is not None:
            return tracker.max_overlap(members)
        return max((len(members & pm) for pm in prior_members), default=0)
    forced_flex = locked_indices - locked_cpt_indices

    if locked_cpt_indices:
        cpt_choices = [next(iter(locked_cpt_indices))]
    else:
        cpt_choices = [i for i in range(n)
                       if i not in excluded_indices and i not in over_total and i not in over_cpt
                       and i not in cpt_ineligible_indices
                       and sal[i] * 1.5 <= salary_cap]

    def _search():
        best = {'cpt': None, 'flex': None, 'val': -1e18}
        for cpt in cpt_choices:
            rem_budget = salary_cap - sal[cpt] * 1.5
            forced = [i for i in forced_flex if i != cpt]
            if any(i in excluded_indices for i in forced):
                continue
            forced_sal = sum(sal[i] for i in forced)
            if len(forced) > 5 or forced_sal > rem_budget:
                continue
            # DST/K caps: the captain + locked FLEX already count toward them.
            if caps_on:
                base_dst = is_dst[cpt] + sum(is_dst[i] for i in forced)
                base_k = is_k[cpt] + sum(is_k[i] for i in forced)
                if not _dst_k_within_caps(base_dst, base_k, max_dst_k, max_dst, max_k):
                    continue
            else:
                base_dst = base_k = 0

            cands = [i for i in range(n)
                     if i != cpt and i not in excluded_indices and i not in over_total
                     and i not in forced and sal[i] <= rem_budget]
            cands.sort(key=lambda i: -flex_val[i])
            nf = len(cands)
            need = 5 - len(forced)
            if nf < need:
                continue

            suffix = [0.0] * (nf + 1)
            # suffix_max_sal[i] = priciest salary among cands[i:], for the
            # min-salary reachability prune below.
            suffix_max_sal = [0.0] * (nf + 1)
            for i in range(nf - 1, -1, -1):
                suffix[i] = suffix[i + 1] + flex_val[cands[i]]
                suffix_max_sal[i] = max(suffix_max_sal[i + 1], sal[cands[i]])
            min_flex_sal = min_salary - sal[cpt] * 1.5  # FLEX (incl. forced) must total at least this

            forced_val = sum(flex_val[i] for i in forced)
            # One-team rule: if the captain + forced FLEX already span both
            # teams, any 5-flex is legal; otherwise the searched picks must
            # include at least one player from a different team.
            base_teams = {team[cpt], *(team[i] for i in forced)}
            needs_other = len(base_teams) < 2
            # Build constraint: how many more away players the 5-flex search
            # must add on top of the captain + forced FLEX (None = no constraint).
            if is_away is not None:
                away_need = required_away - is_away[cpt] - sum(is_away[i] for i in forced)
                if away_need < 0 or away_need > need:
                    continue  # this captain + locks can't make the required build
            else:
                away_need = None
            # Pure value-optimal 5-flex for this captain -- NO min-unique
            # check in the loop (that would kill the prune and blow up to
            # full enumeration); checked once, after, on the finished lineup.
            local = {'val': -1e18, 'set': None}

            def dfs(idx, count, cur_sal, cur_val, chosen, n_away, n_dst, n_k):
                if away_need is not None:
                    # too many away already, or too few slots left to reach the count
                    if n_away > away_need or n_away + (need - count) < away_need:
                        return
                if count == need:
                    if needs_other and all(team[i] in base_teams for i in chosen):
                        return  # one-team lineup -- illegal on DK
                    if min_salary and cur_sal < min_flex_sal:
                        return  # under the user's salary floor
                    total = cur_val + forced_val
                    if total > local['val']:
                        local['val'] = total
                        local['set'] = list(chosen)
                    return
                if idx >= nf or count + (nf - idx) < need:
                    return
                # Upper bound = the best (need - count) values still available
                # (cands is sorted desc). Was the sum of ALL remaining values,
                # which undershoots -- and wrongly prunes -- whenever the tail
                # holds negative values (leverage penalty, negative DK scores).
                k = need - count
                if cur_val + (suffix[idx] - suffix[idx + k]) + forced_val <= local['val']:
                    return
                # Salary floor unreachable even filling every open slot with
                # the priciest remaining player -> cut.
                if min_salary and cur_sal + k * suffix_max_sal[idx] < min_flex_sal:
                    return
                ci = cands[idx]
                if cur_sal + sal[ci] <= rem_budget and (
                        not caps_on or _dst_k_within_caps(n_dst + is_dst[ci], n_k + is_k[ci],
                                                          max_dst_k, max_dst, max_k)):
                    chosen.append(ci)
                    dfs(idx + 1, count + 1, cur_sal + sal[ci], cur_val + flex_val[ci], chosen,
                        n_away + (1 if is_away is not None and is_away[ci] else 0),
                        n_dst + (is_dst[ci] if caps_on else 0), n_k + (is_k[ci] if caps_on else 0))
                    chosen.pop()
                dfs(idx + 1, count, cur_sal, cur_val, chosen, n_away, n_dst, n_k)

            dfs(0, 0, forced_sal, 0.0, [], 0, base_dst, base_k)
            if local['set'] is None:
                continue
            val = cpt_val[cpt] + local['val']
            if val <= best['val']:
                continue
            # Min-unique: checked once on this captain's best set. A captain
            # whose best set overlaps a prior lineup is skipped -- and if EVERY
            # captain is skipped we return None rather than a near-duplicate
            # (the caller redraws; it used to return the best overlapping
            # lineup, which on a big pool meant exact repeats).
            members = {cpt, *forced, *local['set']}
            if _max_overlap(members) <= max_shared:
                best = {'cpt': cpt, 'flex': sorted([*forced, *local['set']]), 'val': val}
        return best

    best = _search()
    if best is None or best['cpt'] is None:
        return None
    return {'cpt': best['cpt'], 'flex': best['flex']}


def _solve_showdown_ilp(
    players: list,
    draw_scores: np.ndarray,
    own_flex: np.ndarray,
    own_cpt: np.ndarray,
    leverage_lambda: float,
    salary_cap: int,
    prior_lineups: list,
    min_unique: int,
    max_exposure: float,
    cpt_max_exposure: float,
    n_total: int,
    locked_indices: set,
    locked_cpt_indices: set,
    excluded_indices: set,
    min_salary: int = 0,
    max_dst_k: Optional[int] = None,
    max_dst: Optional[int] = None,
    max_k: Optional[int] = None,
) -> Optional[dict]:
    """Solve one showdown lineup (1 CPT + 5 FLEX) for a given score draw.

    Objective per player:
        FLEX: draw_i            - leverage_lambda * own_flex_i
        CPT : 1.5 * draw_i      - leverage_lambda * own_cpt_i
    Returns {'cpt': idx, 'flex': [idx x5]} or None if infeasible.
    """
    n = len(players)
    prob = pulp.LpProblem('Showdown_Lineup', pulp.LpMaximize)
    c = [pulp.LpVariable(f'c_{i}', cat='Binary') for i in range(n)]  # captain
    f = [pulp.LpVariable(f'f_{i}', cat='Binary') for i in range(n)]  # flex

    prob += pulp.lpSum(
        (1.5 * draw_scores[i] - leverage_lambda * own_cpt[i]) * c[i]
        + (draw_scores[i] - leverage_lambda * own_flex[i]) * f[i]
        for i in range(n)
    )

    prob += pulp.lpSum(c) == 1
    prob += pulp.lpSum(f) == 5
    for i in range(n):
        prob += c[i] + f[i] <= 1                     # a player fills at most one slot
    prob += pulp.lpSum(1.5 * players[i]['salary'] * c[i] + players[i]['salary'] * f[i]
                       for i in range(n)) <= salary_cap
    if min_salary:
        prob += pulp.lpSum(1.5 * players[i]['salary'] * c[i] + players[i]['salary'] * f[i]
                           for i in range(n)) >= min_salary

    # Per-lineup DST/K caps (captain slot counts too) -- see _solve_showdown_fast.
    if max_dst_k is not None or max_dst is not None or max_k is not None:
        dst_f, k_f = _dst_k_flags(players)
        dst_sum = pulp.lpSum((c[i] + f[i]) for i in range(n) if dst_f[i])
        k_sum = pulp.lpSum((c[i] + f[i]) for i in range(n) if k_f[i])
        if max_dst_k is not None:
            prob += dst_sum + k_sum <= max_dst_k
        if max_dst is not None:
            prob += dst_sum <= max_dst
        if max_k is not None:
            prob += k_sum <= max_k

    for i in excluded_indices:
        if i < n:
            prob += c[i] == 0
            prob += f[i] == 0
    for i in locked_indices:
        if i < n and i not in locked_cpt_indices:
            prob += c[i] + f[i] == 1
    for i in locked_cpt_indices:
        if i < n:
            prob += c[i] == 1

    # Exposure caps (skip locked players). Appearances counted from prior lineups.
    if n_total > 1:
        max_apps = max(1, int(np.ceil(max_exposure * n_total)))
        max_cpt_apps = max(1, int(np.ceil(cpt_max_exposure * n_total)))
        for i in range(n):
            if i in locked_indices or i in locked_cpt_indices:
                continue
            total_apps = sum(1 for lu in prior_lineups if i == lu['cpt'] or i in lu['flex'])
            cpt_apps = sum(1 for lu in prior_lineups if i == lu['cpt'])
            if total_apps >= max_apps:
                prob += c[i] + f[i] == 0
            if cpt_apps >= max_cpt_apps:
                prob += c[i] == 0

    # Min-unique vs each prior lineup: a player counts once whether CPT or FLEX.
    max_shared = 6 - min_unique
    for lu in prior_lineups:
        members = [lu['cpt']] + list(lu['flex'])
        prob += pulp.lpSum(c[i] + f[i] for i in members) <= max_shared

    try:
        prob.solve(pulp.PULP_CBC_CMD(msg=0, timeLimit=5))
    except pulp.PulpSolverError:
        # CBC can transiently fail to spawn its subprocess under heavy machine
        # load -- treat as "no solution this draw" so one bad draw drops a
        # lineup attempt instead of 500ing the whole request.
        return None
    if prob.status != 1:
        return None
    cpt_sel = [i for i in range(n) if pulp.value(c[i]) and pulp.value(c[i]) > 0.5]
    flex_sel = [i for i in range(n) if pulp.value(f[i]) and pulp.value(f[i]) > 0.5]
    if len(cpt_sel) != 1 or len(flex_sel) != 5:
        return None
    return {'cpt': cpt_sel[0], 'flex': sorted(flex_sel)}


def _assign_showdown_slots(sol: dict, players: list) -> list:
    """CPT first, then FLEX by projection desc. Each slot dict carries the
    slot-adjusted salary/projection so downstream math and display don't
    have to remember the 1.5x rule."""
    out = []
    cp = players[sol['cpt']]
    out.append({**cp, 'slot': 'CPT', 'player_idx': sol['cpt'],
                'slot_salary': int(round(cp['salary'] * 1.5)),
                'slot_projection': round(cp['projection'] * 1.5, 2)})
    for i in sorted(sol['flex'], key=lambda j: -players[j]['projection']):
        p = players[i]
        out.append({**p, 'slot': 'FLEX', 'player_idx': i,
                    'slot_salary': int(p['salary']),
                    'slot_projection': round(p['projection'], 2)})
    return out


def _synthesize_kicker_scores(game_id: str, team: str, week: Optional[int] = None) -> Optional[np.ndarray]:
    """Back out a team kicker's DK fantasy line per sim iteration from the
    cached game + player parquet, since the engine models no kickers.

    `week`, when given and that week has been DFS-simmed, sources the game +
    player slices from data/interim/dfs_week_{N}_*.parquet instead of the
    season-long cache -- the SAME sim the Game Read box-select's iteration
    ids and /api/optimize_showdown's aligned draws index into. Without it
    the kicker line came from a different sim than every other player, so
    its iteration i had nothing to do with anyone else's iteration i
    (2026-09-25 fix, found while wiring conditioned projections).

    Per iteration i:
        team_tds  = sum of that team's players' (rTD + recTD + def_td) at i
        team_pts  = away_score[i] or home_score[i] for `team`
        xp_made   = team_tds            (assume all PATs kicked & made)
        fg_made   = max(0, round((team_pts - 7*team_tds) / 3))
        dk_score  = 3.5*fg_made + 1.0*xp_made      (3.5 ~ blended FG value
                    incl. the DK 40-49 (+1) / 50+ (+2) distance bonuses)

    Returns a per-iteration np.ndarray aligned to the parquet's iteration
    order, or None if the game isn't in cache.
    """
    game_df = players_df = None
    if week is not None:
        dfs_by_game = _get_dfs_week_by_game_id(week)
        if dfs_by_game and game_id in dfs_by_game:
            game_df, players_df = dfs_by_game[game_id]
    if game_df is None or players_df is None:
        game_df = GAMES_BY_GAME_ID.get(game_id)
        players_df = PLAYERS_BY_GAME_ID.get(game_id)
    if game_df is None or players_df is None or game_df.empty:
        return None
    g = game_df.sort_values('iteration')
    if str(g.iloc[0]['away_team']) == team:
        team_pts = g['away_score'].values.astype(float)
    elif str(g.iloc[0]['home_team']) == team:
        team_pts = g['home_score'].values.astype(float)
    else:
        return None

    tp = players_df[players_df['Team'] == team]
    td_cols = [c for c in ('rTD', 'recTD', 'def_td') if c in tp.columns]
    if not td_cols:
        return None
    tds_by_iter = tp.groupby('iteration')[td_cols].sum().sum(axis=1)
    tds = tds_by_iter.reindex(g['iteration'].values, fill_value=0.0).values.astype(float)

    n = min(len(team_pts), len(tds))
    team_pts, tds = team_pts[:n], tds[:n]
    fg_made = np.maximum(0.0, np.round((team_pts - 7.0 * tds) / 3.0))
    return 3.5 * fg_made + 1.0 * tds


# solve_showdown_iteration (src/nfl_sim/optimizer.py) is an exact branch-and-
# bound solve, not the MILP solve_optimal_lineup_milp uses for Classic --
# ~15-25ms/iteration against a real ~30-40-player Showdown pool (measured
# 2026-09-17; a naive synthetic/uniform-score benchmark is ~10x slower since
# it defeats the score-based pruning real, skewed DK scores get for free).
# 300 iterations keeps a live /showdown_prep recompute (including a fresh
# Game-Read scenario pick) in the same few-second range as the page's other
# "Load DK Salaries"-style waits, without the multi-minute cost a full
# 1,000-10,000-iteration solve would take synchronously on a request.
SHOWDOWN_OPTIMAL_SAMPLE_CAP = 300


def _compute_showdown_optimal_rates(
    game_id: Optional[str], week: Optional[int],
    player_keys: List[Tuple[str, str]], salary_by_key: Dict[Tuple[str, str], Optional[int]],
    iteration_filter: Optional[List[int]] = None,
) -> Dict[Tuple[str, str], Dict[str, float]]:
    """True per-iteration Showdown-optimal captain/FLEX rates for one game:
    solve_showdown_iteration against a sample of that game's REAL simulated
    iterations -- not the 2-iteration guess /api/week_sim_results' bulk
    week-prepopulation settles for (optimizer_sample_cap=2, chosen there to
    keep a whole-week prepopulation fast; see that request's own comment).
    Prefers the DFS-week-specific sim (real current-week injuries/roster),
    same preference run_simulation() applies, falling back to the season-long
    cache. `iteration_filter`, when given (a Game-Read box-select), scopes
    the solve to just that iteration subset, so re-picking a scenario
    produces real rates conditioned on it rather than the whole season.

    Kickers are out of scope -- the engine models no kicker plays at all (see
    _synthesize_kicker_scores' docstring), so there is no real per-iteration
    kicker score series to solve against; callers should exclude pos == 'K'
    from `player_keys`.
    """
    if not game_id or not player_keys:
        return {}
    wp = _get_dfs_week_players(week) if week else None
    if wp is None or wp.empty:
        wp = ALL_PLAYERS_CACHED
    if wp is None or wp.empty:
        return {}
    g = wp[wp["game_id"] == game_id]
    if iteration_filter:
        allowed = {int(i) for i in iteration_filter}
        g = g[g["iteration"].isin(allowed)]
    if g.empty:
        return {}

    unique_iterations = g["iteration"].unique()
    if len(unique_iterations) > SHOWDOWN_OPTIMAL_SAMPLE_CAP:
        step = len(unique_iterations) // SHOWDOWN_OPTIMAL_SAMPLE_CAP
        unique_iterations = unique_iterations[::step][:SHOWDOWN_OPTIMAL_SAMPLE_CAP]
    if len(unique_iterations) == 0:
        return {}

    from src.nfl_sim.optimizer import solve_showdown_iteration
    salaries_arr = np.array([salary_by_key.get(pk) or 0 for pk in player_keys])
    sub = g[g["iteration"].isin(unique_iterations)]
    pivot = sub.pivot_table(index="iteration", columns=["Player", "Team"],
                             values="dk_score", fill_value=0.0)

    cpt_counts: Dict[Tuple[str, str], int] = {}
    flex_counts: Dict[Tuple[str, str], int] = {}
    solved = 0
    for it in unique_iterations:
        if it not in pivot.index:
            continue
        row = pivot.loc[it]
        scores = np.array([row[pk] if pk in row.index else 0.0 for pk in player_keys])
        lineup = solve_showdown_iteration(player_keys, salaries_arr, scores,
                                          teams=[pk[1] for pk in player_keys])
        if not lineup:
            continue
        solved += 1
        cpt_counts[lineup[0]] = cpt_counts.get(lineup[0], 0) + 1
        for flex_pk in lineup[1:]:
            flex_counts[flex_pk] = flex_counts.get(flex_pk, 0) + 1

    if solved == 0:
        return {}
    return {
        pk: {
            "optimal_cpt_pct": round(100.0 * cpt_counts.get(pk, 0) / solved, 2),
            "optimal_flex_pct": round(100.0 * flex_counts.get(pk, 0) / solved, 2),
        }
        for pk in player_keys
    }


def _compute_conditioned_distributions(
    game_id: Optional[str], week: Optional[int],
    players: List[dict], iteration_filter: List[int],
) -> Tuple[Dict[Tuple[str, str], Dict[str, Any]], int]:
    """Per-player DK-score distribution restricted to a Game-Read scenario.

    Inputs:
        game_id / week     -- locate the game's per-iteration player slice
                              (DFS-week parquet preferred, season cache
                              fallback -- same preference as
                              _compute_showdown_optimal_rates, so the
                              iteration ids mean the same thing).
        players            -- pool dicts with 'name', 'team', 'pos'.
        iteration_filter   -- the box-selected iteration ids.
    Outputs:
        ({(name, team): {projection, p85, ceiling, dk_pcts_all}}, n_iterations)
        -- projection = P50, ceiling = P95, dk_pcts_all = 101-point curve,
        all over ONLY the filtered iterations. Consumed by showdown_prep ->
        the Showdown pool, so the solver objective reflects the read.
    Purpose:
        The Game Read used to condition only lineup SCORING (aligned draws)
        and Opt CPT/FLEX%; the pool's projections stayed unconditioned, so
        the solver still built for the average game. This is the missing
        half. Pure filter + percentile over data already in memory -- no
        re-sim, well under a second for 10k iterations.

    Matching: exact (Player, Team) first, then (Team, Pos) -- the DST rows
    are named "Defense" in the parquet, and a 2-team game makes (team, pos)
    unique for DST (same fallback /api/optimize_showdown's trial_map uses).
    Kickers are handled via _synthesize_kicker_scores (engine has no kicker
    rows); a filtered id beyond a kicker array's length is dropped.
    """
    if not game_id or not iteration_filter:
        return {}, 0
    wp = _get_dfs_week_players(week) if week else None
    if wp is None or wp.empty:
        wp = ALL_PLAYERS_CACHED
    if wp is None or wp.empty:
        return {}, 0
    g = wp[wp["game_id"] == game_id]
    if g.empty:
        return {}, 0
    allowed = np.array(sorted({int(i) for i in iteration_filter}))
    g = g[g["iteration"].isin(allowed)]
    n_iter = int(g["iteration"].nunique())
    if n_iter == 0:
        return {}, 0

    q = np.linspace(0, 100, 101)
    by_name: Dict[Tuple[str, str], np.ndarray] = {}
    by_teampos: Dict[Tuple[str, str], np.ndarray] = {}
    for (pl, tm, ps), grp in g.groupby(["Player", "Team", "Pos"]):
        # reindex onto the full filtered set: a missing row = 0 pts that sim
        arr = grp.set_index("iteration")["dk_score"].reindex(allowed, fill_value=0.0).values
        by_name[(str(pl), str(tm))] = arr
        by_teampos[(str(tm), str(ps))] = arr

    def _summ(arr: np.ndarray) -> Dict[str, Any]:
        pcts = np.percentile(arr, q)
        return {
            "projection": round(float(pcts[50]), 1),
            "p85": round(float(pcts[85]), 1),
            "ceiling": round(float(pcts[95]), 1),
            "dk_pcts_all": pcts.round(2).tolist(),
        }

    out: Dict[Tuple[str, str], Dict[str, Any]] = {}
    for p in players:
        key = (p["name"], p["team"])
        if p.get("pos") == "K":
            karr = _synthesize_kicker_scores(game_id, p["team"], week=week)
            if karr is None:
                continue
            idx = allowed[allowed < len(karr)]
            if len(idx):
                out[key] = _summ(karr[idx])
            continue
        arr = by_name.get(key)
        # Same one-per-team rule as /api/optimize_showdown's draws.
        if arr is None and p.get("pos") == "DST":
            arr = by_teampos.get((p["team"], "DST"))
        if arr is not None:
            out[key] = _summ(arr)
    return out, n_iter


SHOWDOWN_FALLBACK_MAX_UNSPENT = 3000  # fallback opponent draw only, see _build_showdown_field


def _build_showdown_field(
    players: list, salary_cap: int, n_field: int, seed: Optional[int] = None
) -> list:
    """FALLBACK synthetic showdown field, used only when the field model
    (showdown_field_model.sample_field) can't be built. `n_field` lineups, each
    {'cpt': idx, 'flex': [idx x5]}: CPT drawn from cpt_ownership_pct, FLEX
    from ownership_pct, rejection-sampled against the salary cap and DK's
    one-player-from-each-team rule (both always enforced -- neither can be
    broken in a real entry), keeping lineups that use at least
    cap - SHOWDOWN_FALLBACK_MAX_UNSPENT. Even so it is weaker than a real
    field (about 3 points per lineup on finished slates; 10+ with no floor).
    The floor is dropped after n_field*10 attempts so a cheap pool still
    fills."""
    rng = np.random.default_rng(seed)
    n = len(players)
    idxs = np.arange(n)
    cpt_w = np.array([max(0.01, p.get('cpt_ownership_pct') or 0.5) for p in players], dtype=float)
    cpt_w = cpt_w / cpt_w.sum()
    flex_w = np.array([max(0.01, p.get('ownership_pct') or 0.5) for p in players], dtype=float)
    sal = np.array([p['salary'] for p in players], dtype=float)

    field = []
    attempts = 0
    while len(field) < n_field and attempts < n_field * 20:
        attempts += 1
        cpt = int(rng.choice(idxs, p=cpt_w))
        remaining = [j for j in idxs if j != cpt]
        w = flex_w[remaining] / flex_w[remaining].sum()
        flex = rng.choice(remaining, size=5, replace=False, p=w).tolist()
        if len({players[j].get('team') for j in [cpt, *flex]}) < 2:
            continue  # one-team lineup -- illegal on DK
        total = sal[cpt] * 1.5 + sal[flex].sum()
        if total > salary_cap:
            continue  # over the cap -- illegal on DK
        if total < salary_cap - SHOWDOWN_FALLBACK_MAX_UNSPENT and attempts <= n_field * 10:
            continue  # real entries almost never leave this much unspent
        field.append({'cpt': cpt, 'flex': sorted(flex)})
    return field


@app.post('/api/showdown_prep')
def showdown_prep(req: ShowdownPrepRequest):
    """Pre-compute the three things the showdown pool needs that the raw sim
    doesn't give it, so the Player Pool table can show them before any
    optimize run (same idea as the classic optimizer pre-populating
    `ownership_proj` from the weekly sim):

      1. Real per-iteration Showdown-optimal captain/FLEX rates, but ONLY
         when req.iteration_filter (a Game-Read scenario) is set --
         _compute_showdown_optimal_rates re-solves against just that
         iteration subset and overwrites the client's optimal_cpt_pct/
         optimal_flex_pct with it. With no scenario, the client's own values
         are trusted as-is: they already come from a real, near-exhaustive
         solve (optimizer_sample_cap=1000, no sub-sampling) baked into the
         weekly sim or a "Run Engine" rerun, so there's nothing to gain by
         paying for the same unconditioned solve again on every pool load.
      2. Modelled FLEX + CPT ownership for every player
         (_compute_showdown_ownership -- value core + the real optimal-
         CPT/FLEX rates from step 1 as a chalk proxy + a Vegas nudge).
         Players that already carry a hand override keep it.
      3. A synthetic per-iteration line for each kicker (pos 'K') off the
         game's team score + TD count (_synthesize_kicker_scores), returned
         as projection / ceiling / a 101-pt dk_pcts_all so the kicker slots
         into the pool and the optimizer's field sim like any other player.

    Response: {"players": [{name, team, pos, ownership_pct, cpt_ownership_pct,
               optimal_cpt_pct, optimal_flex_pct, projection?, ceiling?,
               dk_pcts_all?}], "kicker_source": str}
    """
    game_id = req.game_id
    if not game_id and req.away_team and req.home_team:
        for gid, gdf in GAMES_BY_GAME_ID.items():
            if gdf.empty:
                continue
            r0 = gdf.iloc[0]
            if {str(r0['away_team']), str(r0['home_team'])} == {req.away_team, req.home_team}:
                game_id = gid
                break

    # ShowdownPrepRequest carries no week field -- game_id is
    # "{year}_{week:02d}_{away}_{home}" (e.g. "2026_01_DEN_KC"), so pull it
    # from there for the trained ownership model's Vegas/slate-size lookups.
    week = None
    if game_id:
        try:
            week = int(game_id.split('_')[1])
        except (IndexError, ValueError):
            pass

    # Per-team implied points from the sim's own mean score (Vegas proxy).
    # Prefers the DFS-week parquet -- the same sim the pool's projections,
    # optimal rates and kicker lines come from -- falling back to the
    # season-long "everyone healthy" cache only if the week isn't DFS-simmed.
    # (2026-09-28: used to read GAMES_BY_GAME_ID unconditionally, so a
    # roster edit + resim_games_2026.py moved every projection but not the
    # ownership model's implied totals -- PHI@CHI wk3: 24.4/23.0 season-long
    # vs. 26.9/21.2 in the actual DFS sim.)
    implied_by_team: Dict[str, float] = {}
    gdf = None
    if game_id and week is not None:
        dfs_by_game = _get_dfs_week_by_game_id(week)
        if dfs_by_game and game_id in dfs_by_game:
            gdf = dfs_by_game[game_id][0]  # (games_df_slice, players_df_slice)
    if gdf is None and game_id:
        gdf = GAMES_BY_GAME_ID.get(game_id)
    if gdf is not None and not gdf.empty:
        r0 = gdf.iloc[0]
        implied_by_team[str(r0['away_team'])] = float(gdf['away_score'].mean())
        implied_by_team[str(r0['home_team'])] = float(gdf['home_score'].mean())

    pool = []
    kicker_source = 'none'
    for p in req.players:
        d = p.dict()
        d['implied_total'] = implied_by_team.get(p.team)
        if p.pos == 'K':
            karr = _synthesize_kicker_scores(game_id, p.team, week=week) if game_id else None
            if karr is not None and len(karr) >= 100:
                kicker_source = 'game_script'
                pcts = np.percentile(karr, np.linspace(0, 100, 101)).round(2).tolist()
                d['projection'] = round(float(np.percentile(karr, 50)), 1)
                d['_ceiling'] = round(float(np.percentile(karr, 95)), 1)
                d['_dk_pcts_all'] = pcts
            elif not d.get('projection'):
                d['projection'] = 8.0  # last-resort flat default
        pool.append(d)

    # Only re-solve here when a Game-Read scenario is actually active. The
    # UNCONDITIONED optimal_cpt_pct/optimal_flex_pct the client sent already
    # come from a real, near-exhaustive solve baked into the weekly sim
    # (see _compute_one_game's optimizer_sample_cap=1000, a full solve with
    # no sub-sampling) or a "Run Engine" single-game rerun (same field's
    # default, 1,000) -- Cam's call 2026-09-17: precompute it properly once
    # rather than re-solving the same unconditioned answer on every pool
    # load. A scenario pick, though, can't be precomputed (it's chosen at
    # browse time), so that case still needs a fresh, scenario-scoped solve.
    #
    # The conditioned rates (and projections, below) are kept in their own
    # dicts and only applied to the RESPONSE, never to `pool` before the
    # ownership model runs. Cam's call 2026-09-25: ownership stays fully
    # fixed to the unconditioned read -- it's a forecast of what the FIELD
    # (ETR/RTS-driven) will play, and the field doesn't know our Game Read.
    # Before this, the conditioned Opt CPT/FLEX% leaked into the model's
    # chalk-proxy feature and moved ownership with every box-select.
    cond_rates: Dict[Tuple[str, str], Dict[str, float]] = {}
    cond_dists: Dict[Tuple[str, str], Dict[str, Any]] = {}
    cond_n = 0
    if req.iteration_filter:
        player_keys = [(d['name'], d['team']) for d in pool if d['pos'] != 'K']
        salary_by_key = {(d['name'], d['team']): d.get('salary') for d in pool}
        cond_rates = _compute_showdown_optimal_rates(
            game_id, week, player_keys, salary_by_key, iteration_filter=req.iteration_filter
        )
        cond_dists, cond_n = _compute_conditioned_distributions(
            game_id, week, pool, req.iteration_filter
        )

    # zlib.crc32, not Python's builtin hash() -- hash() is randomized per
    # process (PYTHONHASHSEED), so the "deterministic" seed used to only
    # hold within one server run, not across restarts.
    predict_showdown_ownership(
        pool, week=week, seed=(zlib.crc32((game_id or 'sd').encode()) & 0xffffffff),
        contest={"field_size": req.field_size, "entry_fee": req.entry_fee, "max_entries": req.max_entries})

    out = []
    for d in pool:
        key = (d['name'], d['team'])
        row = {
            'name': d['name'], 'team': d['team'], 'pos': d['pos'],
            'ownership_pct': d.get('ownership_pct'),
            'cpt_ownership_pct': d.get('cpt_ownership_pct'),
            'optimal_cpt_pct': d.get('optimal_cpt_pct'),
            'optimal_flex_pct': d.get('optimal_flex_pct'),
            'ownership_source': d.get('ownership_source'),  # "model" | "heuristic"
        }
        if d['pos'] == 'K':
            row['projection'] = d.get('projection')
            row['ceiling'] = d.get('_ceiling')
            row['dk_pcts_all'] = d.get('_dk_pcts_all')
        if req.iteration_filter:
            rates = cond_rates.get(key)
            if rates:
                row['optimal_cpt_pct'] = rates['optimal_cpt_pct']
                row['optimal_flex_pct'] = rates['optimal_flex_pct']
            elif d['pos'] != 'K':
                # No real rate resolved (e.g. this game has no cached sim
                # data at all) -- 0 rather than the client's stale guess, so
                # a UI showing "0%" here is an honest "couldn't compute",
                # not a leftover sample from a different (unconditioned)
                # scenario.
                row['optimal_cpt_pct'] = 0.0
                row['optimal_flex_pct'] = 0.0
            # Scenario-conditioned distribution (P50 / P85 / P95 / 101-pt curve).
            # The client treats these as the new sim baseline for the pool.
            dist = cond_dists.get(key)
            if dist:
                row['cond_projection'] = dist['projection']
                row['cond_p85'] = dist['p85']
                row['cond_ceiling'] = dist['ceiling']
                row['cond_dk_pcts_all'] = dist['dk_pcts_all']
        out.append(row)
    return {'players': out, 'game_id': game_id, 'kicker_source': kicker_source,
            'conditioned_n': cond_n if req.iteration_filter else None}


_SHOWDOWN_OPT_LOCK = threading.Lock()


@app.post('/api/optimize_showdown')
def _optimize_showdown_endpoint(req: ShowdownOptimizeRequest):
    """Serialise showdown-optimize requests. The body is CPU-bound pure
    Python (~1s); without this, a burst of duplicate/retry requests (e.g.
    a page reload while one is in flight) all run at once in the anyio
    threadpool, GIL-thrash each other to a near-standstill, and pile up.
    One at a time: the loser waits a beat, then computes its own (fast)."""
    with _SHOWDOWN_OPT_LOCK:
        return optimize_showdown(req)


def optimize_showdown(req: ShowdownOptimizeRequest):
    """Generate N showdown lineups: pure-Python showdown solve + correlated
    stochastic draws + leverage-lambda ownership penalty, then full field-sim
    EV/ITM/Top%/portfolio metrics (shared with /api/optimize)."""

    manual = req.manual_lineups or None
    # For the Lineup Lab, keep every player in the pool (an excluded flag is a
    # generation constraint, not a "this player can't score" statement) so a
    # hand lineup can reference anyone.
    active = [p.dict() for p in req.players] if manual else [p.dict() for p in req.players if not p.excluded]
    if len(active) < 6:
        raise HTTPException(status_code=400, detail='Need at least 6 players in the pool for a showdown lineup.')
    if not (0 < req.salary_cap <= SHOWDOWN_DK_SALARY_CAP):
        raise HTTPException(status_code=400,
                            detail=f'Max salary must be between $1 and ${SHOWDOWN_DK_SALARY_CAP:,} (the DK cap).')
    if not (0 <= req.min_salary <= req.salary_cap):
        raise HTTPException(status_code=400,
                            detail=f'Min salary must be between $0 and the max salary (${req.salary_cap:,}).')
    for _cap_name, _cap in (('Max DST+K', req.max_dst_k), ('Max DST', req.max_dst), ('Max K', req.max_k)):
        if _cap is not None and not (0 <= _cap <= 6):
            raise HTTPException(status_code=400, detail=f'{_cap_name} must be between 0 and 6 (or blank for no limit).')

    # Deterministic ownership seed from pool content (same pool -> same
    # numbers -> comparable EV), same rationale as /api/optimize.
    seed_str = "|".join(
        f"{p['name']}:{p['team']}:{p['salary']}:{p['projection']}"
        for p in sorted(active, key=lambda p: (p['name'], p['team']))
    )
    own_seed = int(hashlib.md5(seed_str.encode()).hexdigest(), 16) % (2**32)
    # Contest-aware segmentation (2026-09-22) -- see the identical comment on
    # /api/optimize's predict_classic_ownership call; entry_fee/total_entries
    # are real values already sent by this endpoint's caller, max_entries
    # isn't tracked by the frontend yet so stays None until that's built.
    active = predict_showdown_ownership(
        active, week=req.week, seed=own_seed,
        contest={"field_size": req.total_entries, "entry_fee": req.entry_fee, "max_entries": req.max_entries})

    n = len(active)
    projections = np.array([p['projection'] for p in active], dtype=float)
    ilp_scores = np.array([
        p['gpp_projection'] if p.get('gpp_projection') is not None else p['projection']
        for p in active
    ], dtype=float)
    own_flex = np.array([p.get('ownership_pct') or 0.5 for p in active], dtype=float)
    own_cpt = np.array([p.get('cpt_ownership_pct') or 0.5 for p in active], dtype=float)

    # σ from percentile spread when available, else 35% of projection.
    std_devs = []
    for p in active:
        pcts = p.get('dk_pcts_all')
        if pcts and len(pcts) == 101:
            std_devs.append(max(0.5, (pcts[75] - pcts[25]) / 1.35))
        else:
            std_devs.append(max(0.5, p['projection'] * 0.35))
    std_devs = np.array(std_devs)

    rho = _build_correlation_matrix(active)
    D = np.diag(std_devs)
    cov = _nearest_positive_definite(D @ rho @ D)
    try:
        L = np.linalg.cholesky(cov)
    except np.linalg.LinAlgError:
        L = np.diag(std_devs)

    WIDTH = {'cash': 0.0, 'flat': 0.6, 'top_heavy': 1.0, 'extreme_top_heavy': 1.4}
    if req.stage == 'generate':
        # Step 1 has no contest yet: width comes from the user's randomness
        # knob, and 'cash' no longer collapses the request to one lineup.
        width_mult = max(0.0, float(req.randomness))
        req_n = max(1, min(req.n_lineups, SHOWDOWN_POOL_MAX))
    else:
        width_mult = WIDTH.get(req.contest_type, 1.0)
        req_n = 1 if req.contest_type == 'cash' else min(req.n_lineups, 1000)

    locked_indices = {i for i, p in enumerate(active) if p.get('locked') or p.get('locked_cpt')}
    locked_cpt_indices = {i for i, p in enumerate(active) if p.get('locked_cpt')}
    if len(locked_cpt_indices) > 1:
        raise HTTPException(status_code=400, detail='Only one player can be locked as captain.')
    # cpt_eligible defaults True; locking a player as captain overrides an
    # accidental cpt_eligible=False on that same player rather than fighting it.
    cpt_ineligible_indices = {i for i, p in enumerate(active)
                               if p.get('cpt_eligible') is False and i not in locked_cpt_indices}
    if not manual and len(cpt_ineligible_indices) >= n:
        raise HTTPException(status_code=400, detail='At least one player must be eligible for the captain pool.')

    # Build minimums -> lineup-count quotas (see _build_quotas). Lab ignores them.
    build_quotas: Dict[int, int] = {}
    if not manual and req.build_minimums:
        if not req.away_team or req.away_team not in {p['team'] for p in active}:
            raise HTTPException(status_code=400,
                                detail='Build minimums need away_team set to one of the pool\'s two teams.')
        try:
            build_quotas = _build_quotas(req.build_minimums, req_n)
        except ValueError as e:
            raise HTTPException(status_code=400, detail=str(e))
    build_have: Dict[int, int] = {}
    build_fails: Dict[int, int] = {}
    build_given_up: set = set()

    # Normalise the leverage penalty so `leverage_lambda` is scale-free and
    # intuitive regardless of the slate's point/ownership magnitudes. `own_scale`
    # = pool-average points per 1% of ownership, so with lambda=1 a
    # league-average-owned player is docked roughly a league-average player's
    # worth of projection (very strong); lambda ~0.15-0.4 is a lean, ~1+ is
    # a hard fade. The frontend slider defaults to 0.25 and tops out ~1.5.
    mean_flex_own = float(np.mean([o for o in own_flex if o > 0])) if np.any(own_flex > 0) else 1.0
    own_scale = float(np.mean(ilp_scores)) / max(mean_flex_own, 1e-6)
    eff_lambda = req.leverage_lambda * own_scale

    def _pack(sol):
        slots = _assign_showdown_slots(sol, active)
        return {
            'sol': sol,
            'slots': slots,
            'total_salary': sum(s['slot_salary'] for s in slots),
            'projected_score': round(sum(s['slot_projection'] for s in slots), 2),
            'total_ownership': round(
                (active[sol['cpt']].get('cpt_ownership_pct') or 0.0)
                + sum((active[i].get('ownership_pct') or 0.0) for i in sol['flex']), 1),
        }

    rng = np.random.default_rng()
    generated = []

    if manual:
        # ── Lineup Lab: score hand-built lineups, no generation ──────────
        def _key(s):
            return re.sub(r'[^a-z0-9]', '', str(s).lower())
        by_name: Dict[str, int] = {}
        for i, p in enumerate(active):
            by_name.setdefault(_key(p['name']), i)
            by_name[f"{_key(p['name'])}|{str(p['team']).upper()}"] = i

        def _resolve(tok: str) -> int:
            tok = str(tok).strip()
            if '|' in tok:
                nm, tm = tok.split('|', 1)
                hit = by_name.get(f"{_key(nm)}|{tm.strip().upper()}")
                if hit is not None:
                    return hit
                tok = nm
            return by_name.get(_key(tok), -1)

        for li, ml in enumerate(manual):
            flex_names = list(ml.flex or [])
            if len(flex_names) != 5:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1} needs exactly 5 FLEX (got {len(flex_names)}).')
            ci = _resolve(ml.cpt)
            fis = [_resolve(x) for x in flex_names]
            missing = ([ml.cpt] if ci < 0 else []) + [flex_names[k] for k, v in enumerate(fis) if v < 0]
            if missing:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1}: player(s) not in pool: {", ".join(missing)}')
            picks = [ci] + fis
            if len(set(picks)) != 6:
                raise HTTPException(status_code=400,
                                    detail=f'Lineup {li + 1}: a player is used twice (CPT and FLEX must be 6 different players).')
            g = _pack({'cpt': ci, 'flex': sorted(fis)})
            g['label'] = ml.label or f'Lineup {li + 1}'
            generated.append(g)
    else:
        prior = _PriorTracker(n)
        attempts = 0
        gen_deadline = time.monotonic() + SHOWDOWN_GEN_SECONDS
        miss_streak = 0
        while len(generated) < req_n and attempts < req_n * 12 and time.monotonic() < gen_deadline:
            attempts += 1
            if width_mult > 0:
                z = rng.standard_normal(n)
                # Redraw wider while solves keep coming back as repeats of
                # earlier lineups (a saturated pool) -- more shake, new cores.
                widen = 1.0 + min(2.0, miss_streak / 40.0) if req.stage == 'generate' else 1.0
                draw = np.maximum(0.0, ilp_scores + width_mult * widen * (L @ z))
            else:
                draw = ilp_scores.copy()
            force = _pick_forced_build(build_quotas, build_have, len(generated), req_n, build_given_up)
            sol = _solve_showdown_fast(
                active, draw, own_flex, own_cpt, eff_lambda,
                req.salary_cap, prior, req.min_unique_players,
                req.max_exposure, req.cpt_max_exposure, req_n,
                locked_indices, locked_cpt_indices, set(),
                cpt_ineligible_indices,
                required_away=force, away_team=req.away_team,
                min_salary=req.min_salary,
                max_dst_k=req.max_dst_k, max_dst=req.max_dst, max_k=req.max_k,
            )
            if sol is None:
                miss_streak += 1
                # A forced build that keeps failing is infeasible under the
                # current locks/caps -- stop forcing it (shortfall is reported).
                if force is not None:
                    build_fails[force] = build_fails.get(force, 0) + 1
                    if build_fails[force] >= BUILD_FORCE_MAX_FAILS:
                        build_given_up.add(force)
                continue
            miss_streak = 0
            if force is not None:
                build_fails[force] = 0
            if req.away_team:
                b = sum(1 for i in [sol['cpt'], *sol['flex']] if active[i]['team'] == req.away_team)
                build_have[b] = build_have.get(b, 0) + 1
            prior.append(sol)
            generated.append(_pack(sol))

    if not generated:
        raise HTTPException(status_code=500, detail='Could not generate any valid showdown lineups. Check the pool and constraints.')

    if req.stage == 'generate' and not manual:
        # Step 1 stops here: no field sim, no contest numbers.
        pool_rows = []
        for lu in generated:
            sol = lu['sol']
            pool_rows.append({
                'players': [{
                    'name': s_['name'], 'pos': s_['pos'], 'team': s_['team'],
                    'slot': s_['slot'], 'salary': s_['slot_salary'], 'base_salary': s_['salary'],
                    'projection': s_['slot_projection'],
                    'ownership_pct': (s_.get('cpt_ownership_pct') if s_['slot'] == 'CPT' else s_.get('ownership_pct')),
                    'dk_id': (s_.get('dk_cpt_id') if s_['slot'] == 'CPT' else s_.get('dk_id')),
                } for s_ in lu['slots']],
                'total_salary': lu['total_salary'],
                'projected_score': lu['projected_score'],
                'objective_score': round(float(1.5 * ilp_scores[sol['cpt']] + sum(ilp_scores[i] for i in sol['flex'])), 2),
                'total_ownership': lu['total_ownership'],
                'cpt_name': active[sol['cpt']]['name'],
                # Chance a random field entry is this exact lineup (CPT own x 5 FLEX owns).
                'product_ownership': float(
                    ((active[sol['cpt']].get('cpt_ownership_pct') or 0.0) / 100.0)
                    * np.prod([(active[i].get('ownership_pct') or 0.0) / 100.0 for i in sol['flex']])),
            })
        cpt_used_g = {g['sol']['cpt'] for g in generated}
        # Overlap stats via one membership matrix (a pairwise Python loop is
        # far too slow at thousands of lineups).
        mem = np.zeros((len(generated), n), dtype=np.float32)
        for gi, g in enumerate(generated):
            mem[gi, g['sol']['cpt']] = 1.0
            mem[gi, g['sol']['flex']] = 1.0
        ng_ = len(generated)
        if ng_ > 1:
            ov = (mem @ mem.T) / 6.0
            avg_corr_g = float((ov.sum() - np.trace(ov)) / (ng_ * (ng_ - 1)))
        else:
            avg_corr_g = 0.0
        return {
            'mode': 'generate',
            'lineups': pool_rows,
            'portfolio': {
                'n_generated': len(generated), 'n_requested': req_n,
                'unique_captains': len(cpt_used_g),
                'avg_correlation': round(avg_corr_g, 3),
                'effective_lineup_count': round(ng_ * (1.0 - avg_corr_g), 1),
                'coverage_score': round(float((mem.sum(axis=0) > 0).sum()) / max(n, 1), 3),
                'avg_total_ownership': round(float(np.mean([g['total_ownership'] for g in generated])), 1),
            },
            'notes': ([] if len(generated) >= req_n else
                      [f'Only {len(generated)} of {req_n} lineups fit the exposure / min-unique / salary limits. '
                       'Loosen max exposure or min unique for more.']),
        }

    # ── Iteration-aligned trial scores from this game's parquet slice ─────
    # Prefer the DFS-week parquet (data/interim/dfs_week_{N}_players.parquet) --
    # it's simulated from data/current_rosters/dfs/, so its starters and usage
    # reflect the week's real injury/availability news. Fall back to the
    # season-long "everyone healthy" parquet (PLAYERS_BY_GAME_ID) only when the
    # week isn't given or hasn't been DFS-simmed yet. `field_source` is surfaced
    # in the response so the UI can show which sim the EV/Top%/1st% ran against.
    n_stat_sims = 10000
    trial_map: Dict[tuple, np.ndarray] = {}
    field_source = 'independent_draws'
    game_df = None
    if req.game_id:
        if req.week is not None:
            dfs_by_game = _get_dfs_week_by_game_id(req.week)
            if dfs_by_game and req.game_id in dfs_by_game:
                game_df = dfs_by_game[req.game_id][1]  # (games_slice, players_slice)
                field_source = f'dfs_week_{req.week}'
        if game_df is None:
            game_df = PLAYERS_BY_GAME_ID.get(req.game_id)
            if game_df is not None:
                field_source = 'season_parquet'
    if game_df is not None:
        try:
            for (pl, tm, ps), grp in game_df.groupby(['Player', 'Team', 'Pos']):
                arr = grp.sort_values('iteration')['dk_score'].values
                trial_map[(pl, tm, ps)] = arr
                trial_map[(tm, ps)] = arr  # 2-team game -> (team,pos) is unique enough
        except Exception as e:
            print(f'showdown: trial map build failed: {e}')

    # Kickers aren't in the sim -- synthesise their per-iteration line from the
    # game's team score + TD count (see _synthesize_kicker_scores).
    if req.game_id:
        for p in active:
            if p['pos'] == 'K' and (p['name'], p['team'], 'K') not in trial_map:
                karr = _synthesize_kicker_scores(req.game_id, p['team'], week=req.week)
                if karr is not None and len(karr) >= 100:
                    trial_map[(p['name'], p['team'], 'K')] = karr
                    trial_map[(p['team'], 'K')] = karr

    # Conditional re-scoring: draw ONLY from the box-selected iterations (see
    # ShowdownOptimizeRequest.iteration_filter) instead of uniformly from all
    # 1000 -- both our lineup(s) and the field below read off the same
    # `aligned` indices, so this reweights the joint game-environment draw for
    # everyone at once rather than needing a separate solve. Sampling uniformly
    # WITH replacement from the filtered set is the correct conditional
    # resample: each of the base 1000 iterations was equally likely a priori,
    # so restricting to a subset and drawing uniformly from it reproduces
    # exactly the "given the game lands in this box" distribution.
    # Iteration count comes from the game's own sim (10,000 or 1,000), not a
    # hardcoded 1000 -- the old bound drew only from the first 1,000 of a
    # 10,000-iteration week and silently dropped box-select ids >= 1000.
    n_index = int(game_df['iteration'].max()) + 1 if game_df is not None and not game_df.empty else 1000
    valid_filter = sorted({int(i) for i in req.iteration_filter if 0 <= int(i) < n_index}) if req.iteration_filter else None
    if valid_filter:
        aligned = rng.choice(np.array(valid_filter), size=n_stat_sims, replace=True)
        iteration_filter_frac = round(len(valid_filter) / float(n_index), 4)
    else:
        aligned = rng.integers(0, n_index, size=n_stat_sims)
        iteration_filter_frac = None

    def player_draws(p: dict, indices: np.ndarray) -> np.ndarray:
        # Explicit None checks -- trial_map values are numpy arrays, so
        # `a.get(...) or a.get(...)` raises "truth value ambiguous".
        arr = trial_map.get((p['name'], p['team'], p['pos']))
        # (team, pos) fallback ONLY where a team has one such player: a skill
        # player with no sim rows (ETR/DK add) must not borrow a teammate's.
        if arr is None and p['pos'] in ('DST', 'K'):
            arr = trial_map.get((p['team'], p['pos']))
        # Sim median ~0 can't be rescaled to a real projection (ETR promotes a
        # player the sim barely uses): draw from the client's own curve instead.
        if (arr is not None and len(arr) >= 100 and p.get('dk_pcts_all')
                and p.get('projection', 0.0) > 2.0 and float(np.median(arr)) <= 1.0):
            arr = None
        if arr is not None and len(arr) >= 100:
            safe = np.clip(indices, 0, len(arr) - 1)
            # Under a Game-Read scenario the client's `projection` is the
            # scenario-conditioned P50 (+ any manual bump), so the rescale
            # median must come from the SAME filtered iterations -- a full-
            # array median would scale a player whose median rises in the
            # scenario up a second time on top of the already-filtered draws.
            if valid_filter:
                fidx = np.array(valid_filter)
                fidx = fidx[fidx < len(arr)]
                med = float(np.percentile(arr[fidx], 50)) if len(fidx) else float(np.percentile(arr, 50))
            else:
                med = float(np.percentile(arr, 50))
            proj = p.get('projection', 10.0)
            if med > 1.0 and abs(proj - med) > 0.1:
                return arr[safe] * (proj / med)
            return arr[safe]
        g = np.random.default_rng(int(hashlib.md5(p['name'].encode()).hexdigest(), 16) % (2**32))
        pcts = p.get('dk_pcts_all')
        if pcts and len(pcts) == 101:
            # Independent draw from the player's own percentile curve. (Was
            # pcts[clip(indices, 0, 100)] -- iteration ids are 0..n_index-1,
            # not percentiles, so ~90-99% of draws clipped to p100, the max.)
            return np.array(pcts, dtype=float)[g.integers(0, 101, len(indices))]
        proj = p.get('projection', 10.0)
        return np.maximum(0.0, g.normal(proj, max(0.5, proj * 0.35), len(indices)))

    draw_cache = {i: player_draws(active[i], aligned) for i in range(n)}

    # ── Field: build once, score at aligned iterations ───────────────────
    # `field_vecs`       — EVERY field lineup's score in EVERY aligned iteration
    #                      (n_field x n_sims), used as `field_matrix` below to
    #                      rank our lineup against the actual simulated field
    #                      in that same iteration's game-environment, not a
    #                      single random opponent or a marginal cutoff blended
    #                      across every environment (see _compute_lineup_field_stats_batch).
    # `field_max_scores` — the single best build in the field at each iteration;
    #                      the bar our lineup must clear to "finish first" (see
    #                      `first_pct` below). Denominator is the FIELD_SAMPLE_K-lineup
    #                      synthetic field, not the raw contest entry count — it
    #                      answers "was this the best build given how the game
    #                      played out".
    # The field model knows how real entries spend salary and pair players
    # (2026-12-22: a plain ownership draw ran ~10 points per lineup weak, which
    # inflated cash / Top% / EV). The plain draw is only the fallback.
    # Real DK cap, NOT req.salary_cap -- a user max-salary setting constrains
    # only our lineups; the field still spends up to $50k.
    opponent_field = 'field_model'
    try:
        field = showdown_field_model.sample_field(active, req.total_entries, FIELD_SAMPLE_K, seed=own_seed)
    except (ValueError, KeyError, FileNotFoundError, MemoryError) as e:
        print(f'showdown: field model unavailable, using the ownership draw: {type(e).__name__}: {e}')
        opponent_field = 'ownership_draw'
        field = _build_showdown_field(active, SHOWDOWN_DK_SALARY_CAP, n_field=FIELD_SAMPLE_K, seed=own_seed)
    field_max_scores = None
    if field:
        # Every field lineup's full score vector across the aligned iterations.
        field_vecs = np.empty((len(field), n_stat_sims), dtype=float)
        for fi, lu in enumerate(field):
            field_vecs[fi] = 1.5 * draw_cache[lu['cpt']] + sum(draw_cache[j] for j in lu['flex'])
        field_max_scores = field_vecs.max(axis=0)
        field_matrix = field_vecs
    else:
        field_matrix = np.full((1, n_stat_sims), float(np.mean(projections)) * 6.0)

    # ── Payout structure ────────────────────────────────────────────────
    prize_pool = req.entry_fee * req.total_entries * 0.85
    if req.payout_structure:
        payout_structure = [t.dict() for t in req.payout_structure]
    else:
        payout_structure = _get_default_payout_structure(
            req.contest_type, prize_pool, req.paying_positions, req.total_entries)

    # ── Per-lineup stats ────────────────────────────────────────────────
    # All lineups ranked against the field in ONE batched pass (see
    # _compute_lineup_field_stats_batch) -- required to make a field this
    # large (FIELD_SAMPLE_K) affordable.
    all_lineup_draws = [
        1.5 * draw_cache[lu['sol']['cpt']] + sum(draw_cache[i] for i in lu['sol']['flex'])
        for lu in generated
    ]
    is_portfolio_stage = req.stage == 'portfolio' and bool(manual)
    stat_out = _compute_lineup_field_stats_batch(
        all_lineup_draws, field_matrix, payout_structure,
        req.entry_fee, req.total_entries, req.paying_positions,
        return_ranks=is_portfolio_stage,
    )
    all_stats, pool_ranks = stat_out if is_portfolio_stage else (stat_out, None)

    results = []
    for lu, lineup_draws, stats in zip(generated, all_lineup_draws, all_stats):
        sol = lu['sol']
        cpt_own = active[sol['cpt']].get('cpt_ownership_pct') or 0.0
        flex_owns = [active[i].get('ownership_pct') or 0.0 for i in sol['flex']]
        # Rough duplication estimate: field_size * P(field builds this exact lineup).
        # ownership_pct is already a per-player marginal share of the
        # UNORDERED 5-FLEX group (pool sums to ~500% = 5 slots x 100%, see
        # _compute_showdown_ownership's docstring), not a per-labeled-slot
        # rate -- so multiplying the 5 marginals together already estimates
        # the unordered combination directly. A prior version of this line
        # also multiplied by 120 (5!) on the theory that ordering needed
        # correcting for; there's no ordering here to correct, so that
        # factor was simply inflating every estimate ~120x.
        p_exact = (cpt_own / 100.0)
        for o in flex_owns:
            p_exact *= (o / 100.0)
        dupe_est = round(req.total_entries * p_exact, 2)
        # Product ownership (2026-09-29): the same p_exact, surfaced on its own
        # as the probability a random field entry is this exact lineup. Tiny
        # (~1e-7), so the frontend shows it as "1 in X"; sent unrounded.
        product_ownership = float(p_exact)
        # "Finished first": iterations where this lineup outscored the best build
        # in the synthetic field (>= so a tie for the top counts). Reported both
        # as a rate and a raw count out of n_stat_sims.
        if field_max_scores is not None:
            first_count = int(np.count_nonzero(lineup_draws >= field_max_scores))
            first_pct = round(first_count / n_stat_sims * 100, 3)
        else:
            first_count, first_pct = 0, 0.0
        results.append({
            **stats,
            'first_pct': first_pct,
            'first_count': first_count,
            'n_sims': n_stat_sims,
            'players': [{
                'name': s['name'], 'pos': s['pos'], 'team': s['team'],
                'slot': s['slot'], 'salary': s['slot_salary'], 'base_salary': s['salary'],
                'projection': s['slot_projection'],
                'ownership_pct': (s.get('cpt_ownership_pct') if s['slot'] == 'CPT' else s.get('ownership_pct')),
                'ownership_source': s.get('ownership_source'),  # "model" | "heuristic" -- which one produced this number
                'dk_id': (s.get('dk_cpt_id') if s['slot'] == 'CPT' else s.get('dk_id')),
            } for s in lu['slots']],
            'total_salary': lu['total_salary'],
            'projected_score': lu['projected_score'],
            'total_ownership': lu['total_ownership'],
            'cpt_name': active[sol['cpt']]['name'],
            'dupe_est': dupe_est,
            'product_ownership': product_ownership,
            'label': lu.get('label'),
            'over_salary_cap': lu['total_salary'] > SHOWDOWN_DK_SALARY_CAP,
        })

    # ── Step 3: pick + grade a portfolio out of the scored pool ──────────
    portfolio_grade = None
    pool_summary = None
    portfolio_note = None
    if is_portfolio_stage:
        if req.portfolio_objective not in portfolio_select.OBJECTIVES:
            raise HTTPException(status_code=400,
                                detail=f'portfolio_objective must be one of {portfolio_select.OBJECTIVES}.')
        pool_pay = portfolio_select.payouts_from_ranks(pool_ranks, payout_structure)
        # Eligibility from the dupe / ownership limits: same tests as the page's
        # display filter, but applied before the greedy pick so the portfolio is
        # built only from legal lineups.
        eligible = np.ones(len(results), dtype=bool)
        for k, r_ in enumerate(results):
            if req.max_dupe is not None and (r_.get('dupe_est') or 0) > req.max_dupe:
                eligible[k] = False
            if req.max_sum_own is not None and (r_.get('total_ownership') or 0) > req.max_sum_own:
                eligible[k] = False
            if (req.min_one_in is not None and r_.get('product_ownership') is not None
                    and r_['product_ownership'] > 1.0 / req.min_one_in):
                eligible[k] = False
        n_ineligible = int((~eligible).sum())
        if not eligible.any():
            raise HTTPException(status_code=400, detail='No pool lineups pass the dupe / ownership limits. Loosen them or generate a bigger pool.')
        pick = portfolio_select.select_portfolio(
            pool_ranks, pool_pay,
            np.array([g['sol']['cpt'] for g in generated]),
            np.array([g['sol']['flex'] for g in generated]),
            n, max(1, req.portfolio_size), req.portfolio_objective,
            req.total_entries, req.paying_positions,
            max_exposure=req.max_exposure, cpt_max_exposure=req.cpt_max_exposure,
            min_unique=req.min_unique_players, eligible=eligible)
        if not pick:
            raise HTTPException(status_code=400, detail='No lineups satisfy the portfolio exposure / min-unique limits.')
        portfolio_grade = portfolio_select.grade_portfolio(
            pool_ranks, pool_pay, pick, req.entry_fee, req.total_entries, req.paying_positions)
        # Baseline: the first N pool lineups (generation order) -- what you'd
        # enter with no portfolio logic. Shows what the selection adds.
        base_pick = [i for i in range(len(generated)) if eligible[i]][:len(pick)]
        portfolio_grade['baseline'] = portfolio_select.grade_portfolio(
            pool_ranks, pool_pay, base_pick, req.entry_fee, req.total_entries, req.paying_positions)
        pool_summary = {
            'pool_size': len(generated),
            'pool_avg_ev_pct': round(float(np.mean([r_['ev_pct'] for r_ in results])), 2),
            'pool_best_ev_pct': round(float(np.max([r_['ev_pct'] for r_ in results])), 2),
            'objective': req.portfolio_objective,
        }
        for rank_no, gi in enumerate(pick):
            results[gi]['pool_index'] = gi
            results[gi]['pick_order'] = rank_no + 1
        results = [results[gi] for gi in pick]
        generated = [generated[gi] for gi in pick]
        req_n = req.portfolio_size
        if len(pick) < req.portfolio_size:
            portfolio_note = (f'Only {len(pick)} of {req.portfolio_size} lineups fit the exposure / min-unique / dupe limits '
                              f'({n_ineligible} pool lineups were over the dupe/ownership limits). Loosen them, or generate a bigger pool.')

    # ── Portfolio metrics ───────────────────────────────────────────────
    ng = len(generated)

    def members(g):
        return {g['sol']['cpt']} | set(g['sol']['flex'])

    sims = []
    for i in range(ng):
        for j in range(i + 1, ng):
            sims.append(len(members(generated[i]) & members(generated[j])) / 6.0)
    avg_corr = float(np.mean(sims)) if sims else 0.0
    elc = round(ng * (1.0 - avg_corr), 1)

    used = set()
    cpt_used = set()
    for g in generated:
        used |= members(g)
        cpt_used.add(g['sol']['cpt'])
    coverage = round(len(used) / max(n, 1), 3)

    portfolio_ev = float(np.mean([r['ev_pct'] for r in results]))
    for i, r in enumerate(results):
        if ng > 1:
            others = [len(members(generated[i]) & members(generated[j])) / 6.0
                      for j in range(ng) if j != i]
            r['portfolio_score'] = round((r['ev_pct'] - portfolio_ev) * 0.7
                                         + (1 - float(np.mean(others))) * 3.0, 2)
        else:
            r['portfolio_score'] = 0.0

    top1_vals = [r['top1_pct'] for r in results]
    top01_vals = [r['top01_pct'] for r in results]
    first_vals = [r['first_pct'] for r in results]

    has_kicker = any(p['pos'] == 'K' for p in active)
    notes = ([] if has_kicker else
             ['Kickers are not in the pool (sim engine does not model them yet) — add them manually on DK.'])
    # Build minimums: required vs achieved, and a note for any shortfall.
    build_min_report = [
        {'away_count': k, 'required': q, 'achieved': build_have.get(k, 0)}
        for k, q in sorted(build_quotas.items(), reverse=True)
    ]
    short = [r for r in build_min_report if r['achieved'] < r['required']]
    if short:
        notes.append('Build minimums not fully met (locks, exposure caps or min-unique left no legal lineup): '
                     + ', '.join(f"{r['away_count']}-{6 - r['away_count']} got {r['achieved']} of {r['required']}"
                                 for r in short) + '.')
    if portfolio_note:
        notes.append(portfolio_note)
    if opponent_field == 'ownership_draw':
        notes.append('Opponents came from a plain ownership draw (the field model could not be built), which is '
                     'weaker than real entrants: read cash / Top% / EV as too high.')
    if field_source == 'season_parquet':
        notes.append('EV / Top% / 1st% ran against the season-long sim (no DFS-week sim for '
                     f'week {req.week} yet) — starters may not match this week\'s availability.')
    elif field_source == 'independent_draws':
        notes.append('No sim parquet for this game — EV / Top% / 1st% used independent player draws '
                     '(no game-environment correlation). Treat them as rough.')

    return {
        'mode': 'manual' if manual else 'optimize',
        'lineups': results,
        'portfolio': {
            'total_ev_pct': round(portfolio_ev, 2),
            'effective_lineup_count': elc,
            'avg_correlation': round(avg_corr, 3),
            'coverage_score': coverage,
            'avg_total_ownership': round(float(np.mean([g['total_ownership'] for g in generated])), 1),
            'unique_captains': len(cpt_used),
            'n_generated': ng,
            'n_requested': req_n,
            'avg_top1_pct': round(float(np.mean(top1_vals)), 2) if top1_vals else 0.0,
            'best_top1_pct': round(float(np.max(top1_vals)), 2) if top1_vals else 0.0,
            'avg_top01_pct': round(float(np.mean(top01_vals)), 2) if top01_vals else 0.0,
            'best_top01_pct': round(float(np.max(top01_vals)), 2) if top01_vals else 0.0,
            'avg_first_pct': round(float(np.mean(first_vals)), 3) if first_vals else 0.0,
            'best_first_pct': round(float(np.max(first_vals)), 3) if first_vals else 0.0,
            'field_source': field_source,
            'opponent_field': opponent_field,  # 'field_model', or 'ownership_draw' (fallback)
            'n_sims': n_stat_sims,
            'iteration_filter_frac': iteration_filter_frac,
            'iteration_filter_n': len(valid_filter) if valid_filter else None,
            'build_minimums': build_min_report,
            'grade': portfolio_grade,
            'pool': pool_summary,
        },
        'notes': notes,
    }


if __name__ == "__main__":
    import uvicorn
    uvicorn.run("app:app", host="127.0.0.1", port=8003, reload=True)

