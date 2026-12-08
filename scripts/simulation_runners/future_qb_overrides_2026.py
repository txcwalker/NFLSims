"""Known FUTURE quarterback changes for the Rest of Season sims (weeks after the current one).

# Status: live | 2026-11-07

Why this exists
---------------
Future regular-season games (current week + 1 ... 18) are simulated from the season-long roster tree
(data/current_rosters/), which has no injuries and no QB changes; only the CURRENT week gets the injury-adjusted
DFS rosters (dfs_week_overlay.py). So a known multi-week absence like Lamar Jackson's (out through week 13,
Brissett starting) was invisible to weeks 10+. This module is the small, hand-entered stopgap before the full
rolling-availability design (docs/implementation_plans/season_rolling_availability_plan.md, parked).

Data: data/overrides/2026/future_qb_overrides_2026.csv  (team, start_week, end_week, qb, from_team, note).
For each listed team's games with start_week <= week <= end_week, the sim uses a per-game roster folder
data/current_rosters/_future_qb/{game_id}/ (regenerated on demand) holding the two teams' JSONs with the
named QB made the starter (`starter_override`) and every other QB of that team marked 'ir' for the game.
`qb` must exist in `from_team`'s season-long JSON (his own traits are copied over) or already on `team`.

Public functions
----------------
load_overrides() -> list[dict]
apply_qb_override(team_traits, qb, donor_traits) -> dict      (pure)
rosters_dir_for_game(game_id, away, home, week) -> str | None
    Builds the per-game tree and returns its path (relative to the repo root), or None when no override applies.
patch_cache(current_week, iterations, ...) -> list[str]
    Re-simulates the affected UNPLAYED future games and replaces their rows in the season parquets (arrow
    rewrite, same as dfs_week_overlay). Skips games already patched with identical inputs; safe to rerun.

CLI: python scripts/simulation_runners/future_qb_overrides_2026.py   (patches the current cache)
"""
import copy
import csv
import hashlib
import json
import os
import shutil
import sys

import pandas as pd

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
if REPO_ROOT not in sys.path:
    sys.path.insert(0, REPO_ROOT)
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

SIM_YEAR = 2026
OVERRIDES_CSV = os.path.join(REPO_ROOT, "data", "overrides", str(SIM_YEAR), f"future_qb_overrides_{SIM_YEAR}.csv")
ROSTERS = os.path.join(REPO_ROOT, "data", "current_rosters")
TREE_ROOT = os.path.join(ROSTERS, "_future_qb")
LEDGER = os.path.join(REPO_ROOT, "data", "interim", f"future_qb_overrides_applied_{SIM_YEAR}.json")


def load_overrides(path=OVERRIDES_CSV):
    """Rows of the override CSV as dicts with int weeks ([] if the file is missing)."""
    if not os.path.exists(path):
        return []
    with open(path, newline="", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    for r in rows:
        r["start_week"], r["end_week"] = int(r["start_week"]), int(r["end_week"])
    return rows


def _applicable(team, week, rows):
    for r in rows:
        if r["team"] == team and r["start_week"] <= week <= r["end_week"]:
            return r
    return None


def apply_qb_override(team_traits, qb, donor_traits=None):
    """Pure: copy of `team_traits` ({player: traits}) with `qb` the lone active starting QB.

    Inputs:  team_traits -- the team's `traits` dict; qb -- name; donor_traits -- the QB's source team `traits`
             (used only when he is not already on the team).
    Outputs: new traits dict. Other QBs get status 'ir' and lose starter_override; `qb` gets status 'active' and
             starter_override True. Raises KeyError if the QB is on neither roster.
    Purpose: the engine's _get_starter_static picks the active QB with starter_override, so this flips the starter."""
    out = copy.deepcopy(team_traits)
    if qb not in out:
        if not donor_traits or qb not in donor_traits:
            raise KeyError(f"{qb} is on neither the team's roster nor the donor roster")
        out[qb] = copy.deepcopy(donor_traits[qb])
    for name, t in out.items():
        if t.get("pos") == "QB" and name != qb:
            t["status"] = "ir"
            t.pop("starter_override", None)
    out[qb]["status"] = "active"
    out[qb]["starter_override"] = True
    return out


def _read(team):
    with open(os.path.join(ROSTERS, f"{team}_traits_{SIM_YEAR}.json"), encoding="utf-8") as f:
        return json.load(f)


def rosters_dir_for_game(game_id, away, home, week, rows=None):
    """Per-game roster folder with the QB override applied, or None if no override covers this game."""
    rows = load_overrides() if rows is None else rows
    ov = {t: _applicable(t, week, rows) for t in (away, home)}
    if not any(ov.values()):
        return None
    d = os.path.join(TREE_ROOT, game_id)
    shutil.rmtree(d, ignore_errors=True)
    os.makedirs(d)
    for team in (away, home):
        data = _read(team)
        if ov[team]:
            donor = _read(ov[team]["from_team"])["traits"] if ov[team]["from_team"] else None
            data["traits"] = apply_qb_override(data["traits"], ov[team]["qb"], donor)
        with open(os.path.join(d, f"{team}_traits_{SIM_YEAR}.json"), "w", encoding="utf-8") as f:
            json.dump(data, f)
    return os.path.relpath(d, REPO_ROOT).replace("\\", "/")


def _signature(row, away, home):
    """Changes when the override row or either team's season-long JSON changes."""
    h = hashlib.sha1(json.dumps(row, sort_keys=True).encode())
    for t in (away, home):
        h.update(str(os.stat(os.path.join(ROSTERS, f"{t}_traits_{SIM_YEAR}.json")).st_mtime_ns).encode())
    return h.hexdigest()


def patch_cache(current_week, iterations=1000, interim_dir=None, verbose=True):
    """Re-simulate affected unplayed future games and replace their rows in the season parquets."""
    from dfs_week_overlay import _rewrite_with_overlay
    from src.data_pipeline.real_results_v_0_1_0 import import_real_played_games
    from src.nfl_sim.batch import BatchSimulator

    rows = load_overrides()
    if not rows:
        return []
    d = interim_dir or os.path.join(REPO_ROOT, "data", "interim")
    games_p = os.path.join(d, f"sim_results_{SIM_YEAR}_games.parquet")
    players_p = os.path.join(d, f"sim_results_{SIM_YEAR}_players.parquet")
    if not (os.path.exists(games_p) and os.path.exists(players_p)):
        return []
    sched = pd.read_csv(os.path.join(REPO_ROOT, "data", "external", f"schedule_{SIM_YEAR}.csv"))
    sched = sched[sched["game_type"] == "REG"]
    played = set(import_real_played_games(SIM_YEAR)["game_id"])
    ledger = json.load(open(LEDGER)) if os.path.exists(LEDGER) else {}

    def stamp():
        return f"{os.stat(games_p).st_mtime_ns}/{os.stat(players_p).st_mtime_ns}"

    todo = []
    for g in sched.itertuples():
        ov = _applicable(g.away_team, g.week, rows) or _applicable(g.home_team, g.week, rows)
        if ov is None or g.week <= current_week or g.game_id in played:
            continue
        todo.append((g, ov))
    done = []
    for g, ov in todo:
        sig = _signature(ov, g.away_team, g.home_team)
        if ledger.get(g.game_id, {}).get("sig") == sig and ledger[g.game_id].get("stamp") == stamp():
            continue
        tree = rosters_dir_for_game(g.game_id, g.away_team, g.home_team, int(g.week), rows)
        if verbose:
            print(f"future QB override: re-simulating {g.away_team} at {g.home_team} (wk {g.week}) with {ov['qb']} at {ov['team']}")
        game_df, player_df = BatchSimulator(g.away_team, g.home_team, year=SIM_YEAR, rosters_dir=tree).run_batch(
            iterations=iterations, vectorized=True)
        game_df = game_df.rename(columns={"game_id": "iteration"})
        game_df["game_id"], game_df["away_team"], game_df["home_team"], game_df["div_game"] = (
            g.game_id, g.away_team, g.home_team, g.div_game)
        player_df = player_df.rename(columns={"game_id": "iteration"})
        player_df["game_id"] = g.game_id
        _rewrite_with_overlay(games_p, game_df, [g.game_id])
        _rewrite_with_overlay(players_p, player_df, [g.game_id])
        done.append(g.game_id)
        ledger[g.game_id] = {"sig": sig}
        for k in ledger:          # the parquet changed under every entry, but their rows are still in place
            ledger[k]["stamp"] = stamp()
        with open(LEDGER, "w") as f:
            json.dump(ledger, f)
    if verbose and not done:
        print(f"future QB override: {len(todo)} affected game(s) already patched.")
    return done


if __name__ == "__main__":
    from src.data_pipeline.current_week_v_0_1_0 import get_current_week
    print(patch_cache(get_current_week(SIM_YEAR)))
