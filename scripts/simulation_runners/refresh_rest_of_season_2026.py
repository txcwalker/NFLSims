"""One command to refresh everything the analytics site's "2026 Rest of Season" page shows.

Runs, in order, from the repo root with the interpreter that launched it:
  1. run_full_season_sim_2026.py   -- real results for completed games + simulated rest of
     season (re-simulates every UNPLAYED game when rosters/DNA/engine changed since the last
     cache, so this is the slow step; nothing is saved until it finishes), writes
     docs/reports/season_summaries_2026.csv, team_stats_2026.csv, matchup_win_probabilities_2026.json,
     docs/reports/2026/teams_data.json and the sim_results_2026_*.parquet cache.
  2. generate_team_stats_2026.py, generate_season_leaders_2026.py, generate_matchup_win_probabilities_2026.py (freezes past weeks write-once),
     generate_playoff_summary_2026.py -- the Team Stats, Leaders and Matchups tabs. These only READ the parquet
     cache and never check it is fresh, so they MUST rerun after every sim (they were missing from this script
     until 2026-11-06 and Team Stats / Matchups were left on the previous sim). Same set as
     regenerate_2026_reports.py.
  3. build_rest_of_season_picture_2026.py -- 3,000 whole-season Monte Carlos (~20 s) from that cache:
     seed / division / playoff / draft-pick odds -> rest_of_season_picture_2026.json (the Playoff Picture
     and Draft Order tabs). Uses the same NFL.com tiebreakers as the Current Season page.

The API (src/api/app.py) re-reads those files whenever their mtime changes and
GET /api/season2026/current/status reports `sim_updated_at`, so the Rest of Season page shows
the new numbers on its next load -- no API restart needed for the DATA (only for new routes).

Usage:
    venv\\Scripts\\python.exe scripts/simulation_runners/refresh_rest_of_season_2026.py
"""
import os
import subprocess
import sys
import time

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
STEPS = [
    "scripts/simulation_runners/run_full_season_sim_2026.py",
    "scripts/simulation_runners/generate_team_stats_2026.py",
    "scripts/simulation_runners/generate_season_leaders_2026.py",
    "scripts/simulation_runners/generate_matchup_win_probabilities_2026.py",
    # The picture build plays the postseason and merges odds + expected records into season_summaries_2026.csv,
    # so it must run BEFORE the playoff summary (which reads that CSV). First run after a roster/DNA/engine change
    # also engine-simulates ~300 playoff matchup pools (~40 min, cached in data/interim/playoff_pair_pools_2026.npz).
    "scripts/simulation_runners/build_rest_of_season_picture_2026.py",
    "scripts/simulation_runners/generate_playoff_summary_2026.py",
]


def main():
    start = time.time()
    for step in STEPS:
        print(f"\n=== {step} ===", flush=True)
        # -u: unbuffered, so a log file shows live progress (the sim prints per game).
        rc = subprocess.call([sys.executable, "-u", step], cwd=ROOT)
        if rc != 0:
            print(f"\nFAILED ({rc}) at {step}; the site keeps showing the previous files.", flush=True)
            sys.exit(rc)
    print(f"\nRest of Season refresh finished in {(time.time() - start) / 60:.1f} min.", flush=True)


if __name__ == "__main__":
    main()
