"""Chain the sim-attribution run ("What the Sims Think") onto the DFS week sims.

Purpose
    Every time the DFS week sim (run_week_sim_2026.py) or a single-game resim (resim_games_2026.py, including the
    roster-toggle job in src/api/app.py) lands new numbers, the per-game unit attribution that explains those numbers
    must be recomputed from the SAME rosters, or the page explains a sim that no longer exists.

How
    launch_attribution() starts scripts/evaluation/sim_attribution.py as a DETACHED subprocess and returns at once.
    A subprocess, not a thread, on purpose:
      * sim_attribution seeds numpy's GLOBAL RNG and chdir's to the repo root -- inside the API process that would
        correlate production sims and move the server's working directory;
      * attribution takes ~4 minutes per game, so it must never hold the sim marker / lock the site auto-refresh waits on.
    The sims therefore finish (and the site refreshes) first; attribution lands minutes later. The attribution script
    merges per game into data/eval/{year}/attribution/week_NN.json, so a one-game resim only recomputes that game, and
    --skip-locked keeps already-kicked-off games' attribution frozen (same rule as the sims' kickoff lock).

Inputs : week (int), matchups (list of (away, home) or None = whole week), n (iterations per variant).
Outputs: a background process; its log is data/eval/2026/attribution/week_NN_run.log. Returns the Popen, or None when
         skipped. NEVER raises -- a failed launch must not fail a sim run.
Disable: env NFL_SIM_ATTRIBUTION=0, or the runners' --no-attribution flag. Skipped automatically under pytest.
"""
import os
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
ATTRIBUTION_SCRIPT = os.path.join(ROOT, "scripts", "evaluation", "sim_attribution.py")
DEFAULT_N = 2500        # same tier week 6 was run at


def _under_pytest():
    """True while a pytest test is running. Output: bool. (A function so tests can switch it off: pytest re-sets
    PYTEST_CURRENT_TEST itself before every test phase, so deleting the env var inside a fixture does not stick.)"""
    return "PYTEST_CURRENT_TEST" in os.environ


def launch_attribution(week, matchups=None, n=DEFAULT_N, enabled=True):
    """Start attribution for `week` (or only `matchups`) in the background.
    Inputs: week int; matchups list[(away, home)] | None; n int; enabled bool (runner flag).
    Output: subprocess.Popen, or None if disabled/skipped/failed to launch (reason printed)."""
    if not enabled or os.environ.get("NFL_SIM_ATTRIBUTION", "1") == "0":
        return None
    if _under_pytest():                              # tests drive the real runners with fake simulators
        return None
    try:
        cmd = [sys.executable, ATTRIBUTION_SCRIPT, str(week), "--n", str(n), "--skip-locked"]
        if matchups:
            cmd += ["--games", ",".join(f"{a}@{h}" for a, h in matchups)]
        log_dir = os.path.join(ROOT, "data", "eval", "2026", "attribution")
        os.makedirs(log_dir, exist_ok=True)
        log = open(os.path.join(log_dir, f"week_{week:02d}_run.log"), "a", encoding="utf-8")
        kw = {}
        if sys.platform == "win32":
            flags = subprocess.DETACHED_PROCESS | subprocess.CREATE_NEW_PROCESS_GROUP | subprocess.CREATE_NO_WINDOW
            # A parent living inside a Windows job object (some launchers/terminals) takes every child down with it
            # when the parent's call ends; BREAKAWAY lets the attribution outlive it. Refused (OSError) if the job
            # forbids breakaway -- then fall back to plain detach.
            kw["creationflags"] = flags | getattr(subprocess, "CREATE_BREAKAWAY_FROM_JOB", 0x01000000)
        else:
            kw["start_new_session"] = True
        try:
            proc = subprocess.Popen(cmd, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL, **kw)
        except OSError:
            if sys.platform != "win32":
                raise
            kw["creationflags"] = flags
            proc = subprocess.Popen(cmd, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL, **kw)
        print(f"[attribution] started in background (pid {proc.pid}) for week {week}"
              f"{' games ' + ','.join(f'{a}@{h}' for a, h in matchups) if matchups else ''}")
        return proc
    except Exception as e:                           # noqa: BLE001 -- must never break the sim run
        print(f"[attribution] NOT started ({e!r}); run sim_attribution.py {week} by hand")
        return None
