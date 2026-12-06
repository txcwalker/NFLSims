"""Injury report -> ledger -> week sheets -> compile -> resim, in one call.

Called automatically when the Injury Report page's Run finishes (registered by
src/api/app.py via injury_report_job.set_post_run_hook), and runnable by hand:
    venv\\Scripts\\python.exe scripts/roster_management/injury_apply.py [--week N] [--no-resim] [--iterations N]

2026-11-24: two steps added. ir_tracker.sync_ir() first writes DK IR tags into the season sheets
(held until released). After compiling, every unkicked game whose cached sim still uses an out
player or starts the wrong QB is resimmed too, so an interrupted run is retried by the next one.

Flow: injury_ledger_sync.sync_week() updates the sticky ledger + week sheets from the fresh
report and returns which games' out-sets CHANGED (either direction: newly out, or ruled back
in). Every touched team is recompiled (cheap); only games whose change is MATERIAL (a QB, or a
skill player with >= 5% target+carry share) and that have not kicked off are resimmed, because
a resim re-rolls the whole game and a bench-WR change is not worth moving the lines. Manual
Game Explorer toggles always win (reported as conflicts). The kickoff lock in resim_games keeps
kicked-off games frozen.

Output: data/injury_report/last_apply.json (what changed, what was resimmed, any error) --
served inside GET /api/injury_report as `apply` and shown on the Injury Report page.
"""
import argparse
import json
import os
import sys
import threading
import time

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "..", "simulation_runners"))
sys.path.insert(0, os.path.abspath(os.path.join(HERE, "..", "..")))
import injury_ledger_sync as sync  # noqa: E402
import ir_tracker  # noqa: E402
from src.data_pipeline import dk_roster_check  # noqa: E402

APPLY_PATH = os.path.join(sync.ROOT, "data", "injury_report", "last_apply.json")
_lock = threading.Lock()      # one apply at a time (two refreshes must not interleave sheet writes)


def _save(result):
    os.makedirs(os.path.dirname(APPLY_PATH), exist_ok=True)
    tmp = APPLY_PATH + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(result, f, indent=2)
    os.replace(tmp, APPLY_PATH)


def read_apply():
    """Output: the last apply result dict, or None."""
    try:
        with open(APPLY_PATH, encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return None


def _ir_step(week, report_path):
    """DK IR tags -> season_long sheets (ir_tracker). Output: sync_ir()'s dict."""
    with open(report_path or sync.REPORT_PATH, encoding="utf-8") as f:
        report = json.load(f)
    return ir_tracker.sync_ir(week, report)


def _stale_step(week):
    """Output: unkicked games whose cached sim disagrees with the week sheets in a material
    way (src/data_pipeline/dk_roster_check.stale_sims)."""
    from sim_run_status import has_kicked_off
    sched = dk_roster_check.week_games(week, sync.ROOT)
    now = time.time()
    return [s for s in dk_roster_check.stale_sims(week, sync.ROOT)
            if s["material"] and s.get("away") and not has_kicked_off(sched[s["away"]], now)]


def add_stale_games(games, stale):
    """Inputs: sync_week's game list, _stale_step()'s list. Output: a new game list where
    every stale game is marked material and carries `stale` (human-readable reasons).
    Purpose: sync_week only reports what CHANGED in the sheets this run, so a resim that
    failed or was killed would never be retried. The stale check compares the sim output."""
    out = [dict(g) for g in games]
    by_game = {g["game"]: g for g in out}
    for s in stale:
        key = f"{s['away']}@{s['home']}"
        reasons = [f"{g['name']} is out but simmed" for g in s["ghosts"]]
        reasons += [f"{q['team']} sim starts {q['sim']}, roster says {q['roster']}" for q in s["qb"]]
        g = by_game.get(key)
        if g is None:
            g = {"game": key, "away": s["away"], "home": s["home"], "added": [], "removed": []}
            out.append(g)
            by_game[key] = g
        g.update(material=True, stale=reasons)
    return out


def apply_and_resim(week=None, iterations=10000, resim=True, compile_fn=None, resim_fn=None, report_path=None):
    """Inputs: week (default = current slate week), iterations per resimmed game, resim (False =
    sheets + compile only), compile_fn(week, team) / resim_fn(week, [(away, home)], iterations)
    (injectable for tests; default to the real ones), report_path (tests).
    Output: result dict (also saved to APPLY_PATH). Never raises: failures land in result['error']
    or the per-game 'error'."""
    result = {"at": time.time(), "week": week, "games": [], "error": None}
    with _lock:
        try:
            week = week or sync.current_week()
            result["week"] = week
            if week is None:
                result["error"] = "no unkicked games left in the schedule"
                return result
            ir = _ir_step(week, report_path)
            result["ir"] = {"newly_held": [f"{h['team']} {h['name']}" for h in ir["hold"]],
                            "possible_returns": ir["possible_returns"],
                            "conflicts": ir["conflicts"]}
            kw = {"report_path": report_path} if report_path else {}
            res = sync.sync_week(week, rebuild_teams=ir["touched_teams"], **kw)
            result.update(report_generated_at=res["report_generated_at"], conflicts=res["conflicts"],
                          unmatched=res["unmatched"])
            if compile_fn is None:
                from apply_team_week_overrides_v_0_1_0 import apply_team_week_overrides as compile_fn
            launch = None
            if resim_fn is None:
                # One attribution run for all resimmed games at the end: the default would
                # start a separate multi-minute background process per game.
                from resim_games_2026 import resim_games, launch_attribution
                launch = launch_attribution

                def resim_fn(w, matchups, n):
                    resim_games(w, matchups, n, attribution=False)
            for team in res["touched_teams"]:
                compile_fn(week, team)
            games = add_stale_games(res["games"], _stale_step(week))
            for g in games:
                g = dict(g, resimmed=False, error=None)
                if resim and g["material"]:
                    try:
                        if g.get("stale"):      # the compiled rosters may be behind the sheets too
                            compile_fn(week, g["away"])
                            compile_fn(week, g["home"])
                        resim_fn(week, [(g["away"], g["home"])], iterations)
                        g["resimmed"] = True
                    except Exception as e:      # kickoff-locked game raises here; others must still run
                        g["error"] = f"{type(e).__name__}: {e}"[:200]
                result["games"].append(g)
                _save(result)       # progress survives if this process is killed mid-run
            done = [(g["away"], g["home"]) for g in result["games"] if g["resimmed"]]
            if launch and done:
                launch(week, done, enabled=True)
        except Exception as e:
            result["error"] = f"{type(e).__name__}: {e}"[:300]
        finally:
            _save(result)
    return result


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--week", type=int)
    ap.add_argument("--iterations", type=int, default=10000)
    ap.add_argument("--no-resim", action="store_true")
    a = ap.parse_args()
    print(json.dumps(apply_and_resim(a.week, a.iterations, resim=not a.no_resim), indent=2))


if __name__ == "__main__":
    main()
