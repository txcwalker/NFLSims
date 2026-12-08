"""Feed the DK injury report into the sticky availability ledger + week sheets.

Problem (2026-11-12): the injury report was report-only, so players it tagged
IR/OUT (Tyrone Tracy, Dyami Brown, Jeremy McNichols for WAS @ NYG) were still
"active" in the week sheets, priced in the pools and played by the sim, and
the same work had to be redone by hand in the Game Explorer toggles. This
script is the bridge: report -> ledger -> week sheet -> (compile + resim).
Everything downstream (sim, Classic pool, Showdown pool) already reads those
sheets, see src/data_pipeline/week_availability.py.

Rules (deliberately conservative):
  * Only designation OUT, not low_confidence, QB/RB/WR/TE (the modeled
    positions), for a team that plays in <week> and whose game has not kicked
    off. Q_OUT / REVIEW are NOT applied -- those need a human call.
  * A MANUAL ledger entry for the same player+week always wins (reported as a
    conflict if it disagrees). Entries this script writes carry
    "auto": "injury_report" so it can replace/remove only its own.
  * Each auto "out" at week W is paired with an auto "active" at W+1 (unless
    something already exists there) so a one-game OUT never silently sticks
    forever. The next week's sync re-asserts it from the fresh report.
  * An auto "out" whose player the report no longer lists as OUT is removed.

Inputs : week (int); optional --report path (default
         data/injury_report/dk_injury_report_latest.json); --dry-run.
Outputs: data/overrides/2026/dfs_status_ledger.json updated, affected teams'
         week_NN sheets rebuilt, printed list of affected games plus the
         exact compile + resim commands.
Usage  : venv\\Scripts\\python.exe scripts/roster_management/injury_ledger_sync.py <week> [--games AWAY@HOME,...] [--dry-run]
"""
import argparse
import csv
import json
import os
import sys
from datetime import datetime, timezone

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.abspath(os.path.join(HERE, "..", "..")))
from roster_feed_v_0_1_0 import read_rows, write_rows, match_key  # noqa: E402
from dfs_status_ledger import load_ledger, save_ledger  # noqa: E402
from build_week_overrides_v_0_1_0 import build_team_week_rows, WEEK_STATUS_COLS  # noqa: E402
from src.data_pipeline.player_match import find_name  # noqa: E402

AUTO_TAG = "injury_report"
MODELED_POS = {"QB", "RB", "WR", "TE"}
ROOT = os.path.abspath(os.path.join(HERE, "..", ".."))     # absolute: runs inside the API process too
REPORT_PATH = os.path.join(ROOT, "data", "injury_report", "dk_injury_report_latest.json")
SEASON_DIR = os.path.join(ROOT, "data", "overrides", "2026", "season_long")
SCHEDULE = os.path.join(ROOT, "data", "external", "schedule_2026.csv")


def week_teams(week):
    """Output: {team: 'AWAY@HOME'} for every game in <week> (schedule_2026.csv)."""
    out = {}
    with open(SCHEDULE, newline="", encoding="utf-8") as f:
        for r in csv.DictReader(f):
            if int(r["week"]) == week:
                g = f"{r['away_team']}@{r['home_team']}"
                out[r["away_team"]] = out[r["home_team"]] = g
    return out


def _is_auto(entry):
    return entry.get("auto") == AUTO_TAG


def plan(report, ledger, season_by_team, week, teams_in_week, now):
    """Pure core. Inputs: report dict, ledger dict (NOT mutated), season_by_team
    {team: {match_key: season_row}}, week, teams_in_week (set), now (aware dt).
    Output: dict(add=[(team,name,key,dk_status)], remove=[(team,key)],
    conflicts=[...], unmatched=[...]). Caller applies it."""
    add, conflicts, unmatched, seen_out = [], [], [], set()
    for p in report.get("players", []):
        team, pos = p.get("team"), p.get("pos")
        if p.get("designation") != "OUT" or p.get("low_confidence"):
            continue
        if team not in teams_in_week or pos not in MODELED_POS:
            continue
        try:
            kick = datetime.fromisoformat(str(p["game_start"]).replace("Z", "+00:00"))
            if kick <= now:
                continue                      # already kicked off: never touch (kickoff lock)
        except (KeyError, ValueError):
            pass
        key = match_key(p["name"])
        book = season_by_team.get(team, {})
        row = book.get(key)
        if row is None:       # nickname spelling (DK "Joshua Palmer" vs sheet "Josh Palmer")
            ours = find_name(p["name"], [r["player_name"] for r in book.values()])
            if ours:
                key = match_key(ours)
                row = book[key]
        if row is None:
            unmatched.append((team, p["name"]))
            continue
        seen_out.add((team, key))
        entries = ledger.get(team, {}).get(key, {}).get("entries", [])
        # A manual "out" still in force already holds him. Adding the auto pair here would
        # put an auto "active" at week+1 on top of it and walk him back in.
        past = [e for e in entries if int(e["week"]) <= week]
        latest = max(past, key=lambda e: int(e["week"])) if past else None
        if latest and not _is_auto(latest) and latest["status"] == "out":
            continue
        same = [e for e in entries if int(e["week"]) == week]
        if same and not _is_auto(same[0]):
            if same[0]["status"] != "out":
                conflicts.append((team, row["player_name"], "ledger says active (manual) but report says OUT"))
            continue
        add.append((team, row["player_name"], key, p.get("dk_status")))
    remove = []
    for team, book in ledger.items():
        for key, rec in book.items():
            if (team, key) in seen_out:
                continue
            if any(_is_auto(e) and int(e["week"]) == week and e["status"] == "out" for e in rec["entries"]) \
                    and team in teams_in_week:
                remove.append((team, key))
    return {"add": add, "remove": remove, "conflicts": conflicts, "unmatched": unmatched}


def apply_plan(ledger, result, week):
    """Mutates ledger per plan(); returns the set of teams touched."""
    touched = set()
    for team, name, key, _ in result["add"]:
        rec = ledger.setdefault(team, {}).setdefault(key, {"player_name": name, "entries": []})
        rec["entries"] = [e for e in rec["entries"] if not (_is_auto(e) and int(e["week"]) in (week, week + 1))]
        rec["entries"].append({"week": week, "status": "out", "auto": AUTO_TAG})
        if not any(int(e["week"]) == week + 1 for e in rec["entries"]):
            rec["entries"].append({"week": week + 1, "status": "active", "auto": AUTO_TAG})
        rec["entries"].sort(key=lambda e: int(e["week"]))
        touched.add(team)
    for team, key in result["remove"]:
        rec = ledger[team][key]
        rec["entries"] = [e for e in rec["entries"] if not (_is_auto(e) and int(e["week"]) in (week, week + 1))]
        # Last week's auto "out" released itself with an auto "active" at THIS week, which
        # the line above just deleted. Put it back, or last week's out becomes permanent
        # (how Roman Wilson stayed out after week 10).
        if any(_is_auto(e) and int(e["week"]) == week - 1 and e["status"] == "out" for e in rec["entries"]) \
                and not any(int(e["week"]) == week for e in rec["entries"]):
            rec["entries"].append({"week": week, "status": "active", "auto": AUTO_TAG})
            rec["entries"].sort(key=lambda e: int(e["week"]))
        touched.add(team)
    return touched


def rebuild_sheet(team, week, ledger):
    """Rebuild week_NN/{team}.csv from season_long + existing week columns + ledger
    (identical to app.py's _apply_roster_toggle_changes step 2, which owns the
    toggle UI). Keeps starter_override."""
    cols, rows = read_rows(os.path.join(SEASON_DIR, f"{team}.csv"))
    path = os.path.join(ROOT, "data", "overrides", "2026", f"week_{week:02d}", f"{team}.csv")
    new_rows, _ = build_team_week_rows(rows, week, existing_week_path=path if os.path.exists(path) else None,
                                       ledger=ledger, team=team)
    write_rows(path, list(cols) + [c for c in WEEK_STATUS_COLS if c not in cols], new_rows)


MATERIAL_SHARE = 0.05      # target+carry share at which a skill player's availability moves a sim


def current_week(now_ts=None):
    """Output: the lowest schedule week that still has an unkicked game (the slate
    being played / about to be played), or None. Uses the same kickoff clock as the
    resim kickoff lock so the two never disagree."""
    import time
    sys.path.insert(0, os.path.join(HERE, "..", "simulation_runners"))
    from sim_run_status import has_kicked_off
    now_ts = time.time() if now_ts is None else now_ts
    weeks = set()
    with open(SCHEDULE, newline="", encoding="utf-8") as f:
        for r in csv.DictReader(f):
            if not has_kicked_off(r, now_ts):
                weeks.add(int(r["week"]))
    return min(weeks) if weeks else None


def _is_material(row):
    """QBs always matter (starter choice); skill players once they carry >= 5% usage."""
    if (row.get("pos") or "").upper() == "QB":
        return True
    try:
        return float(row.get("target_share") or 0) + float(row.get("carry_share") or 0) >= MATERIAL_SHARE
    except ValueError:
        return False


def sync_week(week, games=None, report_path=REPORT_PATH, now=None, dry_run=False, rebuild_teams=()):
    """Inputs: week (int); games (iterable of 'AWAY@HOME' or None = whole week);
    report_path; now (aware datetime, default utcnow); dry_run (plan only).
    Output: dict {report_generated_at, week, games: [{game, away, home, added: [names now out],
    removed: [names now back in], material: bool}], conflicts, unmatched, touched_teams}.
    'added'/'removed' are the DIFFERENCE in the week sheets' out-set before vs after, so a
    re-run with nothing new reports nothing (no repeat resims). Writes ledger + sheets unless
    dry_run (then also returns planned_out / planned_clear)."""
    from src.data_pipeline.week_availability import unavailable_players
    now = now or datetime.now(timezone.utc)
    with open(report_path, encoding="utf-8") as f:
        report = json.load(f)
    gmap = week_teams(week)
    if games:
        keep = {g.strip().upper() for g in games}
        gmap = {t: g for t, g in gmap.items() if g in keep}
    season_by_team = {}
    for team in gmap:
        _, rows = read_rows(os.path.join(SEASON_DIR, f"{team}.csv"))
        season_by_team[team] = {match_key(r["player_name"]): r for r in rows if r.get("player_name")}
    ledger = load_ledger(2026, ROOT)
    plan_res = plan(report, ledger, season_by_team, week, set(gmap), now)
    out = {"report_generated_at": report.get("generated_at"), "week": week, "games": [],
           "conflicts": plan_res["conflicts"], "unmatched": plan_res["unmatched"], "touched_teams": []}
    if dry_run:
        return {**out, "planned_out": plan_res["add"], "planned_clear": plan_res["remove"]}
    before = unavailable_players(week, list(gmap), ROOT)
    touched = apply_plan(ledger, plan_res, week)
    if touched:
        save_ledger(ledger, 2026, ROOT)
    # rebuild_teams: sheets whose season_long rows changed outside this function (IR tracker).
    # Rebuilt here, between `before` and `after`, so their changes show up in the game list.
    touched |= {t for t in rebuild_teams if t in gmap}
    for team in sorted(touched):
        rebuild_sheet(team, week, ledger)
    after = unavailable_players(week, list(gmap), ROOT)
    out["touched_teams"] = sorted(touched)
    by_game = {}
    for team, g in gmap.items():
        by_game.setdefault(g, []).append(team)

    def disp(k):
        r = season_by_team[k[1]].get(k[0])
        return (r or {}).get("player_name", k[0]), r

    for g, teams in sorted(by_game.items()):
        added = [disp(k) for k in sorted(after - before) if k[1] in teams]
        removed = [disp(k) for k in sorted(before - after) if k[1] in teams]
        if not (added or removed):
            continue
        out["games"].append({
            "game": g, "away": g.split("@")[0], "home": g.split("@")[1],
            "added": [n for n, _ in added], "removed": [n for n, _ in removed],
            # a name not in season_long (r is None) is treated as material: better a resim than a miss
            "material": any(r is None or _is_material(r) for _, r in added + removed),
        })
    return out


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("week", type=int)
    ap.add_argument("--report", default=REPORT_PATH)
    ap.add_argument("--games", help="comma list AWAY@HOME; only these games are touched (default: every game in the week)")
    ap.add_argument("--dry-run", action="store_true")
    a = ap.parse_args()
    res = sync_week(a.week, a.games.split(",") if a.games else None, a.report, dry_run=a.dry_run)
    print(f"Report generated {res['report_generated_at']}  (rerun the Injury Report page's Run button if stale)")
    if a.dry_run:
        for team, name, _, st in res["planned_out"]:
            print(f"  OUT  {team:3} {name}  (DK {st})")
        for team, key in res["planned_clear"]:
            print(f"  CLEAR {team:3} {key} (no longer OUT in report)")
    for g in res["games"]:
        print(f"  {g['game']}: now out {g['added']}  back in {g['removed']}  {'MATERIAL' if g['material'] else 'minor'}")
    for c in res["conflicts"]:
        print("  CONFLICT", *c)
    for t, n in res["unmatched"]:
        print(f"  UNMATCHED {t} {n}  (not in season_long sheet -- add/clean by hand)")
    if not a.dry_run and res["games"]:
        print("Next: scripts/roster_management/injury_apply.py runs compile + resim for material games.")


if __name__ == "__main__":
    main()
