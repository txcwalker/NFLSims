"""Track players DraftKings lists on IR and keep the season roster sheets in step.

Problem (2026-11-24): IR was only handled as a one-week "out" in the ledger
(auto "active" the week after), and a season sheet's guessed return_week could
pass while the player was still on IR, so he walked back into the sims.

Rule: once DK tags a player IR, his season_long row becomes roster_slot=ir,
return_week=99 and STAYS that way until Cam releases him. DK dropping the tag
does NOT release him: DK shows some IR players untagged (Terrell Jennings,
season-ending IR, 2026-11-24). Instead the run reports a "possible return".

Rows already held out past this week are left as they are, so a hand-set return
week is respected until it arrives while DK still says IR. A manual Game
Explorer "active" for this week or later wins (reported as a conflict).

Files  : data/overrides/2026/ir_tracker.json (tracked; history of every hold,
         including the row values it replaced) and season_long/{TEAM}.csv.
Usage  : venv\\Scripts\\python.exe scripts/roster_management/ir_tracker.py list
         venv\\Scripts\\python.exe scripts/roster_management/ir_tracker.py sync <week> [--dry-run]
         venv\\Scripts\\python.exe scripts/roster_management/ir_tracker.py release NE "Romeo Doubs" [--return-week 14]
After sync/release, run injury_apply.py to rebuild sheets, compile and resim.
"""
import argparse
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.abspath(os.path.join(HERE, "..", "..")))

from roster_feed_v_0_1_0 import read_rows, write_rows, match_key  # noqa: E402
from dfs_status_ledger import load_ledger  # noqa: E402
from src.data_pipeline.player_match import find_name  # noqa: E402
from src.data_pipeline.week_roster_v_0_1_0 import (  # noqa: E402
    GONE_SLOTS, RESERVE_SLOTS, parse_return_week,
)

ROOT = os.path.abspath(os.path.join(HERE, "..", ".."))
REPORT_PATH = os.path.join(ROOT, "data", "injury_report", "dk_injury_report_latest.json")
HOLD_WEEK = 99


def tracker_path(root=ROOT):
    return os.path.join(root, "data", "overrides", "2026", "ir_tracker.json")


def season_path(team, root=ROOT):
    return os.path.join(root, "data", "overrides", "2026", "season_long", f"{team}.csv")


def load_tracker(root=ROOT):
    """Output: {team: {match_key: record}}; {} before the first sync."""
    try:
        with open(tracker_path(root), encoding="utf-8") as f:
            return json.load(f)
    except OSError:
        return {}


def save_tracker(tracker, root=ROOT):
    """Atomic write: this file is the only record of what each hold replaced."""
    path = tracker_path(root)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path + ".tmp", "w", encoding="utf-8") as f:
        json.dump(tracker, f, indent=2, sort_keys=True)
    os.replace(path + ".tmp", path)


def dk_listings(report):
    """Input: injury report. Output: {team: {name: status}} for every skill
    player DK lists. Falls back to the tagged-player rows for a report written
    before `dk_rosters` existed (then only tagged players are known). A name
    seen on several slates is IR if any of them says IR."""
    out = {}
    rosters = report.get("dk_rosters")
    if rosters:
        pairs = [(t, r["name"], r.get("status")) for t, rows in rosters.items() for r in rows]
    else:
        pairs = [(p.get("team"), p.get("name"), p.get("dk_status")) for p in report.get("players", [])]
    for team, name, status in pairs:
        if out.setdefault(team, {}).get(name) != "IR":
            out[team][name] = status
    return out


def is_held(row, week):
    """True when the season row already keeps the player off the field in `week`."""
    slot = (row.get("roster_slot") or "active").strip().lower()
    if slot in GONE_SLOTS:
        return True
    return slot in RESERVE_SLOTS and parse_return_week(row.get("return_week")) > week


def _manual_active(ledger, team, key, week):
    """True if Cam explicitly set the player active for `week` or later."""
    entries = ledger.get(team, {}).get(key, {}).get("entries", [])
    return any(int(e["week"]) >= week and e.get("status") == "active" and not e.get("auto") for e in entries)


def plan_ir(listings, season, tracker, ledger, week):
    """Pure core (mutates nothing).
    Inputs: listings (dk_listings), season {team: [season rows]}, tracker,
    ledger, week.
    Output: {hold: [{team, name, status_before...}], seen: [(team, key, name)],
    conflicts: [(team, name, why)], possible_returns: [{team, name, dk_status}]}."""
    res = {"hold": [], "seen": [], "conflicts": [], "possible_returns": []}
    for team, players in sorted(listings.items()):
        rows = {r["player_name"]: r for r in season.get(team, []) if r.get("player_name")}
        for dk_name, status in sorted(players.items()):
            ours = find_name(dk_name, rows)
            if ours is None:
                continue                 # not on our sheet, so he cannot be simmed
            row, key = rows[ours], match_key(ours)
            rec = tracker.get(team, {}).get(key)
            if status == "IR":
                slot = (row.get("roster_slot") or "active").strip().lower()
                if slot in GONE_SLOTS:
                    continue
                if _manual_active(ledger, team, key, week):
                    res["conflicts"].append((team, ours, "DK says IR but you set him active in the Game Explorer"))
                    continue
                res["seen"].append((team, key, ours))
                if not is_held(row, week):
                    res["hold"].append({"team": team, "name": ours, "key": key, "dk_name": dk_name,
                                        "roster_slot": row.get("roster_slot") or "",
                                        "return_week": row.get("return_week") or "",
                                        "pos": row.get("pos")})
            elif rec and not rec.get("released") and is_held(row, week):
                res["possible_returns"].append({"team": team, "name": ours, "dk_status": status or "None"})
    return res


def sync_ir(week, report, root=ROOT, dry_run=False):
    """Inputs: week, injury report dict, repo root, dry_run.
    Output: plan_ir()'s dict plus touched_teams. Writes season_long sheets and
    the tracker unless dry_run."""
    listings = dk_listings(report)
    sheets = {t: read_rows(season_path(t, root)) for t in listings if os.path.exists(season_path(t, root))}
    season = {t: rows for t, (_, rows) in sheets.items()}
    tracker = load_tracker(root)
    res = plan_ir(listings, season, tracker, load_ledger(2026, root), week)
    res["touched_teams"] = sorted({h["team"] for h in res["hold"]})
    if dry_run:
        return res
    stamp = str(report.get("generated_at") or "")[:10]
    for team, key, name in res["seen"]:
        rec = tracker.setdefault(team, {}).get(key)
        if rec is None or rec.get("released"):
            rec = tracker[team][key] = {"player_name": name, "first_week": week, "first_seen": stamp,
                                        "history": (rec or {}).get("history", [])}
        rec["last_seen_ir"] = stamp
    for hold in res["hold"]:
        team = hold["team"]
        cols, rows = sheets[team]
        for r in rows:
            if r.get("player_name") == hold["name"]:
                r["roster_slot"] = "ir"
                r["return_week"] = str(HOLD_WEEK)
                tag = f"DK IR {stamp} (ir_tracker)"
                if "(ir_tracker)" not in (r.get("note") or ""):
                    r["note"] = "; ".join(x for x in (tag, (r.get("note") or "").strip()) if x)
        tracker[team][hold["key"]]["history"].append(
            {"week": week, "replaced": {"roster_slot": hold["roster_slot"], "return_week": hold["return_week"]}})
    for team in res["touched_teams"]:
        cols, rows = sheets[team]
        write_rows(season_path(team, root), cols, rows)
    if res["seen"]:
        save_tracker(tracker, root)
    return res


def release(team, name, return_week=None, root=ROOT):
    """Inputs: team abbr, player name, return_week (int, or None = active now).
    Output: the sheet's player name. Sets the season row back to active (or ir
    with that return week) and marks the hold released. If DK still tags him IR,
    the next sync holds him again -- by design."""
    cols, rows = read_rows(season_path(team, root))
    ours = find_name(name, [r.get("player_name") for r in rows])
    if ours is None:
        raise SystemExit(f"{name} is not on the {team} season sheet.")
    for r in rows:
        if r.get("player_name") == ours:
            r["roster_slot"] = "ir" if return_week else "active"
            r["return_week"] = str(return_week) if return_week else ""
            r["note"] = "; ".join(p for p in (r.get("note") or "").split("; ") if "(ir_tracker)" not in p)
    write_rows(season_path(team, root), cols, rows)
    tracker = load_tracker(root)
    rec = tracker.get(team, {}).get(match_key(ours))
    if rec:
        rec["released"] = {"return_week": return_week}
        save_tracker(tracker, root)
    return ours


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    sub.add_parser("list")
    s = sub.add_parser("sync")
    s.add_argument("week", type=int)
    s.add_argument("--dry-run", action="store_true")
    r = sub.add_parser("release")
    r.add_argument("team")
    r.add_argument("name")
    r.add_argument("--return-week", type=int)
    a = ap.parse_args()
    if a.cmd == "list":
        for team, book in sorted(load_tracker().items()):
            for rec in book.values():
                state = "released" if rec.get("released") else "held"
                print(f"{team:3} {rec['player_name']:26} {state:8} since wk{rec['first_week']} "
                      f"(DK last said IR {rec.get('last_seen_ir')})")
    elif a.cmd == "sync":
        with open(REPORT_PATH, encoding="utf-8") as f:
            res = sync_ir(a.week, json.load(f), dry_run=a.dry_run)
        for h in res["hold"]:
            print(f"  HOLD {h['team']:3} {h['name']} (was {h['roster_slot'] or 'active'} {h['return_week']})")
        for c in res["conflicts"]:
            print("  CONFLICT", *c)
        for p in res["possible_returns"]:
            print(f"  POSSIBLE RETURN {p['team']} {p['name']} (DK {p['dk_status']}) -- release if real")
        print(f"{len(res['seen'])} DK IR players on our sheets, {len(res['hold'])} newly held"
              + (" (dry run, nothing written)" if a.dry_run else ""))
    else:
        name = release(a.team.upper(), a.name, a.return_week)
        print(f"Released {name} ({a.team.upper()}). Now run injury_apply.py to rebuild, compile and resim.")


if __name__ == "__main__":
    main()
