"""Print the DK-vs-our-rosters and sim-vs-sheets disagreements for a week.

Same data as the Injury Report page's "Roster check" panel; logic lives in
src/data_pipeline/dk_roster_check.py. Read-only. DK data comes from the last
injury report run (run it first if stale).

Usage: venv\\Scripts\\python.exe scripts/roster_management/roster_check.py [--week N] [--all]
       --all also lists players DK has that our sheets do not (mostly practice squad)
"""
import argparse
import json
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.abspath(os.path.join(HERE, "..", "..")))

import injury_ledger_sync as sync  # noqa: E402
from src.data_pipeline.dk_roster_check import run_check  # noqa: E402


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--week", type=int)
    ap.add_argument("--all", action="store_true")
    a = ap.parse_args()
    week = a.week or sync.current_week()
    with open(sync.REPORT_PATH, encoding="utf-8") as f:
        report = json.load(f)
    r = run_check(week, report, sync.ROOT)
    print(f"Week {week} · DK data {r['dk_generated_at']} · {len(r['teams_checked'])} teams checked")
    if not r["has_dk_rosters"]:
        print("  This report has no full DK rosters -- rerun the injury report.")
    if r["teams_missing"]:
        print("  Not posted on DK:", ", ".join(r["teams_missing"]))
    print(f"\nSTALE SIMS ({len(r['stale_sims'])})")
    for s in r["stale_sims"]:
        who = [f"{g['team']} {g['name']}" for g in s["ghosts"]]
        who += [f"{q['team']} QB sim={q['sim']} roster={q['roster']}" for q in s["qb"]]
        print(f"  {'**' if s['material'] else '  '} {s['away']}@{s['home']}: {', '.join(who)}")
    print(f"\nSTARTING QB ({len(r['qb'])})")
    for q in r["qb"]:
        cands = ", ".join(f"{c['name']} ${c['salary']}" + (f" {c['status']}" if c["status"] not in ("None", None, "") else "")
                          for c in q["candidates"])
        print(f"  {q['team']:3} ours: {q['ours']} (DK: {q['ours_dk_status']})  DK top: {q['dk'] or 'tie/unclear'}  [{cands}]")
    for title, key, fmt in (
        ("DK SAYS OUT, WE PLAY HIM", "should_be_out", lambda x: f"{x['name']} ({x['pos']}) DK {x['dk_status']}"),
        ("ON OUR ROSTER, NOT ON DK", "not_on_dk",
         lambda x: f"{x['name']} ({x['pos']})" + (f" -- DK has him on {x['dk_team']}" if x["dk_team"] else "")),
        ("WE HOLD OUT, DK SHOWS NO TAG", "held_out", lambda x: f"{x['name']} ({x['pos']}) -- {x['why']}"),
    ):
        print(f"\n{title} ({len(r[key])})")
        for x in r[key]:
            print(f"  {x['team']:3} {fmt(x)}")
    above = [x for x in r["dk_only"] if x["above_min"]]
    shown = r["dk_only"] if a.all else above
    print(f"\nON DK, NOT ON OUR ROSTER ({len(r['dk_only'])} total, {len(above)} priced above minimum)")
    for x in shown:
        print(f"  {x['team']:3} {x['name']} ({x['pos']}) ${x['salary']} DK {x['dk_status']}")


if __name__ == "__main__":
    main()
