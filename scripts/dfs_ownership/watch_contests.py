"""Keep the durable list of big DK tournaments (data/contest_watch/watchlist.json).

    venv\\Scripts\\python.exe scripts/dfs_ownership/watch_contests.py snapshot   # pull the lobby now, record watched contests
    venv\\Scripts\\python.exe scripts/dfs_ownership/watch_contests.py seed       # back-fill from the contest ledger + saved payouts.json files
    venv\\Scripts\\python.exe scripts/dfs_ownership/watch_contests.py list       # what is on the list

The list also grows by itself: dk_scraper records the watched contests on every
lobby pull (so using the site is enough), `snapshot` just makes a pull happen
when nobody has used the site. The rules for what is "watched" live in
src/scrapers/contest_watch.py (entry fees 0.50-1,500, Luxury Box / Thunderdome /
Game Changer at any fee, King of the Desert / Pocket Cup / Fantasy Championship
/ Ultimate Main Event qualifiers and finals; cash games and satellites out).

Run `snapshot` once a day (Windows Task Scheduler) if the site is not open daily.
`seed` is idempotent; it is how contests seen before the watchlist existed are
recovered (start dates from the ledger's day labels are approximate and marked so).
"""
from __future__ import annotations

import argparse
import glob
import json
import os
import re
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from src.scrapers import contest_watch as cw  # noqa: E402

ARCHIVE = os.path.join(ROOT, "data", "dfs_ownership")
LEDGER = os.path.join(ROOT, "data", "dk_contest_ledger.json")


def records_from_ledger(path: str = LEDGER) -> list:
    """Ledger rows -> watchlist records. Rows saved before 2026-12-14 have only a
    day label ('Sun 1:00PM'), so their start is derived from the last sighting
    and flagged start_approx; newer rows carry the real start_ms."""
    out = []
    for dg, contests in (cw.load_json_lenient(path, {}) or {}).items():
        for c in contests.values():
            rec = {k: v for k, v in c.items() if k != "payout_summary"}
            rec["dg"] = int(dg)
            if not rec.get("start_ms"):
                rec["start_ms"] = cw.derive_start_ms(rec.get("start_time"), rec.get("last_seen") or 0)
                rec["start_approx"] = rec["start_ms"] is not None
            out.append(rec)
    return out


def records_from_payouts(archive: str = ARCHIVE, year: int = 2026) -> list:
    """Saved payouts.json contests -> watchlist records. A real ISO start time
    is exact; the older rows hold only a day label ('Sun 1:00PM'), so their
    start is derived from when the table was fetched and flagged approximate."""
    import pandas as pd
    out = []
    for p in glob.glob(os.path.join(archive, str(year), "week_*", "*", "payouts.json")):
        doc = cw.load_json_lenient(p, {}) or {}
        for c in doc.get("contests", []):
            st = c.get("start_time") or ""
            ms, approx = None, None
            if re.match(r"\d{4}-\d{2}-\d{2}T", st):  # real ISO time (not a label like "Thu 1:00PM")
                ms, approx = int(pd.to_datetime(st, utc=True).timestamp() * 1000), False
            elif c.get("fetched_at"):
                ms = cw.derive_start_ms(st, pd.to_datetime(c["fetched_at"], utc=True).timestamp())
                approx = ms is not None
            out.append({"contest_id": c["contest_id"], "name": c["name"], "entry_fee": c.get("entry_fee"),
                        "prize_pool": c.get("prize_pool"), "max_entries": c.get("max_entries"),
                        "max_entries_per_user": c.get("max_entries_per_user"),
                        "start_ms": ms, "start_approx": approx, "dg": doc.get("draft_group_id")})
    return out


def seed() -> int:
    """Merge ledger then payouts (real start times win). Returns new records."""
    n = cw.merge_records(records_from_ledger())
    n += cw.merge_records(records_from_payouts())
    return n


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("cmd", choices=["snapshot", "seed", "list"])
    a = ap.parse_args()
    if a.cmd == "snapshot":
        from src.scrapers import dk_scraper
        before = len(cw.load_watchlist())
        dk_scraper.get_dk_slates(force_refresh=True)  # one lobby fetch; the scraper records watched contests itself
        after = len(cw.load_watchlist())
        print(f"Lobby pulled: watchlist {before} -> {after} contests (+{after - before})")
    elif a.cmd == "seed":
        print(f"Seeded: +{seed()} new contests; watchlist now {len(cw.load_watchlist())}")
    else:
        wl = cw.load_watchlist()
        print(f"{len(wl)} contests on the watchlist ({os.path.relpath(cw.WATCHLIST_PATH, ROOT)})")
        for r in sorted(wl.values(), key=lambda r: -(r.get("prize_pool") or 0))[:25]:
            print(f"  {r['contest_id']}  ${r.get('entry_fee'):>7g}  ${(r.get('prize_pool') or 0):>11,.0f}  {r['name'][:60]}")


if __name__ == "__main__":
    main()
