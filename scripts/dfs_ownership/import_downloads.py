"""File the DK standings exports sitting in your Downloads folder.

You download `contest-standings-<id>.zip` from DK (one per contest, any order,
no renaming); this script works out what each one is and files it:

    venv\\Scripts\\python.exe scripts/dfs_ownership/import_downloads.py
    ... --dry-run            # show what would happen, write nothing
    ... --archive-zips       # afterwards move filed zips to <Downloads>/imported_standings/
    ... --downloads D:\\dk    # another folder; --since-days 14 (default) limits by file age

For each id it asks DK's public contest-detail endpoint (no login) for the
contest's name, entry fee, entries per user, prize pool, start time and draft
group, then:
  * week  = from the start time; slate folder = showdown_<A>_<H> / main_slate /
    classic_* (matched by draft group), see contest_filing.slate_folder;
  * file  = <slug>_<price>_<N>max.csv in data/dfs_ownership/<year>/week_NN/<slate>/
    (a second contest with the same stem gets a prize tag, see contest_filing);
  * the payout table is saved into that slate's payouts.json.
A contest already on disk (same stem, same field size) is reported as "have"
and left alone, so re-running is safe. Satellites, Best Ball, Snake etc. are
skipped; qualifiers (King of the Desert, Pocket Cup ...) are filed.

Nothing here logs in to DraftKings or automates the export itself -- the
download click stays with you.
"""
from __future__ import annotations

import argparse
import glob
import os
import shutil
import sys
import time

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from scripts.dfs_ownership import contest_filing as cf  # noqa: E402
from src.scrapers.dk_scraper import CONTEST_DETAIL_URL, _fetch_json, get_dk_contest_payout  # noqa: E402


def find_exports(folder: str, since_days: float) -> dict:
    """{contest_id: newest matching file} for DK export names in `folder`
    modified within `since_days` (zip or csv named contest-standings-<id>...)."""
    cutoff = time.time() - since_days * 86400
    found: dict = {}
    for p in glob.glob(os.path.join(folder, "contest-standings-*")):
        if not p.lower().endswith((".zip", ".csv")) or os.path.getmtime(p) < cutoff:
            continue
        cid = cf.standings_filename_id(p)
        if cid and (cid not in found or os.path.getmtime(p) > os.path.getmtime(found[cid])):
            found[cid] = p
    return found


def run(folder: str, year: int, since_days: float, dry_run: bool, archive_zips: bool,
        fetch_detail=None, fetch_payout=None, archive: str | None = None, pause: float = 0.3) -> list:
    """Import every export in `folder`; returns the per-file result dicts
    (each with `id` and `path` added). Network hooks are injectable for tests."""
    fetch_detail = fetch_detail or (lambda cid: _fetch_json(CONTEST_DETAIL_URL.format(contest_id=cid)))
    fetch_payout = fetch_payout or get_dk_contest_payout
    sched = cf.load_schedule()
    results = []
    for cid, path in sorted(find_exports(folder, since_days).items()):
        kw = {"archive": archive} if archive else {}
        res = cf.import_standings(path, cid, year, sched, fetch_detail, fetch_payout, dry_run=dry_run, **kw)
        res.update({"id": cid, "path": path})
        results.append(res)
        if archive_zips and not dry_run and res["status"] in ("imported", "have"):
            dest = os.path.join(folder, "imported_standings")
            os.makedirs(dest, exist_ok=True)
            shutil.move(path, os.path.join(dest, os.path.basename(path)))
        time.sleep(pause)
    return results


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--downloads", default=os.path.join(os.path.expanduser("~"), "Downloads"))
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--since-days", type=float, default=14)
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--archive-zips", action="store_true")
    a = ap.parse_args()
    res = run(a.downloads, a.year, a.since_days, a.dry_run, a.archive_zips)
    if not res:
        print(f"No contest-standings-<id>.zip/.csv files from the last {a.since_days:g} days in {a.downloads}")
        return
    counts: dict = {}
    for r in res:
        counts[r["status"]] = counts.get(r["status"], 0) + 1
        where = r.get("file") or ""
        print(f"{r['status']:9s} {r['id']}  {r.get('name', '')[:52]:52s} {where}  {r.get('reason', '')}")
    print("\n" + ", ".join(f"{n} {k}" for k, n in sorted(counts.items())) + (" (dry run)" if a.dry_run else ""))


if __name__ == "__main__":
    main()
