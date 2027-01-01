"""One command for the DK standings-export routine (run daily, and after each slate day).

    venv\\Scripts\\python.exe scripts/dfs_ownership/contest_watch_daily.py             # 1. refresh the list
    venv\\Scripts\\python.exe scripts/dfs_ownership/contest_watch_daily.py --import    # 2. file what you downloaded

Step 1 (default): pull the DK lobby (records the contests worth tracking in the durable
watchlist), top the watchlist up from the saved ledger/payout tables, and rebuild the
click-through page data/postmortem/export_worklist.html for every week still inside DK's
~10-day export window, shortlist only (rules: contest_watch.is_wanted). Open it, click
Export Lineups to CSV on each row, leave the zips in Downloads.

Step 2 (--import): file the zips from Downloads into data/dfs_ownership/<year>/week_NN/<slate>/
(named <contest>_<fee>_<N>max.csv, payout table saved), then rebuild the page so the counts
drop. --archive-zips also moves the filed zips to Downloads/imported_standings.

Before step 2: --check lists what is still missing from Downloads and writes a linked report to
data/postmortem/download_check.html (READY / NOT READY); --dedupe removes double downloads first
(rules in check_downloads.py); --open shows the page; --skip <id> gives up on a contest.

Inputs : DK public lobby + contest-detail endpoints (no login), the watchlist, Downloads.
Outputs: the watchlist, the standings archive, and the HTML page. Never touches DK's site
         beyond those public reads: the Export click stays manual.
Purpose: collapse watch_contests.py + export_worklist.py + import_downloads.py into one
         command for RUNBOOK D4.
"""
from __future__ import annotations

import argparse
import os
import pathlib
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from scripts.dfs_ownership import check_downloads as cd  # noqa: E402
from scripts.dfs_ownership import export_worklist as ew  # noqa: E402
from scripts.dfs_ownership import import_downloads as imp  # noqa: E402
from scripts.dfs_ownership import watch_contests as wc  # noqa: E402
from src.scrapers import contest_watch as cw  # noqa: E402
from src.scrapers.dk_scraper import CONTEST_DETAIL_URL, _fetch_json  # noqa: E402


def refresh_watchlist() -> None:
    """Pull the lobby (fail-soft: a DK hiccup must not stop the page) and seed from disk."""
    before = len(cw.load_watchlist())
    try:
        from src.scrapers import dk_scraper
        dk_scraper.get_dk_slates(force_refresh=True)
        print(f"Lobby pulled: watchlist {before} -> {len(cw.load_watchlist())} contests")
    except Exception as exc:  # network / DK outage
        print(f"Lobby pull failed ({type(exc).__name__}: {exc}); using the saved watchlist")
    print(f"Seeded from ledger + payouts: +{wc.seed()} contests")


def import_zips(downloads: str, year: int, since_days: float, archive_zips: bool) -> None:
    """File every contest-standings export in `downloads`; print one line per file and a tally."""
    res = imp.run(downloads, year, since_days, False, archive_zips)
    if not res:
        print(f"No contest-standings files from the last {since_days:g} days in {downloads}")
        return
    counts: dict = {}
    for r in res:
        counts[r["status"]] = counts.get(r["status"], 0) + 1
        if r["status"] != "have":
            print(f"  {r['status']:9s} {r['id']}  {r.get('name', '')[:52]:52s} {r.get('file') or ''} {r.get('reason', '')}")
    print("Import: " + ", ".join(f"{n} {k}" for k, n in sorted(counts.items())))


def check(rows: list, downloads: str, since_days: float, remove_doubles: bool, skip: list) -> str:
    """--check / --dedupe: compare the worklist with what is in Downloads (check_downloads.py),
    print the result and write the linked report page; returns the page's path."""
    found = cd.scan(downloads, since_days)
    deleted, moved = cd.dedupe(found, downloads) if remove_doubles else ([], [])
    skips = cd.add_skips(skip) if skip else cd.load_skips()
    expected = [r for r in rows if not r["have"] and not r["pending"] and int(r["contest_id"]) not in skips]
    res = cd.compare(expected, found, lambda cid: _fetch_json(CONTEST_DETAIL_URL.format(contest_id=cid)))
    cd.report(res, expected, found, sum(1 for r in rows if r["pending"] and not r["have"]), deleted, moved)
    page = ew.write_text(cd.render(res, expected), cd.REPORT_PATH)
    print(f"Report with links: {os.path.relpath(page, ROOT)}")
    return page


def open_in_browser(path: str) -> None:
    """Open the page in Chrome or Edge. The plain file association can be Word, which ignores the
    page's buttons, so the browser is launched by name; prints the path if neither is found."""
    roots = [os.environ.get(k, "") for k in ("ProgramFiles", "ProgramFiles(x86)", "LOCALAPPDATA")]
    for tail in (r"Google\Chrome\Application\chrome.exe", r"Microsoft\Edge\Application\msedge.exe"):
        for root in roots:
            exe = os.path.join(root, tail)
            if root and os.path.exists(exe):
                subprocess.Popen([exe, pathlib.Path(path).as_uri()])
                return
    print(f"No Chrome or Edge found; open {path} in a browser yourself")


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--import", dest="do_import", action="store_true", help="file the zips from Downloads first")
    ap.add_argument("--check", action="store_true", help="report what is missing from Downloads; changes nothing")
    ap.add_argument("--dedupe", action="store_true", help="remove double downloads, then report")
    ap.add_argument("--skip", type=int, nargs="+", default=[], metavar="ID",
                    help="with --check/--dedupe: stop counting these contest ids as missing (remembered)")
    ap.add_argument("--archive-zips", action="store_true", help="with --import: move filed zips to Downloads/imported_standings")
    ap.add_argument("--downloads", default=os.path.join(os.path.expanduser("~"), "Downloads"))
    ap.add_argument("--since-days", type=float, default=14)
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--week", type=int, help="only this week (default: every week inside the window)")
    ap.add_argument("--all", action="store_true", help="every watched contest, not just the shortlist")
    ap.add_argument("--out", default=ew.OUT_PATH)
    ap.add_argument("--open", action="store_true", help="open the page in Chrome/Edge (the buttons need a browser)")
    a = ap.parse_args()

    if a.check or a.dedupe:
        rows = ew.build_rows(a.year, cw.EXPORT_WINDOW_DAYS, a.week, wanted_only=not a.all)
        page = check(rows, a.downloads, a.since_days, a.dedupe, a.skip)
        if a.open:
            open_in_browser(page)
        return
    if a.do_import:
        import_zips(a.downloads, a.year, a.since_days, a.archive_zips)
    else:
        refresh_watchlist()
    rows = ew.build_rows(a.year, cw.EXPORT_WINDOW_DAYS, a.week, wanted_only=not a.all)
    page = ew.write_page(rows, a.out)
    ew.summarize(rows, page)
    if a.open:
        open_in_browser(page)
    urgent = [r for r in rows if r["left"] <= 2 and not r["have"] and not r["pending"]]
    if urgent:
        print(f"!! {len(urgent)} contests close their export window within 2 days (red on the page)")


if __name__ == "__main__":
    main()
