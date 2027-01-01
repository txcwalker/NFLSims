"""Recover contests the lobby pulls never recorded, by scanning contest ids near known ones.

    venv\\Scripts\\python.exe scripts/dfs_ownership/scan_contest_ids.py --week 13
    ... --band 600 --max-requests 6000 --delay 0.3 --dry-run

Why: the lobby only lists upcoming/live contests, so a contest we never saw while it was open has
no id on file (the ledger bug lost week 13's). DK still serves any settled contest by id
(https://api.draftkings.com/contests/v1/contests/<id>), and a slate's contests are created as one
block of nearby ids, so the unknown contests sit next to ones we know.

How: take the watchlist's contests for --week as seeds, scan +-band ids around each (overlaps
merged), and widen an edge in steps while NFL contests keep turning up inside its last `tail`
ids. NFL hits that pass contest_watch.is_watched are merged into the watchlist. Results (including
"not NFL" and "no such id") are cached in data/contest_watch/scan_cache.json so a rerun, or a
wider scan, never repeats a request.

Politeness: public endpoint, no login, one request at a time with --delay between them. Aborts
after 8 consecutive HTTP/network failures (429/403/5xx) instead of hammering.

Inputs : watchlist seeds; DK public contest-detail endpoint. Outputs: the watchlist, scan cache.
"""
from __future__ import annotations

import argparse
import os
import sys
import time
from datetime import datetime, timezone

import requests

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from scripts.dfs_ownership import export_worklist as ew  # noqa: E402
from src.scrapers import contest_watch as cw  # noqa: E402

DETAIL_URL = "https://api.draftkings.com/contests/v1/contests/{cid}?format=json"
CACHE_PATH = os.path.join(ROOT, "data", "contest_watch", "scan_cache.json")
MAX_FAILS = 8


def load_cache(path: str = CACHE_PATH) -> dict:
    """{id(str): record dict | None}. None = fetched, nothing to keep (not NFL / no such id)."""
    return cw.load_json_lenient(path, {}) or {}


def to_record(detail: dict) -> dict | None:
    """DK contestDetail -> watchlist record, or None when it is not an NFL contest.

    Inputs: the `contestDetail` dict. Output: record dict shaped like the lobby's (start_approx False)."""
    if (detail.get("sport") or "").upper() != "NFL":
        return None
    # DK writes e.g. "2026-12-06T18:00:00.0000000Z" (7 fractional digits, UTC): keep the first 19 chars
    start = datetime.strptime(detail["contestStartTime"][:19], "%Y-%m-%dT%H:%M:%S").replace(tzinfo=timezone.utc)
    return {"contest_id": int(detail["contestKey"]), "name": detail.get("name"), "entry_fee": detail.get("entryFee"),
            "prize_pool": detail.get("totalPayouts"), "max_entries": detail.get("maximumEntries"),
            "current_entries": detail.get("entries"), "max_entries_per_user": detail.get("maximumEntriesPerUser"),
            "guaranteed": detail.get("isGuaranteed"), "dg": detail.get("draftGroupId"),
            "start_ms": int(start.timestamp() * 1000), "start_approx": False}


def fetch(cid: int, session: requests.Session):
    """('ok', detail) | ('none', None) for a 404 | ('fail', None) for anything worth backing off on."""
    try:
        r = session.get(DETAIL_URL.format(cid=cid), timeout=20)
    except requests.RequestException:
        return "fail", None
    if r.status_code == 404:
        return "none", None
    if r.status_code != 200:
        return "fail", None
    try:
        return "ok", r.json().get("contestDetail") or {}
    except ValueError:
        return "fail", None


def intervals(seeds: list, band: int) -> list:
    """Sorted seed ids -> merged [lo, hi] intervals of +-band."""
    out: list = []
    for s in sorted(seeds):
        lo, hi = s - band, s + band
        if out and lo <= out[-1][1] + 1:
            out[-1][1] = max(out[-1][1], hi)
        else:
            out.append([lo, hi])
    return out


def scan(seeds: list, band: int, step: int, tail: int, max_requests: int, delay: float,
         dry_run: bool = False, fetcher=None, cache_path: str = CACHE_PATH, log=print,
         relevant=None, max_widen: int = 1500) -> dict:
    """Scan around `seeds`; returns {'requests', 'nfl_found', 'new_watched', 'stopped'}.

    Purpose: the loop described in the module docstring. `fetcher(cid)` is injectable for tests.
    `relevant(rec) -> bool` decides which hits justify widening an edge (default: any NFL
    contest). The real run passes "watched contest starting inside the target week's window":
    plain "is NFL" kept widening through hundreds of unrelated Best Ball contests, which burned
    the whole request budget on one block. `max_widen` caps the extra requests per interval so
    one block cannot starve the others. The cache is saved every 200 requests (a killed run keeps
    its work) and the watchlist is merged at the end."""
    relevant = relevant or (lambda rec: True)
    cache = load_cache(cache_path)
    session = requests.Session()
    fetcher = fetcher or (lambda cid: fetch(cid, session))
    ivs = intervals(seeds, band)
    reqs = fails = nfl = 0
    new_records: list = []
    stopped = ""

    def probe(cid: int) -> bool:
        """Fetch (or recall) one id; True if it is an NFL contest."""
        nonlocal reqs, fails, nfl, stopped
        key = str(cid)
        if key in cache:
            return cache[key] is not None
        if dry_run or reqs >= max_requests or stopped:
            return False
        status, detail = fetcher(cid)
        reqs += 1
        time.sleep(delay)
        if status == "fail":
            fails += 1
            if fails >= MAX_FAILS:
                stopped = f"stopped after {MAX_FAILS} consecutive failures"
            return False
        fails = 0
        rec = to_record(detail) if status == "ok" else None
        cache[key] = rec
        if rec:
            nfl += 1
            new_records.append(rec)
        if reqs % 200 == 0 and not dry_run:
            cw.atomic_write_json(cache_path, cache)
        return rec is not None

    for iv in ivs:
        lo, hi = iv
        # inside the band: everything
        for cid in range(lo, hi + 1):
            probe(cid)
        # widen each edge while relevant contests keep appearing in the newest `step` ids
        widen_start = reqs
        for edge, sign in (("lo", -1), ("hi", 1)):
            while not stopped and reqs < max_requests and reqs - widen_start < max_widen:
                start = (iv[0] if edge == "lo" else iv[1]) + sign
                chunk = [start + sign * i for i in range(step)]
                hits = sum(1 for c in chunk if probe(c) and relevant(cache.get(str(c)) or {}))
                if edge == "lo":
                    iv[0] = chunk[-1]
                else:
                    iv[1] = chunk[-1]
                log(f"  {edge} edge -> {iv[0] if edge == 'lo' else iv[1]}: {hits} NFL in the last {step}  ({reqs} requests so far)")
                if hits == 0:
                    break
        if stopped or reqs >= max_requests:
            break
    if not dry_run:
        cw.atomic_write_json(cache_path, cache)
    added = 0 if dry_run else cw.merge_records(new_records)
    return {"requests": reqs, "nfl_found": nfl, "new_watched": added, "stopped": stopped,
            "intervals": [tuple(i) for i in ivs]}


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--week", type=int, required=True, help="seed from the watchlist contests of this week")
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--band", type=int, default=600, help="ids to scan each side of every seed")
    ap.add_argument("--step", type=int, default=250, help="widening step while an edge keeps finding NFL contests")
    ap.add_argument("--tail", type=int, default=250, help=argparse.SUPPRESS)
    ap.add_argument("--max-requests", type=int, default=6000)
    ap.add_argument("--delay", type=float, default=0.3, help="seconds between requests")
    ap.add_argument("--dry-run", action="store_true", help="plan only: print the intervals, fetch nothing")
    a = ap.parse_args()
    seeds = [int(r["contest_id"]) for r in ew.build_rows(a.year, 60, a.week)]
    if not seeds:
        sys.exit(f"No watchlist contests for week {a.week} to seed from.")
    ivs = intervals(seeds, a.band)
    total = sum(hi - lo + 1 for lo, hi in ivs)
    print(f"{len(seeds)} seeds -> {len(ivs)} intervals, {total:,} ids before widening: "
          + ", ".join(f"{lo}-{hi}" for lo, hi in ivs))
    # widen only on watched contests that start within a day of the seeds' own start times
    starts = [r["start_ms"] for r in ew.build_rows(a.year, 60, a.week)]
    lo_ms, hi_ms = min(starts) - 86_400_000, max(starts) + 86_400_000

    def relevant(rec: dict) -> bool:
        return bool(rec) and lo_ms <= (rec.get("start_ms") or 0) <= hi_ms and cw.is_watched(rec.get("name"), rec.get("entry_fee"))

    res = scan(seeds, a.band, a.step, a.tail, a.max_requests, a.delay, a.dry_run, relevant=relevant)
    print(res)


if __name__ == "__main__":
    main()
