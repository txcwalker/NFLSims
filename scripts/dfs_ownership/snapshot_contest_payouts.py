"""Save the REAL DK payout tables for a week's live contests, before they
disappear from the lobby.

Why (2026-09-29): DK's "Export Full Standings" CSV has no payout column, and
once a contest settles it's gone from the lobby -- so its rank-by-rank
payout table can only be fetched while the contest is still live. Week 3
had to be graded against Week 1's tables as a proxy; prize pools and field
sizes DO move week to week (First Down: $125K/148,632 in Wk3 vs.
$100K/118,906 in Wk4), so the proxy is only approximate. Run this once per
week any time between contests posting and lock:

    venv\\Scripts\\python.exe scripts/dfs_ownership/snapshot_contest_payouts.py --week 4
    ... --no-showdown        # main slate only
    ... --no-main            # showdown slates only (e.g. SNF/MNF once they post)

BACKFILL (2026-10-13): DK's contest-detail endpoint keeps serving a contest's
payout table AFTER it settles -- only the lobby listing disappears -- so a
missed week can be saved by contest id instead of by lobby scan:

    ... --week 5 --from-downloads            # ids from ~/Downloads/contest-standings-<id>.zip
    ... --week 5 --from-entries "data/entries/week 5/DKEntries_Week5.csv" [more.csv]
    ... --week 5 --contest-ids 196403752 196420183

Each id's name/draft group is read from the detail response, so the contest is
filed into main_slate or showdown_<AWAY>_<HOME> automatically (no CSV needed).
`--from-downloads` only takes zips modified in the last `--since-days` (default
10) so old weeks' downloads aren't re-filed under this week.

Showdown slates post on DK's own schedule (the Thursday game early in the
week, Sunday/Monday night later) -- only slates live at run time are
captured, so rerun later in the week to pick up the rest (merges, never
drops an earlier table).

Writes data/dfs_ownership/<year>/week_<NN>/<slate_id>/payouts.json, where
slate_id is "main_slate" or "showdown_<AWAY>_<HOME>" (same folders as
snapshot_slate_salaries.py):

    {"year", "week", "slate_id", "draft_group_id", "updated_at",
     "contests": [{contest_id, name, stem, entry_fee, prize_pool,
                   max_entries, max_entries_per_user, paying_positions,
                   guaranteed, start_time, fetched_at, tiers:[{rank_start,
                   rank_end, payout}]}, ...]}

`stem` is the <name>_<price>_<xmax>max key the standings CSV for that
contest should be saved under (e.g. "firstdown_1_20max"), which is how
score_paper_entries.py finds the table at grading time. Two contests can
share a stem (e.g. two $150 3-max Power Sweeps with different prize pools);
the grader disambiguates by field size, and falls back to price+xmax when a
CSV's name part is spelled differently ("hard_count" vs "hardcount").

Rerunning merges by contest_id (a failed refetch keeps the earlier table),
so it's safe to run more than once. Satellites / super-satellites are
skipped (ticket payouts, not cash).
"""
from __future__ import annotations

import argparse
import glob
import json
import os
import re
import sys
import time
from collections import defaultdict
from datetime import datetime, timedelta, timezone

import pandas as pd

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..")))
from src.scrapers.dk_scraper import (  # noqa: E402
    get_dk_contests, get_dk_contest_payout, resolve_main_slate_draft_group_id,
    get_dk_showdown_slates,
)

BASE = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
ARCHIVE = os.path.join(BASE, "data", "dfs_ownership")
SCHEDULE = os.path.join(BASE, "data", "external", "schedule_2026.csv")

_SKIP_RE = re.compile(r"satellite|supersat", re.IGNORECASE)

# The recurring contest families we build for / enter (and the archive's
# standings CSVs come from). A main slate lists ~1,400 contests and a single
# showdown ~900, mostly small leagues/satellites -- fetching every one is one
# request each, so only these are pulled by default (--all overrides). Add a
# family here when a new contest joins the rotation.
MAIN_FAMILIES = ("First Down", "Screen Pass", "mini-MAX", "Slant", "Power Sweep",
                 "Play Action", "Millionaire", "Spy", "Fair Catch", "Three Point Stance",
                 "Dime Package")
SHOWDOWN_FAMILIES = ("mini-MAX", "Night Showdown", "Millionaire", "Huddle", "Play-Action",
                     "Play Action", "Hard Count", "Bubble Screen", "Wildcat", "First Down",
                     "Single Back", "Singleback", "Power Sweep", "Spy", "Cover Four",
                     "Four Point Stance")

# DK names each primetime showdown's flagship after its night ("$1.5M
# Thursday Night Showdown"); Cam's CSVs call that contest "millionaire".
_SLUG_ALIASES = {"thursdaynight": "millionaire", "sundaynight": "millionaire",
                 "mondaynight": "millionaire", "saturdaynight": "millionaire"}


def contest_slug(name: str) -> str:
    """DK lobby name -> the short <name> part of a standings-CSV filename.

    Input:  e.g. "NFL $100K First Down [20 Entry Max]" or "NFL Showdown $80K
            mini-MAX [150 Entry Max] (PIT @ CLE)" (str, from the lobby).
    Output: e.g. "firstdown" / "minimax" (str). Drops the "NFL"/"Showdown"
            words, the "(AWAY @ HOME)" suffix, $-amount tokens ("$100K",
            "$2.75M", "$4,444"), bracketed notes, "Casual", and the "Fantasy
            Football" filler, then lowercases and strips non-alphanumerics --
            matching the names Cam already uses for the CSVs ("minimax",
            "slant", "powersweep", "millionaire"). _SLUG_ALIASES covers
            names that differ outright."""
    s = re.sub(r"\[.*?\]|\(.*?(?:@|\bvs\.?\s).*?\)", " ", name)  # "(A @ H)" and the London games' "(IND vs WAS)"
    s = re.sub(r"\$[\d,.]+[KkMm]?", " ", s)
    s = re.sub(r"\b(NFL|Showdown|Casual|Fantasy Football)\b", " ", s, flags=re.IGNORECASE)
    slug = re.sub(r"[^a-z0-9]", "", s.lower())
    return _SLUG_ALIASES.get(slug, slug)


def fee_token(fee: float) -> str:
    """Entry fee -> filename price token: 0.5 -> ".5", 1.0 -> "1", 0.25 -> ".25"."""
    txt = f"{fee:g}"
    return txt[1:] if txt.startswith("0.") else txt


def contest_stem(c: dict) -> str:
    """Lobby contest dict -> "<slug>_<price>_<xmax>max" (the CSV naming key)."""
    return f"{contest_slug(c['name'])}_{fee_token(float(c['entry_fee']))}_{int(c['max_entries_per_user'])}max"


def snapshot_slate(year: int, week: int, slate_id: str, dg: int, families: tuple,
                   include: str | None, fetch_all: bool) -> str:
    """Fetch + save payout tables for one slate's cash contests.

    Inputs:  year/week, slate_id ("main_slate" / "showdown_AWAY_HOME" -- the
             archive folder), dg (DK draft group id), families (default name
             filter), include (optional name filter overriding families),
             fetch_all (no filter at all -- slow).
    Output:  path of the written payouts.json. One DK request per contest,
             throttled. Merges with any existing file by contest_id, so a
             failed refetch keeps the earlier table."""
    lobby = get_dk_contests(dg)
    contests = [c for c in lobby["contests"] if not _SKIP_RE.search(c["name"])]
    if include:
        contests = [c for c in contests if include.lower() in c["name"].lower()]
    elif not fetch_all:
        contests = [c for c in contests if any(f.lower() in c["name"].lower() for f in families)]

    folder = os.path.join(ARCHIVE, str(year), f"week_{week:02d}", slate_id)
    os.makedirs(folder, exist_ok=True)
    path = os.path.join(folder, "payouts.json")
    doc = json.load(open(path)) if os.path.exists(path) else {"contests": []}
    by_id = {c["contest_id"]: c for c in doc.get("contests", [])}

    print(f"{slate_id} (draft group {dg}): {len(contests)} cash contest(s) to fetch")
    ok = 0
    for c in contests:
        res = get_dk_contest_payout(c["contest_id"])
        now = datetime.now(timezone.utc).isoformat()
        if not res["tiers"]:
            print(f"  !! {c['name']} ({c['contest_id']}): {res['error']} -- keeping any earlier table")
            continue
        by_id[c["contest_id"]] = {
            "contest_id": c["contest_id"], "name": c["name"], "stem": contest_stem(c),
            "entry_fee": c["entry_fee"], "prize_pool": c["prize_pool"],
            "max_entries": c["max_entries"], "max_entries_per_user": c["max_entries_per_user"],
            "paying_positions": max(t["rank_end"] for t in res["tiers"]),
            "guaranteed": c.get("guaranteed"), "start_time": c.get("start_time"),
            "fetched_at": now, "tiers": res["tiers"],
        }
        ok += 1
        time.sleep(0.3)

    doc.update({"year": year, "week": week, "slate_id": slate_id, "draft_group_id": dg,
                "updated_at": datetime.now(timezone.utc).isoformat(),
                "contests": sorted(by_id.values(), key=lambda x: (x["stem"], -x["prize_pool"]))})
    with open(path, "w") as f:
        json.dump(doc, f, indent=2)
    print(f"  saved {ok} payout table(s) ({len(by_id)} total on file) -> {os.path.relpath(path, BASE)}")
    return path


def snapshot_showdowns(year: int, week: int, include: str | None, fetch_all: bool) -> int:
    """Snapshot every LIVE showdown slate that belongs to `week`.

    DK's lobby labels a showdown only by start time, so each slate's two
    teams (from get_dk_showdown_slates) are matched to the week's schedule
    to get the showdown_<AWAY>_<HOME> folder -- same mapping as
    snapshot_slate_salaries.snapshot_showdown. A live slate whose teams
    aren't a week-N game (e.g. next week's TNF already posted) is skipped.
    Output: number of slates snapshotted."""
    sched = pd.read_csv(SCHEDULE)
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    games = {tuple(sorted([r.away_team, r.home_team])): (r.away_team, r.home_team) for _, r in wk.iterrows()}
    n = 0
    for sl in get_dk_showdown_slates(force_refresh=True).get("slates", []):
        game = games.get(tuple(sorted(sl.get("teams") or [])))
        if not game:
            print(f"  showdown dg {sl['draft_group_id']} {sl.get('teams')}: not a week-{week} game -- skipped")
            continue
        snapshot_slate(year, week, f"showdown_{game[0]}_{game[1]}", sl["draft_group_id"],
                       SHOWDOWN_FAMILIES, include, fetch_all)
        n += 1
    return n


def week_of_start(start_iso: str, sched: pd.DataFrame) -> int | None:
    """Contest start time (UTC ISO string) -> NFL week number.

    Weeks run Tuesday..Monday, anchored on the Tuesday on/before the season's
    first game (schedule_<year>.csv). Used instead of resolve_main_slate_draft_
    group_id(), whose per-week pins can't be trusted for old weeks (2026 weeks
    1-3 are pinned to week 5's draft group). Output None if unparseable or
    outside weeks 1-22."""
    if not start_iso:
        return None
    first = pd.to_datetime(sched["gameday"]).min().date()
    anchor = first - timedelta(days=(first.weekday() - 1) % 7)
    d = (pd.to_datetime(start_iso, utc=True) - pd.Timedelta(hours=6)).date()  # ET-ish, keeps Monday-night in its week
    wk = (d - anchor).days // 7 + 1
    return wk if 1 <= wk <= 22 else None


def _showdown_folder(year: int, week: int, name: str, sched: pd.DataFrame) -> str | None:
    """"... (AWAY @ HOME)" in a contest name -> showdown_<A>_<H> folder, reusing an
    existing folder for the same two teams (DK says LAR, the schedule says LA).
    None if the name has no matchup or the teams don't play in `week`."""
    m = re.search(r"\(([A-Z]{2,3})\s*(?:@|vs\.?)\s*([A-Z]{2,3})\)", name)
    if not m:
        return None
    norm = lambda t: {"LAR": "LA"}.get(t, t)  # noqa: E731
    pair = {m.group(1), m.group(2)}
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    if {norm(t) for t in pair} not in [{norm(r.away_team), norm(r.home_team)} for _, r in wk.iterrows()]:
        return None
    wk_dir = os.path.join(ARCHIVE, str(year), f"week_{week:02d}")
    if os.path.isdir(wk_dir):
        for d in os.listdir(wk_dir):
            parts = d.split("_")
            if d.startswith("showdown_") and len(parts) == 3 and {parts[1], parts[2]} == pair:
                return d
    return f"showdown_{m.group(1)}_{m.group(2)}"


def snapshot_contest_ids(year: int, ids: list[int], only_week: int | None = None) -> int:
    """Fetch + save payout tables for specific contest ids (works after settle).

    Inputs:  year; ids (DK contest ids -- standings-zip filenames, an entries
             export's Contest ID column, or typed); only_week (optional: keep
             just that week's contests).
    Output:  number of tables saved. Each contest files itself: its WEEK comes
             from its own start time (week_of_start), a "(A @ H)" name makes it
             a showdown folder, anything else classic goes to main_slate -- but
             only the draft group holding the most such contests that week
             (other classic slates, e.g. a Monday-night-only one, are skipped).
             Satellites / Snake / ticket-only contests are skipped. Merges into
             payouts.json by contest_id like snapshot_slate."""
    from src.scrapers.dk_scraper import _fetch_json, CONTEST_DETAIL_URL
    sched = pd.read_csv(SCHEDULE)
    details = []
    for cid in ids:
        raw = _fetch_json(CONTEST_DETAIL_URL.format(contest_id=cid))
        cd = (raw or {}).get("contestDetail")
        if not cd:
            print(f"  !! {cid}: no detail returned -- skipped")
            continue
        name = cd.get("name", "")
        wk = week_of_start(cd.get("contestStartTime"), sched)
        if cd.get("sport") != "NFL" or _SKIP_RE.search(name) or "Snake" in name or wk is None:
            continue
        if only_week and wk != only_week:
            continue
        details.append((cid, wk, cd))
        time.sleep(0.15)

    # main slate = the classic draft group with the most contests that week
    is_showdown = lambda cd: bool(re.search(r"\(.*(?:@|\bvs\.?\s).*\)", cd["name"]) or "Showdown" in cd["name"])  # noqa: E731
    counts: dict = defaultdict(lambda: defaultdict(int))
    for cid, wk, cd in details:
        if not is_showdown(cd):
            counts[wk][cd["draftGroupId"]] += 1
    main_dg = {wk: max(c, key=c.get) for wk, c in counts.items()}

    by_slate: dict = defaultdict(list)
    for cid, wk, cd in details:
        if is_showdown(cd):
            slate = _showdown_folder(year, wk, cd["name"], sched)
        else:
            slate = "main_slate" if cd["draftGroupId"] == main_dg.get(wk) else None
        if slate is None:
            print(f"  {cid}: {cd['name']} -- not week {wk}'s main/showdown slate, skipped")
            continue
        res = get_dk_contest_payout(cid)
        if not res["tiers"]:
            print(f"  !! {cid}: {cd['name']}: {res['error']} -- skipped")
            continue
        c = {"name": cd["name"], "entry_fee": cd.get("entryFee"),
             "max_entries_per_user": cd.get("maximumEntriesPerUser") or 1}
        by_slate[(wk, slate)].append({
            "contest_id": cid, "name": cd["name"], "stem": contest_stem(c),
            "entry_fee": cd.get("entryFee"), "prize_pool": cd.get("totalPayouts") or 0,
            "max_entries": cd.get("maximumEntries"), "max_entries_per_user": c["max_entries_per_user"],
            "paying_positions": max(t["rank_end"] for t in res["tiers"]),
            "guaranteed": cd.get("isGuaranteed"), "start_time": cd.get("contestStartTime"),
            "fetched_at": datetime.now(timezone.utc).isoformat(), "tiers": res["tiers"],
        })
        time.sleep(0.3)

    n = 0
    for (wk, slate), recs in sorted(by_slate.items()):
        folder = os.path.join(ARCHIVE, str(year), f"week_{wk:02d}", slate)
        os.makedirs(folder, exist_ok=True)
        path = os.path.join(folder, "payouts.json")
        doc = json.load(open(path)) if os.path.exists(path) else {"contests": []}
        by_id = {c["contest_id"]: c for c in doc.get("contests", [])}
        for r in recs:
            by_id[r["contest_id"]] = r
        doc.update({"year": year, "week": wk, "slate_id": slate,
                    "draft_group_id": doc.get("draft_group_id") or (main_dg.get(wk) if slate == "main_slate" else None),
                    "updated_at": datetime.now(timezone.utc).isoformat(),
                    "contests": sorted(by_id.values(), key=lambda x: (x["stem"], -x["prize_pool"]))})
        with open(path, "w") as f:
            json.dump(doc, f, indent=2)
        print(f"  week {wk} {slate}: +{len(recs)} table(s) ({len(by_id)} on file) -> {os.path.relpath(path, BASE)}")
        n += len(recs)
    return n


def ids_from_downloads(folder: str, since_days: float) -> list[int]:
    """contest-standings-<id>[ (n)].zip filenames in `folder` modified within
    `since_days` -> sorted unique contest ids."""
    cutoff = time.time() - since_days * 86400
    ids = set()
    for p in glob.glob(os.path.join(folder, "contest-standings-*.zip")):
        m = re.match(r"contest-standings-(\d+)", os.path.basename(p))
        if m and os.path.getmtime(p) >= cutoff:
            ids.add(int(m.group(1)))
    return sorted(ids)


def ids_from_entries(paths: list[str]) -> list[int]:
    """DK entries-export CSVs -> the unique values of their "Contest ID" column."""
    ids = set()
    for p in paths:
        df = pd.read_csv(p, usecols=lambda c: c.strip() == "Contest ID")
        ids |= {int(float(v)) for v in df.iloc[:, 0].dropna()}
    return sorted(ids)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--week", type=int, help="required except in the backfill modes, where it only filters (each contest's week comes from its start time)")
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--only", help="only contests whose name contains this text (e.g. 'First Down')")
    ap.add_argument("--all", action="store_true", help="every cash contest (one request each -- slow)")
    ap.add_argument("--no-main", action="store_true", help="skip the classic Main Slate")
    ap.add_argument("--no-showdown", action="store_true", help="skip showdown slates")
    ap.add_argument("--contest-ids", type=int, nargs="+", help="backfill: these DK contest ids (works after settle)")
    ap.add_argument("--from-downloads", nargs="?", const=os.path.join(os.path.expanduser("~"), "Downloads"),
                    help="backfill: ids from contest-standings-<id>.zip files in this folder (default ~/Downloads)")
    ap.add_argument("--since-days", type=float, default=10, help="--from-downloads: only zips newer than this (default 10)")
    ap.add_argument("--from-entries", nargs="+", help="backfill: ids from the Contest ID column of DK entries-export CSVs")
    args = ap.parse_args()
    if args.contest_ids or args.from_downloads or args.from_entries:
        ids = list(args.contest_ids or [])
        if args.from_downloads:
            ids += ids_from_downloads(args.from_downloads, args.since_days)
        if args.from_entries:
            ids += ids_from_entries(args.from_entries)
        ids = sorted(set(ids))
        print(f"Backfilling {len(ids)} contest id(s) for {args.year}" + (f" (week {args.week} only)" if args.week else ""))
        print(f"Saved {snapshot_contest_ids(args.year, ids, args.week)} payout table(s)")
        return
    if not args.week:
        ap.error("--week is required unless --contest-ids / --from-downloads / --from-entries is given")
    if not args.no_main:
        dg = resolve_main_slate_draft_group_id(args.year, args.week, force_refresh=True)
        get_dk_contests(dg, force_refresh=True)
        snapshot_slate(args.year, args.week, "main_slate", dg, MAIN_FAMILIES, args.only, args.all)
    if not args.no_showdown:
        n = snapshot_showdowns(args.year, args.week, args.only, args.all)
        print(f"Showdown: {n} live slate(s) snapshotted -- rerun later in the week for slates not posted yet")


if __name__ == "__main__":
    main()
