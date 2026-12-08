"""DraftKings injury report: tags + RotoWire news -> one designation per player.

Entry point: build_report() (also `python -m src.scrapers.dk_injury_report`).
Classifier: src/scrapers/dk_injury_classifier.py (pure rules, unit tested).
Design notes: docs/injury_report/README.md

How it works (all unauthenticated, the same kind of calls dk_scraper.py makes):
  1. Lobby -> every live NFL slate (Classic + Showdown Captain Mode).
  2. Each slate's draftables feed carries, per player, `status` (Q / D / OUT / IR)
     and `newsStatus` (None / Recent / Breaking). Untagged players are dropped.
  3. For every tagged player who is not on IR, fetch DK's player-card page
     (https://www.draftkings.com/playercard/<playerDkId>?competitionId=..&draftGroupId=..)
     once. The page embeds RotoWire's blurbs as JSON: "news":[{date,summary,detail}].
     Found by watching the real page's network calls, 2026-11-05.
  4. classify_player() turns the tag + newest blurbs into Out / In /
     Questionable-trending-In / Questionable-trending-Out (or Needs review).

IR players are reported as OUT without a page fetch (Cam: if DK has a player on IR,
so do we). A player on several slates is fetched once and lists every slate.

Fail-soft like dk_scraper.py: a failed slate or player page is recorded in
report["errors"] and the run continues -- never raises for a network problem.
NOTE: like dk_scraper.py, requests are sent with NO custom headers (DK's WAF
403s custom user agents -- see dk_scraper.HEADERS).
"""

import argparse
import json
import os
import re
import sys
import time
from datetime import datetime, timezone
from typing import Any, Callable, Dict, List, Optional, Tuple

import requests

from src.data_pipeline.ir_return_watch import build_watch
from src.data_pipeline.player_match import alias_key
from src.scrapers import dk_scraper
from src.scrapers.dk_injury_classifier import (
    IN, LABELS, OUT, Q_IN, Q_OUT, REVIEW, classify_player, parse_blurb_date,
)

PLAYER_CARD_URL = (
    "https://www.draftkings.com/playercard/{player_dk_id}"
    "?competitionId={competition_id}&draftGroupId={draft_group_id}&rosterPositionId={roster_slot_id}"
)
SLATE_TYPES = ("Classic", "Showdown Captain Mode")
REPORT_DIR = os.path.join(dk_scraper.BASE_DIR, "data", "injury_report")
LATEST_NAME = "dk_injury_report_latest.json"
HISTORY_KEEP = 60
CARD_TIMEOUT_SECONDS = 20
DEFAULT_PAUSE_SECONDS = 0.25   # between player-card fetches: ~150 light requests per run
MAX_BLURBS_KEPT = 6
DETAIL_CHARS = 700


def extract_news(html: str, player_dk_id: int) -> Optional[List[Dict[str, Any]]]:
    """Input: player-card page HTML. Output: that player's blurbs (newest first as
    DK sends them), [] if the page has an empty news list, or None if no news
    array exists at all (page layout changed -> caller records an error).
    Purpose: the blurbs live inside the page's embedded JSON, so find each
    '"news":[' and let json's raw_decode read the array that starts there."""
    decoder = json.JSONDecoder()
    saw_key = False
    for m in re.finditer(r'"news":\[', html):
        saw_key = True
        try:
            arr, _ = decoder.raw_decode(html[m.end() - 1:])
        except ValueError:
            continue
        if isinstance(arr, list) and arr and isinstance(arr[0], dict) and "summary" in arr[0]:
            return [b for b in arr if b.get("playerDkId") in (None, player_dk_id)]
    return [] if saw_key else None


def fetch_player_news(session: requests.Session, player_dk_id: int, competition_id: int,
                      draft_group_id: int, roster_slot_id: int) -> Tuple[Optional[List[Dict[str, Any]]], Optional[str]]:
    """Output: (blurbs or None, error string or None). One retry on a network error."""
    url = PLAYER_CARD_URL.format(player_dk_id=player_dk_id, competition_id=competition_id,
                                 draft_group_id=draft_group_id, roster_slot_id=roster_slot_id)
    last_err = None
    for attempt in range(2):
        try:
            resp = session.get(url, timeout=CARD_TIMEOUT_SECONDS)
            resp.raise_for_status()
            news = extract_news(resp.text, player_dk_id)
            if news is None:
                return None, "player-card page had no news data (layout changed?)"
            return news, None
        except Exception as e:  # network / HTTP / decode -- fail soft
            last_err = f"{type(e).__name__}: {e}"
            time.sleep(1.0)
    return None, last_err


def _slate_label(slate: Dict[str, Any], competitions: List[str]) -> str:
    """Showdown slates are labelled by DK only by start time; name them by matchup."""
    if slate.get("game_type") == "Showdown Captain Mode" and competitions:
        return f"Showdown {competitions[0]}"
    return slate.get("label") or f"Draft group {slate['draft_group_id']}"


ROSTER_POSITIONS = ("QB", "RB", "WR", "TE", "FB")


def _add_to_rosters(rosters: Dict[str, Dict[str, Dict[str, Any]]], d: Dict[str, Any],
                    classic: bool) -> None:
    """Inputs: rosters (mutated), d (one draftable), classic (True for a Classic
    slate). Output: none. Keeps one row per (team, game, player). Only Classic
    salaries are kept: Showdown prices (and its CPT multiplier) are on a
    different scale, and the QB-starter check compares salaries."""
    pos = d.get("position")
    name = d.get("displayName")
    comp = d.get("competition") or {}
    if pos not in ROSTER_POSITIONS or not name:
        return
    team = dk_scraper._normalize_team(d.get("teamAbbreviation"))
    key = f"{name}|{comp.get('name')}"
    row = rosters.setdefault(team, {}).setdefault(key, {
        "name": name, "pos": pos, "status": d.get("status") or "None", "salary": None,
        "game": comp.get("name"), "game_start": comp.get("startTime")})
    if classic and row["salary"] is None:
        row["salary"] = d.get("salary")


def collect_tagged_players(slates: List[Dict[str, Any]], errors: List[str],
                           rosters: Optional[Dict[str, Any]] = None) -> Dict[int, Dict[str, Any]]:
    """Output: {playerDkId: record} for every player DK tags Q / D / OUT / IR (or any
    other non-empty status) on any of `slates`. Showdown feeds list each player
    twice (CPT + FLEX); the dict dedupes them. Records accumulate slate labels.
    `rosters` (optional dict, mutated) also collects EVERY skill player DK lists,
    tagged or not -- the roster check and IR tracker read it."""
    players: Dict[int, Dict[str, Any]] = {}
    for slate in slates:
        dg = slate["draft_group_id"]
        url = dk_scraper.DRAFTABLES_URL.format(draft_group_id=dg)
        feed = dk_scraper._fetch_json(url)
        for pause in (2.0, 6.0):   # timeouts / DNS blips cost whole slates (incl. the main one) on live runs
            if feed is not None:
                break
            time.sleep(pause)
            feed = dk_scraper._fetch_json(url)
        if feed is None:
            errors.append(f"draftables fetch failed for draft group {dg} ({slate.get('label')})")
            continue
        draftables = feed.get("draftables", [])
        comps = [d.get("competition", {}).get("name") for d in draftables if d.get("competition")]
        label = _slate_label(slate, [c for c in comps if c])
        for d in draftables:
            if rosters is not None:
                _add_to_rosters(rosters, d, slate.get("game_type") == "Classic")
            status = d.get("status")
            if status in (None, "None", ""):
                continue
            pid = d.get("playerDkId")
            if pid is None:
                continue
            comp = d.get("competition") or {}
            rec = players.setdefault(pid, {
                "player_dk_id": pid,
                "name": d.get("displayName"),
                "team": dk_scraper._normalize_team(d.get("teamAbbreviation")),
                "pos": d.get("position"),
                "dk_status": status,
                "news_status": d.get("newsStatus"),
                "game": comp.get("name"),
                "game_start": comp.get("startTime"),
                "competition_id": comp.get("competitionId"),
                "slates": [],
                "slate_types": [],
                "_fetch_ctx": (comp.get("competitionId"), dg, d.get("rosterSlotId")),
            })
            if label not in rec["slates"]:
                rec["slates"].append(label)
            if slate.get("game_type") not in rec["slate_types"]:
                rec["slate_types"].append(slate.get("game_type"))
    return players


def _needs_news(rec: Dict[str, Any]) -> bool:
    """IR / OUT with no recent news -> no fetch. An IR player is Out whatever his
    blurbs say; with recent news they are fetched only for the IR return watch."""
    if rec["dk_status"] in ("IR", "OUT") and rec.get("news_status") in (None, "None"):
        return False
    ctx = rec["_fetch_ctx"]
    return all(v is not None for v in ctx)


def load_ir_context(year: int = 2026):
    """Output: ({(team, alias_key(name)): [(week, status, code)]}, {team: [game weeks]},
    current week), all from nflverse weekly rosters + schedules.
    Purpose: what the IR return watch needs beyond the news blurbs. Raises on a
    network or schema failure; the caller carries on without the watch."""
    import nfl_data_py as nfl
    from src.data_pipeline.current_week_v_0_1_0 import get_current_week

    rosters = nfl.import_weekly_rosters([year])
    codes: Dict[Tuple[str, str], list] = {}
    for r in rosters[["team", "player_name", "week", "status", "status_description_abbr"]].itertuples():
        codes.setdefault((r.team, alias_key(str(r.player_name))), []).append(
            (int(r.week), str(r.status), str(r.status_description_abbr)))
    from src.data_pipeline.nflverse_schedule import import_schedules
    sched = import_schedules([year])
    team_weeks: Dict[str, list] = {}
    for g in sched[sched["game_type"] == "REG"][["week", "home_team", "away_team"]].itertuples():
        for team in (g.home_team, g.away_team):
            team_weeks.setdefault(team, []).append(int(g.week))
    return codes, team_weeks, int(get_current_week(year))


def build_report(
    slate_types: Tuple[str, ...] = SLATE_TYPES,
    fetch_news: bool = True,
    pause_seconds: float = DEFAULT_PAUSE_SECONDS,
    max_news_fetches: Optional[int] = None,
    now: Optional[datetime] = None,
    log=print,
    progress: Optional[Callable[[str, int, int], None]] = None,
) -> Dict[str, Any]:
    """Inputs: which slate types to scan; fetch_news=False builds a tags-only report
    (no per-player page fetches); max_news_fetches caps fetches for dry runs;
    progress(phase, done, total) is called as the run advances (the API's Run
    button shows it) -- phase is 'slates' or 'news'.
    Output: the report dict written by write_report() -- see the module docstring.
    Purpose: one call = the whole pre-slate injury research table."""
    now = now or datetime.now(timezone.utc)
    errors: List[str] = []
    lobby = dk_scraper.get_dk_slates(force_refresh=True)
    for pause in (2.0, 6.0):       # lobby call has no retry of its own; a DNS blip once produced an empty report
        if lobby["is_live"]:
            break
        time.sleep(pause)
        lobby = dk_scraper.get_dk_slates(force_refresh=True)
    slates = [s for s in lobby["slates"] if s.get("game_type") in slate_types]
    if not lobby["is_live"] or not slates:
        errors.append("DK lobby returned no NFL slates (offline, or nothing live)")
    log(f"Scanning {len(slates)} slate(s)...")
    if progress:
        progress("slates", 0, len(slates))
    rosters: Dict[str, Dict[str, Dict[str, Any]]] = {}
    players = collect_tagged_players(slates, errors, rosters)
    log(f"{len(players)} tagged players across those slates.")
    news_total = sum(1 for r in players.values() if _needs_news(r)) if fetch_news else 0
    if max_news_fetches is not None:
        news_total = min(news_total, max_news_fetches)
    if progress:
        progress("news", 0, news_total)

    session = requests.Session()   # default python-requests headers, same as dk_scraper's requests.get
    fetched = 0
    ir_context = None
    if any(r["dk_status"] == "IR" for r in players.values()):
        try:
            ir_context = load_ir_context()
        except Exception as e:  # nflverse down: the report still ships, without the watch
            errors.append(f"IR return watch unavailable: {type(e).__name__}: {e}")
    rows: List[Dict[str, Any]] = []
    for rec in sorted(players.values(), key=lambda r: (r["team"] or "", r["name"] or "")):
        blurbs: List[Dict[str, Any]] = []
        news_error = None
        if fetch_news and _needs_news(rec) and (max_news_fetches is None or fetched < max_news_fetches):
            comp_id, dg, slot = rec["_fetch_ctx"]
            news, news_error = fetch_player_news(session, rec["player_dk_id"], comp_id, dg, slot)
            fetched += 1
            if progress:
                progress("news", fetched, news_total)
            blurbs = news or []
            if news_error:
                errors.append(f"{rec['name']} ({rec['team']}): {news_error}")
            time.sleep(pause_seconds)
        result = classify_player(rec["dk_status"], blurbs, now=now,
                                 game_start=parse_blurb_date(rec.get("game_start") or ""))
        if news_error:
            result["low_confidence"] = True
            result["flags"].append("blurb fetch failed")
        if rec["dk_status"] == "IR":
            # The tag alone decides IR. A low-confidence flag would make the ledger
            # sync skip the row, so IR never carries one (return news -> IR watch).
            result["low_confidence"], result["flags"] = False, []
        row = {k: v for k, v in rec.items() if k != "_fetch_ctx"}
        if rec["dk_status"] == "IR" and ir_context is not None:
            codes, team_weeks, week = ir_context
            row["ir_watch"] = build_watch(blurbs, codes.get((rec["team"], alias_key(rec["name"] or "")), []),
                                          team_weeks.get(rec["team"], []), week)
        row.update({
            "designation": result["designation"],
            "label": result["label"],
            "low_confidence": result["low_confidence"],
            "flags": result["flags"],
            "summary": result["summary"],
            "evidence": result["evidence"],
            "blurbs": [
                {"date": b.get("date"), "headline": b.get("summary"),
                 "detail": (b.get("detail") or "")[:DETAIL_CHARS]}
                for b in sorted(blurbs, key=lambda b: parse_blurb_date(b.get("date", "")) or datetime.min.replace(tzinfo=timezone.utc),
                                reverse=True)[:MAX_BLURBS_KEPT]
            ],
        })
        rows.append(row)

    counts = {code: sum(1 for r in rows if r["designation"] == code) for code in (OUT, IN, Q_IN, Q_OUT, REVIEW)}
    counts["low_confidence"] = sum(1 for r in rows if r["low_confidence"])
    return {
        "generated_at": now.isoformat(),
        "source": "DraftKings draftables (status) + player-card news (RotoWire). Research aid only; the official team injury reports are the source of truth.",
        "labels": LABELS,
        "slates": [{"draft_group_id": s["draft_group_id"], "type": s.get("game_type"), "label": s.get("label")} for s in slates],
        "counts": counts,
        "news_fetched": fetched,
        "players": rows,
        "dk_rosters": {t: list(r.values()) for t, r in sorted(rosters.items()) if t},
        "errors": errors,
    }


def write_report(report: Dict[str, Any], out_dir: str = REPORT_DIR) -> Optional[str]:
    """Writes `dk_injury_report_latest.json` atomically plus a timestamped copy in
    history/ (pruned to HISTORY_KEEP). Returns the latest path, or None when the
    report is a failed run (no slates found) -- in that case nothing is written, so
    a network blip can never overwrite the last good report with an empty one."""
    if not report.get("slates"):
        return None
    os.makedirs(os.path.join(out_dir, "history"), exist_ok=True)
    latest = os.path.join(out_dir, LATEST_NAME)
    stamp = datetime.fromisoformat(report["generated_at"]).strftime("%Y%m%d_%H%M%S")
    hist = os.path.join(out_dir, "history", f"dk_injury_report_{stamp}.json")
    for path in (hist, latest):
        tmp = path + ".tmp"
        with open(tmp, "w", encoding="utf-8") as f:
            json.dump(report, f, ensure_ascii=False, indent=1)
        os.replace(tmp, path)
    snaps = sorted(os.listdir(os.path.join(out_dir, "history")))
    for old in snaps[:-HISTORY_KEEP]:
        try:
            os.remove(os.path.join(out_dir, "history", old))
        except OSError:
            pass
    return latest


def main(argv: Optional[List[str]] = None) -> int:
    ap = argparse.ArgumentParser(description="Build the DraftKings injury report.")
    ap.add_argument("--no-news", action="store_true", help="tags only, skip per-player news fetches")
    ap.add_argument("--max-news", type=int, default=None, help="cap news fetches (dry run)")
    ap.add_argument("--out", default=REPORT_DIR, help="output directory")
    ap.add_argument("--types", nargs="+", default=list(SLATE_TYPES), help="DK slate game types to scan")
    args = ap.parse_args(argv)
    report = build_report(tuple(args.types), fetch_news=not args.no_news, max_news_fetches=args.max_news)
    path = write_report(report, args.out)
    c = report["counts"]
    if path is None:
        print("\nFAILED: no DK slates were reachable -- nothing written, the previous report is untouched.")
        for e in report["errors"][:10]:
            print("  ERROR:", e)
        return 1
    print(f"\nWrote {path}")
    print(f"{len(report['players'])} players | Out {c[OUT]} | In {c[IN]} | Q-In {c[Q_IN]} | "
          f"Q-Out {c[Q_OUT]} | Review {c[REVIEW]} | low-confidence {c['low_confidence']} | "
          f"{report['news_fetched']} pages fetched | {len(report['errors'])} error(s)")
    for e in report["errors"][:10]:
        print("  ERROR:", e)
    return 0


if __name__ == "__main__":
    sys.exit(main())
