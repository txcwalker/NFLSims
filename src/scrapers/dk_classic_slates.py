"""Registry of DraftKings Classic slates OTHER than the main slate ("smaller
slates": Thanksgiving, Afternoon, Early Only, Primetime, Thu-Fri, the full
Wed-Mon week...), per NFL week.

Inputs:  the slate list from dk_scraper.get_dk_slates() (one lobby fetch) and
         data/external/schedule_{year}.csv (to decide which week a slate is in).
Outputs: data/dk_classic_slates.json (commit it: it cannot be rebuilt once DK
         drops a slate from the lobby):
         {year: {week: {draft_group_id: record}}}, plus the dropdown list the
         Classic optimizer shows.
Purpose: two things need to know "is this draft group a smaller slate of week
         N?" -- salary resolution (a smaller slate must use ITS OWN prices: its
         own pre-lock snapshot in classic_<name>/ if saved, else its own live
         feed, never the main slate's snapshot) and cache routing (it must
         never write the main slate's cached/frozen files). DK drops a slate
         from the lobby the moment it locks, so the answer has to be remembered,
         not re-derived from the live lobby.
"""
import csv
import json
import os
import re
from datetime import datetime
from typing import Any, Dict, List, Optional

from src.scrapers import dk_scraper

REGISTRY_PATH = os.path.join(dk_scraper.BASE_DIR, "data", "dk_classic_slates.json")


def _load() -> Dict[str, Any]:
    """Output: registry dict; {} when missing or unreadable."""
    try:
        with open(REGISTRY_PATH, "r", encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return {}


def _save(reg: Dict[str, Any]) -> None:
    """Inputs: registry dict. Atomic write; a failure is logged, never raised."""
    try:
        os.makedirs(os.path.dirname(REGISTRY_PATH), exist_ok=True)
        tmp = REGISTRY_PATH + ".tmp"
        with open(tmp, "w", encoding="utf-8") as f:
            json.dump(reg, f, indent=1)
        os.replace(tmp, REGISTRY_PATH)
    except OSError as e:
        print(f"DK classic slates: registry write failed: {e}")


def week_dates(year: int, week: int) -> Optional[tuple]:
    """Inputs: year, week (int). Output: (first gameday, last gameday) as
    'YYYY-MM-DD' strings for the week's REG games, or None if unknown."""
    path = os.path.join(dk_scraper.BASE_DIR, "data", "external", f"schedule_{year}.csv")
    try:
        with open(path, newline="", encoding="utf-8") as f:
            days = [r["gameday"] for r in csv.DictReader(f)
                    if r.get("game_type") == "REG" and int(r["week"]) == week]
    except (OSError, ValueError, KeyError):
        return None
    return (min(days), max(days)) if days else None


def slate_label(slate: Dict[str, Any]) -> str:
    """Inputs: a lobby slate dict (suffix, game_count, start_est).
    Output: dropdown text built from DK's own slate name, e.g.
    'Thu · 3 games · Thu 1:00PM'. DK leaves the suffix empty on a plain slate."""
    name = (slate.get("suffix") or "").strip().strip("()").strip() or "Classic"
    parts = [name]
    n = slate.get("game_count")
    if n:
        parts.append(f"{n} game{'s' if n != 1 else ''}")
    try:
        start = datetime.strptime((slate.get("start_est") or "")[:19], "%Y-%m-%dT%H:%M:%S")
        parts.append(f"{start:%a} {start.hour % 12 or 12}:{start:%M%p}")
    except ValueError:
        pass
    return " · ".join(parts)


_DAY_WORDS = {"mon": "monday", "tue": "tuesday", "wed": "wednesday", "thu": "thursday",
              "fri": "friday", "sat": "saturday", "sun": "sunday"}


def slate_slug(dk_name: str, start_est: Optional[str]) -> str:
    """Inputs: DK's slate name ('Thu-Fri', 'Afternoon', '' if unnamed) and its
    Eastern start time. Output: readable file-name text, e.g. 'thursday_friday'.
    A name with no day in it gets the start day added when that isn't Sunday, so
    Thursday's 'Afternoon' (thursday_afternoon) can't be mistaken for Sunday's."""
    words = [_DAY_WORDS.get(w, w) for w in re.findall(r"[a-z0-9]+", (dk_name or "").lower())]
    try:
        day = f"{datetime.strptime((start_est or '')[:10], '%Y-%m-%d'):%A}".lower()
    except ValueError:
        day = None
    if day and day != "sunday" and not set(words) & set(_DAY_WORDS.values()):
        words.insert(0, day)
    return "_".join(words) or "short_slate"


def folder_name(year: int, week: int, draft_group_id: int) -> str:
    """The slate's archive folder / paper-entry id: 'classic_<readable name>'
    (the 'classic_' prefix is how other scripts tell it from a showdown). Chosen
    once and stored in the registry, so a DK rename can't move a saved slate;
    a second slate with the same name that week gets '_2'. Falls back to
    'classic_<draft group>' for a slate the registry doesn't know."""
    reg = _load()
    slates = (reg.get(str(year)) or {}).get(str(week)) or {}
    rec = slates.get(str(draft_group_id))
    if rec is None:
        return f"classic_{draft_group_id}"
    if not rec.get("folder"):
        name = (rec.get("label") or "").split(" · ")[0]
        base = "classic_" + slate_slug("" if name == "Classic" else name, rec.get("start_est"))
        taken = {r.get("folder") for r in slates.values()}
        folder, n = base, 2
        while folder in taken:
            folder, n = f"{base}_{n}", n + 1
        rec["folder"] = folder
        _save(reg)
    return rec["folder"]


def list_for_week(year: int, week: int, lobby_slates: List[Dict[str, Any]],
                  main_dg: Optional[int]) -> List[Dict[str, Any]]:
    """The Classic optimizer's dropdown rows for one week, and the point where
    smaller slates get remembered.

    Inputs:  year, week, lobby_slates (dk_scraper.get_dk_slates()['slates'],
             every game type), main_dg (the week's pinned main slate or None).
    Output:  smaller-slate rows only (the caller adds the main slate), sorted by
             start time: lobby slates of gameType 'Classic' whose start date
             falls inside the week, then remembered ones that have left the
             lobby (locked=True). Showdown, Madden, Single Stat, Snake, Tiers
             and Best Ball never get through the gameType filter.
    """
    window = week_dates(year, week)
    reg = _load()
    stored = reg.setdefault(str(year), {}).setdefault(str(week), {})
    live: Dict[str, Dict[str, Any]] = {}
    for s in lobby_slates:
        dg = s.get("draft_group_id")
        day = (s.get("start_est") or "")[:10]
        if s.get("game_type") != "Classic" or dg == main_dg or not window:
            continue
        if not (window[0] <= day <= window[1]):
            continue
        live[str(dg)] = s

    changed = False
    for key, s in live.items():
        rec = {**stored.get(key, {}), "label": slate_label(s), "start_est": s.get("start_est"),
               "game_count": s.get("game_count")}
        if rec != stored.get(key):
            stored[key] = rec
            changed = True
    if changed:
        _save(reg)

    rows = []
    for key, rec in stored.items():
        if int(key) == main_dg:
            continue
        s = live.get(key)
        rows.append({
            "draft_group_id": int(key), "game_type": "Classic",
            "label": rec["label"] + ("" if s else " (locked)"),
            "contest_count": s.get("contest_count") if s else None,
            "total_entries": s.get("total_entries") if s else None,
            "is_default": False, "locked": s is None,
            "start_est": rec.get("start_est"), "game_count": rec.get("game_count"),
        })
    rows.sort(key=lambda r: (r.get("start_est") or "", -(r.get("game_count") or 0)))
    return rows


def get_secondary(year: int, week: int, draft_group_id: Optional[int]) -> Optional[Dict[str, Any]]:
    """Output: the registry record if `draft_group_id` is a remembered smaller
    slate of this week AND not the week's pinned main slate; else None."""
    if draft_group_id is None:
        return None
    rec = ((_load().get(str(year)) or {}).get(str(week)) or {}).get(str(draft_group_id))
    if rec is None:
        return None
    pin = dk_scraper.get_main_slate_pin(year, week) or {}
    return None if pin.get("draft_group_id") == draft_group_id else rec


def is_registered(year: int, draft_group_id: Optional[int]) -> bool:
    """True if this id is a remembered smaller slate of ANY week. Lets callers
    drop a stale id sent with the wrong week (the frontend changes week a moment
    before it changes slate) instead of pricing that week with it."""
    if draft_group_id is None:
        return False
    return any(str(draft_group_id) in slates for slates in (_load().get(str(year)) or {}).values())


def slate_salaries(year: int, week: int, draft_group_id: int) -> Dict[str, Any]:
    """get_dk_salaries() for a remembered smaller slate, with one guard: the
    teams seen on the first good fetch are stored, and a later fetch with
    different teams is rejected (is_live False, empty). DK repoints old draft
    group ids to unrelated slates and still answers 200 OK."""
    dk = dk_scraper.get_dk_salaries(draft_group_id=draft_group_id)
    if not dk["is_live"]:
        return dk
    teams = sorted(dk["main_slate_teams"])
    reg = _load()
    rec = ((reg.get(str(year)) or {}).get(str(week)) or {}).get(str(draft_group_id))
    if rec is None:
        return dk
    if not rec.get("teams"):
        rec["teams"] = teams
        _save(reg)
    elif rec["teams"] != teams:
        print(f"DK classic slates: draft group {draft_group_id} now lists {teams}, "
              f"expected {rec['teams']} -- ignoring it.")
        return {**dk, "is_live": False, "players": {}, "player_pos": {}, "defense": {},
                "player_ids": {}, "defense_ids": {}, "defense_names": {}, "main_slate_teams": set()}
    return dk
