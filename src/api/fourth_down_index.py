"""
fourth_down_index.py -- season-wide index of graded 4th downs (2026-11-09).

Inputs : ESPN scoreboard (game ids per week) and ESPN /summary play-by-play for every COMPLETED game,
         turned into graded 4th-down cards by app._build_fourth_down_cards (the same function the
         Game Center tab uses).
Outputs: data/fourth_down_index/{season}.json (gitignored: fully regenerable) and flat row lists for
         GET /api/fourth-down-index, which feeds the Explorer's "Browse all" tab.
Purpose: the Browse tab sorts / filters every 4th down of the season (team, week, coach decision, our
         verdict, suggested decision, how far behind best, margin between options). Fetching ESPN
         for ~130 games on every page load would be slow, so each completed game is fetched and
         evaluated ONCE and cached here. In-progress games are skipped until they finish.
Staleness: the file records a fingerprint of the engine code + conversion table + parser; when the
         current fingerprint differs the API reports `stale` and the tab offers a full rebuild (the
         grades in the file came from older logic). Rebuild is also the way to pick up an engine change.
Notes  : the build runs in a background thread (one at a time); progress is polled via status().
         Writes are atomic (temp file + os.replace).
"""
import hashlib
import json
import os
import tempfile
import threading
import time
from datetime import datetime, timezone
from typing import Any, Callable, Dict, List, Optional

_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
INDEX_DIR = os.path.join(_ROOT, "data", "fourth_down_index")

_FINGERPRINT_FILES = [
    os.path.join(_ROOT, "src", "live", "decision_engine.py"),
    os.path.join(_ROOT, "src", "live", "espn_adapter.py"),
    os.path.join(_ROOT, "src", "nfl_sim", "models", "fourth_down_conversion_v_0_1_0", "conversion_gains.json"),
]

_LOCK = threading.Lock()
_JOB: Dict[str, Any] = {"running": False}


def engine_fingerprint() -> str:
    """Short hash of everything that changes a grade: engine, ESPN parser, conversion-landing table."""
    h = hashlib.sha1()
    for p in _FINGERPRINT_FILES:
        try:
            with open(p, "rb") as f:
                h.update(f.read())
        except OSError:
            h.update(b"missing:" + p.encode())
    return h.hexdigest()[:12]


def index_path(season: int) -> str:
    return os.path.join(INDEX_DIR, f"{season}.json")


def load(season: int, path: str = None) -> Dict[str, Any]:
    """The stored index ({"meta": {...}, "games": {game_id: {...}}}) or an empty skeleton."""
    path = path or index_path(season)
    try:
        with open(path, "r", encoding="utf-8") as f:
            data = json.load(f)
        if isinstance(data, dict) and "games" in data:
            return data
    except (OSError, ValueError):
        pass
    return {"meta": {}, "games": {}}


def _save(data: Dict[str, Any], path: str) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(data, f, ensure_ascii=False)
        os.replace(tmp, path)
    except Exception:
        if os.path.exists(tmp):
            os.remove(tmp)
        raise


def flat_rows(data: Dict[str, Any]) -> List[Dict[str, Any]]:
    """One dict per 4th down: the card plus its week. Order: week, game date, then play order."""
    rows: List[Dict[str, Any]] = []
    games = sorted(data.get("games", {}).values(), key=lambda g: (g.get("week") or 0, g.get("date") or "", g.get("game_id") or ""))
    for g in games:
        for c in g.get("cards", []):
            rows.append({**c, "week": g.get("week")})
    return rows


def summary(season: int, path: str = None) -> Dict[str, Any]:
    """Index status for the UI: counts, when built, and whether the engine changed since."""
    data = load(season, path)
    meta = data.get("meta", {})
    return {
        "season": season,
        "games": len(data.get("games", {})),
        "plays": sum(len(g.get("cards", [])) for g in data.get("games", {}).values()),
        "weeks": sorted({g.get("week") for g in data.get("games", {}).values() if g.get("week")}),
        "built_at": meta.get("built_at"),
        "fingerprint": meta.get("fingerprint"),
        "stale": bool(data.get("games")) and meta.get("fingerprint") != engine_fingerprint(),
    }


def status() -> Dict[str, Any]:
    """Snapshot of the background build (running, progress, last error)."""
    with _LOCK:
        return dict(_JOB)


def list_week_games(scoreboard: Dict[str, Any]) -> List[Dict[str, Any]]:
    """[{game_id, state, away, home, date}] from one ESPN scoreboard payload."""
    out = []
    for ev in (scoreboard or {}).get("events", []) or []:
        comp = (ev.get("competitions") or [{}])[0]
        state = ((comp.get("status") or {}).get("type") or {}).get("state", "")
        away = home = ""
        for c in comp.get("competitors", []) or []:
            abbr = (c.get("team") or {}).get("abbreviation", "")
            if c.get("homeAway") == "home":
                home = abbr
            elif c.get("homeAway") == "away":
                away = abbr
        out.append({"game_id": str(ev.get("id")), "state": state, "away": away, "home": home, "date": ev.get("date")})
    return out


def build(season: int, weeks: List[int], rebuild: bool,
          scoreboard_fetcher: Callable[[int, int], Optional[Dict[str, Any]]],
          pbp_fetcher: Callable[[str], Optional[Dict[str, Any]]],
          card_builder: Callable[[str, Dict[str, Any]], List[Dict[str, Any]]],
          path: str = None, progress: Callable[[Dict[str, Any]], None] = None) -> Dict[str, Any]:
    """
    Inputs : season/weeks to cover; rebuild (True = re-evaluate every game, False = only games not yet
             stored, unless the engine fingerprint changed, which forces a rebuild); three injected
             fetchers/builders (real ESPN + app._build_fourth_down_cards in production, fakes in tests).
    Outputs: the saved index dict. Saved after every game, so an interrupted build keeps its progress.
    Purpose: fill / refresh the cache. Only COMPLETED games ("post") are stored.
    """
    path = path or index_path(season)
    fp = engine_fingerprint()
    data = load(season, path)
    if data.get("meta", {}).get("fingerprint") != fp:
        rebuild = True                      # grades in the file came from older logic
    if rebuild:
        data = {"meta": {}, "games": {}}
    data["meta"].update({"season": season, "fingerprint": fp})

    todo = []
    for w in weeks:
        for g in list_week_games(scoreboard_fetcher(season, w)):
            if g["state"] == "post" and g["game_id"] not in data["games"]:
                todo.append({**g, "week": w})
    done = 0
    for g in todo:
        pbp = pbp_fetcher(g["game_id"])
        if pbp:
            try:
                cards = card_builder(g["game_id"], pbp)
            except Exception as e:                      # one bad game must not abort the season
                print(f"4th-down index: skipping game {g['game_id']}: {e}")
                cards = None
            if cards is not None:
                data["games"][g["game_id"]] = {"game_id": g["game_id"], "week": g["week"], "date": g["date"],
                                               "away": g["away"], "home": g["home"], "cards": cards}
                data["meta"]["built_at"] = datetime.now(timezone.utc).isoformat(timespec="seconds")
                _save(data, path)
        done += 1
        if progress:
            progress({"done": done, "total": len(todo), "game": f"{g['away']} @ {g['home']} (wk {g['week']})"})
    if not todo and rebuild:
        _save(data, path)
    return data


def start_job(season: int, rebuild: bool, weeks: Optional[List[int]] = None) -> Dict[str, Any]:
    """
    Starts the background build with the real ESPN fetchers and app._build_fourth_down_cards.
    Returns the job status; if one is already running, returns that status unchanged.
    """
    with _LOCK:
        if _JOB.get("running"):
            return dict(_JOB)
        _JOB.clear()
        _JOB.update({"running": True, "season": season, "rebuild": rebuild, "done": 0, "total": 0,
                     "game": None, "error": None, "started_at": time.time(), "finished_at": None})

    def _progress(p):
        with _LOCK:
            _JOB.update(p)

    def _run():
        err = None
        try:
            from src.live.main import _espn_get, SCOREBOARD_PATH, get_game_pbp
            from src.api.app import _build_fourth_down_cards

            def scoreboard(season_, week_):
                return _espn_get(SCOREBOARD_PATH, params={"week": week_, "seasontype": 2, "dates": season_})

            build(season, weeks or list(range(1, 19)), rebuild, scoreboard, get_game_pbp,
                  _build_fourth_down_cards, progress=_progress)
        except Exception as e:                           # surface to the UI instead of dying silently
            err = str(e)
        with _LOCK:
            _JOB.update({"running": False, "error": err, "finished_at": time.time()})

    threading.Thread(target=_run, daemon=True, name="fourth-down-index").start()
    return status()
