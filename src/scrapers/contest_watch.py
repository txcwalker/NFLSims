"""Which DK contests are worth a standings export, and a durable list of them.

Why (2026-12-14): DK's "Export Full Standings" CSV is only served for about
10 days after a contest settles, and the lobby forgets a contest the moment it
fills or locks. The pros' money is made in the big tournaments, so we need a
record of THOSE contests' ids (and their real start times) that outlives the
lobby, so every Monday the export worklist can say what is still downloadable.

Pieces in this file (stdlib only, no network):
  * is_watched()      -- the rules for "worth exporting" (edit the constants).
  * WatchStore        -- data/contest_watch/watchlist.json, a durable
                         {contest_id: record} map, merged on every lobby pull.
  * record_lobby()    -- fail-soft hook called from dk_scraper after each
                         lobby fetch, so merely using the site keeps the list
                         current.
  * atomic_write_json / load_json_lenient / file_lock -- the safe-write helpers
                         (also used by dk_scraper's contest ledger, which was
                         being truncated to {} when two processes wrote it at
                         once: a shared .tmp name let their bytes interleave).

Companion scripts: scripts/dfs_ownership/{watch_contests,export_worklist,
import_downloads}.py. Design notes: docs/dk_contest_watch/README.md.
"""
from __future__ import annotations

import contextlib
import json
import os
import re
import time
import uuid
from datetime import datetime, timedelta
from typing import Any, Dict, Iterable, Iterator, List, Optional
from zoneinfo import ZoneInfo

BASE_DIR = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
WATCHLIST_PATH = os.path.join(BASE_DIR, "data", "contest_watch", "watchlist.json")
KEEP_DAYS = 120          # forget a contest this long after we last saw it
EXPORT_WINDOW_DAYS = 10  # DK serves the standings CSV about this long after a contest ends (help article, third-party mirror)

# --- what is worth exporting (Cam, 2026-12-14) -------------------------------
FEE_MIN = 0.5            # dollars; below this are the 10-25 cent Jukebox/Dime contests
FEE_MAX = 1500.0
# Any entry fee: the high-stakes families, and the qualifier/final events.
ALWAYS_NAMES = ("luxury box", "thunderdome", "game changer")
# Qualifiers and finals. They are named "satellite"-like and "Qualifier #97", the
# number changes every time, so match the text only. Add new events here.
EVENT_NAMES = ("king of the desert", "pocket cup", "fantasy championship", "ultimate main event")
# Cash games and small leagues: not what we are after.
_CASH_RE = re.compile(r"double up|50-50|head-to-head|\bh2h\b|triple up|quintuple|multiplier|"
                      r"\b\d+-player\b|\bleague\b", re.I)
# Other game styles whose standings files have a different shape (Battle Royales are
# filed by hand as BR_<name>.csv and the leaderboard ignores them).
_OTHER_STYLE_RE = re.compile(r"best ball|snake|\btiers\b|single stat|madden|in-game|pick ?6|battle royale", re.I)
_SATELLITE_RE = re.compile(r"satellite|supersat|ticket", re.I)

_ET = ZoneInfo("America/New_York")


# --- safe file writes ---------------------------------------------------------
@contextlib.contextmanager
def file_lock(path: str, timeout: float = 20.0, stale: float = 60.0) -> Iterator[None]:
    """Cross-process lock around a read-merge-write cycle.

    Inputs:  path -- the file being protected (a `<path>.lock` file is made).
    Output:  none; the body runs while the lock is held.
    Purpose: the API's reload workers and the CLI scripts can all refresh the
             same JSON file; without this, two cycles interleave and one
             clobbers the other. A lock older than `stale` seconds is taken
             over (its owner died). After `timeout` the body runs anyway,
             which is no worse than the old no-lock behaviour."""
    lock = path + ".lock"
    os.makedirs(os.path.dirname(lock), exist_ok=True)
    deadline = time.time() + timeout
    held = False
    while True:
        try:
            fd = os.open(lock, os.O_CREAT | os.O_EXCL | os.O_WRONLY)
            os.close(fd)
            held = True
            break
        except FileExistsError:
            try:
                if time.time() - os.path.getmtime(lock) > stale:
                    os.remove(lock)
                    continue
            except OSError:
                pass
            if time.time() > deadline:
                break
            time.sleep(0.05)
    try:
        yield
    finally:
        if held:
            with contextlib.suppress(OSError):
                os.remove(lock)


def atomic_write_json(path: str, obj: Any) -> None:
    """Writes `obj` to `path` via a uniquely named temp file + os.replace, so a
    reader never sees a half-written file and two writers never share a temp
    file (the shared `<path>.tmp` name is what corrupted the contest ledger)."""
    os.makedirs(os.path.dirname(path), exist_ok=True)
    tmp = f"{path}.{os.getpid()}.{uuid.uuid4().hex[:8]}.tmp"
    try:
        with open(tmp, "w", encoding="utf-8") as f:
            json.dump(obj, f, separators=(",", ":"))
        os.replace(tmp, path)
    finally:
        with contextlib.suppress(OSError):
            if os.path.exists(tmp):
                os.remove(tmp)


def load_json_lenient(path: str, default: Any = None) -> Any:
    """Reads a JSON file, tolerating trailing garbage after the first complete
    document (what an interleaved write left behind: `Extra data`). A missing
    or unreadable file gives `default`."""
    try:
        with open(path, "r", encoding="utf-8") as f:
            text = f.read()
    except OSError:
        return default
    try:
        return json.loads(text)
    except ValueError:
        try:
            obj, _ = json.JSONDecoder().raw_decode(text.lstrip())
            return obj
        except ValueError:
            return default


# --- the rules -----------------------------------------------------------------
def is_event(name: str) -> bool:
    """True for a qualifier/final of one of the EVENT_NAMES (any entry fee)."""
    low = (name or "").lower()
    return any(e in low for e in EVENT_NAMES)


def is_watched(name: str, entry_fee: Optional[float]) -> bool:
    """Is this contest worth a standings export?

    Inputs:  name (str, DK's contest name), entry_fee (float dollars or None).
    Output:  bool.
    Purpose: Cam's list -- every tournament from FEE_MIN to FEE_MAX, plus any
             entry fee for Luxury Box / Thunderdome / Game Changer, plus the
             qualifier and final events. Cash games, small leagues,
             satellites/tickets and the other game styles (Best Ball, Snake,
             Tiers, Single Stat, Madden, In-Game, Pick6) are out. The event
             names win over the satellite/cash wording because DK calls the
             qualifiers "Qualifier #97" and they are the contests we want."""
    low = (name or "").lower()
    if _OTHER_STYLE_RE.search(low):
        return False
    if is_event(low):
        return True
    if _CASH_RE.search(low) or _SATELLITE_RE.search(low):
        return False
    if any(n in low for n in ALWAYS_NAMES):
        return True
    try:
        fee = float(entry_fee)
    except (TypeError, ValueError):
        return False
    return FEE_MIN <= fee <= FEE_MAX


# --- the export shortlist (Cam's name-by-name picks, 2026-12-14) -----------------
# is_watched() decides what the watchlist RECORDS; is_wanted() decides what the
# worklist page asks Cam to click, because ~950 contests a week is too many.
WANTED_PRIZE_FLOOR = 20_000.0      # dollars; applies to WANTED_NAMES only
SATELLITE_MAX_FEE = 15.0           # "Satellite to 1-3 Ultimate Main Event" kept below this fee
# Brand = the contest name with prize, size tags, "NFL" and "Showdown" removed, lower-case.
# A brand is wanted when it CONTAINS one of these, so "Double Spy", "Mini Flea Flicker"
# and the Showdown copies of a name all follow their parent (the prize floor trims the minis).
WANTED_NAMES = (
    "thunderdome", "luxury box", "game changer", "field general", "power sweep", "spy", "wildcat",
    "main event", "fantasy football millionaire", "thursday night", "sunday night", "monday night",
    "first down", "play-action", "huddle", "bootleg", "fair catch", "flea flicker", "red zone",
    "three-point stance", "screen pass", "engage eight", "singleback", "end zone", "spin move",
    "pocket passer", "touch pass", "facemask", "mini-max", "11 personnel", "front four", "goal line", "slant",
)
# Qualifier events keep any prize size: their pools are small by design.
WANTED_ANY_PRIZE = ("king of the desert qualifier", "pocket cup qualifier")
# Dropped outright, whatever the prize.
UNWANTED_NAMES = ("winner take all", "10x booster", "super booster", "satellite to 12-27", "supersat to 12-27")

_BRAND_STRIP_RE = re.compile(r"\[.*?\]|\(.*?\)|\bNFL\b|\bShowdown\b|\$[\d.,]+[KMB]?|#\s*\d+", re.I)


def contest_brand(name: str) -> str:
    """DK contest name -> lower-case brand, e.g. 'NFL Showdown $300K Wildcat [$100K to 1st] (BUF @ GB)' -> 'wildcat'.

    Inputs:  name (str). Output: str. Purpose: lets one decision cover every size and
    slate of the same contest family."""
    return re.sub(r"\s+", " ", _BRAND_STRIP_RE.sub(" ", name or "")).strip().lower()


def is_main_slate_window(start: Optional[datetime]) -> bool:
    """True when a game kicks off inside the Sunday main-slate window (12:00-18:00 ET).

    Inputs:  start (tz-aware ET datetime or None). Output: bool (False for None).
    Purpose: separates the per-game Showdowns of the Sunday main slate (low volume,
             not worth exporting) from Thursday/Sunday-night/Monday games and the
             isolated ones (holiday, Europe 9:30am, Friday/Saturday)."""
    return bool(start) and start.weekday() == 6 and 12 <= start.hour < 18


def is_wanted(name: str, entry_fee: Optional[float], prize_pool: Optional[float],
              start: Optional[datetime] = None) -> bool:
    """Is this contest on Cam's export shortlist?

    Inputs:  name (str), entry_fee and prize_pool (float dollars or None),
             start (ET datetime of kickoff, optional; needed for the Showdown rule).
    Output:  bool.
    Purpose: Order matters. (0) a Showdown of a Sunday main-slate game is out;
             only TNF/SNF/MNF and isolated games count (Cam, 2026-12-14);
             (1) unwanted names out; (2) the Ultimate Main Event
             satellites only under SATELLITE_MAX_FEE; (3) qualifiers in at any
             prize; (4) a WANTED_NAMES brand in when its prize pool is at least
             WANTED_PRIZE_FLOOR; everything else out. A bare 'Contest' brand is
             DK's generic name and is out."""
    if "showdown" in (name or "").lower() and is_main_slate_window(start):
        return False
    brand = contest_brand(name)
    if brand == "contest" or any(u in brand for u in UNWANTED_NAMES):
        return False
    if "satellite" in brand or "supersat" in brand:
        try:
            return "ultimate main event" in brand and float(entry_fee) < SATELLITE_MAX_FEE
        except (TypeError, ValueError):
            return False
    if any(q in brand for q in WANTED_ANY_PRIZE):
        return True
    return any(w in brand for w in WANTED_NAMES) and (prize_pool or 0) >= WANTED_PRIZE_FLOOR


def parse_dk_date(text: Optional[str]) -> Optional[int]:
    """'/Date(1797297300000)/' (the lobby's `sd`) -> epoch milliseconds, or None."""
    m = re.search(r"-?\d{9,}", text or "")
    return int(m.group(0)) if m else None


def derive_start_ms(label: Optional[str], seen_ts: float) -> Optional[int]:
    """Approximate start (epoch ms) from the lobby's day label and a sighting time.

    Inputs:  label like 'Sun 1:00PM' (ET); seen_ts -- epoch seconds when we
             saw the contest in the lobby.
    Output:  the first moment at/after (seen_ts - 6h) matching that weekday and
             clock time, in epoch ms; None if the label does not parse.
    Purpose: old ledger rows carry only the label. A contest is seen BEFORE it
             starts, so its start is the next matching weekday/time."""
    m = re.match(r"\s*(Mon|Tue|Wed|Thu|Fri|Sat|Sun)\w*\s+(\d{1,2}):(\d{2})\s*([AP]M)", label or "", re.I)
    if not m:
        return None
    wd = ["mon", "tue", "wed", "thu", "fri", "sat", "sun"].index(m.group(1).lower())
    hour = int(m.group(2)) % 12 + (12 if m.group(4).upper() == "PM" else 0)
    base = datetime.fromtimestamp(seen_ts - 6 * 3600, _ET)
    for add in range(0, 8):
        day = (base + timedelta(days=add)).replace(hour=hour, minute=int(m.group(3)), second=0, microsecond=0)
        if day.weekday() == wd and day >= base:
            return int(day.timestamp() * 1000)
    return None


# --- the durable list ----------------------------------------------------------
def load_watchlist(path: Optional[str] = None) -> Dict[str, Dict[str, Any]]:
    """{str(contest_id): record}. Record keys: contest_id, name, entry_fee,
    prize_pool, max_entries, max_entries_per_user, current_entries, dg,
    game_type, start_ms, start_approx (True when start_ms was derived from a
    day label), first_seen, last_seen (epoch s)."""
    data = load_json_lenient(path or WATCHLIST_PATH, {}) or {}
    return data.get("contests", {}) if isinstance(data, dict) else {}


def merge_records(records: Iterable[Dict[str, Any]], path: Optional[str] = None,
                  now: Optional[float] = None) -> int:
    """Merges contest records (each needs `contest_id`) into the watchlist.

    Inputs:  records -- iterable of dicts; only those passing is_watched() are
             kept. A later record updates the earlier one, but never replaces a
             real `start_ms` with an approximate one and keeps `first_seen`.
    Output:  how many records are new to the list.
    Purpose: the single write path for the watchlist; locked + atomic."""
    now = time.time() if now is None else now
    path = path or WATCHLIST_PATH  # late-bound so tests can monkeypatch the module constant
    added = 0
    with file_lock(path):
        cur = load_watchlist(path)
        for r in records:
            cid = r.get("contest_id")
            if cid is None or not is_watched(r.get("name"), r.get("entry_fee")):
                continue
            key = str(cid)
            old = cur.get(key)
            new = {**(old or {}), **{k: v for k, v in r.items() if v is not None}}
            if old and not old.get("start_approx") and new.get("start_approx"):
                new["start_ms"], new["start_approx"] = old.get("start_ms"), False
            new.setdefault("first_seen", now)
            new["last_seen"] = max(now if "last_seen" not in r else r["last_seen"], (old or {}).get("last_seen", 0))
            if old is None:
                added += 1
            cur[key] = new
        cutoff = now - KEEP_DAYS * 86400
        cur = {k: v for k, v in cur.items() if v.get("last_seen", now) >= cutoff}
        atomic_write_json(path, {"updated_at": now, "contests": cur})
    return added


def record_lobby(contests_by_dg: Dict[Any, List[Dict[str, Any]]], path: Optional[str] = None) -> int:
    """Hook for dk_scraper: adds the watched contests of one lobby pull. Never
    raises (a failure here must not break the lobby)."""
    try:
        recs = []
        for dg, contests in contests_by_dg.items():
            for c in contests:
                recs.append({**c, "dg": c.get("dg", dg)})
        return merge_records(recs, path)
    except Exception as e:  # noqa: BLE001
        print(f"contest_watch: could not record lobby contests: {e}")
        return 0


def start_datetime(rec: Dict[str, Any]) -> Optional[datetime]:
    """Record -> start as an aware ET datetime, or None."""
    ms = rec.get("start_ms")
    return datetime.fromtimestamp(ms / 1000, _ET) if ms else None


def days_left(rec: Dict[str, Any], today: Optional[datetime] = None) -> Optional[int]:
    """Whole days until the export window closes (negative = already closed).
    The window runs EXPORT_WINDOW_DAYS from the contest's start day (a safe
    underestimate: contests end hours after they start)."""
    st = start_datetime(rec)
    if st is None:
        return None
    today = today or datetime.now(_ET)
    return (st.date() + timedelta(days=EXPORT_WINDOW_DAYS) - today.date()).days
