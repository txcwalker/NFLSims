"""
fourth_down_flags.py -- persistent "flag this 4th down for review" store (2026-11-09).

Inputs : flag dicts from the analytics site (POST/PUT /api/fourth-down-flags).
Outputs: data/fourth_down_flags/flags.json -- one JSON list, tracked in git on purpose (these are
         Cam's hand-made review marks; they cannot be regenerated).
Purpose: lets one flag a bunch of decisions while clicking through any game or week and review them
         together later. Each flag carries a SNAPSHOT of the play card (situation, options, grades)
         as it looked when flagged, so the review list works without re-fetching ESPN, and keeps
         working after a game rolls off the feed. A flag is keyed by (game_id, play_id).
Notes  : writes are atomic (temp file + os.replace) and serialised with a lock; the route layer is
         in app.py. Free-text note + `reviewed` checkbox are the only mutable fields after flagging.
"""
import json
import os
import tempfile
import threading
from datetime import datetime, timezone
from typing import Any, Dict, List, Optional

_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
FLAGS_DIR = os.path.join(_ROOT, "data", "fourth_down_flags")
FLAGS_PATH = os.path.join(FLAGS_DIR, "flags.json")
_LOCK = threading.Lock()


def _key(game_id: str, play_id: str) -> str:
    return f"{game_id}:{play_id}"


def _read(path: str) -> List[Dict[str, Any]]:
    if not os.path.exists(path):
        return []
    try:
        with open(path, "r", encoding="utf-8") as f:
            data = json.load(f)
        return data if isinstance(data, list) else []
    except (OSError, ValueError):
        return []


def _write(path: str, flags: List[Dict[str, Any]]) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as f:
            json.dump(flags, f, indent=1, ensure_ascii=False)
        os.replace(tmp, path)
    except Exception:
        if os.path.exists(tmp):
            os.remove(tmp)
        raise


def list_flags(path: str = None) -> List[Dict[str, Any]]:
    """All flags, newest first."""
    with _LOCK:
        flags = _read(path or FLAGS_PATH)
    return sorted(flags, key=lambda f: f.get("flagged_at") or "", reverse=True)


def upsert_flag(game_id: str, play_id: str, snapshot: Optional[Dict[str, Any]] = None,
                note: Optional[str] = None, reviewed: Optional[bool] = None,
                path: str = None) -> Dict[str, Any]:
    """
    Inputs : game_id / play_id (str, together the key); snapshot (dict, the play card as shown --
             only replaces the stored one when given); note (str|None) and reviewed (bool|None) --
             None leaves the stored value alone.
    Outputs: the stored flag dict (key, game_id, play_id, flagged_at, note, reviewed, snapshot).
    Purpose: create the flag on first call, edit its note / reviewed state afterwards.
    """
    path = path or FLAGS_PATH
    k = _key(game_id, play_id)
    with _LOCK:
        flags = _read(path)
        cur = next((f for f in flags if f.get("key") == k), None)
        if cur is None:
            cur = {"key": k, "game_id": str(game_id), "play_id": str(play_id),
                   "flagged_at": datetime.now(timezone.utc).isoformat(timespec="seconds"),
                   "note": "", "reviewed": False, "snapshot": {}}
            flags.append(cur)
        if snapshot is not None:
            cur["snapshot"] = snapshot
        if note is not None:
            cur["note"] = note
        if reviewed is not None:
            cur["reviewed"] = bool(reviewed)
        _write(path, flags)
    return cur


def delete_flag(game_id: str, play_id: str, path: str = None) -> bool:
    """Removes a flag; True if one existed."""
    path = path or FLAGS_PATH
    k = _key(game_id, play_id)
    with _LOCK:
        flags = _read(path)
        kept = [f for f in flags if f.get("key") != k]
        if len(kept) == len(flags):
            return False
        _write(path, kept)
    return True
