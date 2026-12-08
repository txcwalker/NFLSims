"""Background runner + reader for the DraftKings injury report (src/scrapers/dk_injury_report.py).

Entry points (used by src/api/app.py):
    start_run()    -> status dict   starts a run unless one is already going
    get_status()   -> status dict   {state, started_at, finished_at, phase, done, total, error}
    read_latest()  -> dict | None   the last good report (data/injury_report/dk_injury_report_latest.json)

Why a thread instead of doing the work inside the POST: a run is ~65 sequential
page fetches (about 2 minutes), too long to hold an HTTP request open. The page
polls get_status() for progress instead. The run itself is plain network I/O --
no global RNG / chdir like the attribution chain -- so a thread inside the API
process is safe here.

State is per-process (module globals behind a lock). If uvicorn --reload
restarts mid-run the run is simply lost and the next status read says "idle";
the last good report on disk is never touched by a partial run (write_report
only writes finished reports and refuses an empty one).
"""

import json
import os
import threading
import time
from typing import Any, Callable, Dict, Optional

from src.scrapers import dk_injury_report

_lock = threading.Lock()
_status: Dict[str, Any] = {
    "state": "idle",          # idle | running | done | error
    "started_at": None,       # epoch seconds
    "finished_at": None,
    "phase": None,            # slates | news
    "done": 0,
    "total": 0,
    "error": None,
}


# Optional callable run after a SUCCESSFUL report write (registered by src/api/app.py to push
# the new report into the ledger/week sheets and resim changed games). It runs inside the same
# background thread, with the status held in phase "applying", so the page keeps its progress bar
# until the resims land. A hook failure must never fail the report run.
_post_run_hook: Optional[Callable[[], None]] = None


def set_post_run_hook(fn: Optional[Callable[[], None]]) -> None:
    global _post_run_hook
    _post_run_hook = fn


def get_status() -> Dict[str, Any]:
    """Snapshot copy of the run status (safe to serialize)."""
    with _lock:
        return dict(_status)


def read_latest(out_dir: Optional[str] = None) -> Optional[Dict[str, Any]]:
    """The last good report, or None if none has been written yet / the file is unreadable."""
    path = os.path.join(out_dir or dk_injury_report.REPORT_DIR, dk_injury_report.LATEST_NAME)
    try:
        with open(path, "r", encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return None


def _progress(phase: str, done: int, total: int) -> None:
    with _lock:
        _status.update(phase=phase, done=done, total=total)


def _run(builder: Callable[..., Dict[str, Any]], out_dir: Optional[str]) -> None:
    """Thread body: build -> write -> publish status. Never raises."""
    try:
        report = builder(progress=_progress, log=lambda *_: None)
        path = dk_injury_report.write_report(report, out_dir or dk_injury_report.REPORT_DIR)
        with _lock:
            if path is None:      # no slates reachable -- previous report stays in place
                _status.update(state="error", finished_at=time.time(),
                               error="; ".join(report.get("errors") or ["DraftKings was unreachable"])[:300])
            else:
                _status.update(phase="applying" if (_post_run_hook and out_dir is None) else _status["phase"])
        # out_dir is only overridden by tests: never run the real hook (it edits rosters and resims)
        # against a scratch directory.
        if path is not None and _post_run_hook is not None and out_dir is None:
            try:
                _post_run_hook()
            except Exception:       # the hook records its own errors; never fail the report
                pass
        if path is not None:
            with _lock:
                _status.update(state="done", finished_at=time.time(), error=None)
    except Exception as e:        # a bug must show up as a visible error, not a stuck "running"
        with _lock:
            _status.update(state="error", finished_at=time.time(), error=f"{type(e).__name__}: {e}"[:300])


def start_run(builder: Callable[..., Dict[str, Any]] = dk_injury_report.build_report,
              out_dir: Optional[str] = None, sync: bool = False) -> Dict[str, Any]:
    """Starts a report run unless one is already running.

    Inputs: builder (overridable for tests), out_dir (tests), sync=True runs inline
    (tests only). Output: the status dict plus `started` (False when a run was
    already in progress and nothing new began)."""
    with _lock:
        if _status["state"] == "running":
            return {**_status, "started": False}
        _status.update(state="running", started_at=time.time(), finished_at=None,
                       phase="slates", done=0, total=0, error=None)
    if sync:
        _run(builder, out_dir)
    else:
        threading.Thread(target=_run, args=(builder, out_dir), daemon=True, name="injury-report").start()
    return {**get_status(), "started": True}
