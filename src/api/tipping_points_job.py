"""Tipping points for one Showdown game: ETR file -> cached payload, computed in a detached subprocess.

Inputs : away/home team codes, week; the game's one-game ETR Showdown export under data/etr/ (see etr_projections.select_showdown_csv).
Outputs: payload dict for POST /api/tipping_points (status 'ready' | 'running' | 'unavailable' | 'failed'); cache + marker files in
         data/interim/lineup_conditions/cache/ (gitignored: the cache carries ETR numbers).
Purpose: the engine (lineup_conditions.tipping_curves) takes ~100 s at 600 draws, so the API never runs it in-process: `start()` spawns
         `python -m src.api.tipping_points_job <etr_csv> <draws> <workers>`, which writes the cache atomically; requests just poll
         `get_payload()`. The cache key is (file path, file mtime, draws), so a re-dropped ETR file recomputes by itself.
Why a subprocess: multiprocessing's spawn on Windows inside uvicorn (--reload) is fragile, and a crash must never take the API with it.
Notes  : needs a ONE-GAME file with salaries (the Showdown export). A slate file that merely lists the game is refused.
"""
import hashlib
import json
import os
import subprocess
import sys
import time
from pathlib import Path
from typing import Any, Dict, Optional

import numpy as np
import pandas as pd

from src.api import etr_projections as etr
from src.api import lineup_conditions as lc

ROOT = Path(__file__).resolve().parents[2]
CACHE_DIR = ROOT / "data" / "interim" / "lineup_conditions" / "cache"
N_DRAW = 600
SEED = 21
ENGINE_VERSION = 1            # bump when tipping_curves / Marginals output changes meaning: invalidates old caches
STALE_MARKER_SECONDS = 20 * 60


def _key(path: str, n_draw: int) -> str:
    """Stable cache name from file path, mtime, draws and engine version."""
    raw = f"{os.path.abspath(path)}|{os.path.getmtime(path):.0f}|{n_draw}|{ENGINE_VERSION}"
    return hashlib.sha1(raw.encode()).hexdigest()[:16]


def find_game_file(away: str, home: str, week: Optional[int]) -> Dict[str, Any]:
    """Locate the one-game Showdown export. Output: {'path': str} or {'reason': str}. Refuses files that are not a single-game
    export with DK Showdown salaries (a main-slate file also 'covers' the game but has Classic salaries)."""
    away, home = etr.norm_team(away), etr.norm_team(home)
    path = etr.select_showdown_csv(etr.ETR_DIR, away, home, week)
    if path is None:
        return {"reason": f"No ETR file in data/etr/ covers {away} @ {home}" + (f" for week {week}." if week else ".")}
    rows = etr.load_etr_rows(path, etr.SHOWDOWN_POSITIONS)
    if {e["team"] for e in rows} != {away, home}:
        return {"reason": "The ETR file found covers more than this game; tipping points need the one-game Showdown export."}
    if any(e.get("salary") is None or e.get("mean") is None for e in rows):
        return {"reason": "The ETR file has no Showdown salaries / projections for every player."}
    return {"path": path}


def _marker(key: str) -> Path:
    return CACHE_DIR / f"{key}.running"


def _result(key: str) -> Path:
    return CACHE_DIR / f"{key}.json"


def get_payload(away: str, home: str, week: Optional[int], n_draw: int = N_DRAW, start_if_missing: bool = True,
                retry: bool = False) -> Dict[str, Any]:
    """Status or finished payload for a game. Starts the background job when nothing is cached or running (unless told not to).
    A failed run is reported once as status 'failed' (with the error) until `retry=True` clears it and starts again."""
    found = find_game_file(away, home, week)
    if "path" not in found:
        return {"status": "unavailable", "reason": found["reason"]}
    path = found["path"]; key = _key(path, n_draw)
    res = _result(key)
    if res.exists():
        try:
            return json.loads(res.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            res.unlink(missing_ok=True)                                   # half-written or corrupt: recompute
    failed = res.with_suffix(".failed")
    if failed.exists():
        if not retry:
            return {"status": "failed", "error": failed.read_text()[:300]}
        failed.unlink(missing_ok=True)
    mk = _marker(key)
    if mk.exists() and time.time() - mk.stat().st_mtime < STALE_MARKER_SECONDS:
        return {"status": "running", "started": mk.stat().st_mtime, "draws": n_draw}
    if not start_if_missing:
        return {"status": "missing", "draws": n_draw}
    start(path, n_draw)
    return {"status": "running", "started": time.time(), "draws": n_draw}


def start(path: str, n_draw: int = N_DRAW, workers: Optional[int] = None) -> None:
    """Launch the detached worker. Never raises into the API: a launch failure shows up as a missing cache (status 'running'
    until the marker goes stale) -- so write the marker only after Popen succeeded."""
    CACHE_DIR.mkdir(parents=True, exist_ok=True)
    key = _key(path, n_draw)
    workers = workers or max(1, min(8, (os.cpu_count() or 2) - 1))
    flags = 0
    if os.name == "nt":
        flags = subprocess.CREATE_NEW_PROCESS_GROUP | subprocess.DETACHED_PROCESS
    log = open(CACHE_DIR / f"{key}.log", "w")
    subprocess.Popen([sys.executable, "-m", "src.api.tipping_points_job", path, str(n_draw), str(workers)],
                     cwd=str(ROOT), stdout=log, stderr=log, creationflags=flags, close_fds=True)
    _marker(key).write_text(str(time.time()))


def _clean(o):
    """JSON-safe copy: numpy -> python, NaN -> None, float keys -> strings."""
    if isinstance(o, np.ndarray):
        return _clean(o.tolist())
    if isinstance(o, dict):
        return {str(k): _clean(v) for k, v in o.items()}
    if isinstance(o, (list, tuple)):
        return [_clean(x) for x in o]
    if isinstance(o, (np.floating, float)):
        return None if (o != o) else round(float(o), 4)
    if isinstance(o, np.integer):
        return int(o)
    return o


def build_payload(path: str, n_draw: int, workers: int, seed: int = SEED) -> Dict[str, Any]:
    """Run the engine on the ETR file and shape the result for the card. Output: status 'ready' payload with one row per player
    (tips at 25/50/75% for optimal and top-1% line; chance HE reaches them; ownership as in the ETR file) and the group curves."""
    rows = etr.load_etr_rows(path, etr.SHOWDOWN_POSITIONS)
    pool = pd.DataFrame([dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], mean=r["mean"], ceiling=r["ceiling"],
                              own_total=r.get("own_total"), own_cpt=r.get("own_cpt")) for r in rows])
    pool = pool.sort_values("salary", ascending=False).reset_index(drop=True)
    marg = lc.Marginals(lc.load_pools())
    t0 = time.time()
    res = lc.tipping_curves(pool, marg, n_draw=n_draw, seed=seed, workers=workers)
    by_key = {(g["pos"], g["salary"]): g for g in res["groups"]}
    players = []
    for r in pool.itertuples():
        g = by_key[(r.pos, int(r.salary))]
        s = marg.cdf_sample(r.pos, float(r.mean), None if pd.isna(r.ceiling) else float(r.ceiling))
        row = dict(name=r.name, pos=r.pos, team=r.team, salary=int(r.salary), mean=r.mean, ceiling=r.ceiling,
                   own_cpt=r.own_cpt, own_flex=(None if r.own_total is None or r.own_cpt is None else max(0.0, r.own_total - r.own_cpt)),
                   group_size=len(g["members"]))
        for slot in ("cpt", "flex"):
            tips = g[slot]["tips"]
            row[slot] = {k: {str(lv): list(v) for lv, v in tips[k].items()} for k in ("opt", "near", "top01", "top1")}
            lo, hi = tips["opt"][0.5]
            row[slot]["p_opt"] = None if lo is None else float(((s >= lo) & (s <= (hi if hi is not None else 1e9))).mean())
            lo1, _ = tips["top1"][0.5]
            row[slot]["p_top1"] = None if lo1 is None else float((s >= lo1).mean())
        players.append(row)
    return _clean({
        "status": "ready", "file": os.path.relpath(path, etr.ETR_DIR).replace(os.sep, "/"), "file_mtime": os.path.getmtime(path),
        "draws": n_draw, "seed": seed, "seconds": round(time.time() - t0, 1), "computed_at": time.time(),
        "grid": res["grid"], "bands": [list(b) for b in lc.REGRET_BANDS], "players": players,
        "curves": [{"pos": g["pos"], "salary": g["salary"], "members": g["members"],
                    "cpt": g["cpt"]["curves"], "flex": g["flex"]["curves"]} for g in res["groups"]],
    })


def main(argv=None) -> int:
    """Worker entry: compute, write cache atomically, drop the marker. Exit code 1 on failure (marker kept until stale)."""
    argv = argv or sys.argv[1:]
    path, n_draw, workers = argv[0], int(argv[1]), int(argv[2])
    key = _key(path, n_draw)
    try:
        payload = build_payload(path, n_draw, workers)
        tmp = _result(key).with_suffix(".tmp")
        tmp.write_text(json.dumps(payload), encoding="utf-8")
        os.replace(tmp, _result(key))
    except Exception as e:                                                 # noqa: BLE001 -- log, never leave a silent hang
        print("FAILED:", repr(e), file=sys.stderr)
        _result(key).with_suffix(".failed").write_text(repr(e))
        return 1
    finally:
        _marker(key).unlink(missing_ok=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
