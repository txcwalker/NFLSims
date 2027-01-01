"""Lineup 'what it needs' for one Showdown game: slate cache (draws + optimum per draw) in a detached subprocess, then fast answers.

Inputs : away/home team codes, week; the game's one-game ETR Showdown export (same file and refusals as tipping_points_job);
         lineups as lists of six player names (captain first).
Outputs: payload dict for POST /api/lineup_needs: status 'ready' with one entry per lineup (baseline odds, per-player needs, ways to
         win / bust, plain-English lines), or 'running' | 'unavailable' | 'failed'. Cache: data/interim/lineup_conditions/needs_cache/
         (gitignored: it carries ETR numbers).
Purpose: src/api/lineup_needs.py needs, per slate, N independent score draws and the unforced optimum on each (one solve per draw,
         ~15 s for 10,000 at ~8 workers). That part is lineup-independent, so it is computed once per (ETR file, draws, version) in a
         detached process and cached as a compressed .npz; every request after that only does cheap numpy work for its lineups.
Notes  : placement on the page is Cam's call (plan section 3.7); this module and the endpoint exist so the answer can be inspected.
"""
import hashlib
import json
import os
import subprocess
import sys
import time
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

import numpy as np
import pandas as pd

from src.api import etr_projections as etr
from src.api import lineup_conditions as lc
from src.api import lineup_needs as ln
from src.nfl_sim import showdown_field_model as sf
from src.api import tipping_points_job as tp

ROOT = Path(__file__).resolve().parents[2]
CACHE_DIR = ROOT / "data" / "interim" / "lineup_conditions" / "needs_cache"
N_DRAW = 10000
SEED = 33
ENGINE_VERSION = 2            # bump when the draws / lines / rule logic change meaning (2: field baseline, precision_without)
FIELD_ENTRIES = 50000         # contest size that picks the field model's tier for the 'average entry' baseline
FIELD_SAMPLE = 5000           # field lineups sampled for that baseline
MAX_LINEUPS = 25              # per request: each lineup costs ~0.2-0.5 s of rule search
STALE_MARKER_SECONDS = 15 * 60


def _key(path: str, n_draw: int) -> str:
    raw = f"{os.path.abspath(path)}|{os.path.getmtime(path):.0f}|{n_draw}|{ENGINE_VERSION}|{lc.ETR_CEILING_QUANTILE}"
    return hashlib.sha1(raw.encode()).hexdigest()[:16]


def _paths(key: str) -> Dict[str, Path]:
    return {"npz": CACHE_DIR / f"{key}.npz", "run": CACHE_DIR / f"{key}.running", "fail": CACHE_DIR / f"{key}.failed",
            "log": CACHE_DIR / f"{key}.log"}


def field_baseline(rows: Sequence[dict], pool: pd.DataFrame, draws: np.ndarray, opt: np.ndarray, seed: int = SEED) -> Optional[Dict[str, float]]:
    """How often an AVERAGE contest entry reaches each score line on the same draws, so a lineup has something to be compared to.

    Inputs : rows = ETR rows (need own_total / own_cpt, in percent), pool = the slate pool in the draws' column order,
             draws [n_draw, n], opt [n_draw].
    Output : {'win': top-5% line rate, 'top1': ..., 'cash': ...} averaged over FIELD_SAMPLE lineups drawn from the showdown
             field model (ownership-matched, so upcoming games with no real entries work too); None when the export has no
             ownership or the field model cannot be built (the card then just omits the comparison)."""
    if not any(r.get("own_total") is not None for r in rows):
        return None
    players = [dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], projection=r["mean"],
                    ownership_pct=max(0.0, (r.get("own_total") or 0.0) - (r.get("own_cpt") or 0.0)),
                    cpt_ownership_pct=r.get("own_cpt") or 0.0) for r in rows]
    try:
        field = sf.build_field(players, FIELD_ENTRIES)
        col = {(t, sf.norm_name(n)): i for i, (n, t) in enumerate(zip(pool.name, pool.team))}
        to_col = np.array([col[(t, sf.norm_name(n))] for n, t in zip(field.pool["name"], field.pool["team"])])
    except (ValueError, KeyError, FileNotFoundError) as e:
        print(f"field baseline skipped: {type(e).__name__}: {e}", file=sys.stderr)
        return None
    pick = np.random.default_rng(seed).choice(len(field.p), size=FIELD_SAMPLE, p=field.p / field.p.sum())
    W = np.zeros((draws.shape[1], FIELD_SAMPLE))                         # weights: 1.5 captain, 1 flex
    k = np.arange(FIELD_SAMPLE)
    W[to_col[field.U["cpt"][pick]], k] = 1.5
    for j in range(5):
        W[to_col[field.U["flex"][pick, j]], k] = 1.0
    hits = {"win": 0.0, "top1": 0.0, "cash": 0.0}
    for a in range(0, FIELD_SAMPLE, 500):                                 # chunked: draws x lineups is large
        ratio = (draws @ W[:, a:a + 500]) / np.maximum(opt[:, None], 1e-9)
        for name, line in (("win", "top5"), ("top1", "top1"), ("cash", "cash")):
            hits[name] += float((ratio >= ln.LINES[line]).mean(axis=0).sum())
    return {name: v / FIELD_SAMPLE for name, v in hits.items()}


def build_cache(path: str, n_draw: int, workers: int, seed: int = SEED) -> Path:
    """Compute and save the slate cache. Output: path of the .npz (atomic write). Contents: names/pos/team/salary/mean arrays,
    draws float32 [n_draw, n], opt float64 [n_draw], field float64 [win, top1, cash] (NaN when unavailable)."""
    rows = etr.load_etr_rows(path, etr.SHOWDOWN_POSITIONS)
    pool = pd.DataFrame([dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], mean=r["mean"], ceiling=r["ceiling"])
                         for r in rows]).sort_values("salary", ascending=False).reset_index(drop=True)
    marg = lc.Marginals(lc.load_pools())
    draws = lc.draw_slate(pool, marg, n_draw, seed)
    opt = ln.optimal_totals(pool.salary.values, pool.team.values, draws, workers=workers)
    base = field_baseline(rows, pool, draws, opt, seed)
    field = np.array([base["win"], base["top1"], base["cash"]] if base else [np.nan] * 3)
    out = _paths(_key(path, n_draw))["npz"]
    tmp = out.with_suffix(".tmp.npz")
    np.savez_compressed(tmp, names=np.array(list(pool.name), dtype="U"), pos=np.array(list(pool.pos), dtype="U"), team=np.array(list(pool.team), dtype="U"),
                        salary=pool.salary.values.astype(float), mean=pool["mean"].values.astype(float),
                        draws=draws.astype(np.float32), opt=opt, field=field)
    os.replace(tmp, out)
    return out


def start(path: str, n_draw: int = N_DRAW, workers: Optional[int] = None) -> None:
    """Launch the detached cache builder (same pattern as tipping_points_job.start). Marker written only after Popen succeeded."""
    CACHE_DIR.mkdir(parents=True, exist_ok=True)
    p = _paths(_key(path, n_draw))
    workers = workers or max(1, min(8, (os.cpu_count() or 2) - 1))
    flags = (subprocess.CREATE_NEW_PROCESS_GROUP | subprocess.DETACHED_PROCESS) if os.name == "nt" else 0
    log = open(p["log"], "w")
    subprocess.Popen([sys.executable, "-m", "src.api.lineup_needs_job", path, str(n_draw), str(workers)],
                     cwd=str(ROOT), stdout=log, stderr=log, creationflags=flags, close_fds=True)
    p["run"].write_text(str(time.time()))


def cache_status(away: str, home: str, week: Optional[int], n_draw: int = N_DRAW, start_if_missing: bool = True,
                 retry: bool = False) -> Dict[str, Any]:
    """Where the slate cache stands. Output: {'status': 'ready', 'path': npz} | {'status': 'running'|'failed'|'unavailable'|'missing', ...}."""
    found = tp.find_game_file(away, home, week)
    if "path" not in found:
        return {"status": "unavailable", "reason": found["reason"]}
    path = found["path"]; p = _paths(_key(path, n_draw))
    if p["npz"].exists():
        return {"status": "ready", "path": str(p["npz"]), "file": path}
    if p["fail"].exists():
        if not retry:
            return {"status": "failed", "error": p["fail"].read_text()[:300]}
        p["fail"].unlink(missing_ok=True)
    if p["run"].exists() and time.time() - p["run"].stat().st_mtime < STALE_MARKER_SECONDS:
        return {"status": "running", "started": p["run"].stat().st_mtime}
    if not start_if_missing:
        return {"status": "missing"}
    start(path, n_draw)
    return {"status": "running", "started": time.time()}


def resolve_lineup(items: Sequence[Any], norm_to_idx: Dict[str, int], team_pos_to_idx: Optional[Dict[tuple, int]] = None) -> Optional[List[int]]:
    """Six players (captain first) -> pool indices; None if any is unknown or a player repeats. Each item is a display name or a
    dict {name, team, pos}: a name is matched by normalised name first; a DST / K that does not match by name (DK says
    'MIN DST', ETR says 'Vikings') falls back to (team, pos)."""
    ids = []
    for it in items:
        nm, team, pos = (it, None, None) if isinstance(it, str) else (it.get("name", ""), it.get("team"), it.get("pos"))
        i = norm_to_idx.get(etr.norm_name(nm))
        if i is None and team and pos and team_pos_to_idx:
            i = team_pos_to_idx.get((etr.norm_team(team), pos))
        ids.append(i)
    if len(ids) != 6 or None in ids or len(set(ids)) != 6:
        return None
    return ids


def lineups_needs(npz_path: str, lineups: Sequence[Sequence[Any]]) -> List[dict]:
    """Answer for each lineup using the cached slate. Output: list (same order) of dicts: {'names', 'ok': True, 'needs', 'text'} or
    {'names', 'ok': False, 'error'}. Rule search runs on float64 copies of the draws for exactly the lineup's six columns' needs."""
    z = np.load(npz_path, allow_pickle=False)
    names = [str(x) for x in z["names"]]; draws = z["draws"].astype(np.float64); opt = z["opt"]
    norm_to_idx = {etr.norm_name(n): i for i, n in enumerate(names)}
    pos_arr, team_arr = [str(x) for x in z["pos"]], [str(x) for x in z["team"]]
    team_pos_to_idx = {(team_arr[i], pos_arr[i]): i for i in range(len(names)) if pos_arr[i] in ("DST", "K")}
    out = []
    for lu in list(lineups)[:MAX_LINEUPS]:
        ids = resolve_lineup(lu, norm_to_idx, team_pos_to_idx)
        if ids is None:
            out.append({"names": [x if isinstance(x, str) else x.get("name", "") for x in lu], "ok": False, "error": "A name was not found in this game's ETR file, or a player repeats."})
            continue
        need = ln.lineup_needs(draws, opt, ids[0], ids[1:])
        disp = [names[i] for i in ids]
        out.append({"names": disp, "ok": True, "needs": tp._clean(_with_names(need, disp)), "text": ln.describe(need, disp)})
    return out


def field_rates(npz_path: str) -> Optional[Dict[str, float]]:
    """The cached average-entry baseline of a slate, or None when the slate has none."""
    v = np.load(npz_path, allow_pickle=False)["field"]
    return None if np.isnan(v).any() else {"win": float(v[0]), "top1": float(v[1]), "cash": float(v[2])}


def _with_names(need: dict, disp: Sequence[str]) -> dict:
    """Attach display names to the per-player rows and rule conditions so the UI needs no index lookups."""
    need = json.loads(json.dumps(need, default=lambda o: o.item() if hasattr(o, "item") else list(o)))
    for p in need["players"]:
        p["name"] = disp[p["player"]]
    for k in ("win_rules", "bust_rules"):
        for r in need[k]["rules"]:
            for c in r["conditions"]:
                c["name"] = disp[c["player"]]
    return need


def get_payload(away: str, home: str, week: Optional[int], lineups: Sequence[Sequence[Any]], retry: bool = False) -> Dict[str, Any]:
    """POST /api/lineup_needs body handler. Output: status payload; when ready, includes 'lineups' (see lineups_needs) and the caveats."""
    st = cache_status(away, home, week, retry=retry)
    if st["status"] != "ready":
        return st
    return {"status": "ready", "draws": N_DRAW, "lines": ln.LINES, "lineups": lineups_needs(st["path"], lineups),
            "field": field_rates(st["path"]),
            "limits": ["Players' scores are drawn independently: no QB-receiver correlation, so stacks look less likely to boom together than they are.",
                       "Strong night = reaching 85% of the slate's best lineup (the real top-5% line), not a rank in a field. The top-1% line is shown as a probability only.",
                       "Checked on 12 finished slates (about 70,000 real entries, salary-based projections): the ORDER holds (a lineup whose real scores met its ways-to-win "
                       "had a strong night 12% of the time vs 1% when none were met; the same for the bust rules, 96% vs 73%), but the LEVELS do not: real lineups reached "
                       "the top-5% line about 3x as often as the draws say and missed the cash line less often (80% vs 93%). Read the rules and lifts, not the percentages.",
                       "Rules are conditions on a player's own score, never on the game's result. Cuts are the player's raw points; the captain's 1.5x is applied on top."]}


def main(argv=None) -> int:
    """Worker entry: build the cache, drop the marker. Exit 1 on failure (a .failed file records why)."""
    argv = argv or sys.argv[1:]
    path, n_draw, workers = argv[0], int(argv[1]), int(argv[2])
    p = _paths(_key(path, n_draw))
    try:
        build_cache(path, n_draw, workers)
    except Exception as e:                                                 # noqa: BLE001 -- log, never leave a silent hang
        print("FAILED:", repr(e), file=sys.stderr)
        p["fail"].write_text(repr(e))
        return 1
    finally:
        p["run"].unlink(missing_ok=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
