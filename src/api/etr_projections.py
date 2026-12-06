"""ETR (Establish The Run) weekly projections -> the DFS Optimizer's "ETR mode".

Status: live | added 2026-12-06 | advances: ETR-projection Classic optimizer (DK only).

Inputs
    data/etr/*.csv  -- ETR's "NFL Weekly Projections" export, dropped in by hand
                       (columns: Player, Pos, Team, Opp, DK Proj, ..., DK Ceiling,
                       FD Ceiling, Slate). The newest CSV by modified time wins.
                       The folder is gitignored (paid content, public repo).
    pool_rows       -- the week's `/api/week_projections` player dicts (name, team,
                       pos, salary, dk_score, ...) -- the SAME pool the Optimizer
                       builds from, so a match here is a match there.
    games           -- [(away, home), ...] for the week, only used to sanity-check
                       that the file really is for the requested week.

Outputs
    build_payload() -> JSON-able dict served by GET /api/etr/projections:
        matches   {"<pool name>_<team>": {etr_name, mean, ceiling, slate, score}}
        fuzzy     matches that were NOT an exact name hit (for eyeballing)
        unmatched ETR rows on a pool team that found no pool player
        pool_without_etr  priced pool players ETR has no row for (keep sim numbers)
        week_check  share of ETR rows whose Team/Opp pair is a game that week

Purpose
    ETR gives ONE mean per player plus a ceiling -- no distribution, no salary, no
    ownership. The frontend uses `mean` to rescale each player's own sim
    distribution (shape + correlation stay ours) and `ceiling` as the objective's
    ceiling; everything else (salary, ownership, field sim) is unchanged.

Notes
    Name matching is exact-after-normalization first, then difflib within the same
    team+position. A name that only matches on a DIFFERENT team is deliberately NOT
    applied (a stale team on either side would put a number on the wrong context);
    it lands in `unmatched` and keeps its sim projection. stdlib only.
"""
from __future__ import annotations

import csv
import difflib
import glob
import os
import re
import unicodedata
from typing import Any, Dict, Iterable, List, Optional, Tuple

_REPO_ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
ETR_DIR = os.path.join(_REPO_ROOT, "data", "etr")

# Positions the Classic optimizer can roster; ETR also ships kickers.
OPT_POSITIONS = ("QB", "RB", "WR", "TE", "DST")
# A same-team/same-position name is accepted as the same person at/above this
# difflib ratio ("Amon-Ra St Brown" vs "Amon-Ra St. Brown" is 1.0 after
# normalization; this only catches nicknames / spelling drift).
FUZZY_MIN_RATIO = 0.82
_SUFFIXES = {"jr", "sr", "ii", "iii", "iv", "v"}
# ETR team code -> repo team code, if they ever differ (repo uses LA, ARI, WAS...).
TEAM_ALIASES = {"LAR": "LA", "JAC": "JAX", "WSH": "WAS", "ARZ": "ARI", "LVR": "LV", "OAK": "LV", "SD": "LAC", "STL": "LA"}


def norm_name(name: str) -> str:
    """Lowercase, accent-free, punctuation-free, suffix-free name key.
    Input: display name (str). Output: comparison key (str)."""
    s = unicodedata.normalize("NFKD", str(name or "")).encode("ascii", "ignore").decode()
    s = re.sub(r"[^a-z0-9 ]", " ", s.lower().replace("'", "").replace(".", ""))
    toks = [t for t in s.split() if t not in _SUFFIXES]
    return " ".join(toks)


def norm_team(team: str) -> str:
    t = str(team or "").strip().upper()
    return TEAM_ALIASES.get(t, t)


def find_latest_csv(etr_dir: str = ETR_DIR) -> Optional[str]:
    """Newest *.csv in the ETR folder (by mtime), or None when there is none."""
    files = glob.glob(os.path.join(etr_dir, "*.csv"))
    return max(files, key=os.path.getmtime) if files else None


def _f(v: Any) -> Optional[float]:
    try:
        return float(v)
    except (TypeError, ValueError):
        return None


def load_etr_rows(path: str) -> List[Dict[str, Any]]:
    """Parse the ETR export into normalized row dicts (DK columns only).
    DST rows ("DEN DST") are keyed by team; kickers are dropped."""
    rows: List[Dict[str, Any]] = []
    with open(path, "r", encoding="utf-8-sig", newline="") as fh:
        for r in csv.DictReader(fh):
            pos = (r.get("Pos") or "").strip().upper()
            if pos in ("DEF", "D"):
                pos = "DST"
            if pos not in OPT_POSITIONS:
                continue
            mean, ceil = _f(r.get("DK Proj")), _f(r.get("DK Ceiling"))
            if mean is None:
                continue
            team = norm_team(r.get("Team"))
            opp = norm_team(str(r.get("Opp") or "").lstrip("@"))
            rows.append({
                "name": (r.get("Player") or "").strip(), "pos": pos, "team": team, "opp": opp,
                "mean": mean, "ceiling": ceil, "slate": (r.get("Slate") or "").strip(),
            })
    return rows


def match_to_pool(etr_rows: Iterable[Dict[str, Any]], pool_rows: List[Dict[str, Any]]) -> Dict[str, Any]:
    """Join ETR rows to pool players.
    Inputs: etr_rows (load_etr_rows output), pool_rows (/api/week_projections players).
    Output: {"matches", "fuzzy", "unmatched"} -- see module docstring."""
    pool = [p for p in pool_rows if str(p.get("pos") or "").upper() in OPT_POSITIONS and p.get("name")]
    pool_teams = {norm_team(p.get("team")) for p in pool}
    by_team_pos: Dict[Tuple[str, str], List[Dict[str, Any]]] = {}
    by_pos: Dict[str, List[Dict[str, Any]]] = {}
    for p in pool:
        pos, team = str(p["pos"]).upper(), norm_team(p.get("team"))
        by_team_pos.setdefault((team, pos), []).append(p)
        by_pos.setdefault(pos, []).append(p)

    matches: Dict[str, Dict[str, Any]] = {}
    fuzzy: List[Dict[str, Any]] = []
    unmatched: List[Dict[str, Any]] = []

    def _record(p: Dict[str, Any], e: Dict[str, Any], score: float, how: str) -> None:
        key = f"{p['name']}_{p['team']}"
        prev = matches.get(key)
        if prev is not None and prev["score"] >= score:
            return  # two ETR rows for one player: keep the better match
        matches[key] = {"etr_name": e["name"], "mean": e["mean"], "ceiling": e["ceiling"],
                        "slate": e["slate"], "score": round(score, 3)}
        if how != "exact":
            fuzzy.append({"etr": f"{e['name']} ({e['team']})", "pool": f"{p['name']} ({p['team']})",
                          "score": round(score, 3), "how": how})

    for e in etr_rows:
        if e["team"] not in pool_teams:
            continue  # a game that isn't on this pool's slate -- not a miss
        if e["pos"] == "DST":
            cands = by_team_pos.get((e["team"], "DST"), [])
            if cands:
                _record(cands[0], e, 1.0, "exact")
            else:
                unmatched.append(e)
            continue
        want = norm_name(e["name"])
        same = by_team_pos.get((e["team"], e["pos"]), [])
        hit = next((p for p in same if norm_name(p["name"]) == want), None)
        if hit is not None:
            _record(hit, e, 1.0, "exact")
            continue
        best, best_r = None, 0.0
        for p in same:
            r = difflib.SequenceMatcher(None, want, norm_name(p["name"])).ratio()
            if r > best_r:
                best, best_r = p, r
        if best is not None and best_r >= FUZZY_MIN_RATIO:
            _record(best, e, best_r, "fuzzy")
            continue
        unmatched.append(e)
    return {"matches": matches, "fuzzy": fuzzy, "unmatched": unmatched}


def week_check(etr_rows: Iterable[Dict[str, Any]], games: Iterable[Tuple[str, str]]) -> Dict[str, Any]:
    """Share of ETR rows whose (team, opp) pair is a real game that week -- a
    stale file from another week scores near 0. games: [(away, home), ...]."""
    pairs = {frozenset((norm_team(a), norm_team(h))) for a, h in games}
    rows = [e for e in etr_rows if e["pos"] != "DST" or e["opp"]]
    ok = sum(1 for e in rows if frozenset((e["team"], e["opp"])) in pairs)
    return {"rows": len(rows), "in_week": ok, "share": round(ok / len(rows), 3) if rows else 0.0}


def build_payload(week: int, pool_rows: List[Dict[str, Any]], games: Iterable[Tuple[str, str]],
                  etr_dir: str = ETR_DIR, min_pool_mean: float = 3.0) -> Dict[str, Any]:
    """Everything the frontend needs for ETR mode. `available` is False (with a
    reason) when no CSV exists, so the page can say so instead of erroring."""
    path = find_latest_csv(etr_dir)
    if path is None:
        return {"available": False, "reason": f"No CSV found in data/etr/ (week {week}).",
                "matches": {}, "fuzzy": [], "unmatched": [], "pool_without_etr": []}
    rows = load_etr_rows(path)
    m = match_to_pool(rows, pool_rows)
    matched_keys = set(m["matches"])
    missing = [
        {"name": p["name"], "team": p["team"], "pos": p["pos"], "salary": p.get("salary"),
         "sim_mean": p.get("dk_score")}
        for p in pool_rows
        if str(p.get("pos") or "").upper() in OPT_POSITIONS and p.get("salary")
        and f"{p['name']}_{p['team']}" not in matched_keys and (p.get("dk_score") or 0) >= min_pool_mean
    ]
    missing.sort(key=lambda r: -(r["sim_mean"] or 0))
    return {
        "available": True,
        "file": os.path.basename(path),
        "file_mtime": os.path.getmtime(path),
        "week": week,
        "n_rows": len(rows),
        "week_check": week_check(rows, games),
        "matches": m["matches"],
        "fuzzy": m["fuzzy"],
        "unmatched": [{"name": e["name"], "team": e["team"], "pos": e["pos"], "mean": e["mean"]}
                      for e in m["unmatched"]],
        "pool_without_etr": missing,
    }
