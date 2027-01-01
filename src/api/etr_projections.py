"""ETR (Establish The Run) weekly projections -> the DFS Optimizer's "ETR mode".

Status: live | added 2026-12-06 | advances: ETR-projection Classic optimizer (DK only).

Inputs
    data/etr/**/*.csv -- ETR exports, dropped in by hand, e.g.
                       data/etr/week 13/main_slate/<file>.csv. A "week N" folder
                       in the path hides the file from every other week; files
                       outside a week folder are eligible for any week. ETR's
                       (columns: Player, Pos|DK Pos, Team, Opp, DK Proj, ..., DK Ceiling,
                       FD Ceiling, Slate). Several files may sit side by side;
                       which one is used depends on the caller (see select_csv).
                       Newer exports also carry DK Salary, Small/Large Field
                       ownership and an id. Large Field ownership is used (it
                       replaces our model's in ETR mode, main slate only); Small
                       Field and id are not.
                       The folder is gitignored (paid content, public repo).
                       ETR's SHOWDOWN export differs: Player, Pos, Team, Salary,
                       Proj, Ceiling, Total Own, CPT Own, CPT Salary, CPT Proj,
                       Site, Slate -- two teams, no Opp column.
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
        pool_without_etr  priced pool players ETR has no row for (zeroed by the frontend)
        etr_only  ETR rows (salary + mean >= 3) with no pool player -- ADDED by the frontend
        week_check  share of ETR rows whose Team/Opp pair is a game that week

    build_showdown_payload() -> same idea for ONE game, served by
        POST /api/etr/showdown. Kickers included; matched against the pool the
        Showdown page posts (sim players + DK kickers + other DK-priced players).

Purpose
    ETR gives ONE mean per player plus a ceiling -- no distribution. The frontend
    uses `mean` to rescale each player's own sim distribution (shape + correlation
    stay ours) and `ceiling` as the objective's ceiling. When the file carries
    ownership, it replaces our model's, and /api/optimize builds the contest field
    to match it (field_simulator.build_field_sample_matched). Salary stays DK's.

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
# Showdown rosters kickers too.
SHOWDOWN_POSITIONS = OPT_POSITIONS + ("K",)
_WEEK_DIR = re.compile(r"^week[ _-]*0*(\d+)$", re.IGNORECASE)
# A file whose rows are at least this share this week's games is "this week's".
WEEK_OK_SHARE = 0.8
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


def _f(v: Any) -> Optional[float]:
    try:
        return float(v)
    except (TypeError, ValueError):
        return None


def _money(v: Any) -> Optional[int]:
    """'$10,000' -> 10000; blank/garbage -> None."""
    try:
        return int(float(re.sub(r"[^0-9.]", "", str(v or "")) or "nan"))
    except ValueError:
        return None


def _pct(v: Any) -> Optional[float]:
    """'28.0%' -> 28.0; blank/garbage -> None."""
    try:
        return float(str(v or "").replace("%", "").strip())
    except ValueError:
        return None


def load_etr_rows(path: str, positions: Tuple[str, ...] = OPT_POSITIONS) -> List[Dict[str, Any]]:
    """Parse the ETR export into normalized row dicts (DK columns only).
    DST rows ("DEN DST") are keyed by team; positions outside `positions`
    (by default: kickers) are dropped."""
    rows: List[Dict[str, Any]] = []
    with open(path, "r", encoding="utf-8-sig", newline="") as fh:
        for r in csv.DictReader(fh):
            # ETR's newer export names the column "DK Pos" (older ones: "Pos").
            pos = (r.get("Pos") or r.get("DK Pos") or "").strip().upper()
            if pos in ("DEF", "D"):
                pos = "DST"
            if pos == "PK":
                pos = "K"
            if pos not in positions:
                continue
            if (r.get("Site") or "DK").strip().upper() != "DK":
                continue
            # Showdown exports drop the "DK " prefix: Proj / Ceiling / Salary.
            mean = _f(r.get("DK Proj") or r.get("Proj"))
            ceil = _f(r.get("DK Ceiling") or r.get("Ceiling"))
            if mean is None:
                continue
            team = norm_team(r.get("Team"))
            raw_opp = str(r.get("Opp") or "").strip()
            opp = norm_team(raw_opp.lstrip("@"))
            rows.append({
                "name": (r.get("Player") or "").strip(), "pos": pos, "team": team, "opp": opp,
                "away": raw_opp.startswith("@"),  # "@ATL" = this player's team is the road team
                "mean": mean, "ceiling": ceil, "slate": (r.get("Slate") or "").strip(),
                # Optional columns (2026-12-06 export): used only to ADD players the sim lacks.
                "salary": _money(r.get("DK Salary") or r.get("Salary")),
                "own": _pct(r.get("Large Field")),
                "own_small": _pct(r.get("Small Field")),
                # Showdown only: Total Own includes the captain slot.
                "own_total": _pct(r.get("Total Own")),
                "own_cpt": _pct(r.get("CPT Own")),
            })
    return rows


def match_to_pool(etr_rows: Iterable[Dict[str, Any]], pool_rows: List[Dict[str, Any]],
                  positions: Tuple[str, ...] = OPT_POSITIONS) -> Dict[str, Any]:
    """Join ETR rows to pool players.
    Inputs: etr_rows (load_etr_rows output), pool_rows (/api/week_projections players).
    Output: {"matches", "fuzzy", "unmatched"} -- see module docstring."""
    pool = [p for p in pool_rows if str(p.get("pos") or "").upper() in positions and p.get("name")]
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
                        "slate": e["slate"], "score": round(score, 3),
                        "own": e.get("own"),  # Classic: ETR's Large Field ownership
                        "own_small": e.get("own_small"),
                        "own_total": e.get("own_total"), "own_cpt": e.get("own_cpt")}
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


def list_csvs(etr_dir: str, week: Optional[int] = None) -> List[str]:
    """Every CSV under etr_dir that may serve `week` (None = any week).
    A file inside a "week N" folder serves week N only."""
    out = []
    for path in glob.glob(os.path.join(etr_dir, "**", "*.csv"), recursive=True):
        parts = os.path.relpath(path, etr_dir).split(os.sep)[:-1]
        folder_weeks = {int(m.group(1)) for m in map(_WEEK_DIR.match, parts) if m}
        if week is None or not folder_weeks or week in folder_weeks:
            out.append(path)
    return out


def _label(path: str, etr_dir: str) -> str:
    """Path shown on the page, relative to the ETR folder, forward slashes."""
    return os.path.relpath(path, etr_dir).replace(os.sep, "/")


def select_csv(etr_dir: str, games: Iterable[Tuple[str, str]], target_teams: Iterable[str],
               week: Optional[int] = None) -> Optional[str]:
    """Pick the Classic file when several exports sit in the folder.
    Inputs: etr_dir, this week's [(away, home)] games, the pool's teams.
    Output: path or None. Ranking: this week's file > covers more pool teams >
    carries DK salaries > newest. So a one-game or showdown export dropped in
    later never hijacks the main-slate pool; files with no Opp column (the
    Showdown export) are never used for Classic."""
    games = list(games)
    teams = {norm_team(t) for t in target_teams}
    best, best_key = None, None
    for path in list_csvs(etr_dir, week):
        rows = load_etr_rows(path)
        if not any(e["opp"] for e in rows):
            continue
        key = (
            week_check(rows, games)["share"] >= WEEK_OK_SHARE,
            len(teams & {e["team"] for e in rows}),
            any(e.get("salary") for e in rows),
            os.path.getmtime(path),
        )
        if best_key is None or key > best_key:
            best, best_key = path, key
    return best


def select_showdown_csv(etr_dir: str, away: str, home: str, week: Optional[int] = None) -> Optional[str]:
    """The export to use for one game, or None.
    A file serves the game if it is a Showdown export holding exactly these two
    teams, or it has an Opp column listing them against each other (so another
    matchup's file can't be applied). A one-game export beats a slate file (it
    has kickers and ownership); then newest wins."""
    away, home = norm_team(away), norm_team(home)
    best, best_key = None, None
    for path in list_csvs(etr_dir, week):
        rows = load_etr_rows(path, SHOWDOWN_POSITIONS)
        teams = {e["team"] for e in rows}
        seen = {(e["team"], e["opp"]) for e in rows}
        one_game = teams == {away, home}
        has_opp = any(e["opp"] for e in rows)
        if not ((away, home) in seen and (home, away) in seen) and not (one_game and not has_opp):
            continue
        key = (one_game, os.path.getmtime(path))
        if best_key is None or key > best_key:
            best, best_key = path, key
    return best


def build_showdown_payload(away: str, home: str, pool_rows: List[Dict[str, Any]],
                           etr_dir: str = ETR_DIR, week: Optional[int] = None) -> Dict[str, Any]:
    """ETR mode for one Showdown game.
    Inputs: away/home team codes; pool_rows [{name, team, pos}] as the page has
    them (sim players, DK kickers, other DK-priced players).
    Output: {available, reason?} or {available, file, file_mtime, teams,
    team_positions ["BUF|K", ...], matches, fuzzy, unmatched}. The page uses
    `team_positions` so a file with no kicker row never zeroes the kickers."""
    away, home = norm_team(away), norm_team(home)
    path = select_showdown_csv(etr_dir, away, home, week)
    if path is None:
        return {"available": False, "matches": {}, "fuzzy": [], "unmatched": [], "teams": [],
                "team_positions": [],
                "reason": f"No CSV in data/etr/ covers {away} @ {home}" + (f" for week {week}." if week else ".")}
    rows = [e for e in load_etr_rows(path, SHOWDOWN_POSITIONS) if e["team"] in (away, home)]
    m = match_to_pool(rows, pool_rows, SHOWDOWN_POSITIONS)
    return {
        "available": True,
        "file": _label(path, etr_dir),
        "file_mtime": os.path.getmtime(path),
        "teams": sorted({e["team"] for e in rows}),
        "team_positions": sorted({f"{e['team']}|{e['pos']}" for e in rows}),
        "has_ownership": any(e.get("own_total") is not None for e in rows),
        "matches": m["matches"],
        "fuzzy": m["fuzzy"],
        "unmatched": [{"name": e["name"], "team": e["team"], "pos": e["pos"], "mean": e["mean"]}
                      for e in m["unmatched"]],
    }


def build_cash_pool(payload: Dict[str, Any], pool_rows: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """The ETR player pool for the Cash Lineups page, built with the same rules
    the ETR Optimizer applies in the browser (applyEtrProjections in
    frontend/src/optimizerShared.js -- change both together).

    Inputs: payload (build_payload output, available=True); pool_rows (the
    week's /api/week_projections players).
    Output: [{name, team, pos, salary, opponent, projection, sim_mean,
    etr, etr_omitted, etr_only}] -- main-slate, priced players only.
      matched        projection = ETR's mean
      omitted        ETR covers the team but not the player: projection 0
      team uncovered projection = our sim mean (etr False)
      etr_only       ETR rows with no pool player, added with ETR's salary/mean
    Unlike the Optimizer, which rescales the sim curve and optimizes its median,
    this uses ETR's mean directly: the cash page's sim builds maximize the sim
    MEAN, so the two sources are compared like for like.
    """
    main = [p for p in pool_rows
            if p.get("is_main") and p.get("salary") is not None
            and str(p.get("pos") or "").upper() in OPT_POSITIONS]
    matches = payload.get("matches") or {}
    covered = set(payload.get("teams") or [])
    opp_by_team = {p["team"]: p.get("opponent") for p in main}

    out: List[Dict[str, Any]] = []
    for p in main:
        m = matches.get(f"{p['name']}_{p['team']}")
        sim_mean = p.get("dk_score")
        row = {"name": p["name"], "team": p["team"], "pos": str(p["pos"]).upper(),
               "salary": p["salary"], "opponent": p.get("opponent"), "sim_mean": sim_mean,
               "etr": False, "etr_omitted": False, "etr_only": False, "projection": sim_mean or 0.0}
        if m and m.get("mean") is not None:
            row.update(etr=True, projection=float(m["mean"]))
        elif p["team"] in covered:
            row.update(etr=True, etr_omitted=True, projection=0.0)
        out.append(row)

    have = {(r["name"], r["team"]) for r in out}
    for e in payload.get("etr_only") or []:
        if e["team"] not in opp_by_team or (e["name"], e["team"]) in have:
            continue  # off this slate, or already in the pool
        out.append({"name": e["name"], "team": e["team"], "pos": e["pos"], "salary": e["salary"],
                    "opponent": opp_by_team[e["team"]], "sim_mean": None, "etr": True,
                    "etr_omitted": False, "etr_only": True, "projection": float(e["mean"])})
    return out


def build_payload(week: int, pool_rows: List[Dict[str, Any]], games: Iterable[Tuple[str, str]],
                  etr_dir: str = ETR_DIR, min_pool_mean: float = 3.0) -> Dict[str, Any]:
    """Everything the frontend needs for ETR mode. `available` is False (with a
    reason) when no CSV exists, so the page can say so instead of erroring."""
    games = list(games)
    path = select_csv(etr_dir, games, {p.get("team") for p in pool_rows if p.get("salary")}, week)
    if path is None:
        return {"available": False, "reason": f"No CSV found in data/etr/ (week {week}).",
                "matches": {}, "fuzzy": [], "unmatched": [], "pool_without_etr": []}
    rows = load_etr_rows(path)
    m = match_to_pool(rows, pool_rows)
    matched_keys = set(m["matches"])
    # ETR players the sim pool has NO ONE for (the sim lacks them: wrong starting QB,
    # an IR player ETR says is back, a signing...). ETR is the source of truth for who
    # plays (Cam, 2026-12-06), so the frontend ADDS these to the ETR pool with ETR's
    # salary/mean/ceiling and no sim distribution. Needs a salary; tiny means skipped.
    etr_only = []
    for e in m["unmatched"]:
        if e.get("salary") and e["mean"] >= min_pool_mean:
            away, home = (e["team"], e["opp"]) if e.get("away") else (e["opp"], e["team"])
            etr_only.append({"name": e["name"], "team": e["team"], "pos": e["pos"],
                             "game": f"{away}@{home}", "salary": e["salary"], "mean": e["mean"],
                             "ceiling": e["ceiling"], "own": e.get("own"),
                             "own_small": e.get("own_small")})
    etr_only.sort(key=lambda r: -r["mean"])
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
        "file": _label(path, etr_dir),
        "file_mtime": os.path.getmtime(path),
        "week": week,
        "n_rows": len(rows),
        # Teams ETR has any row for: the frontend zeroes a pool player ETR omits ONLY
        # when his team is in this set (a team ETR doesn't cover isn't "omitted").
        "teams": sorted({e["team"] for e in rows}),
        "week_check": week_check(rows, games),
        "has_ownership": any(e.get("own") is not None for e in rows),
        "matches": m["matches"],
        "fuzzy": m["fuzzy"],
        "unmatched": [{"name": e["name"], "team": e["team"], "pos": e["pos"], "mean": e["mean"]}
                      for e in m["unmatched"]],
        "pool_without_etr": missing,
        "etr_only": etr_only,
    }
