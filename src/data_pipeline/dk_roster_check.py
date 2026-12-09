"""Compare DraftKings' rosters (and the live sims) against our week sheets.

Entry point: run_check(week) -> report dict (used by GET /api/roster_check, the
Injury Report page, and scripts/roster_management/roster_check.py).

Two independent questions, both read-only:
  1. DK vs us  -- starting QB, who is on each team, and availability.
  2. Sim vs us -- stale_sims(): does the cached sim still use a player the week
     sheet says is out, or start a different QB than the compiled roster? This
     one checks the sim OUTPUT, so it catches a resim that never happened
     (2026-11-24: an API reload killed the injury apply mid-resim and 12 of 16
     games kept simming ruled-out players, Drake Maye included).

DK has no depth chart, so "DK's starter" is the highest Classic salary among QBs
it does not tag OUT / IR / D. A tie at the top means DK is not saying.
Only QB order matters (Cam); other positions are compared as membership.

Inputs : data/injury_report/dk_injury_report_latest.json (`dk_rosters`),
         data/overrides/{year}/week_NN/*.csv, data/current_rosters/dfs/,
         data/dna/qb_dna.json, data/external/schedule_{year}.csv,
         data/interim/dfs_week_N_players.parquet.
Outputs: dict (see run_check). Writes nothing.
"""
import csv
import json
import os
from datetime import date, timedelta
from typing import Any, Dict, List, Optional

from src.data_pipeline.player_match import alias_key
from src.data_pipeline.week_availability import _row_is_out, name_key, unavailable_players

SKILL = {"QB", "RB", "WR", "TE"}
_GONE = {"cut", "left_team", "retired"}
_DK_NOT_STARTING = {"OUT", "IR", "D"}
# DK's floor price per position: an unknown player at the floor is almost always
# practice squad, so it is listed as low priority.
_MIN_SALARY = {"QB": 4000, "RB": 4000, "WR": 3000, "TE": 2500, "FB": 4000}
# A sim "uses" an out player at these per-game means; below that it is noise.
STALE_MIN_OPPS = 2.0     # rush attempts + targets (about 3% of a team's plays)
STALE_MIN_PASS = 1.0


def read_csv_rows(path: str) -> List[Dict[str, str]]:
    """Input: CSV path. Output: list of rows; [] if missing. Tries utf-8 then
    latin-1 (the sheets are written latin-1 but may be re-saved from Excel)."""
    for enc in ("utf-8-sig", "latin-1"):
        try:
            with open(path, newline="", encoding=enc) as f:
                return list(csv.DictReader(f))
        except UnicodeDecodeError:
            continue
        except OSError:
            break
    return []


def week_games(week: int, base_dir: str = ".", year: int = 2026) -> Dict[str, Dict[str, str]]:
    """Output: {team: schedule row} for every game in `week`."""
    out = {}
    for r in read_csv_rows(os.path.join(base_dir, "data", "external", f"schedule_{year}.csv")):
        if r.get("week") == str(week):
            out[r["away_team"]] = out[r["home_team"]] = r
    return out


def dk_team_rosters(report: Dict[str, Any], games: Dict[str, Dict[str, str]]) -> Dict[str, Dict[str, dict]]:
    """Inputs: injury report (needs `dk_rosters`), games from week_games().
    Output: {team: {alias_key: DK row}} restricted to THIS week's matchup -- DK
    posts future-week slates too, and teams can meet twice."""
    out: Dict[str, Dict[str, dict]] = {}
    for team, rows in (report.get("dk_rosters") or {}).items():
        g = games.get(team)
        if not g:
            continue
        want = {g["away_team"], g["home_team"]}
        try:   # a day of slack: DK start times are UTC, gameday is local
            earliest = (date.fromisoformat(g["gameday"]) - timedelta(days=1)).isoformat()
        except (KeyError, ValueError):
            earliest = ""
        for r in rows:
            sides = {s.strip().upper().replace("LAR", "LA") for s in str(r.get("game")).split("@")}
            if sides != want or str(r.get("game_start") or "")[:10] < earliest:
                continue
            cur = out.setdefault(team, {}).get(alias_key(r["name"]))
            if cur is None or (cur.get("salary") is None and r.get("salary") is not None):
                out[team][alias_key(r["name"])] = r
    return out


def dk_starting_qb(dk_team: Dict[str, dict]) -> Dict[str, Any]:
    """Input: one team's DK rows. Output: {"name": str|None, "candidates":
    [{name, salary, status}] best first}. name is None when no priced healthy QB
    exists or the top salary is tied."""
    qbs = sorted((r for r in dk_team.values() if r["pos"] == "QB" and r.get("salary") is not None
                  and r.get("status") not in _DK_NOT_STARTING), key=lambda r: -r["salary"])
    cands = [{"name": r["name"], "salary": r["salary"], "status": r["status"]} for r in qbs[:3]]
    if not qbs or (len(qbs) > 1 and qbs[0]["salary"] == qbs[1]["salary"]):
        return {"name": None, "candidates": cands}
    return {"name": qbs[0]["name"], "candidates": cands}


def our_starting_qb(traits: Dict[str, dict], qb_dna: Dict[str, dict]) -> Optional[str]:
    """Inputs: one team's compiled traits, qb_dna. Output: the QB the engine
    will start. MIRRORS NFLGameEngine._get_starter_static: active QBs only,
    starter_override first, else most career attempts. Change them together."""
    qbs = [n for n, t in traits.items() if t.get("pos") == "QB" and t.get("status", "active") == "active"]
    if not qbs:
        return None
    forced = [n for n in qbs if traits[n].get("starter_override")]
    if forced:
        return forced[0]
    return max(qbs, key=lambda n: qb_dna.get(n, {}).get("total_attempts", 0))


def compiled_starters(week: int, teams, base_dir: str = ".", year: int = 2026) -> Dict[str, str]:
    """Output: {team: starting QB} from data/current_rosters/dfs/, only for
    files compiled for `week` (the tree holds one week at a time)."""
    try:
        with open(os.path.join(base_dir, "data", "dna", "qb_dna.json"), encoding="utf-8") as f:
            qb_dna = json.load(f)
    except (OSError, ValueError):
        qb_dna = {}
    out = {}
    for team in teams:
        path = os.path.join(base_dir, "data", "current_rosters", "dfs", f"{team}_traits_{year}.json")
        try:
            with open(path, encoding="utf-8") as f:
                data = json.load(f)
        except (OSError, ValueError):
            continue
        if data.get("max_week") != week:
            continue
        starter = our_starting_qb(data.get("traits", {}), qb_dna)
        if starter:
            out[team] = starter
    return out


def compare_team(team: str, dk_team: Dict[str, dict], sheet_rows: List[dict], week: int,
                 our_qb: Optional[str], all_dk: Dict[str, Dict[str, dict]]) -> Dict[str, list]:
    """Pure core of the DK-vs-us comparison for one team.
    Inputs: team, its DK rows, its week-sheet rows, week, the QB our sim starts,
    every team's DK rows (to spot a player DK has moved).
    Output: dict of lists, each item carrying `team`:
      qb            our starter differs from DK's (or DK does not list ours)
      should_be_out DK says IR/OUT/D but our sheet plays him
      held_out      we hold him out but DK shows no injury tag
      not_on_dk     active on our sheet, DK does not list him on this team
      dk_only       DK lists him, our sheet does not have him"""
    res: Dict[str, list] = {k: [] for k in ("qb", "should_be_out", "held_out", "not_on_dk", "dk_only")}
    ours = {alias_key(r["player_name"]): r for r in sheet_rows
            if r.get("player_name") and (r.get("pos") or "").upper() in SKILL}

    # A QB our sheet holds on the practice squad is not a starter candidate, however DK
    # prices him (Daniel Jones, ATL week 14: salary carried over from his last team).
    squad = {k for k, r in ours.items() if (r.get("roster_slot") or "").strip().lower() == "practice_squad"}
    dk_qb = dk_starting_qb({k: v for k, v in dk_team.items() if k not in squad or k == alias_key(our_qb or "")})
    listed = our_qb is not None and alias_key(our_qb) in dk_team
    differs = dk_qb["name"] is not None and (our_qb is None or alias_key(dk_qb["name"]) != alias_key(our_qb))
    dk_status = dk_team[alias_key(our_qb)]["status"] if listed else None
    if differs or (our_qb and (not listed or dk_status in _DK_NOT_STARTING)):
        # DK sends the string "None" for an untagged player, which read as "DK has no such player".
        tag = "no injury tag" if dk_status in ("None", None, "") else dk_status
        res["qb"].append({"team": team, "ours": our_qb, "dk": dk_qb["name"], "candidates": dk_qb["candidates"],
                          "ours_dk_status": tag if listed else "not listed"})

    for key, row in ours.items():
        slot = (row.get("roster_slot") or "active").strip().lower()
        if slot in _GONE:
            continue
        dk = dk_team.get(key)
        out = _row_is_out(row, week)
        if dk is None:
            if slot == "active" and not out:
                other = next((t for t, r in all_dk.items() if t != team and key in r), None)
                res["not_on_dk"].append({"team": team, "name": row["player_name"], "pos": row["pos"],
                                         "dk_team": other})
            continue
        if dk["status"] in ("IR", "OUT", "D") and not out and slot != "practice_squad":
            res["should_be_out"].append({"team": team, "name": row["player_name"], "pos": row["pos"],
                                         "dk_status": dk["status"]})
        elif out and dk["status"] in ("None", None, ""):
            gameday = (row.get("dfs_status") or "").strip().lower() == "out"
            res["held_out"].append({"team": team, "name": row["player_name"], "pos": row["pos"],
                                    "why": "gameday out toggle" if gameday else
                                    f"sheet {slot}, return week {row.get('return_week') or 'none'}"})
    for key, dk in dk_team.items():
        if key not in ours:
            res["dk_only"].append({"team": team, "name": dk["name"], "pos": dk["pos"], "dk_status": dk["status"],
                                   "salary": dk.get("salary"),
                                   "above_min": (dk.get("salary") or 0) > _MIN_SALARY.get(dk["pos"], 0)})
    return res


def find_stale(usage: Dict[str, Dict[tuple, Dict[str, float]]], out_keys: set,
               starters: Dict[str, str]) -> List[Dict[str, Any]]:
    """Pure core of the sim-vs-sheets check.
    Inputs: usage {game_id: {(team, player): {"pAtt", "opps"}}} per-sim means,
    out_keys {(name_key, team)} from unavailable_players(), starters
    {team: QB the compiled roster starts}.
    Output: one dict per game that disagrees: {game_id, ghosts:[{team, name,
    pass_att, opps}], qb: [{team, sim, roster}], material: bool}. material =
    a QB problem, or one team's ghosts TOGETHER reaching the STALE_MIN_* thresholds."""
    games = []
    for game_id, players in sorted(usage.items()):
        ghosts, qb = [], []
        for (team, name), u in players.items():
            if (name_key(name), team) in out_keys and (u["pAtt"] > 0.05 or u["opps"] > 0.05):
                ghosts.append({"team": team, "name": name, "pass_att": round(u["pAtt"], 1),
                               "opps": round(u["opps"], 1)})
        for team in sorted({t for t, _ in players}):
            passers = {n: u["pAtt"] for (t, n), u in players.items() if t == team and u["pAtt"] > 0}
            if team not in starters or not passers:
                continue
            top = max(passers, key=passers.get)
            if name_key(top) != name_key(starters[team]):
                qb.append({"team": team, "sim": top, "roster": starters[team]})
        if not (ghosts or qb):
            continue
        # Summed per TEAM: three out players at 1.6 targets each still take ~5 targets
        # from the healthy ones (CIN, week 12).
        totals: Dict[str, List[float]] = {}
        for g in ghosts:
            t = totals.setdefault(g["team"], [0.0, 0.0])
            t[0] += g["pass_att"]
            t[1] += g["opps"]
        material = bool(qb) or any(p >= STALE_MIN_PASS or o >= STALE_MIN_OPPS for p, o in totals.values())
        ghosts.sort(key=lambda g: -(g["pass_att"] + g["opps"]))
        games.append({"game_id": game_id, "ghosts": ghosts, "qb": qb, "material": material})
    return games


def sim_usage(players_path: str) -> Dict[str, Dict[tuple, Dict[str, float]]]:
    """Input: dfs_week_N_players.parquet. Output: find_stale()'s `usage`."""
    import pandas as pd
    df = pd.read_parquet(players_path, columns=["game_id", "Team", "Player", "pAtt", "rAtt", "targets"])
    df = df[df["Player"] != "Defense"]
    means = df.groupby(["game_id", "Team", "Player"], observed=True)[["pAtt", "rAtt", "targets"]].mean()
    out: Dict[str, Dict[tuple, Dict[str, float]]] = {}
    for (game_id, team, name), r in means.iterrows():
        out.setdefault(game_id, {})[(team, name)] = {"pAtt": float(r.pAtt), "opps": float(r.rAtt + r.targets)}
    return out


def stale_sims(week: int, base_dir: str = ".", year: int = 2026) -> List[Dict[str, Any]]:
    """find_stale() over the week's cached sim, with away/home added to each
    row. [] when the week has not been simmed."""
    path = os.path.join(base_dir, "data", "interim", f"dfs_week_{week}_players.parquet")
    if not os.path.exists(path):
        return []
    games = week_games(week, base_dir, year)
    teams = sorted(games)
    stale = find_stale(sim_usage(path), unavailable_players(week, teams, base_dir, year),
                       compiled_starters(week, teams, base_dir, year))
    by_id = {g["game_id"]: g for g in games.values()}
    for s in stale:
        row = by_id.get(s["game_id"], {})
        s["away"], s["home"] = row.get("away_team"), row.get("home_team")
    return stale


def run_check(week: int, report: Dict[str, Any], base_dir: str = ".", year: int = 2026,
              include_stale: bool = True) -> Dict[str, Any]:
    """Inputs: week, the latest injury report, repo root.
    Output: {week, dk_generated_at, has_dk_rosters, teams_checked, teams_missing,
    qb, should_be_out, held_out, not_on_dk, dk_only, stale_sims}. Teams DK has
    not posted are listed in teams_missing, never reported as empty rosters."""
    games = week_games(week, base_dir, year)
    dk = dk_team_rosters(report or {}, games)
    starters = compiled_starters(week, sorted(games), base_dir, year)
    result: Dict[str, Any] = {k: [] for k in ("qb", "should_be_out", "held_out", "not_on_dk", "dk_only")}
    for team in sorted(dk):
        rows = read_csv_rows(os.path.join(base_dir, "data", "overrides", str(year),
                                          f"week_{week:02d}", f"{team}.csv"))
        if not rows:
            continue
        for k, v in compare_team(team, dk[team], rows, week, starters.get(team), dk).items():
            result[k].extend(v)
    result["dk_only"].sort(key=lambda r: (not r["above_min"], r["team"], r["name"]))
    result.update(week=week, dk_generated_at=(report or {}).get("generated_at"),
                  has_dk_rosters=bool((report or {}).get("dk_rosters")),
                  teams_checked=sorted(dk), teams_missing=sorted(set(games) - set(dk)),
                  stale_sims=stale_sims(week, base_dir, year) if include_stale else None)
    return result
