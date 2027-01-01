"""Check a saved Optimizer build against the week's take sheet.

A "take" is an opinion written down before lock as an exposure limit ("Love in
at least 25% of my lineups"). This reads data/takes/<season>/week_NN.csv and
reports whether the latest saved ETR build honors it. It changes nothing.

Usage (from the repo root):
    python scripts/dfs_ownership/check_takes.py --week 16              # before lock
    python scripts/dfs_ownership/check_takes.py --week 16 --contest slant_9_150max   # after games

Sheet columns: player, team, min_pct, max_pct, confidence (1-3), reason.
Leave min_pct or max_pct blank when you only care about one side. A defense is
player "Defense" plus its team. Lines starting with # are ignored.

"ETR own" is ETR's projected ownership. With --contest, "real own" and "pts"
come from that contest's downloaded standings file (main_slate folder).
"""
import argparse
import csv
import json
import os
import re
from datetime import datetime, timezone
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Standings files name a defense by nickname, builds by team code.
NICKNAMES = {
    "ARI": "Cardinals", "ATL": "Falcons", "BAL": "Ravens", "BUF": "Bills", "CAR": "Panthers",
    "CHI": "Bears", "CIN": "Bengals", "CLE": "Browns", "DAL": "Cowboys", "DEN": "Broncos",
    "DET": "Lions", "GB": "Packers", "HOU": "Texans", "IND": "Colts", "JAX": "Jaguars",
    "KC": "Chiefs", "LA": "Rams", "LAC": "Chargers", "LV": "Raiders", "MIA": "Dolphins",
    "MIN": "Vikings", "NE": "Patriots", "NO": "Saints", "NYG": "Giants", "NYJ": "Jets",
    "PHI": "Eagles", "PIT": "Steelers", "SEA": "Seahawks", "SF": "49ers", "TB": "Buccaneers",
    "TEN": "Titans", "WAS": "Commanders",
}


def name_key(name):
    """Inputs: name (str). Output: str, lowercase letters only with Jr/III style
    suffixes removed, so the sheet, build and standings spellings match."""
    no_suffix = re.sub(r"\b(jr|sr|ii|iii|iv)\b\.?", "", str(name).lower())
    return re.sub(r"[^a-z]", "", no_suffix)


def read_sheet(path):
    """Inputs: path to a take sheet CSV. Output: list of dicts {player, team,
    min_pct (float|None), max_pct (float|None), confidence, reason}.
    Purpose: skip comment/blank lines and turn blank limits into None."""
    with open(path, encoding="utf-8-sig", newline="") as fh:
        lines = [ln for ln in fh if ln.strip() and not ln.lstrip().startswith("#")]
    takes = []
    for row in csv.DictReader(lines):
        row = {k: (v or "").strip() for k, v in row.items() if k}
        for side in ("min_pct", "max_pct"):
            row[side] = float(row[side].rstrip("%")) if row.get(side) else None
        takes.append(row)
    return takes


def exposure_pct(lineups, player, team):
    """Inputs: lineups (build's list of {players:[{name, team}]}), player, team.
    Output: float percent of lineups holding that player."""
    want = (name_key(player), team.upper())
    hits = sum(any((name_key(p["name"]), p["team"]) == want for p in lu["players"]) for lu in lineups)
    return 100.0 * hits / len(lineups)


def verdict(pct, min_pct, max_pct):
    """Inputs: actual exposure and the two limits (None = no limit).
    Output: 'OK', 'UNDER' or 'OVER'."""
    if min_pct is not None and pct < min_pct:
        return "UNDER"
    if max_pct is not None and pct > max_pct:
        return "OVER"
    return "OK"


def latest_build(season, week):
    """Inputs: season, week. Output: Path of the newest saved ETR build (file
    names are UTC timestamps, so name order is time order)."""
    folder = ROOT / "data" / "optimizer_etr" / str(season) / f"week_{week:02d}" / "builds"
    builds = sorted(folder.glob("*.json"))
    if not builds:
        raise SystemExit(f"No saved ETR builds in {folder}")
    return builds[-1]


def read_contest(season, week, stem):
    """Inputs: season, week, contest file stem (e.g. 'slant_9_150max').
    Output: ({name_key: real ownership %}, {name_key: DK points}). Ownership is
    summed across roster positions (a player's RB and FLEX rows)."""
    path = (ROOT / "data" / "dfs_ownership" / str(season) / f"week_{week:02d}"
            / "main_slate" / f"{stem}.csv")
    own, pts = {}, {}
    with open(path, encoding="utf-8-sig", newline="") as fh:
        for row in csv.DictReader(fh):
            if not row.get("Player"):
                continue
            key = name_key(row["Player"])
            own[key] = own.get(key, 0.0) + float(row["%Drafted"].rstrip("%") or 0)
            pts[key] = float(row["FPTS"] or 0)
    return own, pts


def main():
    """Inputs: command line. Output: printed report. Exit code 1 if any take is
    not met, so it can gate a later step."""
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--week", type=int, required=True)
    ap.add_argument("--season", type=int, default=2026)
    ap.add_argument("--build", help="a specific build JSON instead of the newest")
    ap.add_argument("--contest", help="standings file stem, to add real ownership and points")
    args = ap.parse_args()

    sheet = ROOT / "data" / "takes" / str(args.season) / f"week_{args.week:02d}.csv"
    if not sheet.exists():
        raise SystemExit(f"No take sheet at {sheet}")
    takes = read_sheet(sheet)
    if not takes:
        raise SystemExit(f"No takes written yet in {sheet}")

    build_path = Path(args.build) if args.build else latest_build(args.season, args.week)
    build = json.loads(build_path.read_text(encoding="utf-8"))
    lineups = build["lineups"]
    pool = {(name_key(v["name"]), v["team"]): v for v in build["players_used"].values()}

    built = datetime.strptime(build_path.stem, "%Y%m%dT%H%M%SZ").replace(tzinfo=timezone.utc)
    edited = datetime.fromtimestamp(os.path.getmtime(sheet), timezone.utc)
    print(f"Build {built.astimezone():%a %H:%M} local, {len(lineups)} lineups")
    if edited > built:
        print(f"NOTE: the sheet was edited {edited.astimezone():%a %H:%M}, after this build.")

    own, pts = read_contest(args.season, args.week, args.contest) if args.contest else ({}, {})
    head = f"{'player':<24}{'min':>5}{'max':>5}{'mine':>6}{'ETR own':>9}  {'result':<7}"
    print(head + (f"{'real own':>9}{'pts':>7}" if args.contest else ""))

    missed = 0
    for take in takes:
        team = take["team"].upper()
        info = pool.get((name_key(take["player"]), team))
        pct = exposure_pct(lineups, take["player"], team)
        result = verdict(pct, take["min_pct"], take["max_pct"])
        # A name the build never saw is more likely a typo than a real 0%.
        if info is None:
            result = "NO MATCH"
        missed += result != "OK"
        limit = lambda v: "-" if v is None else f"{v:.0f}"
        etr = info.get("ownership_pct") if info else None
        line = (f"{take['player'] + ' ' + team:<24}{limit(take['min_pct']):>5}{limit(take['max_pct']):>5}"
                f"{pct:>6.0f}{'-' if etr is None else f'{etr:.1f}':>9}  {result:<7}")
        if args.contest:
            key = name_key(NICKNAMES.get(team, "") if take["player"] == "Defense" else take["player"])
            line += f"{own.get(key, 0):>9.1f}{pts.get(key, 0):>7.1f}"
        print(line)

    print(f"{len(takes) - missed} of {len(takes)} takes met")
    raise SystemExit(1 if missed else 0)


if __name__ == "__main__":
    main()
