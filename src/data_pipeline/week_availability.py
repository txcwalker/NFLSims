"""Single answer to "is this player out for week W?" for every consumer.

Why this exists (2026-11-12): the Showdown pool read DraftKings' draftables,
the Classic pool read the traits files, the sim read the week sheet, and the
injury report read nothing -- so Odell Beckham (off NYG), Tyrone Tracy, Dyami
Brown and Jeremy McNichols (all on IR) were priced AND simmed for WAS @ NYG.
The week sheets (data/overrides/{year}/week_NN/{TEAM}.csv) are what the sim is
compiled from, so they are the one truth; the sticky ledger and the injury
report both feed INTO them (scripts/roster_management/injury_ledger_sync.py),
and every pool reads OUT of them through this module.

Inputs : week (int), teams (iterable of team abbrs), base_dir (repo root).
Outputs: set of (name_key, team) for players who will not play, where
         name_key = lowercase letters only, generational suffix stripped.
Purpose: pure file reads, never raises (a missing sheet means "nobody is
         known to be out", the pre-existing behaviour).

A player is OUT when his week-sheet row has dfs_status "out", or roster_slot
in the GONE set (cut / left_team / retired), or sits on a reserve slot
(ir/pup/...) whose return_week has not arrived and is not "force_active".
"""
import csv
import os
from typing import Iterable, Set, Tuple

_SUFFIXES = ("jr", "sr", "ii", "iii", "iv", "v")
_GONE = {"cut", "left_team", "retired"}
_RESERVE = {"ir", "pup", "nfi", "suspended", "exempt"}


def name_key(name: str) -> str:
    """Input: display name. Output: lowercase letters-only key with a trailing
    generational suffix removed ('Tyrone Tracy Jr.' == 'Tyrone Tracy')."""
    words = "".join(c if c.isalnum() else " " for c in str(name).lower()).split()
    if words and words[-1] in _SUFFIXES and len(words) > 1:
        words = words[:-1]
    return "".join(words)


def _row_is_out(row: dict, week: int) -> bool:
    status = (row.get("dfs_status") or "").strip().lower()
    if status == "out":
        return True
    slot = (row.get("roster_slot") or "active").strip().lower()
    if slot in _GONE:
        return True
    if slot in _RESERVE and status != "force_active":
        try:
            return int(round(float(str(row.get("return_week")).strip()))) > week
        except (TypeError, ValueError):
            return True            # no return week = out for the season
    return False


def unavailable_players(week: int, teams: Iterable[str], base_dir: str = ".", year: int = 2026) -> Set[Tuple[str, str]]:
    """See module docstring. Reads week_NN/{TEAM}.csv for each team."""
    out: Set[Tuple[str, str]] = set()
    for team in teams:
        path = os.path.join(base_dir, "data", "overrides", str(year), f"week_{int(week):02d}", f"{team}.csv")
        # Sheets are written latin-1 (roster_feed.write_rows) but may be saved from Excel as
        # utf-8: try utf-8 first, fall back, never raise.
        for enc in ("utf-8-sig", "latin-1"):
            try:
                with open(path, newline="", encoding=enc) as f:
                    for row in csv.DictReader(f):
                        if row.get("player_name") and _row_is_out(row, int(week)):
                            out.add((name_key(row["player_name"]), team.upper()))
                break
            except UnicodeDecodeError:
                continue
            except OSError:
                break
    return out


def week_for_matchup(team_a: str, team_b: str, base_dir: str = ".", year: int = 2026):
    """Output: week (int) of the team_a/team_b game per data/external/schedule_{year}.csv,
    or None. Lets the Showdown pool (which only knows its two teams) find the right
    week sheet. Teams can meet twice (WAS/NYG: weeks 5 and 10), so this returns the
    first meeting whose gameday is today or later, else the most recent one."""
    from datetime import date
    path = os.path.join(base_dir, "data", "external", f"schedule_{year}.csv")
    want = {team_a, team_b}
    meetings = []
    try:
        with open(path, newline="", encoding="utf-8") as f:
            for row in csv.DictReader(f):
                if {row.get("away_team"), row.get("home_team")} == want:
                    meetings.append((row.get("gameday") or "", int(row["week"])))
    except (OSError, ValueError, KeyError):
        return None
    if not meetings:
        return None
    meetings.sort()
    today = date.today().isoformat()
    upcoming = [w for d, w in meetings if d >= today]
    return upcoming[0] if upcoming else meetings[-1][1]
