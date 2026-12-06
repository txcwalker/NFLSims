"""
build_fourth_down_index.py -- fill / refresh the season-wide 4th-down grades cache from the command line.

Inputs : --season (default 2026), --weeks (e.g. 1-9, default 1-18), --rebuild (re-evaluate every game).
Outputs: data/fourth_down_index/{season}.json (gitignored) -- what the Explorer's "Browse all" tab reads.
Purpose: same job as POST /api/fourth-down-index/refresh, runnable without the API (~2-4 min for a
         season the first time; later runs only add newly completed games unless the engine changed).
Run    : venv/Scripts/python.exe scripts/audit/fourth_down/build_fourth_down_index.py [--rebuild]
"""
import argparse
import os
import sys
import warnings

warnings.filterwarnings("ignore")
sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", "..")))
os.chdir(os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", "..")))

from src.api import fourth_down_index as fdi  # noqa: E402
from src.live.main import _espn_get, SCOREBOARD_PATH, get_game_pbp  # noqa: E402
from src.api.app import _build_fourth_down_cards  # noqa: E402


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--season", type=int, default=2026)
    ap.add_argument("--weeks", default="1-18")
    ap.add_argument("--rebuild", action="store_true")
    a = ap.parse_args()
    lo, _, hi = a.weeks.partition("-")
    weeks = list(range(int(lo), int(hi or lo) + 1))
    data = fdi.build(
        a.season, weeks, a.rebuild,
        lambda season, week: _espn_get(SCOREBOARD_PATH, params={"week": week, "seasontype": 2, "dates": season}),
        get_game_pbp, _build_fourth_down_cards,
        progress=lambda p: print(f"  {p['done']}/{p['total']}  {p['game']}"),
    )
    print(fdi.summary(a.season))


if __name__ == "__main__":
    main()
