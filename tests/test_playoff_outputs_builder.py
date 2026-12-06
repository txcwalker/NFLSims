"""Smoke test for build_playoff_outputs (scripts/simulation_runners/build_actual_season_stats_2026.py):
the JSON handed to the Current Season Playoff Picture / Draft Order tabs."""
import importlib.util
import os

import pandas as pd

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SPEC = importlib.util.spec_from_file_location(
    "build_actual_season_stats_2026",
    os.path.join(ROOT, "scripts", "simulation_runners", "build_actual_season_stats_2026.py"),
)


def _load():
    mod = importlib.util.module_from_spec(SPEC)
    SPEC.loader.exec_module(mod)
    return mod


def test_picture_has_seven_seeds_per_conference_and_draft_covers_all_clubs():
    mod = _load()
    # BUF beats everyone it plays in a tiny schedule: it must be AFC seed 1.
    games = pd.DataFrame([
        {"away_team": "BUF", "home_team": "MIA", "away_score": 27, "home_score": 20, "div_game": True},
        {"away_team": "NE", "home_team": "BUF", "away_score": 10, "home_score": 24, "div_game": True},
        {"away_team": "SF", "home_team": "LA", "away_score": 17, "home_score": 21, "div_game": True},
    ])
    picture, draft = mod.build_playoff_outputs(games, 3)
    afc = picture["conferences"]["AFC"]["rows"]
    assert len(afc) == 16 and sum(r["in_playoffs"] for r in afc) == 7
    assert afc[0]["team"] == "BUF" and afc[0]["seed"] == 1 and afc[0]["division_winner"]
    assert len(draft["rows"]) == 32
    assert [r["pick"] for r in draft["rows"]] == list(range(1, 33))
    # clubs holding a seed pick after every club that does not
    flags = [r["in_playoffs"] for r in draft["rows"]]
    assert flags == sorted(flags)
