"""Backfill helpers in scripts/dfs_ownership/snapshot_contest_payouts.py:
week-from-start-time and showdown-folder naming (pure functions, no network)."""
import pandas as pd

from scripts.dfs_ownership.snapshot_contest_payouts import (
    contest_stem, week_of_start, _showdown_folder,
)

SCHED = pd.DataFrame({
    "week": [1, 5, 5],
    "game_type": ["REG", "REG", "REG"],
    "gameday": ["2026-09-09", "2026-10-08", "2026-10-12"],
    "away_team": ["NE", "TB", "BUF"],
    "home_team": ["SEA", "DAL", "LA"],
})


def test_week_of_start_tuesday_to_monday():
    # Week 1 opens Wed Sep 9 -> Tuesday Sep 8 anchor.
    assert week_of_start("2026-09-09T00:20:00Z", SCHED) == 1
    assert week_of_start("2026-10-11T17:00:00Z", SCHED) == 5   # Sunday main slate
    assert week_of_start("2026-10-13T01:15:00Z", SCHED) == 5   # Mon Oct 12 9:15pm ET, Monday-night showdown
    assert week_of_start("2026-10-14T00:30:00Z", SCHED) == 6   # Tue Oct 13 8:30pm ET: new week
    assert week_of_start("2026-10-16T00:15:00Z", SCHED) == 6   # Thursday night
    assert week_of_start(None, SCHED) is None


def test_showdown_folder_matches_schedule_and_normalizes_lar():
    assert _showdown_folder(2026, 5, "NFL Showdown $1.5M (BUF @ LAR)", SCHED).startswith("showdown_BUF_")
    assert _showdown_folder(2026, 5, "NFL Showdown $70K First Down (TB @ DAL)", SCHED) == "showdown_TB_DAL"
    # a game that isn't played that week is rejected
    assert _showdown_folder(2026, 1, "NFL Showdown $70K First Down (TB @ DAL)", SCHED) is None
    assert _showdown_folder(2026, 5, "NFL $100K First Down [20 Entry Max]", SCHED) is None


def test_contest_stem():
    c = {"name": "NFL $100K First Down [20 Entry Max]", "entry_fee": 1.0, "max_entries_per_user": 20}
    assert contest_stem(c) == "firstdown_1_20max"
