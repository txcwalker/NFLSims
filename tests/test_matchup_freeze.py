"""Tests for the write-once freeze of past-week Rest of Season matchup sims."""
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "scripts", "simulation_runners"))
from generate_matchup_win_probabilities_2026 import freeze_past_weeks  # noqa: E402


def _weeks(v):
    return {"1": [{"game_id": "g1", "home_win_pct": v}], "2": [{"game_id": "g2", "home_win_pct": v}],
            "3": [{"game_id": "g3", "home_win_pct": v}]}


def test_past_weeks_freeze_once_and_ignore_later_sims(tmp_path):
    d = str(tmp_path)
    first = freeze_past_weeks(_weeks(50), current_week=3, freeze_dir=d)
    assert first["1"][0]["home_win_pct"] == 50 and first["3"][0]["home_win_pct"] == 50
    assert sorted(os.listdir(d)) == ["week_01.json", "week_02.json"]  # current/future not frozen
    second = freeze_past_weeks(_weeks(70), current_week=3, freeze_dir=d)
    assert second["1"][0]["home_win_pct"] == 50 and second["2"][0]["home_win_pct"] == 50  # frozen
    assert second["3"][0]["home_win_pct"] == 70  # current week follows the latest sims


def test_week_rolls_into_frozen_when_current_week_advances(tmp_path):
    d = str(tmp_path)
    freeze_past_weeks(_weeks(50), current_week=3, freeze_dir=d)
    out = freeze_past_weeks(_weeks(60), current_week=4, freeze_dir=d)
    assert out["3"][0]["home_win_pct"] == 60 and os.path.exists(os.path.join(d, "week_03.json"))
    assert freeze_past_weeks(_weeks(99), current_week=4, freeze_dir=d)["3"][0]["home_win_pct"] == 60


def test_refreeze_overrides_one_week(tmp_path):
    d = str(tmp_path)
    freeze_past_weeks(_weeks(50), current_week=3, freeze_dir=d)
    out = freeze_past_weeks(_weeks(80), current_week=3, freeze_dir=d, refreeze=(2,))
    assert out["1"][0]["home_win_pct"] == 50 and out["2"][0]["home_win_pct"] == 80
