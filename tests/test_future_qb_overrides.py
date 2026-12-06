"""Tests for the hand-entered future QB override (future_qb_overrides_2026.py)."""
import os
import sys

import pytest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "scripts", "simulation_runners"))
import future_qb_overrides_2026 as F  # noqa: E402


def _team():
    return {
        "Lamar": {"pos": "QB", "status": "active", "starter_override": True, "cpoe": 5.0},
        "Fagnano": {"pos": "QB", "status": "active", "cpoe": -3.0},
        "Henry": {"pos": "RB", "status": "active"},
    }


def test_donor_qb_becomes_the_only_active_starter():
    out = F.apply_qb_override(_team(), "Brissett", {"Brissett": {"pos": "QB", "status": "active", "cpoe": 1.0}})
    assert out["Brissett"]["starter_override"] and out["Brissett"]["status"] == "active" and out["Brissett"]["cpoe"] == 1.0
    assert out["Lamar"]["status"] == "ir" and "starter_override" not in out["Lamar"]
    assert out["Fagnano"]["status"] == "ir"
    assert out["Henry"]["status"] == "active"          # non-QBs untouched


def test_input_is_not_mutated_and_missing_qb_raises():
    t = _team()
    F.apply_qb_override(t, "Fagnano")
    assert t["Lamar"]["status"] == "active"
    with pytest.raises(KeyError):
        F.apply_qb_override(t, "Nobody", {})


def test_week_window_selection():
    rows = [{"team": "BAL", "start_week": 10, "end_week": 13, "qb": "X", "from_team": "ARI"}]
    assert F._applicable("BAL", 10, rows) and F._applicable("BAL", 13, rows)
    assert F._applicable("BAL", 9, rows) is None and F._applicable("BAL", 14, rows) is None
    assert F._applicable("KC", 11, rows) is None
