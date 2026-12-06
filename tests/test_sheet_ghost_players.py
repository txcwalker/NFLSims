"""A traits player absent from the week sheet (departed/cut) must compile to status 'out',
even with 0 shares -- otherwise a departed QB (TB's Jake Browning, 2026-10-13) stays 'active'
and game_engine._get_starter_static's most-career-attempts fallback picks him."""
import os
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, ROOT)
sys.path.insert(0, os.path.join(ROOT, "scripts", "roster_management"))

from apply_sheet_helpers_v_0_1_0 import apply_sheet_to_traits  # noqa: E402


def test_absent_zero_share_qb_is_marked_out_and_loses_starter_flag():
    traits = {
        "Old QB": {"pos": "QB", "status": "active", "target_share": 0.0, "carry_share": 0.0, "starter_override": True},
        "WR Gone": {"pos": "WR", "status": "active", "target_share": 0.2, "carry_share": 0.0},
    }
    updated, created, zeroed = apply_sheet_to_traits(traits, [], {})
    assert traits["Old QB"]["status"] == "out"
    assert "starter_override" not in traits["Old QB"]
    assert traits["WR Gone"]["status"] == "out" and traits["WR Gone"]["target_share"] == 0.0
    assert zeroed == ["WR Gone"]
