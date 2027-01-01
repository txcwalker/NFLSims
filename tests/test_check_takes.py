"""Tests for scripts/dfs_ownership/check_takes.py (pure functions only)."""
import importlib.util
from pathlib import Path

_PATH = Path(__file__).resolve().parents[1] / "scripts" / "dfs_ownership" / "check_takes.py"
_spec = importlib.util.spec_from_file_location("check_takes", _PATH)
ct = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(ct)


def test_read_sheet_skips_comments_and_blank_limits(tmp_path):
    p = tmp_path / "s.csv"
    p.write_text("# note\nplayer,team,min_pct,max_pct,confidence,reason\n"
                 "# Jordan Love,GB,25,,2,x\nJosh Jacobs,GB,,15%,3,pricey\n", encoding="utf-8")
    takes = ct.read_sheet(p)
    assert len(takes) == 1
    assert takes[0]["min_pct"] is None and takes[0]["max_pct"] == 15.0


def test_exposure_matches_across_suffixes_and_by_team():
    lineups = [{"players": [{"name": "Travis Etienne Jr.", "team": "NO"}]},
               {"players": [{"name": "Defense", "team": "GB"}]}]
    assert ct.exposure_pct(lineups, "Travis Etienne", "NO") == 50.0
    assert ct.exposure_pct(lineups, "Defense", "NYG") == 0.0


def test_verdict_limits_are_inclusive():
    assert ct.verdict(25, 25, None) == "OK"
    assert ct.verdict(24, 25, None) == "UNDER"
    assert ct.verdict(16, None, 15) == "OVER"
    assert ct.verdict(15, None, 15) == "OK"
