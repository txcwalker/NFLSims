"""Tests for the attribution chain (scripts/simulation_runners/attribution_chain.py) and the per-game merge in
scripts/evaluation/sim_attribution.py. No simulation runs: Popen is replaced by a recorder."""
import json
import os
import sys

import pytest

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, os.path.join(ROOT, "scripts", "simulation_runners"))
sys.path.insert(0, os.path.join(ROOT, "scripts", "evaluation"))
sys.path.insert(0, ROOT)

import attribution_chain as ac  # noqa: E402


def test_skipped_under_pytest():
    assert ac.launch_attribution(8) is None            # PYTEST_CURRENT_TEST is set while a test runs


@pytest.fixture
def recorder(monkeypatch, tmp_path):
    """Un-pytest the environment and capture the Popen call, logging into tmp_path instead of the repo."""
    monkeypatch.setattr(ac, "_under_pytest", lambda: False)
    monkeypatch.delenv("NFL_SIM_ATTRIBUTION", raising=False)
    monkeypatch.setattr(ac, "ROOT", str(tmp_path))
    calls = []

    class P:
        pid = 1
    monkeypatch.setattr(ac.subprocess, "Popen", lambda cmd, **kw: calls.append((cmd, kw)) or P())
    return calls


def test_whole_week_command(recorder):
    assert ac.launch_attribution(9) is not None
    cmd = recorder[0][0]
    assert cmd[2:5] == ["9", "--n", str(ac.DEFAULT_N)] and "--skip-locked" in cmd and "--games" not in cmd


def test_single_game_command(recorder):
    ac.launch_attribution(9, [("TEN", "IND"), ("HOU", "JAX")])
    cmd = recorder[0][0]
    assert cmd[cmd.index("--games") + 1] == "TEN@IND,HOU@JAX"


def test_disabled_by_flag_and_env(recorder, monkeypatch):
    assert ac.launch_attribution(9, enabled=False) is None
    monkeypatch.setenv("NFL_SIM_ATTRIBUTION", "0")
    assert ac.launch_attribution(9) is None
    assert recorder == []


def test_launch_failure_never_raises(monkeypatch, tmp_path):
    monkeypatch.setattr(ac, "_under_pytest", lambda: False)
    monkeypatch.setattr(ac, "ROOT", str(tmp_path))

    def boom(*a, **k):
        raise OSError("no")
    monkeypatch.setattr(ac.subprocess, "Popen", boom)
    assert ac.launch_attribution(9) is None


def test_merge_keeps_other_games_and_schedule_order(monkeypatch, tmp_path):
    import sim_attribution as sa
    monkeypatch.chdir(tmp_path)
    os.makedirs("data/eval/2026/attribution")
    old = [{"away": "A", "home": "B", "tag": "old"}, {"away": "C", "home": "D", "tag": "old"}]
    json.dump({"week": 9, "games": old}, open("data/eval/2026/attribution/week_09.json", "w"))
    merged = sa.merge_with_existing(9, [{"away": "C", "home": "D", "tag": "new"}, {"away": "E", "home": "F", "tag": "new"}],
                                    order=[("A", "B"), ("C", "D"), ("E", "F")])
    assert [(g["away"], g["tag"]) for g in merged] == [("A", "old"), ("C", "new"), ("E", "new")]
