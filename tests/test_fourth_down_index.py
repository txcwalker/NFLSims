"""Tests for the season-wide 4th-down index (src/api/fourth_down_index.py) with fake ESPN + a fake card
builder, on temp files. Covers: only completed games stored, incremental updates, rebuild, stale
fingerprint, a failing game not aborting the build, flat-row ordering, and the margin field."""
import os
import sys

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from src.api import fourth_down_index as fdi


def _sb(games):
    return {"events": [{"id": gid, "date": "2026-11-01T18:00Z", "competitions": [{
        "status": {"type": {"state": state}},
        "competitors": [{"homeAway": "home", "team": {"abbreviation": h}}, {"homeAway": "away", "team": {"abbreviation": a}}]}]}
        for gid, state, a, h in games]}


BOARD = {1: _sb([("g1", "post", "AAA", "BBB"), ("g2", "in", "CCC", "DDD")]),
         2: _sb([("g3", "post", "EEE", "FFF")])}


def _run(path, rebuild=False, weeks=(1, 2), builder=None, calls=None):
    def pbp(gid):
        if calls is not None:
            calls.append(gid)
        return {"id": gid}
    builder = builder or (lambda gid, p: [{"game_id": gid, "play_id": "1", "margin": 1.0}, {"game_id": gid, "play_id": "2", "margin": 3.0}])
    return fdi.build(2026, list(weeks), rebuild, lambda s, w: BOARD.get(w), pbp, builder, path=path)


def test_only_completed_games_and_flat_rows_ordered(tmp_path):
    p = str(tmp_path / "i.json")
    d = _run(p)
    assert set(d["games"]) == {"g1", "g3"}                 # g2 is in progress
    rows = fdi.flat_rows(fdi.load(2026, p))
    assert [(r["week"], r["game_id"], r["play_id"]) for r in rows] == [(1, "g1", "1"), (1, "g1", "2"), (2, "g3", "1"), (2, "g3", "2")]


def test_incremental_run_skips_stored_games_and_rebuild_redoes_them(tmp_path):
    p = str(tmp_path / "i.json")
    _run(p)
    calls = []
    _run(p, calls=calls)
    assert calls == []                                      # nothing new
    _run(p, rebuild=True, calls=calls)
    assert sorted(calls) == ["g1", "g3"]


def test_fingerprint_change_forces_rebuild_and_summary_reports_stale(tmp_path, monkeypatch):
    p = str(tmp_path / "i.json")
    _run(p)
    assert fdi.summary(2026, p)["stale"] is False
    monkeypatch.setattr(fdi, "engine_fingerprint", lambda: "different")
    assert fdi.summary(2026, p)["stale"] is True
    calls = []
    _run(p, calls=calls)
    assert sorted(calls) == ["g1", "g3"]                    # re-evaluated with the new engine
    assert fdi.summary(2026, p)["stale"] is False


def test_one_failing_game_does_not_abort(tmp_path):
    p = str(tmp_path / "i.json")

    def builder(gid, pbp):
        if gid == "g1":
            raise ValueError("boom")
        return [{"game_id": gid, "play_id": "1"}]

    d = _run(p, builder=builder)
    assert set(d["games"]) == {"g3"}


def test_missing_file_loads_empty(tmp_path):
    assert fdi.load(2026, str(tmp_path / "nope.json")) == {"meta": {}, "games": {}}
    assert fdi.summary(2026, str(tmp_path / "nope.json"))["plays"] == 0


def test_margin_is_gap_between_best_and_runner_up():
    from src.api.app import _fourth_down_options
    sim = {"recommendation": {"action": "go"}, "punt_wp": 0.46, "field_goal_ev": None, "go_for_it_ev": 0.50, "fd_prob": 0.5,
           "grades": {"go": {"grade": "best", "regret": 0.0}, "punt": {"grade": "acceptable", "regret": 4.0}}}
    assert _fourth_down_options(sim)["margin"] == 4.0
    sim["grades"] = {"go": {"grade": "best", "regret": 0.0}}
    assert _fourth_down_options(sim)["margin"] is None
