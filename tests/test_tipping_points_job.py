"""tipping_points_job: file selection, cache / running / failed states, JSON cleaning. No real subprocess or engine run."""
import json
import os
import time

import numpy as np
import pytest

from src.api import tipping_points_job as tp

HEADER = '"Player","Pos","Team","Salary","Proj","Ceiling","Total Own","CPT Own","CPT Salary","CPT Proj"\n'


def _csv(rows):
    return HEADER + "".join(f'"{n}","{p}","{t}","${s}","{m}","{c}","10%","4%","${int(s*1.5)}","{m*1.5}"\n' for n, p, t, s, m, c in rows)


@pytest.fixture()
def env(tmp_path, monkeypatch):
    etr_dir = tmp_path / "etr"; (etr_dir / "week 14" / "TNF").mkdir(parents=True)
    monkeypatch.setattr(tp.etr, "ETR_DIR", str(etr_dir)); monkeypatch.setattr(tp, "CACHE_DIR", tmp_path / "cache")
    (tmp_path / "cache").mkdir()
    started = []
    monkeypatch.setattr(tp, "start", lambda path, n=tp.N_DRAW, workers=None: started.append(path))
    f = etr_dir / "week 14" / "TNF" / "DK NFL Showdown Projections.csv"
    f.write_text(_csv([("A QB", "QB", "MIN", 9000, 16.0, 28.0), ("A WR", "WR", "MIN", 7000, 11.0, 22.0), ("B RB", "RB", "NE", 6000, 9.0, 19.0),
                       ("B K", "K", "NE", 4000, 7.0, 12.0)]), encoding="utf-8")
    return f, started


def test_unavailable_without_file(env):
    r = tp.get_payload("KC", "DEN", 14)
    assert r["status"] == "unavailable" and "KC" in r["reason"]


def test_starts_job_once_then_reports_running(env):
    f, started = env
    assert tp.get_payload("MIN", "NE", 14)["status"] == "running" and started == [str(f)]
    tp._marker(tp._key(str(f), tp.N_DRAW)).write_text(str(time.time()))      # what the real start() writes
    assert tp.get_payload("MIN", "NE", 14)["status"] == "running" and len(started) == 1


def test_stale_marker_restarts(env):
    f, started = env
    mk = tp._marker(tp._key(str(f), tp.N_DRAW)); mk.write_text("x")
    old = time.time() - tp.STALE_MARKER_SECONDS - 5; os.utime(mk, (old, old))
    tp.get_payload("MIN", "NE", 14)
    assert len(started) == 1


def test_cached_payload_served_and_new_file_recomputes(env):
    f, started = env
    key = tp._key(str(f), tp.N_DRAW)
    tp._result(key).write_text(json.dumps({"status": "ready", "players": []}))
    assert tp.get_payload("MIN", "NE", 14)["status"] == "ready" and not started
    new = time.time() + 60; os.utime(f, (new, new))                           # ETR file re-dropped -> new key
    assert tp.get_payload("MIN", "NE", 14)["status"] == "running" and len(started) == 1


def test_failed_run_reported_then_retry(env):
    f, started = env
    key = tp._key(str(f), tp.N_DRAW)
    tp._result(key).with_suffix(".failed").write_text("boom")
    r = tp.get_payload("MIN", "NE", 14)
    assert r["status"] == "failed" and "boom" in r["error"] and not started
    assert tp.get_payload("MIN", "NE", 14, retry=True)["status"] == "running" and len(started) == 1


def test_corrupt_cache_is_recomputed(env):
    f, started = env
    tp._result(tp._key(str(f), tp.N_DRAW)).write_text("{not json")
    assert tp.get_payload("MIN", "NE", 14)["status"] == "running" and len(started) == 1


def test_refuses_file_covering_more_than_the_game(env, monkeypatch):
    f, _ = env
    f.write_text(_csv([("A QB", "QB", "MIN", 9000, 16.0, 28.0), ("B RB", "RB", "NE", 6000, 9.0, 19.0), ("C WR", "WR", "KC", 5000, 8.0, 17.0)]), encoding="utf-8")
    r = tp.find_game_file("MIN", "NE", 14)
    assert "path" not in r


def test_clean_handles_numpy_and_nan():
    out = tp._clean({0.5: np.array([1.23456, float("nan")]), "k": (np.float64(2.0), np.int64(3), None)})
    assert out == {"0.5": [1.2346, None], "k": [2.0, 3, None]}
    json.dumps(out)


def test_build_payload_shape(env):
    f, _ = env
    p = tp.build_payload(str(f), n_draw=6, workers=1)
    assert p["status"] == "ready" and len(p["players"]) == 4 and len(p["curves"]) == 4
    row = p["players"][0]
    assert {"cpt", "flex", "own_cpt", "own_flex", "salary"} <= set(row) and "0.5" in row["cpt"]["opt"]
    assert abs(row["own_flex"] - 6.0) < 1e-9                                  # 10% total - 4% captain
    json.dumps(p)
