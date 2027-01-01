"""lineup_needs_job: cache states, a real tiny end-to-end build (200 draws), name resolution, request cap. No subprocess."""
import os
import time

import numpy as np
import pytest

from src.api import lineup_needs_job as lj
from src.api import tipping_points_job as tp

HEADER = '"Player","Pos","Team","Salary","Proj","Ceiling","Total Own","CPT Own","CPT Salary","CPT Proj"\n'
ROWS = [("A QB", "QB", "MIN", 11000, 17.0, 29.0), ("A WR1", "WR", "MIN", 9000, 13.0, 25.0), ("A RB", "RB", "MIN", 7000, 10.0, 21.0),
        ("A TE", "TE", "MIN", 5000, 7.0, 16.0), ("A K", "K", "MIN", 4000, 7.0, 12.0), ("A DST", "DST", "MIN", 3000, 6.0, 12.0),
        ("B QB", "QB", "NE", 10000, 16.0, 27.0), ("B WR1", "WR", "NE", 8000, 12.0, 24.0), ("B RB", "RB", "NE", 6000, 9.0, 19.0),
        ("B TE", "TE", "NE", 4000, 6.0, 14.0), ("B K", "K", "NE", 3000, 6.5, 11.0), ("B DST", "DST", "NE", 2000, 5.0, 10.0)]


def _csv(rows):
    return HEADER + "".join(f'"{n}","{p}","{t}","${s}","{m}","{c}","10%","4%","${int(s*1.5)}","{m*1.5}"\n' for n, p, t, s, m, c in rows)


@pytest.fixture()
def env(tmp_path, monkeypatch):
    etr_dir = tmp_path / "etr"; (etr_dir / "week 14" / "TNF").mkdir(parents=True)
    monkeypatch.setattr(tp.etr, "ETR_DIR", str(etr_dir)); monkeypatch.setattr(lj, "CACHE_DIR", tmp_path / "cache")
    (tmp_path / "cache").mkdir()
    started = []
    monkeypatch.setattr(lj, "start", lambda path, n=lj.N_DRAW, workers=None: started.append(path))
    f = etr_dir / "week 14" / "TNF" / "DK NFL Showdown Projections.csv"
    f.write_text(_csv(ROWS), encoding="utf-8")
    return f, started


def test_unavailable_without_file(env):
    assert lj.cache_status("KC", "DEN", 14)["status"] == "unavailable"


def test_starts_once_and_reports_running(env):
    f, started = env
    assert lj.cache_status("MIN", "NE", 14)["status"] == "running" and started == [str(f)]
    lj._paths(lj._key(str(f), lj.N_DRAW))["run"].write_text(str(time.time()))
    assert lj.cache_status("MIN", "NE", 14)["status"] == "running" and len(started) == 1


def test_stale_marker_restarts_and_failed_is_sticky_until_retry(env):
    f, started = env
    p = lj._paths(lj._key(str(f), lj.N_DRAW)); p["run"].write_text("x")
    old = time.time() - lj.STALE_MARKER_SECONDS - 5; os.utime(p["run"], (old, old))
    lj.cache_status("MIN", "NE", 14); assert len(started) == 1
    p["fail"].write_text("boom")
    assert lj.cache_status("MIN", "NE", 14)["status"] == "failed"
    assert lj.cache_status("MIN", "NE", 14, retry=True)["status"] == "running"


def test_end_to_end_small_build_and_answers(env):
    f, _ = env
    npz = lj.build_cache(str(f), n_draw=200, workers=1)
    assert npz.exists()
    z = np.load(npz)
    assert z["draws"].shape == (200, 12) and z["opt"].shape == (200,) and (z["opt"] > 0).all()
    lineups = [["A QB", "A WR1", "B QB", "B WR1", "A RB", "B RB"], ["Nobody", "A WR1", "B QB", "B WR1", "A RB", "B RB"],
               ["A QB", "A QB", "B QB", "B WR1", "A RB", "B RB"]]
    out = lj.lineups_needs(str(npz), lineups)
    assert out[0]["ok"] and len(out[0]["text"]) >= 1 and out[0]["needs"]["players"][0]["name"] == "A QB"
    assert not out[1]["ok"] and not out[2]["ok"]


def test_request_is_capped(env, monkeypatch):
    f, _ = env
    npz = lj.build_cache(str(f), n_draw=100, workers=1)
    monkeypatch.setattr(lj, "MAX_LINEUPS", 2)
    lu = ["A QB", "A WR1", "B QB", "B WR1", "A RB", "B RB"]
    assert len(lj.lineups_needs(str(npz), [lu] * 5)) == 2


def test_get_payload_ready(env):
    f, _ = env
    lj.build_cache(str(f), n_draw=lj.N_DRAW if False else 100, workers=1)   # key for N_DRAW differs: build the real-key file small
    key = lj._key(str(f), lj.N_DRAW)
    src = lj._paths(lj._key(str(f), 100))["npz"]; src.replace(lj._paths(key)["npz"])
    r = lj.get_payload("MIN", "NE", 14, [["A QB", "A WR1", "B QB", "B WR1", "A RB", "B RB"]])
    assert r["status"] == "ready" and r["lineups"][0]["ok"] and r["limits"]


def test_dst_and_kicker_resolve_by_team_and_position(env):
    f, _ = env
    npz = lj.build_cache(str(f), n_draw=100, workers=1)
    lu = [{"name": "A QB", "team": "MIN", "pos": "QB"}, {"name": "A WR1"}, {"name": "MIN DST", "team": "MIN", "pos": "DST"},
          {"name": "Patriots K", "team": "NE", "pos": "K"}, {"name": "B QB"}, {"name": "B RB"}]
    out = lj.lineups_needs(str(npz), [lu])
    assert out[0]["ok"] and "A DST" in out[0]["names"] and "B K" in out[0]["names"]


def test_field_baseline_and_missing_ownership(env):
    f, _ = env
    npz = lj.build_cache(str(f), n_draw=200, workers=1)
    base = lj.field_rates(str(npz))
    assert base and 0 <= base["top1"] <= base["win"] <= base["cash"] <= 1
    f.write_text(f.read_text(encoding="utf-8").replace('"10%","4%"', '"",""'), encoding="utf-8")   # export with no ownership
    assert lj.field_rates(str(lj.build_cache(str(f), n_draw=200, workers=1))) is None
