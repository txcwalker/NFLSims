"""Tests for the 2026-12-20 optimizer speedups: the ETR contest-field cache
(src/api/etr_field_cache.py + app._etr_matched_field) and the per-week trial
score map cache (app._build_week_trial_scores).

What must hold:
  * A projection edit reuses the stored field, yet the returned lineups carry the
    request's CURRENT projections (so field scoring still follows the edit).
  * A changed salary / ownership / pool membership / cap, or new builder code,
    builds a new field.
  * A stored field survives a "restart" (new cache object, same directory).
  * The trial map is built once per loaded DataFrame, filtered by team per call,
    and rebuilt when the DataFrame object changes (a re-simmed parquet).
"""
import json

import numpy as np
import pandas as pd
import pytest

from src.api import app as A
from src.api import etr_field_cache as efc


# ── module-level behaviour ────────────────────────────────────────────────────

def _members(own=10.0, salary=5000):
    return [("A", "KC", salary, own), ("B", "KC", 4000, 5.0)]


def test_key_ignores_member_order_but_not_values():
    k = efc.EtrFieldCache.key
    assert k(15, 50000, 5000, _members(), "x") == k(15, 50000, 5000, list(reversed(_members())), "x")
    assert k(15, 50000, 5000, _members(), "x") != k(15, 50000, 5000, _members(own=11.0), "x")
    assert k(15, 50000, 5000, _members(), "x") != k(15, 50000, 5000, _members(salary=5100), "x")
    assert k(15, 50000, 5000, _members(), "x") != k(15, 50000, 5000, _members(), "y")   # builder code changed
    assert k(15, 50000, 5000, _members(), "x") != k(15, 49000, 5000, _members(), "x")   # cap
    assert k(15, 50000, 5000, _members(), "x") != k(16, 50000, 5000, _members(), "x")   # week (seed)


def test_code_signature_changes_with_source_and_params(tmp_path):
    src = tmp_path / "builder.py"
    src.write_text("v1")
    a = efc.code_signature(str(src), {"p": 1})
    assert a == efc.code_signature(str(src), {"p": 1})
    assert a != efc.code_signature(str(src), {"p": 2})
    src.write_text("v2")
    assert a != efc.code_signature(str(src), {"p": 1})


def test_hydrate_attaches_current_dicts_and_drops_unknown():
    stored = [[("A", "KC"), ("B", "KC")], [("A", "KC"), ("Z", "KC")]]
    cur = {("A", "KC"): {"name": "A", "projection": 99.0}, ("B", "KC"): {"name": "B", "projection": 1.0}}
    out = efc.hydrate(stored, cur)
    assert len(out) == 1 and out[0][0] is cur[("A", "KC")]


def test_disk_roundtrip_survives_a_new_cache_object(tmp_path):
    c1 = efc.EtrFieldCache(str(tmp_path))
    c1.put("k", [[("A", "KC"), ("B", "KC")]])
    c2 = efc.EtrFieldCache(str(tmp_path))          # "server restart"
    assert c2.get("k") == [[("A", "KC"), ("B", "KC")]]
    assert efc.EtrFieldCache(str(tmp_path)).get("missing") is None


def test_unreadable_file_is_a_miss_not_an_error(tmp_path):
    (tmp_path / "bad.json").write_text("{not json")
    assert efc.EtrFieldCache(str(tmp_path)).get("bad") is None


def test_disk_prunes_to_the_newest_files(tmp_path):
    c = efc.EtrFieldCache(str(tmp_path), memory_size=2, disk_keep=3)
    import os, time
    for i in range(5):
        c.put(f"k{i}", [[("A", "KC")]])
        os.utime(tmp_path / f"k{i}.json", (time.time() + i, time.time() + i))
    left = sorted(p.name for p in tmp_path.glob("*.json"))
    assert left == ["k2.json", "k3.json", "k4.json"]


def test_memory_only_cache_never_touches_disk():
    c = efc.EtrFieldCache(None)
    c.put("k", [[("A", "KC")]])
    assert c.get("k") == [[("A", "KC")]]


# ── app._etr_matched_field ────────────────────────────────────────────────────

def _pool(proj_a=20.0, own_a=15.0):
    mk = lambda n, t, pos, sal, proj, own: dict(name=n, team=t, pos=pos, salary=sal, projection=proj,
                                                 ownership_pct=own, dk_pcts_all=None)
    return [mk("QB1", "KC", "QB", 6000, 22.0, 20.0), mk("WR1", "KC", "WR", 8000, proj_a, own_a),
            mk("WR2", "KC", "WR", 4000, 9.0, 5.0)]


@pytest.fixture
def field_env(tmp_path, monkeypatch):
    """Fresh cache dir + a counting fake builder that returns two lineups made of the pool's own dicts."""
    calls = {"n": 0}

    def fake_build(pool, target, salary_cap, K, seed):
        calls["n"] += 1
        return {"lineups": [list(pool), list(pool[:2])], "k_built": 2, "ownership_error": 0.0}

    monkeypatch.setattr(A, "build_field_sample_matched", fake_build)
    monkeypatch.setattr(A, "ETR_FIELD_CACHE", efc.EtrFieldCache(str(tmp_path / "etr")))
    return calls, tmp_path


def test_projection_edit_reuses_field_but_scores_with_the_new_projection(field_env):
    calls, _ = field_env
    first = A._etr_matched_field(_pool(), _pool(), 50000, 15)
    assert calls["n"] == 1 and len(first) == 2

    edited = _pool(proj_a=31.5)                      # user bumped WR1's projection
    again = A._etr_matched_field(edited, edited, 50000, 15)
    assert calls["n"] == 1                           # no rebuild
    wr1 = next(p for p in again[0] if p["name"] == "WR1")
    assert wr1 is next(p for p in edited if p["name"] == "WR1") and wr1["projection"] == 31.5


def test_changed_ownership_or_pool_or_cap_rebuilds(field_env):
    calls, _ = field_env
    A._etr_matched_field(_pool(), _pool(), 50000, 15)
    A._etr_matched_field(_pool(own_a=16.0), _pool(own_a=16.0), 50000, 15)
    assert calls["n"] == 2
    A._etr_matched_field(_pool()[:2], _pool()[:2], 50000, 15)
    assert calls["n"] == 3
    A._etr_matched_field(_pool(), _pool(), 49000, 15)
    assert calls["n"] == 4


def test_zeroed_player_leaves_the_pool_and_rebuilds(field_env):
    calls, _ = field_env
    A._etr_matched_field(_pool(), _pool(), 50000, 15)
    zeroed = _pool(proj_a=0.0)                       # ETR dropped WR1: projection 0 -> not in the pool
    A._etr_matched_field(zeroed, zeroed, 50000, 15)
    assert calls["n"] == 2


def test_stored_field_survives_a_restart(field_env, monkeypatch):
    calls, tmp = field_env
    A._etr_matched_field(_pool(), _pool(), 50000, 15)
    monkeypatch.setattr(A, "ETR_FIELD_CACHE", efc.EtrFieldCache(str(tmp / "etr")))   # new process, same disk
    out = A._etr_matched_field(_pool(), _pool(), 50000, 15)
    assert calls["n"] == 1 and len(out) == 2


def test_empty_build_returns_none_and_stores_nothing(tmp_path, monkeypatch):
    monkeypatch.setattr(A, "build_field_sample_matched",
                        lambda *a, **k: {"lineups": [], "k_built": 0, "ownership_error": 0.0})
    monkeypatch.setattr(A, "ETR_FIELD_CACHE", efc.EtrFieldCache(str(tmp_path / "etr")))
    assert A._etr_matched_field(_pool(), _pool(), 50000, 15) is None
    assert not list((tmp_path / "etr").glob("*.json")) if (tmp_path / "etr").exists() else True


# ── app._build_week_trial_scores ──────────────────────────────────────────────

def _sim_df(n_iter=4):
    rows = []
    for team, base in (("KC", 10.0), ("BUF", 20.0)):
        for name, pos in ((f"{team} QB", "QB"), ("Defense", "DST")):
            for it in range(n_iter):
                rows.append(dict(Player=name, Team=team, Pos=pos, iteration=it, dk_score=base + it))
    return pd.DataFrame(rows)


@pytest.fixture
def trial_env(monkeypatch):
    holder = {"df": _sim_df(), "builds": 0}
    real = A._trial_map_from_df

    def counting(df):
        holder["builds"] += 1
        return real(df)

    monkeypatch.setattr(A, "_get_dfs_week_players", lambda week: holder["df"])
    monkeypatch.setattr(A, "_trial_map_from_df", counting)
    A.WEEK_TRIAL_MAP_CACHE.clear()
    yield holder
    A.WEEK_TRIAL_MAP_CACHE.clear()


def test_trial_map_built_once_and_filtered_by_team(trial_env):
    m1, n1, src = A._build_week_trial_scores(15, {"KC"})
    m2, n2, _ = A._build_week_trial_scores(15, {"KC", "BUF"})
    assert trial_env["builds"] == 1 and src == "dfs_week_15" and n1 == n2 == 4
    assert {k[1] for k in m1} == {"KC"} and {k[1] for k in m2} == {"KC", "BUF"}
    assert ("KC DST", "KC", "DST") in m1 and ("Defense", "KC", "DST") in m1
    np.testing.assert_array_equal(m1[("KC QB", "KC", "QB")], [10, 11, 12, 13])
    assert m1[("KC QB", "KC", "QB")] is m2[("KC QB", "KC", "QB")]      # shared, read-only


def test_trial_map_rebuilds_when_the_week_is_resimmed(trial_env):
    A._build_week_trial_scores(15, {"KC"})
    trial_env["df"] = _sim_df(n_iter=6)                                # new DataFrame object = new parquet load
    _, n, _ = A._build_week_trial_scores(15, {"KC"})
    assert trial_env["builds"] == 2 and n == 6


def test_unknown_team_gives_none(trial_env):
    assert A._build_week_trial_scores(15, {"ZZZ"}) == ({}, 0, "none")
    assert A._build_week_trial_scores(None, {"KC"}) == ({}, 0, "none")
