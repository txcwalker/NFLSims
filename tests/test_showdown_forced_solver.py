"""Forced-slot showdown solver vs brute force, and the Phase 2 engine's structural guarantees on a tiny slate."""
import itertools
import numpy as np
import pandas as pd

from src.api import lineup_conditions as lc
from src.api.showdown_forced_solver import best_lineup


def brute(sal, sc, teams, force=None, cap=50000):
    n = len(sal); best = None
    for c in range(n):
        for fl in itertools.combinations([i for i in range(n) if i != c], 5):
            if 1.5 * sal[c] + sum(sal[i] for i in fl) > cap: continue
            if len({teams[i] for i in (c, *fl)}) < 2: continue
            if force:
                kind, j = force
                if (kind == "cpt" and c != j) or (kind == "flex" and j not in fl): continue
            tot = 1.5 * sc[c] + sum(sc[i] for i in fl)
            if best is None or tot > best: best = tot
    return best


def test_solver_matches_brute_force():
    rng = np.random.default_rng(0)
    for _ in range(25):
        n = 9
        sal = rng.integers(2, 12, n) * 1000.0; sc = rng.normal(8, 6, n); teams = ["A"] * 4 + ["B"] * 5
        for force in (None, ("cpt", 3), ("flex", 5)):
            got = best_lineup(sal, sc, teams, force=force)[0]; want = brute(sal, sc, teams, force)
            assert (got is None) == (want is None)
            if want is not None: assert abs(got - want) < 1e-9


def _toy():
    rng = np.random.default_rng(3)
    pool = pd.DataFrame({
        "name": [f"p{i}" for i in range(9)], "pos": ["QB", "WR", "WR", "RB", "TE", "QB", "WR", "WR", "RB"],
        "team": ["A"] * 4 + ["B"] * 5, "salary": [11000, 9000, 7000, 6000, 4000, 10600, 8200, 5200, 3000],
        "mean": [18.0, 13, 10, 9, 6, 17, 12, 8, 5], "ceiling": [30.0, 24, 20, 19, 14, 29, 23, 17, 12]})
    base = rng.gamma(2.0, 0.5, 3000); base /= base.mean()
    return pool, lc.Marginals({f"{p}|{k}": base.astype(np.float32) for p in lc.BUCKET_EDGES for k in range(4)})


def test_engine_structure_and_monotone_captain_curve():
    pool, marg = _toy()
    res = lc.tipping_curves(pool, marg, n_draw=30, seed=1, grid=np.arange(0, 41, 5.0))
    assert len(res["groups"]) == 9                                  # all (pos, salary) pairs distinct here
    for g in res["groups"]:
        c = g["cpt"]["curves"]
        assert c.shape == (9, 5)
        assert np.all(np.diff(c, axis=0) >= -1e-9)                  # raising his own score can only help as captain (common draws)
        assert np.all(np.diff(c, axis=1) >= -1e-9)                  # wider regret band -> probability can only rise
        assert abs(c[:, 4] - 1).max() < 1.0 and (c[-1] >= c[0] - 1e-9).all()
    top = max(res["groups"], key=lambda g: g["salary"])
    assert top["cpt"]["curves"][-1, 0] >= 0.8                       # a 40-pt captain is nearly always the optimal captain


def test_groups_share_one_sweep():
    pool, marg = _toy()
    pool.loc[[7, 8], "salary"] = 3000; pool.loc[[7, 8], "pos"] = "WR"
    res = lc.tipping_curves(pool, marg, n_draw=10, seed=2, grid=np.array([0.0, 20.0]))
    grp = [g for g in res["groups"] if g["salary"] == 3000]
    assert len(grp) == 1 and grp[0]["members"] == ["p7", "p8"]
    t = lc.player_table(pool, marg, res)
    assert len(t) == 9


def test_level_range_helpers():
    x = np.array([0, 10, 20, 30.0]); y = np.array([0.0, 0.4, 0.6, 0.8])
    assert lc.level_range(x, y, 0.5) == (15.0, None)
    y2 = np.array([0.0, 0.7, 0.7, 0.2])
    lo, hi = lc.level_range(x, y2, 0.5); assert abs(lo - 7.142857) < 1e-4 and abs(hi - 24.0) < 1e-9
    assert lc.initial_run_end(x, np.array([0.9, 0.8, 0.4, 0.1]), 0.5) == 17.5 and lc.initial_run_end(x, y, 0.5) is None
