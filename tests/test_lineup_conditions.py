"""Tests for src/api/lineup_conditions.py (Phase 1): scoring formulas, anchored marginals, grouping, regret bands.
All expectations are hand-computable. Shape pools are synthetic so no artifact or network is needed."""
import numpy as np
import pandas as pd

from src.api import lineup_conditions as lc


def test_dk_points_player_bonuses_and_fumbles():
    df = pd.DataFrame([dict(passing_yards=312, passing_tds=3, passing_interceptions=1, rushing_yards=12, rushing_tds=1,
                            sack_fumbles_lost=1, passing_2pt_conversions=1)])
    # 312*.04=12.48 + 12 TD - 1 INT + 3 bonus + 1.2 rush + 6 rush TD - 1 fumble + 2 two-point = 34.68
    assert abs(lc.dk_points_player(df).iloc[0] - 34.68) < 1e-9


def test_dk_points_receiver_100_yard_bonus():
    df = pd.DataFrame([dict(receptions=8, receiving_yards=100, receiving_tds=1)])
    assert abs(lc.dk_points_player(df).iloc[0] - (8 + 10 + 6 + 3)) < 1e-9


def test_dk_points_kicker():
    df = pd.DataFrame([dict(fg_made_30_39=1, fg_made_40_49=1, fg_made_50_59=1, pat_made=2, fg_missed=1)])
    assert lc.dk_points_kicker(df).iloc[0] == 3 + 4 + 5 + 2          # real DK has no miss penalty (verified vs standings)


def test_dk_points_dst_ladder():
    df = pd.DataFrame([dict(def_sacks=3, def_interceptions=1, fumble_recovery_opp=1, def_tds=1)] * 3)
    pts = lc.dk_points_dst(df, pd.Series([0, 17, 40]))
    base = 3 + 2 + 2 + 6
    assert list(pts) == [base + 10, base + 1, base - 4]


def test_anchoring_hits_target_quantile_and_mean():
    rng = np.random.default_rng(0)
    r = rng.gamma(2.0, 0.5, 20000); r /= r.mean()
    for fn in (lc._anchored, lc._tail_stretched):
        t = fn(r, 2.0, 0.87)
        assert abs(t.mean() - 1.0) < 1e-6
        if fn is lc._tail_stretched:                              # the power transform is comparison-only and can saturate
            assert abs(np.quantile(t, 0.87) - 2.0) < 0.05
        assert np.all(np.diff(t[np.argsort(r)]) >= -1e-9)        # order preserved


def test_marginals_mean_and_ceiling():
    rng = np.random.default_rng(1)
    base = rng.gamma(2.0, 0.5, 5000); base /= base.mean()
    pools = {f"WR|{k}": base.astype(np.float32) for k in range(4)}
    m = lc.Marginals(pools)
    s = m.cdf_sample("WR", 10.0, 20.0)
    assert abs(s.mean() - 10.0) < 0.05
    assert abs(np.quantile(s, 0.87) - 20.0) < 0.6
    d = m.draw("WR", 10.0, 20.0, 4000, np.random.default_rng(2))
    assert abs(d.mean() - 10.0) < 0.4
    assert m.draw("WR", 0.0, None, 5, np.random.default_rng(3)).sum() == 0


def test_missing_ceiling_falls_back_to_default_ratio():
    base = np.random.default_rng(4).gamma(2.0, 0.5, 5000); base /= base.mean()
    m = lc.Marginals({f"TE|{k}": base.astype(np.float32) for k in range(3)})
    s = m.cdf_sample("TE", 8.0, None)
    assert np.isfinite(s).all() and abs(s.mean() - 8.0) < 0.05


def test_group_by_pos_salary_only_priced_salaries():
    p = pd.DataFrame({"pos": ["WR", "WR", "WR", "QB"], "salary": [200, 200, 6800, 7200]}, index=list("abcd"))
    g = lc.group_by_pos_salary(p)
    assert g == {("WR", 200): ["a", "b"], ("WR", 6800): ["c"], ("QB", 7200): ["d"]}


def test_regret_bands():
    assert lc.regret_band(100, 100) == "optimal"
    assert lc.regret_band(100, 99) == "near-optimal"
    assert lc.regret_band(100, 96.5) == "top 0.1% line"
    assert lc.regret_band(100, 92) == "top 1% line"
    assert lc.regret_band(100, 80) == "cash line"
    assert lc.regret_band(100, 70) == "below cash line"
    assert lc.regret_band(100, 120) == "optimal"           # forced lineup cannot beat the optimum; guarded


def test_score_grid_common_upper_bound():
    g = lc.score_grid()
    assert g[0] == 0 and g[-1] == lc.SCORE_GRID_MAX


def test_unreachable_ceiling_is_clamped_not_wild():
    """A ceiling far beyond what the stretch can reach must clamp (finite, mean preserved), never blow up."""
    r = np.random.default_rng(6).gamma(2.0, 0.5, 5000); r /= r.mean()
    t = lc._tail_stretched(r, 9.0, 0.87)
    assert np.isfinite(t).all() and abs(t.mean() - 1.0) < 1e-6 and np.quantile(t, 0.87) < 3.0
