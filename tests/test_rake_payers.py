"""src/evaluation/rake_payers.py -- zone-hit counting on a synthetic field."""
import numpy as np

from src.evaluation import rake_payers as rp

N_ITER = 400


def _field():
    rng = np.random.default_rng(0)
    # 3 "players": a strong one (mean 30), a weak one (mean 5), a coin-flip one (mean 15)
    sim = {
        ("strong", None): rng.normal(60, 5, N_ITER),
        ("weak", None): rng.normal(5, 3, N_ITER),
        ("mid", None): rng.normal(15, 6, N_ITER),
    }
    lineups = (
        [((("strong", None), 1.0), (("mid", None), 1.0))] * 60      # contenders
        + [((("weak", None), 1.0), (("weak", None), 1.0))] * 40     # dead money
    )
    return lineups, sim


def test_weak_lineups_never_reach_the_top_zone_and_strong_ones_do():
    lineups, sim = _field()
    res = rp.analyze_field(lineups, sim, N_ITER, fracs={"top": 0.10}, chunk=100)
    h = res["hits"]["top"]
    assert res["n_scored"] == 100 and res["n_unscorable"] == 0
    assert (h[60:] == 0).all()                  # the 40 weak lineups: dead money
    assert h[:60].min() > 0
    assert res["k"]["top"] == 10                # top 10% of 100 entries
    s = rp.summarize(res, fracs={"top": 0.10})["top"]
    assert s["rake_payer_pct"] == 40.0


def test_mean_hit_rate_matches_zone_fraction_without_ties():
    rng = np.random.default_rng(1)
    # 200 one-player lineups, each its own independent draw -> no ties
    sim = {(f"p{i}", None): rng.normal(20, 5, N_ITER) for i in range(200)}
    lineups = [((f"p{i}", None), 1.0) for i in range(200)]
    lineups = [(lu,) for lu in lineups]
    res = rp.analyze_field(lineups, sim, N_ITER, fracs={"top": 0.05}, chunk=64)
    s = rp.summarize(res, fracs={"top": 0.05})["top"]
    assert abs(s["mean_hit_rate_pct"] - 5.0) < 0.6      # fair share by construction


def test_missing_player_excludes_the_entry_instead_of_faking_a_rake_payer():
    lineups, sim = _field()
    lineups = lineups + [((("ghost", None), 1.0), (("mid", None), 1.0))]
    res = rp.analyze_field(lineups, sim, N_ITER, fracs={"top": 0.10})
    assert res["n_unscorable"] == 1 and res["n_scored"] == 100


def test_cpt_multiplier_is_applied():
    sim = {("a", None): np.full(N_ITER, 10.0), ("b", None): np.full(N_ITER, 10.5)}
    # lineup X: a at 1.5x (15) beats lineup Y: b at 1.0x (10.5) in every iteration
    res = rp.analyze_field([((("a", None), 1.5),), ((("b", None), 1.0),)], sim, N_ITER, fracs={"top": 0.5})
    assert res["hits"]["top"].tolist() == [N_ITER, 0]
