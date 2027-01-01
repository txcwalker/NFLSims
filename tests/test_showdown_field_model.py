"""Tests for src/nfl_sim/showdown_field_model.py (showdown field model: partner view + crowding).

Uses a small synthetic 12-player, 2-team pool and a fake parameter set so no sims, ETR files or models are needed.
Covers: lineup legality, ownership matching, probability bookkeeping, partner-table arithmetic, crowding lookups,
copy scaling with field size, tier lookup, and that the shipped params.json matches the feature list."""
import numpy as np
import pytest

from src.nfl_sim import showdown_field_model as sf

TEAMS = {"AAA": ["A QB", "A WRX", "A WRY", "A RB", "A TE", "A DST"], "BBB": ["B QB", "B WRX", "B WRY", "B RB", "B TE", "B K"]}
SAL = [9000, 8000, 7000, 6000, 5000, 4000]
POS = {"QB": "QB", "WRX": "WR", "WRY": "WR", "RB": "RB", "TE": "TE", "DST": "DST", "K": "K"}


def players(own_flex=None):
    rows = []
    for t, names in TEAMS.items():
        for i, n in enumerate(names):
            rows.append(dict(name=n, team=t, pos=POS[n.split()[1]], salary=SAL[i], projection=20 - 2.5 * i,
                             ownership_pct=(own_flex or [60, 50, 40, 35, 25, 20])[i] * 1.0,
                             cpt_ownership_pct=[20, 15, 12, 10, 6, 5][i] * 1.0))
    return rows


@pytest.fixture(autouse=True)
def fake_params(monkeypatch):
    th = [0.5] + [0.0] * (len(sf.FEATURES) - 1)
    t = {"min_entries": 0, "max_entries": 10 ** 12, "theta": th, "gamma": 1.2, "kappa": 1.5, "contests": 1}
    monkeypatch.setattr(sf, "_PARAMS", {"features": sf.FEATURES, "tiers": {"all": t}})
    sf._CACHE.clear()


def test_universe_is_legal():
    pool = sf.prepare_pool(players())
    U = sf.enumerate_universe(pool)
    assert len(U["key"]) > 100
    sal, csal, tc = pool["salary"].values, pool["cpt_salary"].values, pool["team_code"].values
    used = csal[U["cpt"]] + sal[U["flex"]].sum(1)
    assert (used <= sf.CAP).all() and (sf.CAP - used < sf.MAX_LEFT).all()
    assert not (tc[U["flex"]] == tc[U["cpt"]][:, None]).all(1).any()          # both teams present
    assert (U["flex"][:, :-1] < U["flex"][:, 1:]).all()                        # distinct and sorted
    assert (U["flex"] != U["cpt"][:, None]).all()
    assert (np.diff(U["key"]) > 0).all()


def test_marginal_fit_matches_targets():
    pool = sf.prepare_pool(players())
    U = sf.enumerate_universe(pool)
    X = sf.lineup_features(U, pool)
    tc = pool["own_cpt"].values / pool["own_cpt"].sum()
    tf = pool["own_flex"].values / pool["own_flex"].sum() * 5
    ac, af = sf.marginal_fit(U, X, np.zeros(len(sf.FEATURES)), tc, tf, iters=200, tol=1e-4)
    p = sf.probs_from_params(U, X, ac, af, np.zeros(len(sf.FEATURES)))
    assert p.sum() == pytest.approx(1.0)
    assert np.allclose(np.bincount(U["cpt"], weights=p, minlength=U["n"]), tc, atol=2e-3)
    assert np.allclose(sum(np.bincount(U["flex"][:, j], weights=p, minlength=U["n"]) for j in range(5)), tf, atol=2e-3)


def test_partner_view_arithmetic():
    f = sf.build_field(players(), 10000)
    assert f.p.sum() == pytest.approx(1.0)
    v = sf.partner_view(f, "A QB", ["A WRX"], top_partners=50)
    assert 0 < v["core_share"] < 1
    assert v["core_expected_entries"] == pytest.approx(v["core_share"] * f.scale, rel=1e-3)
    # the 3 remaining flex slots of every core lineup are shared among the other players
    assert sum(r["p_flex"] for r in v["partners"]) == pytest.approx(4.0, abs=0.05)
    assert all(0 <= r["p_flex"] <= 1 for r in v["partners"])
    assert v["completions"][0]["expected_copies"] >= v["completions"][-1]["expected_copies"]
    assert all(c["cpt"] == "A QB" and "A WRX" in c["flex"] for c in v["completions"])
    # no-captain core reports who captains it
    v2 = sf.partner_view(f, None, ["A WRX"], top_partners=50)
    assert sum(r["p_captain"] for r in v2["partners"]) == pytest.approx(1.0, abs=0.01)   # someone else captains every core lineup


def test_unknown_name_and_bad_pool():
    f = sf.build_field(players(), 10000)
    with pytest.raises(KeyError):
        sf.partner_view(f, "Nobody Here")
    bad = players() + [dict(name="C QB", team="CCC", pos="QB", salary=5000, projection=10, ownership_pct=30, cpt_ownership_pct=10)]
    with pytest.raises(ValueError):
        sf.prepare_pool(bad)


def test_crowding_lookup_and_errors():
    f = sf.build_field(players(), 10000)
    top = sf.partner_view(f, None, [], top_lineups=1)["completions"][0]
    res = sf.crowding(f, [dict(cpt=top["cpt"], flex=top["flex"]), dict(cpt="A QB", flex=["A QB"] * 5),
                          dict(cpt="A QB", flex=["A WRX", "A WRY", "A RB", "A TE", "Missing"])])
    assert res[0]["expected_copies"] == pytest.approx(top["expected_copies"], abs=0.01)
    assert res[0]["crowd_pct"] < 0.5                       # the most common lineup sits at the front
    assert "error" in res[1] and "error" in res[2]


def test_copies_scale_with_field_size():
    a = sf.partner_view(sf.build_field(players(), 10000), None, [], top_lineups=1)["completions"][0]["expected_copies"]
    b = sf.partner_view(sf.build_field(players(), 20000), None, [], top_lineups=1)["completions"][0]["expected_copies"]
    assert b == pytest.approx(2 * a, rel=0.02)


def test_tier_lookup_and_shipped_params():
    sf._PARAMS = None
    params = sf.load_params()                              # the real learned file
    assert params["features"] == sf.FEATURES
    for size in (200, 5000, 50000, 500000):
        t = sf.tier_for(size)
        assert len(t["theta"]) == len(sf.FEATURES) and t["kappa"] > 1 and t["gamma"] >= 1


def test_generic_defense_names_are_made_unique():
    rows = players()
    for r in rows:
        if r["name"] in ("A DST", "B K"):
            r["name"], r["pos"] = "Defense", "DST"                  # how the pool posts both teams' defences
    pool = sf.prepare_pool(rows)
    assert sorted(pool.loc[pool["pos"] == "DST", "name"]) == ["AAA Defense", "BBB Defense"] and pool["key"].is_unique
