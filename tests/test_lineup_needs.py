"""Tests for src/api/lineup_needs.py (Phase 5: what a Showdown lineup needs). Pure numpy, tiny toy slates, no files."""
import numpy as np
import pytest

from src.api import lineup_needs as ln
from src.api.showdown_forced_solver import best_lineup


def _toy(n_draw=4000, seed=1):
    rng = np.random.default_rng(seed)
    draws = rng.gamma(2.0, 4.0, size=(n_draw, 8))
    return draws


def test_lineup_score_is_one_and_a_half_captain_plus_flex():
    d = np.array([[10.0, 1, 2, 3, 4, 5, 99, 99]])
    assert ln.lineup_score(d, 0, [1, 2, 3, 4, 5])[0] == 1.5 * 10 + 15


def test_outcome_flags_follow_real_score_lines():
    opt = np.array([100.0, 100.0, 100.0, 100.0])
    sc = np.array([97.0, 92.0, 80.0, 50.0])
    f = ln.outcome_flags(sc, opt)
    assert f["top01"].tolist() == [True, False, False, False]
    assert f["win"].tolist() == [True, True, False, False]
    assert f["cash"].tolist() == [True, True, True, False]
    assert f["bust"].tolist() == [False, False, False, True]


def test_optimal_totals_matches_the_solver():
    rng = np.random.default_rng(3)
    sal = np.array([9000, 8000, 7000, 6000, 5000, 4000, 3000, 2000], float)
    teams = ["A", "A", "A", "A", "B", "B", "B", "B"]
    draws = rng.gamma(2.0, 5.0, size=(30, 8))
    tot = ln.optimal_totals(sal, teams, draws)
    for k in range(30):
        assert abs(tot[k] - best_lineup(sal, draws[k], teams)[0]) < 1e-9


def test_greedy_rules_finds_a_planted_captain_dependency():
    d = _toy()
    big = d[:, 0] >= np.quantile(d[:, 0], 0.80)
    sc = ln.lineup_score(d, 0, [1, 2, 3, 4, 5])
    opt = np.where(big, sc / 0.95, sc * 5.0)               # wins (ratio .95) exactly when the captain is in his top fifth
    need = ln.lineup_needs(d, opt, 0, [1, 2, 3, 4, 5])
    assert abs(need["baseline"]["win"] - 0.20) < 0.01
    first = need["win_rules"]["rules"][0]
    assert first["conditions"][0]["player"] == 0 and first["conditions"][0]["op"] == ">="
    assert first["precision"] > 0.95 and need["win_rules"]["covered"] > 0.95
    assert need["thin"]["reliable"]


def test_no_rule_is_shown_for_pure_noise():
    d = _toy(seed=5)
    rng = np.random.default_rng(9)
    opt = ln.lineup_score(d, 0, [1, 2, 3, 4, 5]) / np.where(rng.random(len(d)) < 0.2, 0.95, 0.3)   # win independent of every player
    need = ln.lineup_needs(d, opt, 0, [1, 2, 3, 4, 5])
    assert all(r["lift"] < 1.6 for r in need["win_rules"]["rules"]) or not need["win_rules"]["rules"]


def test_per_player_needs_cuts_and_unreliable_flag():
    d = _toy(n_draw=600)
    sc = ln.lineup_score(d, 0, [1, 2, 3, 4, 5])
    opt = np.full(len(d), np.quantile(sc, 0.99) / 0.92)    # about 1% of draws win -> far fewer than MIN_WINS
    need = ln.lineup_needs(d, opt, 0, [1, 2, 3, 4, 5])
    assert need["thin"]["reliable"] is False
    assert len(need["players"]) == 6 and all("win_cut" in p for p in need["players"])
    cap = need["players"][0]
    assert cap["win_cut"] > cap["median_all"]               # winners score more than a typical draw


def test_describe_returns_readable_lines():
    d = _toy()
    big = d[:, 0] >= np.quantile(d[:, 0], 0.80)
    sc = ln.lineup_score(d, 0, [1, 2, 3, 4, 5]); opt = np.where(big, sc / 0.95, sc * 5.0)
    need = ln.lineup_needs(d, opt, 0, [1, 2, 3, 4, 5])
    text = "\n".join(ln.describe(need, ["Cap", "F1", "F2", "F3", "F4", "F5"]))
    assert "CPT Cap scores" in text and "strong night" in text.lower()


def test_rule_rate_with_and_without_adds_back_to_the_base_rate():
    draws = np.random.default_rng(4).gamma(4.0, 3.0, size=(4000, 6))
    target = draws[:, 0] > np.quantile(draws[:, 0], 0.8)
    out = ln.greedy_rules(draws, list(range(6)), target, "win")
    r = out["rules"][0]
    assert r["p_rule"] * r["precision"] + (1 - r["p_rule"]) * r["precision_without"] == pytest.approx(out["base"])
