"""Tests for src/api/portfolio_select.py (step 3 of the optimizer flow)."""
import numpy as np

from src.api import portfolio_select as ps

PAY = [{'rank_start': 1, 'rank_end': 1, 'payout': 1000.0},
       {'rank_start': 2, 'rank_end': 10, 'payout': 100.0}]


def test_payouts_from_ranks_tiers():
    ranks = np.array([[1, 2, 10, 11, 500]])
    out = ps.payouts_from_ranks(ranks, PAY)
    assert out.tolist() == [[1000.0, 100.0, 100.0, 0.0, 0.0]]


def test_coverage_greedy_prefers_new_iterations():
    # Lineups 0 and 1 hit the SAME 2 iterations; lineup 2 hits 1 different one.
    # Picking 2 lineups for top1 should take {0 or 1} + 2, never {0, 1}.
    S = 10
    ranks = np.full((3, S), 10_000, dtype=np.int32)
    ranks[0, [0, 1]] = 1
    ranks[1, [0, 1]] = 1
    ranks[2, 5] = 1
    pay = ps.payouts_from_ranks(ranks, PAY)
    cpt = np.array([0, 1, 2])
    flex = np.array([[3, 4, 5, 6, 7]] * 3)
    chosen = ps.select_portfolio(ranks, pay, cpt, flex, 10, 2, 'top1', 100, 10,
                                 max_exposure=1.0, cpt_max_exposure=1.0, min_unique=1)
    assert 2 in chosen and len(chosen) == 2
    g = ps.grade_portfolio(ranks, pay, chosen, 1.0, 100, 10)
    assert g['p_any_top1_pct'] == 30.0


def test_exposure_cap_limits_captain_reuse():
    L, S = 6, 4
    ranks = np.ones((L, S), dtype=np.int32)
    pay = ps.payouts_from_ranks(ranks, PAY)
    cpt = np.zeros(L, dtype=int)                       # everyone captains player 0
    flex = np.array([[1 + i, 7, 8, 9, 10] for i in range(L)])
    chosen = ps.select_portfolio(ranks, pay, cpt, flex, 12, 4, 'ev', 100, 10,
                                 max_exposure=1.0, cpt_max_exposure=0.5, min_unique=1)
    assert len(chosen) == 2                            # cap = ceil(0.5 * 4) = 2 captain slots
