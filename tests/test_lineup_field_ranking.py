"""Tests for lineup_stats.compute_lineup_field_stats_batch: turning a lineup's
scores into contest finishing places and dollars.

The property everything rests on: money paid out equals the prize pool. A whole
field ranked against itself must lose exactly the rake, and lineups drawn from
the same distribution as a SAMPLE of a bigger contest must average the same.
"""
import numpy as np
import pytest

from src.api import portfolio_select
from src.api.lineup_stats import compute_lineup_field_stats_batch as stats
from src.api.lineup_stats import get_default_payout_structure, rank_value_tables, split_tied_payout

FEE = 10.0
RAKE = 0.15


def _contest(total):
    """Estimated payout table for a `total`-entry contest paying the top 20%."""
    paying = max(1, round(total * 0.2))
    return get_default_payout_structure('top_heavy', FEE * total * (1 - RAKE), paying, total), paying


def _scores(rng, n, sims):
    return rng.normal(120, 25, (n, sims))


def test_whole_field_against_itself_loses_exactly_the_rake():
    rng = np.random.default_rng(1)
    field = _scores(rng, 600, 300)
    field[1] = field[0]                      # a duplicated lineup splits its prizes
    field[7] = field[0]
    tiers, paying = _contest(600)
    res = stats(list(field), field, tiers, FEE, 600, paying, own_rows=np.arange(600))
    assert np.mean([r['ev_pct'] for r in res]) == pytest.approx(-RAKE * 100, abs=0.05)
    assert res[0]['ev_pct'] == res[1]['ev_pct'] == res[7]['ev_pct']


def test_complete_field_pays_first_once_and_splits_a_tie():
    field = np.array([[200.0], [100.0], [90.0], [80.0]])
    tiers = [{'rank_start': 1, 'rank_end': 1, 'payout': 30.0}, {'rank_start': 2, 'rank_end': 2, 'payout': 10.0}]
    res = stats(list(field), field, tiers, FEE, 4, 2, own_rows=[0, 1, 2, 3])
    assert [r['ev_pct'] for r in res] == [200.0, 0.0, -100.0, -100.0]
    field[1] = 200.0
    res = stats(list(field), field, tiers, FEE, 4, 2, own_rows=[0, 1, 2, 3])
    assert [r['ev_pct'] for r in res[:2]] == [100.0, 100.0]   # (30 + 10) / 2 = 20 on a 10 fee


@pytest.mark.parametrize('total', [100, 11_000, 100_000])
def test_sampled_field_pays_out_the_pool_on_average(total):
    """Candidates from the field's own distribution should average the rake,
    whether the contest is smaller or far bigger than the sample. A small
    sample and many runs keep the noise from the one huge first prize low."""
    rng = np.random.default_rng(2)
    field, cands = _scores(rng, 200, 4000), list(_scores(rng, 200, 4000))
    tiers, paying = _contest(total)
    res = stats(cands, field, tiers, FEE, total, paying)
    assert np.mean([r['ev_pct'] for r in res]) == pytest.approx(-RAKE * 100, abs=2.5)
    assert np.mean([r['itm_pct'] for r in res]) == pytest.approx(paying / total * 100, abs=1.0)


@pytest.mark.parametrize('n_sample,total', [(50, 10), (200, 5_000), (500, 40_000)])
def test_rank_tables_conserve_the_pool_exactly(n_sample, total):
    """Averaged over every possible number of sample lineups ahead, each contest
    rank is equally likely, so the average payout is pool / entries."""
    tiers, paying = _contest(total)
    tables = rank_value_tables(n_sample, total, tiers, FEE, paying)
    assert tables['ev'].mean() == pytest.approx(FEE * (1 - RAKE), rel=1e-3)
    assert tables['first'].mean() == pytest.approx(1 / total, rel=1e-3)


def test_first_place_is_reachable_in_a_contest_bigger_than_the_sample():
    rng = np.random.default_rng(3)
    field = _scores(rng, 1000, 400)
    unbeatable = [np.full(400, 1000.0)]
    tiers, paying = _contest(100_000)
    r = stats(unbeatable, field, tiers, FEE, 100_000, paying)[0]
    # Beating all 1,000 sampled lineups wins a 100,000-entry contest about 1% of the time.
    assert 2 <= r['rank1_count'] <= 7
    assert r['top1_pct'] > 99


def test_a_lineups_numbers_do_not_depend_on_the_other_candidates():
    rng = np.random.default_rng(4)
    field, cands = _scores(rng, 800, 300), list(_scores(rng, 40, 300))
    tiers, paying = _contest(5_000)
    alone = stats(cands[:1], field, tiers, FEE, 5_000, paying)[0]
    crowd = stats(cands, field, tiers, FEE, 5_000, paying)[0]
    assert alone == crowd


def test_portfolio_ranks_agree_with_lineup_numbers():
    rng = np.random.default_rng(5)
    field, cands = _scores(rng, 1500, 4000), list(_scores(rng, 60, 4000) + 10)
    tiers, paying = _contest(20_000)
    res, ranks = stats(cands, field, tiers, FEE, 20_000, paying, return_ranks=True)
    assert ranks.shape == (60, 4000)
    itm_from_ranks = (ranks <= paying).mean(axis=1) * 100
    assert itm_from_ranks == pytest.approx([r['itm_pct'] for r in res], abs=2.5)
    pay = portfolio_select.payouts_from_ranks(ranks, tiers)
    assert pay.mean() == pytest.approx(np.mean([(r['ev_pct'] / 100 + 1) * FEE for r in res]), rel=0.15)
    # Within one iteration a higher score never gets a worse place.
    order = np.argsort(-np.vstack(cands), axis=0)
    assert (np.diff(np.take_along_axis(ranks, order, axis=0), axis=0) >= 0).all()


def test_split_tied_payout():
    tiers = [{'rank_start': 1, 'rank_end': 1, 'payout': 30.0}, {'rank_start': 2, 'rank_end': 2, 'payout': 10.0}]
    assert split_tied_payout(tiers, 1, 1) == 30.0
    assert split_tied_payout(tiers, 1, 4) == 10.0      # 40 shared four ways
    assert split_tied_payout(tiers, 3, 2) == 0.0
    assert split_tied_payout(tiers, None, 1) is None
