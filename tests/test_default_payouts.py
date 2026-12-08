"""Tests for lineup_stats.get_default_payout_structure (the estimate used when
no real DK payout table exists). Pure arithmetic, no files."""
import pytest

from src.api.lineup_stats import get_default_payout_structure as payouts

SHAPES = ["extreme_top_heavy", "top_heavy", "flat", "something_else"]
# (field size, paid ranks): big GPP, mid, around the 100-rank join, tiny.
SIZES = [(150000, 35000), (50000, 12000), (1000, 230), (500, 101), (400, 96), (100, 20), (10, 3), (3, 1)]


def _total(table):
    return sum((t["rank_end"] - t["rank_start"] + 1) * t["payout"] for t in table)


@pytest.mark.parametrize("shape", SHAPES)
@pytest.mark.parametrize("field,paid", SIZES)
def test_pays_the_pool_contiguously_and_never_rises(shape, field, paid):
    pool = 5 * field * 0.85
    table = payouts(shape, pool, paid, field)
    # each tier is rounded to the cent, so allow half a cent per paid rank
    assert _total(table) == pytest.approx(pool, abs=0.005 * paid + 0.01)
    assert table[0]["rank_start"] == 1 and table[-1]["rank_end"] == paid
    for a, b in zip(table, table[1:]):
        assert b["rank_start"] == a["rank_end"] + 1
        assert b["payout"] <= a["payout"] + 0.01


def test_large_field_min_cash_and_shapes():
    pool = 5 * 50000 * 0.85
    top = {s: payouts(s, pool, 12000, 50000) for s in SHAPES[:3]}
    for table in top.values():
        assert 1.5 * 5 < table[-1]["payout"] < 2.0 * 5  # min cash, $5 entry
    assert top["extreme_top_heavy"][0]["payout"] > top["top_heavy"][0]["payout"] > top["flat"][0]["payout"]


def test_cash_splits_the_pool_across_the_top_half():
    pool = 5 * 100 * 0.85
    assert payouts("cash", pool, 40, 100) == [{"rank_start": 1, "rank_end": 50, "payout": 8.5}]
