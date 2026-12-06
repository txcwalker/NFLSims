"""Showdown ownership normalizer: sums (CPT 100 / FLEX 500) and the
per-player rule FLEX + CPT <= 100."""
from src.ownership.normalize import normalize_showdown_ownership


def _pool(raw_flex, raw_cpt):
    return [dict(salary=5000, ownership_pct=f, cpt_ownership_pct=c) for f, c in zip(raw_flex, raw_cpt)]


def test_small_pool_caps_and_sums():
    ps = _pool([62, 62, 40, 30, 20, 10, 5, 2], [20, 15, 10, 5, 5, 3, 1, 1])
    for p in ps:
        p.pop('x', None)
    normalize_showdown_ownership(ps, set(), set())
    assert abs(sum(p['ownership_pct'] for p in ps) - 500) < 1.0
    assert abs(sum(p['cpt_ownership_pct'] for p in ps) - 100) < 1.0
    for p in ps:
        assert p['ownership_pct'] + p['cpt_ownership_pct'] <= 100.15


def test_locked_value_untouched():
    ps = _pool([62, 62, 40, 30, 20, 10, 5, 2], [20, 15, 10, 5, 5, 3, 1, 1])
    normalize_showdown_ownership(ps, {7}, set())
    assert ps[7]['ownership_pct'] == 2
    assert abs(sum(p['ownership_pct'] for p in ps) - 500) < 1.0
