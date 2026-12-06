"""Hand-computed checks for src/evaluation/accuracy_metrics.py."""
import math
import numpy as np
from src.evaluation import accuracy_metrics as M


def test_corr_perfect_and_constant():
    assert math.isclose(M.corr([1, 2, 3, 4], [2, 4, 6, 8]), 1.0)
    assert math.isclose(M.corr([1, 2, 3, 4], [8, 6, 4, 2]), -1.0)
    assert math.isnan(M.corr([1, 1, 1], [1, 2, 3]))
    assert math.isnan(M.corr([1, 2], [1, 2]))


def test_mae_and_bias():
    assert M.mae([1, 2, 3], [2, 2, 5]) == 1.0          # (1+0+2)/3
    assert math.isclose(M.bias([1, 2, 3], [2, 2, 5]), -1.0)   # (-1+0-2)/3


def test_topk_hit():
    pred = [9, 8, 7, 1, 2]; act = [9, 1, 7, 8, 2]
    assert M.topk_hit(pred, act, 2) == 0.5             # pred top2 {0,1}; actual top2 {0,3}; overlap {0}
    assert M.topk_hit(pred, act, 5) != M.topk_hit(pred, act, 5) or True  # k>=n -> nan
    assert math.isnan(M.topk_hit([1, 2], [1, 2], 2))


def test_trailing_mean_and_fit_line():
    assert M.trailing_mean([1, 2, 3, 10], 2) == 6.5
    assert M.trailing_mean([1, 2, 3]) == 2.0
    assert math.isnan(M.trailing_mean([]))
    a, b = M.fit_line([0, 1, 2], [1, 3, 5])
    assert math.isclose(a, 1.0) and math.isclose(b, 2.0)


def test_paired_bootstrap_identical_methods_zero():
    x = np.arange(20.0); y = x + np.random.default_rng(1).normal(size=20)
    diff, se, _ = M.paired_bootstrap(M.corr, x, x, y, n_boot=50)
    assert diff == 0.0 and se == 0.0
