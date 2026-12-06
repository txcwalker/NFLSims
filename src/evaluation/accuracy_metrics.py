"""Pure metric functions for the sim accuracy scorecard (no I/O).

Inputs : numpy arrays / pandas frames passed in by scripts/evaluation/sim_accuracy_scorecard.py (projection vs actual).
Outputs: floats / small dicts -- every function is deterministic given its inputs (bootstrap takes a seed).
Purpose: one tested home for the arithmetic the scorecard reports, so a script edit cannot silently change a definition.
         Tests: tests/test_accuracy_metrics.py (hand-computed small cases).
"""
import numpy as np


def corr(x, y):
    """Pearson r of two equal-length arrays. Returns nan when n < 3 or either side is constant."""
    x, y = np.asarray(x, float), np.asarray(y, float)
    if len(x) < 3 or np.std(x) == 0 or np.std(y) == 0:
        return float("nan")
    return float(np.corrcoef(x, y)[0, 1])


def mae(pred, actual):
    """Mean absolute error of pred vs actual."""
    return float(np.mean(np.abs(np.asarray(pred, float) - np.asarray(actual, float))))


def bias(pred, actual):
    """Mean signed error, pred - actual (positive = over-projects)."""
    return float(np.mean(np.asarray(pred, float) - np.asarray(actual, float)))


def topk_hit(pred, actual, k):
    """Share of the k largest predictions that are also among the k largest actuals (ties broken by position).
    Returns nan when fewer than k+1 items. Chance level is k / n."""
    pred, actual = np.asarray(pred, float), np.asarray(actual, float)
    if len(pred) <= k:
        return float("nan")
    top_p = set(np.argsort(-pred, kind="stable")[:k])
    top_a = set(np.argsort(-actual, kind="stable")[:k])
    return len(top_p & top_a) / k


def paired_bootstrap(fn, a_pred, b_pred, actual, n_boot=1000, seed=0, groups=None):
    """Paired bootstrap of fn(a_pred, actual) - fn(b_pred, actual).

    fn(pred, actual) -> float (e.g. corr, mae). Resamples rows (or whole groups when `groups` is given, e.g. weeks, which
    respects within-week dependence) with replacement. Returns (point_diff, se, share_of_resamples_with_diff>0)."""
    a_pred, b_pred, actual = (np.asarray(v, float) for v in (a_pred, b_pred, actual))
    rng = np.random.default_rng(seed)
    point = fn(a_pred, actual) - fn(b_pred, actual)
    if groups is None:
        idx_sets = [np.arange(len(actual))]
        pick = lambda: rng.integers(0, len(actual), len(actual))
    else:
        groups = np.asarray(groups)
        idx_sets = [np.where(groups == g)[0] for g in np.unique(groups)]
        pick = lambda: np.concatenate([idx_sets[i] for i in rng.integers(0, len(idx_sets), len(idx_sets))])
    diffs = []
    for _ in range(n_boot):
        ix = pick()
        d = fn(a_pred[ix], actual[ix]) - fn(b_pred[ix], actual[ix])
        if not np.isnan(d):
            diffs.append(d)
    diffs = np.array(diffs)
    return point, float(diffs.std()), float((diffs > 0).mean())


def trailing_mean(history, n=None):
    """Mean of the last n entries of `history` (oldest -> newest); all entries when n is None. nan when empty."""
    h = list(history)[-n:] if n else list(history)
    return float(np.mean(h)) if h else float("nan")


def fit_line(x, y):
    """Least-squares y = a + b*x. Returns (a, b)."""
    b, a = np.polyfit(np.asarray(x, float), np.asarray(y, float), 1)
    return float(a), float(b)
