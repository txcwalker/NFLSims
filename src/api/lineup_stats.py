"""Lineup-vs-field statistics: ITM%/Top1%/Top0.1%/EV% and the "range of
outcomes" percentile-finish histogram, ranked against a full simulated field
(not one random opponent -- see _compute_lineup_field_stats_batch's own
docstring for why that distinction matters).

Factored out of src/api/app.py (where /api/optimize and /api/optimize_showdown
still call these for freshly-generated lineups) so src/api/sim_replay_store.py
can reuse the exact same math for REAL submitted lineups ranked against a
REAL contest's rescored field, without a circular import back into app.py.
Pure functions -- no FastAPI/app-global dependencies, just numpy.
"""
import numpy as np


# Min cash as a share of the AVERAGE paid prize. At a 15% rake and ~24% of the
# field paid, 0.5 works out to ~1.8x the entry fee, close to a typical DK min cash.
MIN_CASH_SHARE = 0.5


def get_default_payout_structure(contest_type: str, prize_pool: float, paying_positions: int, total_entries: int) -> list:
    """Estimated payout table, used when no real DK table is available.

    Inputs:
        contest_type     -- 'extreme_top_heavy' | 'top_heavy' | 'flat' | 'cash' |
                            anything else (generic).
        prize_pool       -- total dollars to hand out (float).
        paying_positions -- how many finishing ranks are paid (int).
        total_entries    -- field size (int); only 'cash' uses it.
    Output:
        [{'rank_start', 'rank_end', 'payout'}] -- contiguous from rank 1,
        payouts never rising with rank, summing to prize_pool (to the cent
        rounding of each tier).
    Purpose:
        The per-rank weights below give each contest type its SHAPE at the top;
        every paid rank under them gets a flat min cash (MIN_CASH_SHARE of the
        average prize), and the top weights are scaled to hand out the rest.
        2026-12-07: the old version used the weights as literal shares of the
        pool and paid 0.08% of it to every other rank, which at 12,000 paid
        handed out ~10x the prize pool (EV/ROI read +1,000% and up).
    """
    if contest_type == 'cash':
        # 50/50 style: the top half splits the pool evenly.
        cutoff = max(1, int(total_entries * 0.50))
        return [{'rank_start': 1, 'rank_end': cutoff, 'payout': round(prize_pool / cutoff, 2)}]

    # (rank_start, rank_end, weight per rank)
    if contest_type == 'extreme_top_heavy':
        # Bat Flip style
        tiers = [
            (1, 1, 0.286), (2, 2, 0.086), (3, 3, 0.057), (4, 4, 0.029),
            (5, 5, 0.014), (6, 7, 0.0075), (8, 10, 0.0045), (11, 25, 0.003),
            (26, 50, 0.0015), (51, 100, 0.001)
        ]
    elif contest_type == 'top_heavy':
        # Rally Cap style
        tiers = [
            (1, 1, 0.200), (2, 2, 0.093), (3, 3, 0.047), (4, 4, 0.027),
            (5, 5, 0.013), (6, 6, 0.0093), (7, 7, 0.0067), (8, 8, 0.0053),
            (9, 10, 0.004), (11, 15, 0.0027), (16, 20, 0.002), (21, 50, 0.0013),
            (51, 100, 0.001)
        ]
    elif contest_type == 'flat':
        # Home Plate style
        tiers = [
            (1, 1, 0.107), (2, 2, 0.071), (3, 3, 0.057), (4, 4, 0.043),
            (5, 5, 0.029), (6, 6, 0.021), (7, 8, 0.017), (9, 11, 0.014),
            (12, 15, 0.011), (16, 20, 0.010), (21, 30, 0.0086), (31, 55, 0.0071),
            (56, 96, 0.005)
        ]
    else:
        tiers = [(1, 1, 0.200), (2, 10, 0.050), (11, 50, 0.010)]

    paying_positions = max(1, int(paying_positions))
    top = [(a, min(b, paying_positions), w) for a, b, w in tiers if a <= paying_positions]
    top_weight = sum((b - a + 1) * w for a, b, w in top)
    _, last_rank, last_weight = top[-1]
    rest = paying_positions - last_rank

    floor = 0.0
    if rest:
        floor = MIN_CASH_SHARE * prize_pool / paying_positions
        scale = (prize_pool - floor * rest) / top_weight
        if scale * last_weight < floor:
            # Few paid ranks below the shaped part: a flat min cash would out-pay
            # the tier above it, so continue that tier's amount instead.
            scale = prize_pool / (top_weight + last_weight * rest)
            floor = scale * last_weight
    else:
        scale = prize_pool / top_weight

    structure = [{'rank_start': a, 'rank_end': b, 'payout': round(w * scale, 2)} for a, b, w in top]
    if rest:
        structure.append({'rank_start': last_rank + 1, 'rank_end': paying_positions, 'payout': round(floor, 2)})
    return structure


def _tier_fields(tier):
    """(rank_start, rank_end, payout) from a tier dict or a pydantic tier object."""
    if isinstance(tier, dict):
        return tier['rank_start'], tier['rank_end'], tier['payout']
    return tier.rank_start, tier.rank_end, tier.payout


def _payout_by_rank(payout_structure: list, entry_fee: float, total_entries: int,
                    paying_positions: int, n_ranks: int) -> np.ndarray:
    """Dollar payout for ranks 1..n_ranks as an array (index 0 = 1st place).

    Inputs:  the contest's tier table (or empty, in which case 85% of the fees
             is split evenly over `paying_positions`), and the array length.
    Output:  float64 array of length n_ranks, 0 outside every tier.
    """
    pay = np.zeros(n_ranks)
    if payout_structure:
        for tier in payout_structure:
            start, end, amount = _tier_fields(tier)
            pay[max(int(start), 1) - 1:max(int(end), 0)] = amount
    else:
        paid = max(int(paying_positions), 1)
        pay[:paid] = entry_fee * total_entries * 0.85 / paid
    return pay


def split_tied_payout(payout_structure: list, rank, n_tied: int):
    """What each of `n_tied` entries sharing finishing place `rank` is paid.

    DraftKings pools the prizes for places rank .. rank+n_tied-1 and splits them
    evenly. Inputs: tier table, shared rank (int, 1 = first, or None), how many
    entries share it. Output: dollars each (float), or None if rank is unknown.
    """
    if rank is None:
        return None
    last = rank + max(int(n_tied), 1) - 1
    total = 0.0
    for tier in payout_structure:
        start, end, amount = _tier_fields(tier)
        total += amount * max(0, min(end, last) - max(start, rank) + 1)
    return total / (last - rank + 1)


def rank_value_tables(n_sample: int, total_entries: int, payout_structure: list, entry_fee: float,
                      paying_positions: int, rank_grid: int = 0) -> dict:
    """What it is worth to have exactly b sampled lineups ahead of you, b = 0..n_sample.

    Purpose:
        The optimizers rank a lineup against a SAMPLE of the field (K lineups)
        standing in for a contest with M = total_entries - 1 opponents. Seeing b
        of K ahead of you does not pin down your contest place: with 0 of 5,000
        ahead in a 100,000-entry contest you could still be anywhere in roughly
        the top 100. Treating the share ahead as unknown (uniform prior), the
        number of real opponents ahead is Beta-Binomial(M, b+1, K-b+1):

            P(x ahead | b) = C(x+b, x) * C(M-x+K-b, M-x) / C(M+K+1, M)

        Averaging over that gives the expected payout and finish odds for each b.
        It conserves money exactly: a lineup no better or worse than the field
        has every b equally likely, which makes every contest place equally
        likely. Rounding one scaled-up place instead (the old method) handed top
        prizes out several times in small contests and never in big ones.

    Inputs:
        n_sample, total_entries   -- K and the contest size (int).
        payout_structure          -- tier table (see _payout_by_rank).
        entry_fee, paying_positions -- contest numbers.
        rank_grid                 -- if > 0, also return 'ranks' (K+1, rank_grid):
            the place at evenly spaced quantiles, for drawing a concrete finish.
            Places worse than every threshold are all reported as the same one.
    Output:
        {'ev', 'itm', 'top1', 'top01', 'top10', 'first'}: float arrays of length
        K+1 ('ev' in dollars, the rest probabilities), plus 'ranks' if asked.
    """
    k, m = int(n_sample), max(int(total_entries) - 1, 0)
    thresholds = {
        'itm': max(int(paying_positions), 1),
        'top1': max(1, int(total_entries * 0.01)),
        'top01': max(1, int(total_entries * 0.001)),
        'top10': 10,
        'first': 1,
    }
    last_paid = max((int(_tier_fields(t)[1]) for t in payout_structure or []), default=0)
    # Nothing below this place changes any number, so don't compute past it.
    needed = min(m + 1, max(last_paid, *thresholds.values()))
    pay = _payout_by_rank(payout_structure, entry_fee, total_entries, paying_positions, needed)

    out = {name: np.zeros(k + 1) for name in ('ev', *thresholds)}
    ranks = np.full((k + 1, rank_grid), needed + 1, dtype=np.int32) if rank_grid else None
    quantiles = (np.arange(rank_grid) + 0.5) / rank_grid if rank_grid else None
    # log_fact[n] = ln(n!), so each binomial coefficient is a table lookup.
    log_fact = np.concatenate([[0.0], np.cumsum(np.log(np.arange(1, m + k + 2)))])
    log_total = log_fact[m + k + 1] - log_fact[m] - log_fact[k + 1]

    for b in range(k + 1):
        # Only the places with real probability: mean +/- 20 standard deviations.
        mean = m * (b + 1) / (k + 2)
        sd = np.sqrt(m * (b + 1) * (k - b + 1) * (k + 2 + m) / ((k + 2) ** 2 * (k + 3)))
        lo = max(0, int(mean - 20 * sd - 20))
        if lo >= needed:
            break                      # this b, and every worse one, wins nothing
        hi = min(needed, int(mean + 20 * sd + 20))
        x = np.arange(lo, hi)
        pmf = np.exp(log_fact[x + b] - log_fact[x] - log_fact[b]
                     + log_fact[m - x + k - b] - log_fact[m - x] - log_fact[k - b] - log_total)
        cum = np.cumsum(pmf)
        out['ev'][b] = pmf @ pay[lo:hi]
        for name, place in thresholds.items():
            n_inside = min(place, hi) - lo
            out[name][b] = cum[n_inside - 1] if n_inside > 0 else 0.0
        if rank_grid:
            ranks[b] = np.minimum(lo + np.searchsorted(cum, quantiles) + 1, needed + 1)
    if rank_grid:
        out['ranks'] = ranks
    return out


def compute_lineup_field_stats_batch(
    lineup_draws_list: list,
    field_matrix: np.ndarray,
    payout_structure: list,
    entry_fee: float,
    total_entries: int,
    paying_positions: int,
    n_bins: int = 40,
    return_ranks: bool = False,
    own_rows=None,
    return_payouts: bool = False,
    draw_seed: int = 0,
):
    """Score every lineup against the whole field, iteration by iteration.

    `field_matrix` is (n_field, n_sims): each field lineup's score in each
    iteration, drawn from the same game environment as the lineup's own draws.
    So iteration i is one self-contained run: a hot game lifts a lineup AND the
    field together, which a fixed cutoff or a single random opponent would miss.

    Each lineup is ranked against the field ONLY -- never against the other
    lineups in the same call, so its numbers don't change with what else was
    generated. Ties split the places they cover, as DraftKings does.

    Two kinds of field:
        own_rows is None  -- the field is a SAMPLE of a `total_entries` contest
            (optimizers). Places come from rank_value_tables' estimate of where
            "b of K ahead" lands in the full contest.
        own_rows given    -- the field IS the contest and lineup j is row
            own_rows[j] of it (Sim Replays). Places are exact, and the lineup is
            not counted as its own opponent.

    Output: one dict per lineup (same order): ITM%/Top1%/Top0.1%/EV%, score
    percentiles, expected 1st / top-10 counts and the finish-percentile
    histogram for the "range of outcomes" chart.

    `return_payouts=True` (Bankroll luck range): adds an (n_lineups, n_sims)
    array of dollars won in each iteration, to measure how widely results swing.
    Exact fields split ties; sampled fields use the same concrete drawn place as
    `return_ranks`, so one iteration can win a top prize or nothing.

    `return_ranks=True` (portfolio builder): returns `(results, ranks)`, an
    (n_lineups, n_sims) int32 matrix of a concrete finishing place per
    iteration. For a sampled field it is drawn from the same distribution as the
    numbers above, with ONE draw per iteration shared by all lineups, so a
    higher score never gets a worse place; places past every paying/threshold
    line are all reported as the same number.
    """
    n_field, n_sims = field_matrix.shape
    n_lineups = len(lineup_draws_list)
    lineup_matrix = np.vstack(lineup_draws_list)  # float64, used for p50/p95/etc

    # One row per iteration, rounded identically on both sides so that equal
    # lineups compare equal (DK points never need more than 2 decimals).
    field_rows = np.round(np.ascontiguousarray(field_matrix.T, dtype=np.float32), 2)
    lineup_rows = np.round(np.ascontiguousarray(lineup_matrix.T, dtype=np.float32), 2)
    field_rows.sort(axis=1)
    above = np.empty((n_lineups, n_sims), dtype=np.int32)   # field lineups strictly ahead
    tied = np.empty((n_lineups, n_sims), dtype=np.int32)    # field lineups level with it
    for i in range(n_sims):
        below_or_level = np.searchsorted(field_rows[i], lineup_rows[i], side='right')
        above[:, i] = n_field - below_or_level
        tied[:, i] = below_or_level - np.searchsorted(field_rows[i], lineup_rows[i], side='left')
    del field_rows, lineup_rows

    if own_rows is not None:
        tied -= 1                      # the lineup found itself
        n_opponents = n_field - 1
        places = np.arange(1, n_field + 1)
        tables = {
            'ev': _payout_by_rank(payout_structure, entry_fee, total_entries, paying_positions, n_field),
            'itm': places <= max(int(paying_positions), 1),
            'top1': places <= max(1, int(total_entries * 0.01)),
            'top01': places <= max(1, int(total_entries * 0.001)),
            'top10': places <= 10,
            'first': places <= 1,
        }
    else:
        n_opponents = n_field
        tables = rank_value_tables(n_field, total_entries, payout_structure, entry_fee,
                                   paying_positions, rank_grid=512 if return_ranks or return_payouts else 0)

    # Running totals, so "average over the places a tie covers" is one subtraction.
    cumulative = {name: np.concatenate([[0.0], np.cumsum(tables[name], dtype=np.float64)])
                  for name in ('ev', 'itm', 'top1', 'top01', 'top10', 'first')}
    cash_percentile = round((1 - paying_positions / max(total_entries, 1)) * 100, 2)

    results = []
    payouts = np.zeros((n_lineups, n_sims), dtype=np.float32) if return_payouts else None
    if return_payouts and own_rows is None:
        # A different `draw_seed` per contest keeps one contest's field-sampling
        # luck independent of another's when their payouts are added up.
        draw = np.random.default_rng(draw_seed).integers(0, tables['ranks'].shape[1], n_sims)
        by_place = _payout_by_rank(payout_structure, entry_fee, total_entries, paying_positions,
                                   max(int(total_entries), int(tables['ranks'].max())))
    for j in range(n_lineups):
        lineup_draws = lineup_matrix[j]
        start, stop = above[j], above[j] + tied[j] + 1
        per_run = {name: (c[stop] - c[start]) / (stop - start) for name, c in cumulative.items()}
        # % of the field this lineup beats in that same iteration (a tie is half).
        percentile = (n_opponents - above[j] - tied[j] / 2.0) / max(n_opponents, 1) * 100.0

        if return_payouts:
            payouts[j] = (per_run['ev'] if own_rows is not None
                          else by_place[tables['ranks'][above[j] + tied[j] // 2, draw] - 1])

        ev_dollars = float(np.mean(per_run['ev']))
        counts, edges = np.histogram(percentile, bins=n_bins, range=(0, 100))

        results.append({
            'itm_pct':    round(float(np.mean(per_run['itm'])) * 100, 2),
            'top1_pct':   round(float(np.mean(per_run['top1'])) * 100, 2),
            'top01_pct':  round(float(np.mean(per_run['top01'])) * 100, 2),
            'ev_pct':     round(((ev_dollars / max(entry_fee, 1e-9)) - 1) * 100, 2),
            'lineup_p50': round(float(np.percentile(lineup_draws, 50)), 2),
            'lineup_p75': round(float(np.percentile(lineup_draws, 75)), 2),
            'lineup_p95': round(float(np.percentile(lineup_draws, 95)), 2),
            'lineup_std': round(float(np.std(lineup_draws)), 2),
            'cash_percentile': cash_percentile,
            'score_min': round(float(np.min(lineup_draws)), 2),
            'score_max': round(float(np.max(lineup_draws)), 2),
            'score_mean': round(float(np.mean(lineup_draws)), 2),
            'rank1_count': int(round(float(np.sum(per_run['first'])))),
            'rank_top10_count': int(round(float(np.sum(per_run['top10'])))),
            'n_field': n_field,
            'histogram': {
                'bin_edges': [round(float(e), 2) for e in edges],
                'counts': [int(c) for c in counts],
                'n_sims': n_sims,
            },
        })

    if return_payouts:
        return results, payouts
    if not return_ranks:
        return results
    middle = above + tied // 2
    if own_rows is not None:
        return results, (middle + 1).astype(np.int32)
    draw = np.random.default_rng(0).integers(0, tables['ranks'].shape[1], n_sims)
    return results, tables['ranks'][middle, draw[None, :]]
