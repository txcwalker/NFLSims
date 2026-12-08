"""Step 3 of the optimizer flow: choose a portfolio from a scored lineup pool
and grade it as a portfolio.

Inputs come from lineup_stats.compute_lineup_field_stats_batch(return_ranks=True):
an (n_lineups, n_sims) matrix of each lineup's implied contest rank in every
simulated iteration. Everything here is pure numpy -- no FastAPI/app globals.

Why portfolio-level selection is not just "top N by EV": EV is additive, so
ranking by EV and taking N is already EV-optimal -- but a GPP portfolio is
judged by whether SOME lineup hits the top of the field. Two lineups that win
in the same iterations add nothing to each other. 'top1' / 'top01' / 'itm'
therefore select greedily by MARGINAL coverage: each pick is the lineup that
newly hits the most iterations the portfolio hasn't already hit. 'ev' is the
plain additive ranking. Exposure caps and min-unique apply to every objective.
"""
import numpy as np

OBJECTIVES = ('top1', 'top01', 'itm', 'ev')


def payouts_from_ranks(implied_ranks: np.ndarray, payout_structure: list) -> np.ndarray:
    """Inputs: implied_ranks (L, S) int ranks (1 = first); payout_structure --
    list of {'rank_start','rank_end','payout'} dicts. Output: (L, S) float32
    dollar payout per lineup per iteration (0 outside every tier).
    Purpose: vectorised tier lookup (searchsorted on tier starts) so 1000
    lineups x 10k iterations doesn't need a Python loop per tier."""
    out = np.zeros(implied_ranks.shape, dtype=np.float32)
    if not payout_structure:
        return out
    tiers = sorted(((t['rank_start'], t['rank_end'], t['payout']) for t in payout_structure))
    starts = np.array([t[0] for t in tiers])
    ends = np.array([t[1] for t in tiers])
    pays = np.array([t[2] for t in tiers], dtype=np.float32)
    idx = np.searchsorted(starts, implied_ranks, side='right') - 1
    ok = (idx >= 0) & (implied_ranks <= ends[np.clip(idx, 0, None)])
    out[ok] = pays[idx[ok]]
    return out


def _hit_matrix(implied_ranks, objective, total_entries, paying_positions):
    """(L, S) float32 0/1: did the lineup reach this objective's target in that iteration."""
    if objective == 'top01':
        thresh = max(1, int(total_entries * 0.001))
    elif objective == 'itm':
        thresh = max(1, int(paying_positions))
    else:  # top1
        thresh = max(1, int(total_entries * 0.01))
    return (implied_ranks <= thresh).astype(np.float32)


def select_portfolio(implied_ranks, payouts, cpt_idx, flex_idx, n_players, n_select,
                     objective, total_entries, paying_positions,
                     max_exposure=1.0, cpt_max_exposure=1.0, min_unique=1,
                     exposure_caps=None, lineup_size=6, eligible=None):
    """Greedy portfolio pick.

    Inputs:  implied_ranks (L, S); payouts (L, S) from payouts_from_ranks;
             cpt_idx (L,) captain pool index per lineup; flex_idx (L, 5);
             n_players pool size; n_select how many to pick; objective in
             OBJECTIVES; contest size/paying spots; max_exposure /
             cpt_max_exposure as fractions of n_select; min_unique = fewest
             players (of `lineup_size`) a new lineup must differ by from EVERY
             chosen one. Classic (no captain): cpt_idx=None, flex_idx = all 9
             players per lineup, lineup_size=9, and `exposure_caps` = per-player
             fraction (n_players,) built from the per-position caps.
    Output:  list of lineup indices in pick order (may be shorter than
             n_select if the constraints run out of legal candidates).
    Purpose: coverage-greedy for top1/top01/itm (ties and leftovers broken by
             EV), plain EV ranking for 'ev', all under exposure/min-unique."""
    L, S = implied_ranks.shape
    n_select = min(n_select, L)
    ev = payouts.mean(axis=1)
    member = np.zeros((L, n_players), dtype=np.int8)
    cptm = np.zeros((L, n_players), dtype=np.int8) if cpt_idx is not None else None
    for i in range(L):
        member[i, flex_idx[i]] = 1
        if cpt_idx is not None:
            member[i, cpt_idx[i]] = 1
            cptm[i, cpt_idx[i]] = 1
    if exposure_caps is not None:
        cap_any = np.maximum(1, np.ceil(np.asarray(exposure_caps) * n_select - 1e-9)).astype(np.int32)
    else:
        cap_any = max(1, int(np.ceil(max_exposure * n_select - 1e-9)))
    cap_cpt = max(1, int(np.ceil(cpt_max_exposure * n_select - 1e-9)))
    max_overlap = lineup_size - max(1, int(min_unique))

    coverage = objective in ('top1', 'top01', 'itm')
    hits = _hit_matrix(implied_ranks, objective, total_entries, paying_positions) if coverage else None
    covered = np.zeros(S, dtype=np.float32)
    # EV tie-break scaled to be strictly smaller than one iteration of gain.
    ev_scale = 0.5 / max(float(np.abs(ev).max()), 1e-9)

    chosen, taken = [], np.zeros(L, dtype=bool)
    cnt_any = np.zeros(n_players, dtype=np.int32)
    cnt_cpt = np.zeros(n_players, dtype=np.int32)
    ov_max = np.zeros(L, dtype=np.int16)
    for _ in range(n_select):
        if coverage:
            score = hits @ (1.0 - covered) + ev * ev_scale
        else:
            score = ev.astype(np.float64).copy()
        feasible = ~taken
        if eligible is not None:          # dupe / ownership limits: never pick an ineligible lineup
            feasible &= np.asarray(eligible, dtype=bool)
        feasible &= (member @ (cnt_any >= cap_any).astype(np.int8)) == 0
        if cptm is not None:
            feasible &= (cptm @ (cnt_cpt >= cap_cpt).astype(np.int8)) == 0
        if chosen:
            feasible &= ov_max <= max_overlap
        if not feasible.any():
            break
        j = int(np.argmax(np.where(feasible, score, -np.inf)))
        chosen.append(j)
        taken[j] = True
        cnt_any += member[j]
        if cptm is not None:
            cnt_cpt += cptm[j]
        ov_max = np.maximum(ov_max, (member @ member[j]).astype(np.int16))
        if coverage:
            covered = np.maximum(covered, hits[j])
    return chosen


def grade_portfolio(implied_ranks, payouts, chosen, entry_fee, total_entries, paying_positions):
    """Inputs: the same matrices, `chosen` indices, contest numbers.
    Output: dict of portfolio-level outcomes over the simulated iterations.
    Purpose: answers "how does this SET do" -- chance at least one lineup lands
    top 1% / 0.1% / wins / cashes, expected ROI on the whole spend, chance the
    portfolio profits, and the ROI spread (p10/p50/p90)."""
    if not chosen:
        return {}
    r = implied_ranks[chosen]
    pay = payouts[chosen]
    n = len(chosen)
    spend = n * float(entry_fee)
    total = pay.sum(axis=0)                 # (S,) portfolio $ per iteration
    roi = total / max(spend, 1e-9) - 1.0
    top1 = max(1, int(total_entries * 0.01))
    top01 = max(1, int(total_entries * 0.001))
    return {
        'n_lineups': n,
        'spend': round(spend, 2),
        'expected_payout': round(float(total.mean()), 2),
        'expected_roi_pct': round(float(roi.mean()) * 100, 2),
        'p_profit_pct': round(float((total > spend).mean()) * 100, 2),
        'p_any_top1_pct': round(float((r <= top1).any(axis=0).mean()) * 100, 2),
        'p_any_top01_pct': round(float((r <= top01).any(axis=0).mean()) * 100, 2),
        'p_any_first_pct': round(float((r <= 1).any(axis=0).mean()) * 100, 3),
        'p_any_itm_pct': round(float((r <= paying_positions).any(axis=0).mean()) * 100, 2),
        'avg_lineups_itm': round(float((r <= paying_positions).sum(axis=0).mean()), 2),
        'roi_p10_pct': round(float(np.percentile(roi, 10)) * 100, 1),
        'roi_p50_pct': round(float(np.percentile(roi, 50)) * 100, 1),
        'roi_p90_pct': round(float(np.percentile(roi, 90)) * 100, 1),
    }
