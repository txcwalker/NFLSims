"""Phase 5: what a Showdown lineup NEEDS to win, and what usually sinks it.

Inputs : the same independent score draws the tipping-point engine uses (src/api/lineup_conditions.draw_slate), one unforced
         optimum per draw (OPT_d), and a lineup = (captain index, five flex indices) into the pool.
Outputs: lineup_needs(...) -> dict with the lineup's baseline odds, a per-player 'needs' table, ranked 'ways to win' and
         'ways to bust' (greedy rules over the draws) and a thinness read; describe(...) turns it into plain-English lines.
Purpose: Cam's original question -- "what needs to go right or wrong for this lineup to cash / win / finish top 1%" -- answered
         from the same slate model as the tipping points, with no contest field needed:
           * the lineup's score on a draw is 1.5 x CPT + the five FLEX scores;
           * it has a STRONG night ('win' in the code) when it reaches the real top-5% line, 0.85 x that draw's unforced optimum
             (Phase 0, 104 contests, flat across field sizes). The top-1% line (0.915), top-0.1% (0.96) and cash line (0.77) are
             reported as probabilities only: at 10,000 draws a typical lineup reaches the top-1% line on well under 100 of them,
             too few to find rules (Phase 5 validation measured this);
           * it BUSTS the draw when it falls under the cash line.
         Conditions are on a player's OWN raw score (never on game result): "X scores 17+", "Y scores under 6". A rule is up to
         two such conditions joined by AND; ways-to-win are picked greedily so each new rule covers winning draws the previous
         ones did not (set cover), and only rules whose win rate is clearly above the lineup's base win rate are kept.
Limits : draws are INDEPENDENT between players (no QB-receiver correlation), so a rule can never be "the stack goes off"; it can
         only be "both of them score big", whose probability is the product. Real stacks make joint conditions likelier than
         shown. Win/bust lines are score ratios, not the lineup's rank in a real field. Too few winning draws (< MIN_WINS)
         makes the rules unreliable and is flagged in the output.
"""
from concurrent.futures import ProcessPoolExecutor
from itertools import combinations
from typing import Dict, List, Optional, Sequence

import numpy as np

from src.api.showdown_forced_solver import best_lineup

LINES = {"top01": 0.96, "top1": 0.915, "top5": 0.85, "cash": 0.77}   # share of the unforced optimum: Phase 0 real score lines (hindsight shares)
WIN_LEVELS = (0.5, 0.7, 0.8, 0.9, 0.95)                             # a "big game" = at/above this quantile of the player's own draws
BUST_LEVELS = (0.05, 0.1, 0.2, 0.3, 0.5)                            # a "flop" = at/below this quantile
TARGET_COVERAGE = 0.70                                     # stop adding ways-to-win once this share of winning draws is covered
MAX_RULES = 5
MIN_WINS = 100                                             # fewer winning draws than this: flag the rules as unreliable
SOLVE_CHUNK = 250
MIN_RULE_DRAWS = 50                                        # a rule must match at least this many draws
MIN_Z = 3.5                                                # ... and beat the base rate by this many binomial standard errors


# ---------------------------------------------------------------------------------------------------------------------
# Slate-level pieces (computed once per slate, shared by every lineup)
# ---------------------------------------------------------------------------------------------------------------------
def _opt_chunk(args):
    """Worker: unforced optimum for a block of draws. Inputs (salaries, teams, draws[k, n]). Output: float array [k]."""
    sal, teams, block = args
    return np.array([best_lineup(sal, row, teams)[0] or 0.0 for row in block])


def optimal_totals(salaries: Sequence[float], teams: Sequence[str], draws: np.ndarray, workers: int = 1) -> np.ndarray:
    """Unforced best-lineup total for every draw. Inputs: salaries/teams of the pool, draws [n_draw, n]. Output: float [n_draw].
    Cost is one branch-and-bound solve per draw (about 1 ms at 50 players); workers>1 splits the draws across processes."""
    sal = np.asarray(salaries, float); teams = list(teams)
    blocks = [(sal, teams, draws[i:i + SOLVE_CHUNK]) for i in range(0, len(draws), SOLVE_CHUNK)]
    if workers > 1 and len(blocks) > 1:
        with ProcessPoolExecutor(max_workers=workers) as ex:
            return np.concatenate(list(ex.map(_opt_chunk, blocks)))
    return np.concatenate([_opt_chunk(b) for b in blocks])


def lineup_score(draws: np.ndarray, cpt: int, flex: Sequence[int]) -> np.ndarray:
    """Lineup points on every draw: 1.5 x captain + five flex. Output: float [n_draw]."""
    return 1.5 * draws[:, cpt] + draws[:, list(flex)].sum(axis=1)


def outcome_flags(score: np.ndarray, opt: np.ndarray) -> Dict[str, np.ndarray]:
    """Boolean arrays [n_draw]: top1 (reaches the top-1% line), top01, win = the top-5% line ('strong night': the target the rules
    are built on, because the top-1% line is hit by too few draws for a lineup-specific rule search), cash (reaches the cash line),
    bust (does not cash), near_opt."""
    r = np.divide(score, opt, out=np.zeros_like(score), where=opt > 0)
    return {"win": r >= LINES["top5"], "top1": r >= LINES["top1"], "top01": r >= LINES["top01"], "cash": r >= LINES["cash"],
            "bust": r < LINES["cash"], "near_opt": r >= 0.98}


# ---------------------------------------------------------------------------------------------------------------------
# Rules
# ---------------------------------------------------------------------------------------------------------------------
def _atoms(draws: np.ndarray, members: List[int], kind: str):
    """Candidate single conditions. Output: list of dict(player=member position 0..5, idx=pool index, op='>=' or '<=', level,
    cut=points, mask=bool[n_draw]). kind 'win' -> big games ('>=' at the WIN_LEVELS quantiles); 'bust' -> flops ('<=' at BUST_LEVELS)."""
    out = []
    for pos, idx in enumerate(members):
        x = draws[:, idx]
        for lv in (WIN_LEVELS if kind == "win" else BUST_LEVELS):
            cut = float(np.quantile(x, lv))
            mask = x >= cut if kind == "win" else x <= cut
            out.append(dict(player=pos, idx=idx, op=">=" if kind == "win" else "<=", level=lv, cut=cut, mask=mask))
    return out


def _required_precision(base: float) -> float:
    """How much better than the base rate a rule must be to be shown: double it, but never ask for more than halfway to 100%."""
    return min(2.0 * base, base + 0.5 * (1.0 - base))


def greedy_rules(draws: np.ndarray, members: List[int], target: np.ndarray, kind: str,
                 coverage: float = TARGET_COVERAGE, max_rules: int = MAX_RULES) -> dict:
    """Greedy set cover over the draws where `target` is True. Inputs: draws, lineup member pool indices (captain first),
    target = boolean [n_draw] (win or bust), kind 'win'|'bust'. Output: {'base', 'rules': [...], 'covered', 'n_target'}.
    Each rule is one or two atoms (different players) joined by AND; a rule is eligible if its precision P(target | rule) clears
    _required_precision(base) and it matches at least MIN_RULE_DRAWS draws and clears MIN_Z standard errors above the base rate. Each step takes the eligible rule with the highest
    (newly covered target draws x its precision), so a loose rule that merely covers a lot loses to a sharp one; stops at `coverage` of all target draws or `max_rules`."""
    n_t = int(target.sum()); n = len(target); base = n_t / n if n else 0.0
    res = dict(base=base, n_target=n_t, rules=[], covered=0.0)
    if n_t == 0:
        return res
    atoms = _atoms(draws, members, kind)
    cands = [(a,) for a in atoms] + [(a, b) for a, b in combinations(atoms, 2) if a["player"] != b["player"]]
    masks = [np.logical_and.reduce([c["mask"] for c in cand]) for cand in cands]
    need = _required_precision(base)
    elig = []
    for cand, m in zip(cands, masks):
        k = int(m.sum())
        if k < MIN_RULE_DRAWS:
            continue
        prec = float((m & target).sum()) / k
        z = (prec - base) / np.sqrt(max(base * (1.0 - base), 1e-9) / k)      # ~700 candidate rules are tried: demand a high z
        if prec >= need and z >= MIN_Z:
            elig.append((cand, m, prec))
    covered = np.zeros(n, bool)
    for _ in range(max_rules):
        best, best_new, best_gain = None, 0, 0.0
        for cand, m, prec in elig:
            new = int((m & target & ~covered).sum())
            gain = new * prec                                   # reward newly covered draws, penalise loose rules
            if gain > best_gain:
                best, best_new, best_gain = (cand, m, prec), new, gain
        if best is None or best_new < max(5, 0.02 * n_t):
            break
        cand, m, prec = best
        covered |= m & target
        without = float(target[~m].mean()) if (~m).any() else None      # target rate on the draws the rule does NOT match
        res["rules"].append(dict(
            conditions=[dict(player=a["player"], idx=a["idx"], op=a["op"], cut=round(a["cut"], 1), level=a["level"]) for a in cand],
            p_rule=float(m.mean()), precision=prec, precision_without=without, lift=prec / base if base > 0 else None,
            covers=float((m & target).sum() / n_t), new_covers=float(best_new / n_t)))
        if covered.sum() / n_t >= coverage:
            break
    res["covered"] = float(covered.sum() / n_t)
    return res


def per_player_needs(draws: np.ndarray, members: List[int], win: np.ndarray, bust: np.ndarray) -> List[dict]:
    """One row per lineup member (captain first). Output keys: player (0..5), idx, mean, median_all, median_in_wins,
    median_in_busts, win_cut (80% of winning draws have him at/above it), p_win_cut (chance he gets there),
    win_given_cut (win rate when he does) and lift, bust_cut (80% of busting draws have him at/below it), p_bust_cut, bust_given_cut."""
    rows = []
    for pos, idx in enumerate(members):
        x = draws[:, idx]
        r = dict(player=pos, idx=idx, mean=float(x.mean()), median_all=float(np.median(x)))
        if win.any():
            cut = float(np.quantile(x[win], 0.20)); m = x >= cut
            r.update(median_in_wins=float(np.median(x[win])), win_cut=cut, p_win_cut=float(m.mean()),
                     win_given_cut=float(win[m].mean()) if m.any() else None,
                     lift=(float(win[m].mean()) / float(win.mean())) if m.any() else None)
        if bust.any():
            cut = float(np.quantile(x[bust], 0.80)); m = x <= cut
            r.update(median_in_busts=float(np.median(x[bust])), bust_cut=cut, p_bust_cut=float(m.mean()),
                     bust_given_cut=float(bust[m].mean()) if m.any() else None)
        rows.append(r)
    return rows


def lineup_needs(draws: np.ndarray, opt: np.ndarray, cpt: int, flex: Sequence[int]) -> dict:
    """The Phase 5 answer for one lineup. Inputs: draws [n_draw, n], opt [n_draw] from optimal_totals(), cpt index, five flex
    indices (pool indices). Output: dict(baseline, players, win_rules, bust_rules, thin) -- see the module docstring.
    thin = {'wins', 'reliable', 'pieces_median'} where pieces_median is the median number of the six lineup players at/above
    their own 75th-percentile score on winning draws (a lineup that needs 5 of 6 pieces to boom is thin)."""
    members = [int(cpt)] + [int(f) for f in flex]
    sc = lineup_score(draws, cpt, flex); f = outcome_flags(sc, opt)
    base = {k: float(v.mean()) for k, v in f.items()}
    base["mean_score"] = float(sc.mean())
    base["mean_opt"] = float(opt.mean())
    win, bust = f["win"], f["bust"]
    q75 = np.array([np.quantile(draws[:, i], 0.75) for i in members])
    big = (draws[:, members] >= q75).sum(axis=1)
    thin = dict(wins=int(win.sum()), reliable=bool(win.sum() >= MIN_WINS),
                pieces_median=float(np.median(big[win])) if win.any() else None,
                pieces_median_all=float(np.median(big)))
    return dict(baseline=base, players=per_player_needs(draws, members, win, bust), members=members,
                win_rules=greedy_rules(draws, members, win, "win"), bust_rules=greedy_rules(draws, members, bust, "bust"), thin=thin)


# ---------------------------------------------------------------------------------------------------------------------
# Plain English
# ---------------------------------------------------------------------------------------------------------------------
def _slot_name(pos: int, names: Sequence[str]) -> str:
    return ("CPT " if pos == 0 else "") + names[pos]


def _cond_text(c: dict, names: Sequence[str]) -> str:
    """'CPT Name scores 17+' / 'Name scores under 6' (raw points; the captain's 1.5x is NOT applied to the cut)."""
    who = _slot_name(c["player"], names)
    return f"{who} scores {c['cut']:.0f}+" if c["op"] == ">=" else f"{who} scores {c['cut']:.0f} or less"


def describe(need: dict, names: Sequence[str]) -> List[str]:
    """Plain-English lines for one lineup. Inputs: lineup_needs() output and the six display names (captain first)."""
    b, t = need["baseline"], need["thin"]
    out = [f"Strong night (top-5% line) in {b['win']:.1%} of simulated slates, top-1% line in {b['top1']:.2%}, cash line missed in {b['bust']:.0%}."]
    if not t["reliable"]:
        out.append(f"Only {t['wins']} strong-night draws: the 'ways to win' below are rough.")
    wr = need["win_rules"]
    if wr["rules"]:
        out.append("A strong night comes when:")
        for r in wr["rules"]:
            txt = " and ".join(_cond_text(c, names) for c in r["conditions"])
            out.append(f"  - {txt}  ({r['p_rule']:.0%} of draws; strong night {r['precision']:.1%} then, {r['lift']:.1f}x; covers {r['new_covers']:.0%} more of its strong nights)")
        out.append(f"  Together these cover {wr['covered']:.0%} of its strong nights.")
    if t["pieces_median"] is not None:
        out.append(f"On a strong night a median {t['pieces_median']:.0f} of its 6 players are in their own top quarter "
                   f"(any draw: {t['pieces_median_all']:.0f}).")
    br = need["bust_rules"]
    if br["rules"]:
        out.append("It misses the cash line mainly when:")
        for r in br["rules"]:
            txt = " and ".join(_cond_text(c, names) for c in r["conditions"])
            out.append(f"  - {txt}  ({r['p_rule']:.0%} of draws; busts {r['precision']:.0%} then)")
    return out
