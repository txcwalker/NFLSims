# Phase 2 report: the tipping-curve engine

Date 2026-12-18. Code: `tipping_curves()` / `player_table()` in [src/api/lineup_conditions.py](../../../src/api/lineup_conditions.py), exact forced-slot solver in [src/api/showdown_forced_solver.py](../../../src/api/showdown_forced_solver.py), runners [phase2_run_slate.py](../../../scripts/evaluation/lineup_conditions/phase2_run_slate.py) and [phase2_noise_check.py](../../../scripts/evaluation/lineup_conditions/phase2_noise_check.py), tests [tests/test_showdown_forced_solver.py](../../../tests/test_showdown_forced_solver.py) (15 tests pass together with the Phase 1 ones). Per-player numbers carry ETR figures, so they are written to `data/interim/lineup_conditions/` (gitignored), not here.

## What it does
For one showdown slate it draws every player's score independently (Phase 1 distributions at ETR means), then for each (position, salary) group pins one player at 0, 2, ... 45 points and, per draw, compares the unforced best lineup (OPT) with the best lineup that holds him as captain (or as a flex). Regret = (OPT - best-with-him) / OPT, banded at 0 / 2% / 4% / 8.5% / 23% (real score lines from Phase 0). Output per group and slot: the probability curve for each band and the scores where it crosses 25 / 50 / 75%. `player_table()` adds, per player, the chance HE reaches his group's tipping points (from his own distribution) and puts it beside ownership.

## Results on the week 14 TNF slate (29 players, 29 groups, 150 draws)
- Runtime: 26 s with 8 workers (about 4 min single process).
- **Optimal captain:** needs roughly 28-30 points at every salary; barely any salary effect (cheap captains need about 1-2 points more because their 1.5x is smaller).
- **Optimal flex:** a RANGE, not a threshold. From about 13 points (high salary) down to about 10-11 (min salary) up to the captain level; above that he belongs in the CPT slot, so as a flex he is no longer optimal. This is why the engine reports `flex_opt_lo` and `flex_opt_hi`.
- **Top-1%-line piece** (best lineup around him within 8.5% of optimal, more likely than not): captain about 10-13 points, flex about 0-3 points. So a flex only needs to avoid a dud to leave a top-1% lineup alive; a captain needs a real game.
- For the top-priced stars, captain ownership sits above the chance of reaching the optimal-captain level (roughly 1.5x on this slate); cheap players show near-zero chance at near-zero ownership. That is the comparison the page is for.

## Noise (150-draw seeds vs a 600-draw run)
- Median absolute difference: optimal-flex lower bound 0.1-0.2 pts, top-1% thresholds 0.1-0.4 pts, but **optimal-captain / flex-upper bound 0.2-1.3 pts (90th percentile up to 1.9)**: it depends on rare huge games.
- All groups share the same draws, so the salary-to-salary pattern is much steadier than the absolute level. Plan: 600 draws on the site (about 100 s per slate, cached), show the optimal-captain level rounded to whole points, thresholds to one decimal at most.

## Limits
- Not yet checked against real finished slates (Phase 4): the 28-30 optimal-captain level rests on the independence model and the Phase 1 right tail. Phase 0 found the expected optimal captain score matches reality (41.3 vs 41), which is encouraging but not the same test.
- "Optimal flex" is defined against the best lineup holding him as a flex, so above his captain level it falls even though he is great; read it as a range.
- One representative player per (position, salary) group is pinned; his own projection never matters while pinned, but his team does (the both-teams rule), so groups spanning both teams ($200 scrubs) are approximated by their first member.
- Independent draws: no shared team or QB-to-receiver correlation (deferred by Cam; Phase 0 said it is good enough for the optimal lineup's team split).
