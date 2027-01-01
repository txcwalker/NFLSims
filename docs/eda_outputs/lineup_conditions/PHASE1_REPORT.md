# Phase 1 report: per-player score distributions from history + ETR

Date 2026-12-18. Code: [src/api/lineup_conditions.py](../../../src/api/lineup_conditions.py), builds in [scripts/evaluation/lineup_conditions/](../../../scripts/evaluation/lineup_conditions/) (`phase1_build.py`, `phase1_calibrate.py`), tests in [tests/test_lineup_conditions.py](../../../tests/test_lineup_conditions.py) (11 pass). Detail tables: [phase1_build.md](phase1_build.md), [phase1_calibrate.md](phase1_calibrate.md).

## Verdict
The distributions are usable. History gives the SHAPE (by position and projection level), ETR gives the LEVEL (mean). Pulling the shape toward ETR's ceiling is allowed but is not needed: **how the ceiling is used matters less than expected, and the heavy-handed version (power transform) was clearly worse.**

## What was built
- 5 seasons of nflverse player-games (29,401 QB/RB/WR/TE, 2,716 K, 2,718 DST) scored with real DK rules (300/100 bonuses, fumbles lost, 2-pointers, special-teams TDs).
- Projection proxy = mean of the player's previous 8 games (min 4); shape = actual / proxy, normalised to mean 1, in 3-4 projection buckets per position (20 pools, `src/nfl_sim/models/lineup_conditions_v_0_1_0/shapes.npz`, 83 KB).
- `Marginals.draw()` / `cdf_sample()`: shape x ETR mean; the part above the median is stretched so the 87th percentile meets ETR's ceiling (solved by bisection, clamped at x3).
- K and DST are now real distributions (the Phase 0 gamma placeholder is gone). Kicker formula matches real standings FPTS exactly (38/38, **no missed-kick penalty**). DST formula matches 32 of 38 team-weeks exactly, 92% within 2 points (points allowed is approximated from the opponent's TDs and field goals, so safeties/defensive TDs scored by the offence's team can shift it).

## Calibration on weeks 13-14 (307 main-slate players, ETR proj >= 4, real stat line)
| shape | KS of PIT | P(<= ETR floor) model vs real 9.4% | P(>= 20) model vs real 18.9% | P(>= 30) vs real 4.6% | CRPS (lower is better) |
|---|---|---|---|---|---|
| raw history | 0.077 | 16.1% | 16.5% | 4.8% | 4.095 |
| tail stretch (default) | 0.113 | 17.5% | 17.5% | 5.6% | 4.095 |
| power transform | 0.277 | 36.6% | 18.4% | 7.6% | 4.805 |

- Raw and tail-stretch score the same; the stretch makes the right tail match ETR's ceiling at no cost. The power transform fattened every tail but also pushed the median down (too many duds, 37% at/below ETR's floor): rejected.
- The model still has too many low scores: 17% at/below ETR's floor vs 9.4% real. ETR's floor is a conservative number (and 307 players is a small sample), but the direction is clear: **this makes "bad flex" and "bad captain" conditions slightly too easy to hit.** Treat the low end as provisional.
- Real scores ran 7.5% above ETR means in these two weeks (WR/QB hot). Not corrected: two weeks is noise.
- ETR's ceiling/proj ratio does carry dispersion information (real sd of actual/proj: 0.53, 0.75, 1.03 across low/mid/high ceiling terciles) but the position/projection pools already track it (model sd 0.58, 0.79, 1.04), which is why extra anchoring adds nothing.

## Cam's rule, tested on 5 seasons ("over 20 almost always includes a TD, over 30 is 2+ TDs")
| position | 20+ pts: any TD | 20+ pts: 2+ TD | 30+ pts: any TD | 30+ pts: 2+ TD |
|---|---|---|---|---|
| QB | 99.8% | 92.6% | 100% | 100% |
| RB | 92.4% | 41.4% | 98.9% | 80.3% |
| WR | 77.0% | 25.9% | 93.5% | 50.7% |
| TE | 80.8% | 37.1% | 97.3% | 62.2% |

Half true. For QBs it is almost exact. **For WR/TE the rule overstates it**: 1 in 4 WR games over 20 had no TD (big-yardage games), and 30+ is 2+ TDs only about half the time. Position matters, so the tables (per position, by DK-points bin; full version in [phase1_build.md](phase1_build.md)) should be used rather than one rule of thumb.

## Also done
- Common score grid to 45 (`score_grid`): cheap players no longer lose their optimal-captain tier to a short sweep.
- `group_by_pos_salary`: only salaries somebody is priced at; ties share one computation.
- `regret_band`: regret (OPT - best lineup containing him) / OPT in bands optimal / 2% / 4% (top 0.1% line) / 8.5% (top 1%) / 23% (cash line) / below cash line. Cam said "onto phase 1" after the Phase 0 report proposed this, so it is the working definition; the old 3.4 tiers are retired.

## Not done / limits
- No solver loop yet (Phase 2): the tipping-point engine, params artifact use, API and card.
- Shapes use a trailing-mean proxy, not real pre-game projections (none exist for 2021-2025), so the raw shape is a bit wider than ETR-quality projections would give. Only weeks 13-14 test this; re-run `phase1_calibrate.py` as ETR files accumulate.
- Team-level correlation and QB + pass-catcher correlation stay deferred (Phase 0: independence reproduces the optimal-lineup profile well enough).
- `data/interim/nflverse_history/` (about 42 MB, gitignored) must be re-downloaded by `phase1_build.py` on a fresh clone; the shape artifact itself is committed-size small.
