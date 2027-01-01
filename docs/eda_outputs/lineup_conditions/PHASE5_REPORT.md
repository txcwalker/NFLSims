# Phase 5 report: what a lineup needs to go right, and what sinks it

Plan: [lineup_conditions_plan.md](../../implementation_plans/lineup_conditions_plan.md) section 3.7. Detail tables: [phase5_validation.md](phase5_validation.md).
Code: [src/api/lineup_needs.py](../../../src/api/lineup_needs.py) (engine), [src/api/lineup_needs_job.py](../../../src/api/lineup_needs_job.py) (slate cache + `POST /api/lineup_needs`),
[frontend/src/components/LineupNeeds.jsx](../../../frontend/src/components/LineupNeeds.jsx) (since 2026-12-21 a per-lineup "What it needs" button; the separate card described below was removed), [scripts/evaluation/lineup_conditions/phase5_validate.py](../../../scripts/evaluation/lineup_conditions/phase5_validate.py).
Tests: `tests/test_lineup_needs.py` (7), `tests/test_lineup_needs_job.py` (7).

**Whether this earns a permanent place on the page is your call.** It is built, validated and visible (a collapsed card under "Tipping points" on the Showdown Optimizer, shown only when lineups exist), flagged "experimental".

## What it does

For one finished-or-upcoming Showdown game and a set of lineups (captain plus five flex), using the SAME independent score draws as the tipping points (10,000 draws, one unforced best lineup computed per draw):

1. **Lineup score on a draw** = 1.5 x captain + five flex. It has a **strong night** when that is at least 85% of that draw's best lineup (the real top-5% line, Phase 0). It **busts** when it is under 77% (the real cash line). Probabilities for the top-1% line (91.5%) and top-0.1% line (96%) are also reported.
2. **Per-player needs:** the score his draws reach in 80% of the lineup's strong nights ("he usually needs at least this"), how often he gets there, and the strong-night rate when he does. Same for busts ("in 80% of busts he scores no more than this").
3. **Ways to win / ways to bust:** greedy rules, each one or two conditions of the form "X scores N+" (win) or "X scores N or less" (bust), chosen so each new rule covers strong nights (busts) the earlier ones did not. A rule must beat the lineup's base rate by double (or halfway to 100%), match 50+ draws and clear 3.5 standard errors (about 700 candidate rules are tried, so a plain 2-sigma bar picks noise: the unit test with pure noise caught that). Up to 5 rules, stopping at 70% coverage.
4. **Thinness:** how many of the six players are in their own top quarter on a typical strong night versus a typical draw, plus how many draws were available at all (flag if fewer than 100).

Conditions are on a player's OWN score. Nothing uses game result, Vegas totals or how the points arrive.

### A decision made during validation: the rule target is the top-5% line, not top 1%

The first version built rules on the top-1% line. Validation showed that line is hit by too few draws for a lineup-specific rule search: only 4% of real lineups had 100+ winning draws out of 6,000 and the rules could not be judged (about 1 real hit among 609 lineups that had rules). The top-5% line has 74% of lineups above the 100-draw bar and the validation had 4,143 real hits. The top-1% and top-0.1% probabilities are still reported, as numbers only.

## Validation (12 slates with real entries, weeks 1 to 8; 69,982 real entries)

Real contest entries (random sample, up to 6,000 per slate from the largest contest) were scored by the engine with salary-based projections and compared with what really happened (real lineup points against the slate's real best lineup).

**What holds: the ordering and the rules.**

| Test | Result |
|---|---|
| Lineup met at least one of its own "strong night" rules in real life vs none | **12.2% vs 0.8%** reached the top-5% line (top-predicted lineups: 13.9% vs 0.7%) |
| Lineup met its single strongest strong-night rule vs not | 12.8% vs 3.8% (engine's own claim for that rule: 16.5%) |
| Lineup met at least one bust rule vs none | **96.0% vs 73.2%** missed the cash line |
| Lineup met its strongest bust rule vs not | 99.4% vs 77.5% |
| Ranking: AUC of engine P(top-5% line) for the real outcome | 0.61 (vs field top 5%: 0.60); P(bust): 0.60 |

So the rules discriminate real lineups well, about 15x on the strong-night side, and the engine's quoted rule precision is within a factor of 1.3 of reality.

**What does not hold: the absolute probabilities.**

| Quantity | Engine (independent draws) | Real lineups |
|---|---|---|
| Reach top-5% line (85% of best) | 1.9% | 5.9% (field top 5%: 4.9%) |
| Reach top-1% line (91.5%) | 0.34% | 1.28% (field top 1%: 0.98%) |
| Reach top-0.1% line (96%) | 0.06% | 0.21% (field: 0.07%) |
| Miss the cash line | 92.7% | 80.4% |

Real lineups reach the high lines roughly 3x as often as the independent draws say, and bust less. Plausible causes, not separated: (a) independence: real stacks make a lineup's total far more variable, which fattens exactly the tails these lines sit in; (b) the projection used here is salary-only, and field lineups are chosen with information the engine does not have (ownership, news); (c) a real field is not a random draw of legal lineups. The factor also varies enormously by night: the realised top-5% rate runs from 0.9% (one slate) to 18.6% (another) while the engine says 1.3% to 2.4% for all of them, because one real world sets it.

Do not rescale automatically: a 3x factor from 12 correlated nights is too crude. The payload carries the measured limits instead, and the card prints them.

## Limits (also in the card and payload)

1. Independent players: no QB-to-receiver correlation. This understates how often a stacked lineup booms together, and is the leading suspect for the 3x gap.
2. Probabilities are in the model's slates, not a rank in a field (no dupes, no field model).
3. 12 slates, one real world each; the real upside rate swings by 20x between nights.
4. Salary-based projections in the validation; an ETR-backed run is untested here (ETR keeps the same ordering, since projections barely moved tipping points in Phase 0, but nobody checked).
5. Rules were checked on random and top-predicted entries from ONE contest per slate (150-max cheap), a field of ordinary lineups. Optimizer-built lineups are not that population.
6. Rule cuts are quantiles of a player's own draws (50th, 70th, 80th, 90th, 95th for strong nights; 5th to 50th for busts), so they read as "a big game" or "a flop", not a pinpoint number.

## Open items (not done)

- Correlation between a QB and his receivers (the leading fix for the level gap). Phase 5's rule search would then include "stack goes off" as one condition. Plan section 7.
- "Strongly correlated rules count as one" from the plan: not needed while draws are independent (no two conditions on different players are correlated), so left out.
- Placement: kept as a collapsed experimental card using the first 10 lineups of the built set; a per-lineup row action would be the next step if you want it.
