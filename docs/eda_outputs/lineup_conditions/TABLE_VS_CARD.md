# Why the lineup table and the "What it needs" button disagree

Checked 2026-12-22 on Cam's saved Showdown lineups (weeks 13-15) and 12 finished slates (weeks 1-8). Read-only: no product code changed.

## Short answer

Three things differ, and the largest problem is in the **table**: its simulated field is much weaker than real entrants.

## 1. The table's field is too weak (a bug)

`_build_showdown_field` in [app.py](../../../src/api/app.py) draws captain and FLEX by ownership alone. Nothing pushes it to spend the salary, and every 4th attempt skips the salary-cap check.

| Salary spent | Table's field (median / over the cap) | Real entries (median) |
|---|---|---|
| Week 15 SF @ LAC | $45,500 / 14% over | $49,700 |
| Week 14 MIN @ NE | $45,100 / 9% over | $49,500 |
| Week 13 DAL @ SEA | $45,000 / 12% over | $49,600 |

Same saved lineups, same sim scores, same payout table; only the opponent field changes. Averages over the saved lineups:

| Slate (lineups) | Field | Field's avg points | Cash | Top 1% | EV |
|---|---|---|---|---|---|
| SF @ LAC (20), average cash odds 27% | table's | 79.6 | 46% | 2.74% | +93% |
| | card's field model | 89.4 | 32% | 2.00% | +38% |
| | real entries | 89.7 | 32% | 2.20% | +75% |
| MIN @ NE (30), average cash odds 22% | table's | 72.5 | 39% | 3.35% | +161% |
| | card's field model | 80.6 | 26% | 1.96% | +54% |
| | real entries | 81.4 | 24% | 1.62% | +30% |
| DAL @ SEA (10), average cash odds 22% | table's | 86.1 | 35% | 1.97% | +56% |
| | card's field model | 97.9 | 23% | 1.78% | +26% |
| | real entries | 98.3 | 23% | 1.95% | +29% |

- The card's field model ([showdown_field_model.py](../../../src/nfl_sim/showdown_field_model.py)) lands within 1 point of real entries' average score and 2 points of their cash rate on all three.
- The same field also ranks the pool when the portfolio is picked, and drives "finished first". Whether a better field changes **which** lineups get picked is not tested.
- "Real entries" is the $1 First Down field. The MIN and DAL saved contests are other, dearer contests, whose real fields are probably stronger.
- The EVs in the last column are not profit estimates: the lineups were built to score well in this same sim.

## 2. The button and the table then differ on two more things

SF @ LAC lineup #1 (a 5-1 stack), top-1% chance, changing one thing at a time:

| Step | Lineup #1 | Times the average entry |
|---|---|---|
| Table: sim scores, table's field, rank in field | 3.25% | 3.3x |
| Real entries as the field | 2.40% | 2.5x |
| Card's line (91.5% of the best possible lineup) instead of a rank | 1.77% | 1.4x |
| Card's player scores instead of the sim's (= the button) | 0.29% | 0.4x |

Player links (QB with receivers, +0.2 to +0.45 rank correlation in the sim) are one part of the last step: the card's scores re-ordered to carry them give 0.87% (0.9x). They do not explain the whole gap, so the earlier guess ("mostly because players are independent") was too strong.

## 3. Neither version is clearly better on finished games

12 slates, weeks 1-8, about 6,000 real entries each. "Ranking score" is the chance the model rates a lineup that hit above one that did not (50% = coin flip).

| Player scores | Predicted top-5% line rate (real 5.95%) | Ranking score, top-5% line | Ranking score, real field top 1% |
|---|---|---|---|
| Card, independent | 1.85% | 61% | 62% |
| Card with sim player links | 2.18% | 60% | 65% |
| Sim | 4.19% | 58% | 64% |

- Single slates run from 25% to 90%, so 12 slates cannot separate the three.
- Player links beat the unlinked card on 7 of 12 slates. Too little to justify building them in yet.
- Weeks 1-8 have no ETR files, so these use salary-based projections; some of those sims may have been run after the games.
- The sim has a line for 90% of the roster spots real entries used (98% of QB/WR/TE spots; no kickers).

## Fixed 2026-12-22

The table now draws its opponents from the field model (`showdown_field_model.sample_field`). The plain ownership draw is only a fallback; it now respects the cap and spends at least $47,000.

| Same saved lineups | Cash, before → after (real) | EV, before → after (real) |
|---|---|---|
| SF @ LAC | 46% → 32% (32%) | +93% → +38% (+75%) |
| MIN @ NE | 39% → 24% (24%) | +161% → +38% (+30%) |
| DAL @ SEA | 35% → 22% (23%) | +56% → +21% (+29%) |

**Which lineups get picked.** Portfolio step run twice with each field on one 500-lineup pool per slate (pools rebuilt by a script from the saved settings, so close to the page's, not identical):

| Slate (picks) | Shared by two runs with nothing changed | Shared between old and new field |
|---|---|---|
| SF @ LAC (20) | 15 | 13 |
| MIN @ NE (30) | 20-22 | 17.5 |
| DAL @ SEA (10) | 6-8 | 3 |

So the fix moves the picks a little on two slates and a lot on DAL @ SEA.

**Sim mode** (our ownership model instead of ETR's): the field model's average score is within 4 points of real entries on all three slates, and its top-1% line within 4 points.

Saved showdown cash / Top% / EV numbers from before this date are on the old field.

## Still open

1. Do not cut lineups on either top-1% number; both rank only a little better than chance.
2. Revisit player links when more ETR slates exist.
3. The field model learned from two games (week 13 DAL @ SEA, week 14 MIN @ NE); SF @ LAC is the one slate above it had not seen.

Scripts (run from the repo root): [phase5b_field_effect.py](../../../scripts/evaluation/lineup_conditions/phase5b_field_effect.py) (section 1 and the fix), [phase5b_links.py](../../../scripts/evaluation/lineup_conditions/phase5b_links.py) (section 3).
