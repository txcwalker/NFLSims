# Salary tipping points and lineup "what it needs" — implementation plan

Status: DRAFT v3 + PHASES 0-5 DONE 2026-12-18 (reports index: [README](../eda_outputs/lineup_conditions/README.md); phase 5: lineup needs engine + `POST /api/lineup_needs` + experimental collapsed card, [report](../eda_outputs/lineup_conditions/PHASE5_REPORT.md); phase 4: [report](../eda_outputs/lineup_conditions/PHASE4_REPORT.md), curves about calibrated on 21 finished slates; phase 3: API + collapsed card live locally, [report](../eda_outputs/lineup_conditions/PHASE3_REPORT.md); [phase 2 report](../eda_outputs/lineup_conditions/PHASE2_REPORT.md): engine built and tested, 26 s per slate at 150 draws; use 600 draws on the site; phase 1: [phase 1 report](../eda_outputs/lineup_conditions/PHASE1_REPORT.md): history shapes x ETR mean, ceiling stretch scores same as raw shape, power transform rejected, regret-in-points bands adopted; [report](../eda_outputs/lineup_conditions/PHASE0_REPORT.md): independence validated, projections barely matter, sweep ~90 s per slate; tier definitions in 3.4 are SUPERSEDED by the regret-in-points proposal in the report, pending Cam's decision). Nothing built beyond Phase 0 scripts under `scripts/evaluation/lineup_conditions/`. Origin: the "narratives layer" idea from the 2026-12-17 MIN @ NE showdown session ([WORKLOG.md](../../WORKLOG.md)). v3 folds in Cam's second round of answers: salary-based tipping points, primetime showdowns only, correlation as a tuning detail rather than a design decision, classic as a separate follow-up.

## 1. Goal

For a showdown slate, answer: **how many points does a player at a given position and salary need to score, relative to everyone else, for a lineup holding him to be the optimal captain, the optimal flex, a good flex, a bad flex, a bad captain?** Cam decides how a player gets there; the tool only says where the tipping point is, next to the player's ETR projection, salary and projected ownership.

Derived later from the same machinery: per-lineup win and failure conditions and a "thinness" count (Phase 5).

Nothing here changes lineup generation, ownership, or payouts. It is a reading aid.

## 2. Decisions so far (Cam, 2026-12-17)

* ETR mean / floor / ceiling are inputs. No game-engine sims. Outcome-agnostic: conditions are on a player's own score, never on game result, and Vegas is not an input.
* **Salary-based, not player-based.** Tipping points are computed per (position, salary) and looked up for each player. Showdown salaries are mostly unique, but all the $200 / $400 players (kickers, DSTs, scrubs) collapse into one group per position. Projections matter little; salary and ownership do the work (tested in Phase 0, see 3.1).
* **Scope: primetime showdowns only (TNF, SNF, MNF)** — the single-game slates with ETR files in `data/etr/week N/{TNF,SNF,MNF}/`. Run once per slate and cache; not on every page load.
* **Classic is a separate follow-up** with its own plan (all positions, many players sharing a salary, minimum-price players by position; slower, and fine). Not part of this plan's phases.
* **Correlation must not block this.** Start with the simplest model and let real data say whether it is good enough (3.2).
* Ownership: show ETR's projected ownership beside each number, with the file date and a note that it moves between Wednesday and Sunday morning. No ownership adjustment of the thresholds in v1.
* Win and failure conditions both wanted (lineup view, Phase 5).

## 3. Method

### 3.1 Slate model
Each real player gets a DK-point distribution: a mean-1 shape from real history (nflverse player-games by position and projection level) x ETR mean, stretched to ETR's ceiling. Showdown CPT = 1.5x points at 1.5x salary. Phase 0 measures what quantile ETR's `DK Ceiling` and `DK Floor` really are (weeks 13-15, about 450 player-games, provisional).

Cam's point that projections hardly matter is plausible but is *tested*, not assumed: Phase 0 reruns the tipping-point curves with every ETR mean shifted +/-20% and reports how far they move. If they barely move, the curves are mostly a salary-structure result and a no-ETR fallback (salary-to-mean curve from history) is viable.

### 3.2 Correlation: simplest first, validated on real slates
v1 draws players independently. Independence will probably understate the real optimal lineup (real optimals are built on a team blob: QB plus his top receivers all booming), which would bias tipping points slightly low. Rather than design that up front, Phase 0 checks it against reality:
* We have 33 real showdown slates (hindsight optimals and every real lineup's score in `data/dfs_ownership/`). Compare, by (position, salary, points), how often a real player landed in the hindsight-optimal lineup vs the independent model's rate.
* If it matches closely, ship independent. If it is clearly off, add ONE shared team-level factor (a single number scaling a team's offense up or down in a draw, fitted on history), then a QB-to-top-pass-catcher pair term only if still off. A t-copula or heavier machinery is out of scope unless those fail.
* This is a tuning knob inside Phase 0, not a decision Cam has to make.

### 3.3 Hypothetical-player tipping curves
For each (position, salary) group, insert a hypothetical player at that salary into the slate's draws (the rest of the real slate drawn as in 3.1), give him a score v on a grid, and measure how lineups holding him fare. The curve of outcome probability against v is his tipping curve; the tipping point is where it crosses a chosen probability. Each real player is then looked up by his (position, salary) and shown beside his own ETR mean and ceiling ("a $6,800 WR needs 29 to be an optimal flex; ETR ceiling is 31").

Cost: about 20 distinct showdown salaries x 2 slots x ~15 grid scores x ~400 draws, roughly 240k solves; [`solve_showdown_iteration`](../../src/nfl_sim/optimizer.py) is an exact sub-millisecond solver (already used by `_compute_showdown_optimal_rates` in [app.py](../../src/api/app.py)). Phase 0 times it; draws can be dialled down; results cache by (slate, ETR file).

### 3.4 Tiers
Defined on **typical lineups**, because "the best lineup around him" is nearly vacuous for a flex (one dud flex rarely stops the best lineup from cashing). Lineups come from the showdown field model ([showdown_field_model.py](../../src/nfl_sim/showdown_field_model.py)), which gives every legal lineup a field-like probability from ownership and salary structure; the field model needs the slate's kickers and ownership loaded, which ETR primetime files provide. In each draw we sample a few thousand field lineups, score them, and take that draw's own top-1% and cash lines from the sample. So the bar is relative to everyone else in the same draw.

For a hypothetical player X in a slot at score v:
* **Optimal:** he is in the draw's hindsight-optimal lineup (`solve_showdown_iteration`).
* **Good:** lineups holding him in that slot reach the top 1% at least about 3x as often as a random field lineup.
* **Neutral:** in between.
* **Bad:** lineups holding him cash at well under the field's base cash rate (starting point: under half of it).

These multiples are provisional; Phase 0 shows the numbers so they can be set by eye. Cam's definition ("most lineups around that score won't cash") needs one adjustment: in a typical tournament only about 20% of *all* lineups cash, so "most won't cash" is true of nearly everyone and would label the whole slate bad. Relative to the field's base rate is the version that separates players. If the field-model sample proves too slow or too distorted, the fallback is the "best lineup around him" version (all lineups, not most), which Cam said is acceptable but which will leave most flex slots with no "bad" tier at all.

### 3.5 Probability levels
Each tier gets three tipping points, e.g. optimal captain: 25% at 24 points, 50% at 29, 75% at 36. 50% is the headline ("a coin flip that he is the optimal captain"); 25% is where it starts to be plausible and 75% where it is likely. Shown as a small range per cell so the shape is visible, not just one number.

### 3.6 Ownership
Beside each tipping point: ETR CPT and FLEX ownership, labelled with the ETR file's date. The tool does not move thresholds with ownership in v1. The ownership-adjusted bar ("points needed to beat how often the field uses him") is a later layer on top of the field model.

### 3.7 Lineup view (Phase 5)
Using the same draws: for a lineup L, mark draws where L reaches the top 1% of the sampled field and where it busts; for each of its players and a few pair conditions ("QB and WR1 both past their tipping points"), compute lift = P(cond | win) / P(cond), and the same for busts. A greedy rule list picks up to 5 conditions covering about 70% of win draws; strongly correlated conditions count as one. Output is plain English per lineup.

## 4. Where it lives
* `src/api/lineup_conditions.py`: pure functions (shape library, slate draws, tier solver wrapper, tipping-curve sweep, later the lineup conditions). Params artifact in `src/nfl_sim/models/lineup_conditions_v_0_1_0/`.
* `POST /api/tipping_points` in [app.py](../../src/api/app.py), taking the loaded ETR showdown pool (mean, floor, ceiling, salary, team, position, ownership).
* UI: a collapsed "Tipping points" card on [ShowdownOptimizer.jsx](../../frontend/src/pages/ShowdownOptimizer.jsx), shown only for primetime slates with an ETR file, same pattern as the Field partners card.
* History/calibration scripts under `scripts/evaluation/lineup_conditions/`.

## 5. Phases (each ends in a check-in; implementation and testing stay separate)

| Phase | Work | Done when |
|---|---|---|
| 0. Calibrate and benchmark | ETR floor/ceiling quantiles (weeks 13-15); independence vs the 33 real slates, adding a shared team factor only if needed; sensitivity of tipping curves to +/-20% ETR means; field-model sampling speed and kicker handling; solver sweep runtime. | One report with numbers and the provisional tier multiples. Cam signs off before any build. |
| 1. Marginals + TD tables | Shape library, ETR anchoring, P(TD count given score) tables, check of "20+ nearly always has a TD, 30+ has 2+" by position. | Reproduces ETR mean and ceiling; P(>=T) calibrated on weeks 13-15 actuals; rule check reported. |
| 2. Tipping-curve engine | Draws, hypothetical-player sweep per (position, salary), tiers, cache. Tests with hand-computable cases. | Tests green; the week 14 MIN @ NE table looks sane to Cam. |
| 3. API + card | Endpoint and UI on primetime slates. | Visible and readable on a real slate in the browser. |
| 4. Hindsight validation (DONE 2026-12-18) | On weeks with standings: do real optimal captains and flexes sit where the curves say? | Calibration table and written limits on the page. Done: 21 slates, [PHASE4_REPORT](../eda_outputs/lineup_conditions/PHASE4_REPORT.md); limits added to the card footer. |
| 5. Lineup conditions (BUILT 2026-12-18, placement is Cam's call) | Win and failure conditions per lineup, thinness count. | Built and validated on 70,000 real entries ([PHASE5_REPORT](../eda_outputs/lineup_conditions/PHASE5_REPORT.md)): rules rank lineups well, absolute probabilities ~3x low for high lines. Experimental collapsed card; Cam decides whether it stays. |
| Later | Classic plan (own document); ownership-adjusted bar. | Not started. |

If Phase 0 shows the independent model cannot be fixed with one shared factor, or ETR's ceiling is not a stable quantile, stop and report before building any UI.

## 6. Risks and limits
* Three ETR weeks to calibrate ETR itself: provisional, rerun as files arrive.
* Independent draws bias tipping points low until the team factor is validated (3.2).
* Tier multiples are my first guesses until Phase 0 shows real numbers.
* Hindsight tiers describe what scored, not what is +EV: a high tipping point on a low-owned player can still be the right play; dupes enter only in a later layer.
* The field model was learned on two games and has known limits (see its WORKLOG entry); tier results inherit them.
* The page shows ranges and states it is ETR-implied, to discourage reading single numbers as certain.

## 7. Questions still open
1. Does "bad" as relative to the field's base cash rate (3.4) match what you mean?
2. OK with showing the 25 / 50 / 75% range per cell (3.5), with 50% as the headline?


## 8. Open after Phases 4-5 (2026-12-18)
1. QB-to-receiver / team correlation: the leading suspect for the ~3x gap between independent-draw odds of high lines and what real lineups do (PHASE5_REPORT limit 1) and for the 5-15 point optimism of middle FLEX top-1% chances (PHASE4_REPORT limit 2). Phase 0 chose independence to ship; a shared team factor is the next experiment, and it would also let Phase 5 rules include "the stack goes off".
2. Rerun Phase 4 with ETR-backed pools once more weeks 13+ slates have finished (only weeks 13-14 have ETR files).
3. Decide whether the Lineup needs card stays, moves to a per-lineup row action, or is cut.
4. Classic version (own plan) still not started.
