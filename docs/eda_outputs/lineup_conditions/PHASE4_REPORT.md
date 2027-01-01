# Phase 4 report: do the tipping points match finished slates?

Plan: [lineup_conditions_plan.md](../../implementation_plans/lineup_conditions_plan.md). Detail tables: [phase4_calibration.md](phase4_calibration.md).
Scripts: [scripts/evaluation/lineup_conditions/](../../../scripts/evaluation/lineup_conditions/) (`phase4_data.py`, `phase4_run.py`, `phase4_evaluate.py`).

## What was tested

The Phase 2 engine says, for every player, slot (CPT or FLEX) and score `v`: "the best lineup that holds him in that slot is within
X% of the slate's best lineup with probability P". Once a slate is finished that question has an exact answer: take everyone's REAL
points, solve for the real best lineup, force the player into the slot, and see how far short it falls. So each curve can be scored
like any probability forecast.

- **Slates:** all 21 Showdown slates (weeks 1 to 14) with both DK salaries at lock and a real standings file on disk. 1,079 player-slates
  (732 once identical groups, such as twenty $200 scrubs who all scored 0, are counted a single time).
- **Inputs to the engine:** deliberately weak. No ETR file exists for these slates, so each player's mean is a leave-one-week-out
  salary regression (what a player at that position and salary scored in OTHER weeks) and the ceiling is the per-position default
  ratio. This tests the method, with the worst sensible projection. It does NOT test ETR.
- **Draws:** 150 per slate, same engine settings as the site except 150 instead of 600 draws.
- **Real optimum includes kickers and defenses** (98% of priced players have a real score in the standings; the 2% that do not are left out of the tables and scored 0 in the optimum).

## Result in one paragraph

The curves are close to calibrated. Averaged over all forecasts the engine said a captain keeps the lineup inside the real
top-1% score line 13.9% of the time and it really happened 16.8% of the time; for flex, 68.6% said vs 62.9% real. Per band and
slot the forecasts beat a constant base rate by a wide margin (Brier skill 0.29 to 0.59): the curves carry real information about who
needs what. The weak spots are listed under "Limits".

## Calibration (all 1,079 player-slates)

| Slot | Band | Engine said | Really happened | Brier skill vs base rate |
|---|---|---|---|---|
| CPT | optimal captain | 2.5% | 1.9% | 0.31 |
| CPT | within 2% of best | 4.1% | 4.2% | 0.44 |
| CPT | top-0.1% line | 6.6% | 7.3% | 0.54 |
| CPT | top-1% line | 13.9% | 16.8% | 0.59 |
| FLEX | optimal flex | 11.2% | 11.1% | 0.42 |
| FLEX | within 2% of best | 18.5% | 17.1% | 0.59 |
| FLEX | top-0.1% line | 29.1% | 25.8% | 0.55 |
| FLEX | top-1% line | 68.6% | 62.9% | 0.29 |

Counting each identical (position, salary, score) group once moves nothing important (CPT top 1%: 20.4% said vs 23.2% real; FLEX top 1%: 75.0% vs 69.7%).

By probability bin (the 50% tipping point is the middle of the story):

- **Captain, top-1% line:** bins from 5% to 95% line up closely with reality (15 to 35%: said 24%, real 30%; 35 to 65%: 50% vs 53%; 65 to 85%: 75% vs 78%; 85 to 95%: 91% vs 97%).
- **Captain, optimal:** players the engine put at 15 to 35% were optimal 21% of the time, 35 to 65% was 39% real. The few players at 65%+ (n=11) were optimal 64% of the time. Direction right, a little over-confident, but the sample is tiny (21 real optimal captains in total).
- **Flex, optimal:** 15 to 35%: said 25%, real 22%; 35 to 65%: 50% vs 46%; 65 to 85%: 75% vs 64%; 85 to 95%: 89% vs 82%.
- **Flex, top-1% line:** the 35 to 85% middle runs about 6 to 14 points high (35 to 65%: said 51%, real 47%; 65 to 85%: 72%, real 57%). The extremes are right (95%+ said 99.4%, real 98.9%).
- **Past the 50% tipping point.** Captain top-1% line: players past it really were top-1%-line pieces 84% of the time (engine 81%); below it 6% (engine 3%). Flex optimal: past the point 64% (engine 74%), below 4% (engine 3%).

By salary and position the pattern holds: CPT top-1% predicted vs real is $200-$2K 1.5% vs 5.9%, $2-6K 15.4% vs 14.9%, $6-9K 35.6% vs 41.2%, $9K+ 53.5% vs 57.0%. The cheap-captain gap comes from ONE slate (week 2 BUF at DET, where 10 of 12 scrubs who scored zero still kept a lineup inside the line, because that world's best lineup was a cheap flex wall that does not need a good captain); without it the $200-$2K figure is 4.4% real vs 3.2% said. By position (CPT top 1%): QB 17% vs 20%, RB 15% vs 18%, WR 12% vs 15%, TE 9% vs 13%, K 28% vs 25%, DST 26% vs 26%.

## What the engine said about the REAL optimal lineups

Across the 21 slates the real optimal captain had a mean engine probability of being optimal, GIVEN his real score, of 0.49; the 120 real
optimal flex players had 0.57. That is the right order: "he scored enough to be the optimal captain" turned into "he was" about half
the time, which is what a 50% tipping point should mean.

## Limits to write on the page (and why)

1. **One real world per slate.** The slate-to-slate spread is far larger than the player-to-player spread: the realised share of
   flex players keeping a top-1% lineup alive ran from 41% to 100% across slates (engine 61% to 83%), with a correlation of only 0.18
   between the engine's slate average and the real one. Most of the misses are "this particular night's world". An individual night can
   sit well off the average: calibration here is for the average of many nights.
2. **FLEX top-1%-line probabilities in the middle are optimistic** by roughly 5 to 15 points (the engine says 65 to 85%, nights say
   about 57%). Treat a flex "needs" number as a floor for a good outcome, not a guarantee. Cause not isolated: candidates are the
   independence assumption (real optimal lineups pile on teammates, which makes the second-best flex pieces matter less) and the fat
   low tail found in Phase 1.
3. **Optimal-captain probabilities are optimistic at the top** (n is tiny: 22 players past 50%, realised 50% vs 69% said). With
   600 draws the optimal-captain threshold is already known to wobble about a point between runs.
4. **Projection quality was not tested.** These slates used a salary-only projection. If ETR is better than salary, the real
   curves for ETR-backed players should be at least this good; the phase did not check that. Weeks 13 and 14 have ETR files and could be
   rerun that way once more finished slates exist (kept out of this report: ETR figures stay in `data/interim`).
5. **Small sample.** 21 slates. Brier skills come from clustered outcomes (see 1) so treat them as indicative; individual bins with fewer than 20 players are noise.
6. **No team or QB-to-receiver correlation in the draws** (shipped decision from Phase 0). The calibration above is with that same
   assumption, so the numbers already include its cost, to the extent 21 slates can show it.

## What changed because of Phase 4

- Card footer on the page now states the check and the two caveats that matter (middle flex numbers optimistic; one night differs from the average). See [TippingPointsCard.jsx](../../../frontend/src/components/TippingPointsCard.jsx).
- No engine parameter was changed. The only candidate correction (flex top-1%-line in the middle) is small relative to the slate-to-slate noise and has no clean fix without a correlation model; recorded as an open item in the plan.
