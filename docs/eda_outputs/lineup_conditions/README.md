# Lineup conditions: reports index

Plan and status: [lineup_conditions_plan.md](../../implementation_plans/lineup_conditions_plan.md). Read in order:

| Phase | Question | Report |
|---|---|---|
| 0 | Are independent draws and the regret bands defensible? Where do real score lines sit? | [PHASE0_REPORT.md](PHASE0_REPORT.md) (**contains per-player ETR figures: do not commit**) |
| 1 | Player score distributions (history shape x ETR mean, stretched to the ceiling), TD tables, K/DST scoring | [PHASE1_REPORT.md](PHASE1_REPORT.md) |
| 2 | The tipping-point engine: score at which a player is the optimal captain / flex / a top-1%-line piece | [PHASE2_REPORT.md](PHASE2_REPORT.md) |
| 3 | The API and the Tipping points card on the Showdown Optimizer | [PHASE3_REPORT.md](PHASE3_REPORT.md) |
| 4 | Do the curves match 21 finished slates? | [PHASE4_REPORT.md](PHASE4_REPORT.md), [phase4_calibration.md](phase4_calibration.md) |
| 5 | What a lineup needs to win and what sinks it; validated on 70,000 real entries | [PHASE5_REPORT.md](PHASE5_REPORT.md), [phase5_validation.md](phase5_validation.md) |
| 5b | Why the lineup table and the "What it needs" button disagree (the table's simulated field was too weak; fixed 2026-12-22) | [TABLE_VS_CARD.md](TABLE_VS_CARD.md) |

## Findings in five lines

1. Tipping points are about calibrated on average (Phase 4: captain top-1% line said 13.9% vs 16.8% real; flex 68.6% vs 62.9%); the middle flex numbers run 5-15 points high, and one night can sit far from the average.
2. The slate-to-slate spread, not the player-to-player spread, is the main uncertainty (real upside rates differ 20x between nights).
3. Lineup "what it needs" rules rank real lineups well (strong-night rate 12.2% when a rule was met vs 0.8%), but absolute probabilities from independent draws are about 3x too low for the high lines and too high for busts.
4. QB-to-receiver correlation, deliberately left out (Phase 0 chose independence to ship), was tested in 5b: it explains part of the stack disagreement but little of the level gap.
5. Nothing here has been checked with ETR-backed projections on finished slates (the validation used a salary-based projection because ETR files exist only for weeks 13-14).

Not committed on purpose: the ETR-bearing Phase 0 files (see PHASE0_REPORT.md). Generated data lives in `data/interim/lineup_conditions/` (gitignored).
