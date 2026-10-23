# EDA Index

Status: live | updated 2026-10-23

One row per analysis folder, so we can see what exists, whether it is still trustworthy, and what to redo before starting something new. Add or update a row whenever an EDA lands. Each folder should hold its own README with definitions, findings and a refresh command (`touchdown_lengths/` is the template).

**Reading the "Status" column**
- **Current**: real-data baseline or a result that is still valid.
- **Stale?**: a sim-vs-real comparison made before later engine changes (2026-07-22 sacks recalibration, trench rebuild, pace pool rebuild, and others). The real-data half is fine, the sim half needs a rerun.
- **Historical**: superseded by later work. Kept for context.
- **No README**: outputs exist but nothing explains them. The question, data window and script are not written down anywhere.

"Last commit" is not the generation date for the July 15 rows: that was a bulk repo-audit commit.

## Real-data baselines and sim-vs-real checks

| Topic | Folder | Script | Status | Notes / redo? |
|---|---|---|---|---|
| Touchdown length, 1-yd TD share | [touchdown_lengths/](touchdown_lengths/README.md) | `analyze_touchdown_lengths.py`, `analyze_sim_touchdown_lengths.py` | Current (2026-10-23) | Sim over-produces 1-yd passing TDs (+6pp of all TDs) and under-produces 40+ yd TDs. Goal-to-go bug found and fixed (branch `fix/goal-to-go-distance`): 1-yd pass excess gone, but 1-yd share still 21% vs 15.5% real. Open: goal-line rush yardage from the 3-5 and snaps at the 1 |
| Red-zone / goal-line TD conversion | [redzone_efficiency/](redzone_efficiency/redzone_efficiency_report.md) | `analyze_redzone_efficiency.py` | Stale? | Sim half predates engine changes. Rerun, and read alongside the TD-length sim result |
| 3rd-down play calling and conversion | [3rd_down_check/](3rd_down_check/3rd_down_diagnostics.md) | `analyze_3rd_downs.py` | Stale? | Same: rerun the sim half |
| Plays per game | [ppg/](ppg/README.md) | `analyze_plays_per_game.py` | Current | Real 2025 vs 2016-24. Add 2026 when useful |
| Scoring vs plays/yards | [scoring/](scoring/scoring_eda_report.md) | `scripts/scoring_eda.py` | Current | Real 2015-24 team-games, regression fits |
| Clock physics / pace | [clock/](clock/README.md) | `analyze_clock_physics.py`, `analyze_clock_pace_grid.py` | Current | Pace pool was rebuilt 2026-10-08, see audit Round 18 |
| Kicking timing, touchbacks | [kicking_timing/](kicking_timing/README.md) | `analyze_kicking_timing.py` | Current | 2021-25 |
| QB scramble yardage | [qb_scramble_yardage/](qb_scramble_yardage/README.md) | `analyze_scramble_yardage.py` | Current | 2020-25 |
| Returns (kick, punt, INT, fumble) | [returns/](returns/summary.md) | `run_returns_eda.py`, `fit_return_distributions.py` | Current | |
| Completion rate by target depth | [completion_by_depth/](completion_by_depth/README.md) | `analyze_completion_by_depth.py` | Current | Real 2021-25 |
| Chaos gates (sacks, INTs, penalties) | [chaos/](chaos/chaos_eda_report.md) | none found | Stale? | Real 2016-25 is fine. Sack gate was recalibrated 2026-07-22 so the sack findings predate it |
| Team pace stability | [team_pace/](team_pace/stability.json) | `analyze_team_pace.py` | No README | Only JSON/CSV. Result is summarized in AGENTS.md section 11.15 |
| Defensive predictiveness | [defense/](defense/predictiveness.md) | `analyze_defense_predictiveness.py` | Current | 2026-10-13. Result: defense is mostly noise at NFL sample sizes |

## Trench / DNA inputs

| Topic | Folder | Status | Notes |
|---|---|---|---|
| Run-block metrics | [run_block/](run_block/README.md) | Current | `run_run_block_eda.py`. Team-season CSV also lives loose at the root |
| Run-defense metrics | [run_defense/](run_defense/README.md) | Current | `run_run_defense_eda.py`. Same loose-CSV issue |
| Pass-block / pass-rush metrics | [pass_block/](pass_block/README.md) | Current | `analyze_pass_block_metrics.py`. Same loose-CSV issue |
| Trench distribution fits | `trench/` | No README | `fit_trench_multiplier_distributions.py`, `plot_trench_matchup_outcomes.py`. 6 charts and 3 fit CSVs, no write-up |
| Trench matchup vs outcomes | `trench_matchup_outcomes/` | No README | `analyze_trench_matchup_outcomes.py`. 3 CSVs only |
| Air yards sampler/model inputs | `air_yards/` | No README | 7 CSVs + charts for the 2026-07 retrain |
| Play selection model | `play_selection/` | No README | 12 CSVs + calibration plots from the pass-rate model |

## Model training diagnostics (not standalone research)

| Topic | Folder | Status |
|---|---|---|
| Win probability v0.1.0 | `wp_v010/` | No README (2 charts) |
| EFSD v0.1.0 | [efsd_v010/](efsd_v010/index.md) | Current |
| Field goal model v0.1.0 | `fg_v010/` | No README (5 charts) |
| 4th-down conversion v0.1.0 | `fd_conversion_v010/` | No README (2 charts) |
| YAC model v0.1.1 | `yac/` | No README (4 charts) |

## DFS / operational outputs (not football EDA)

| Topic | Folder | Status |
|---|---|---|
| Window-blend backtest | [window_blend_backtest/](window_blend_backtest/results.md) | Current (2026-10-07) |
| Optimizer draw source | `optimizer_draw_source/` | No README (2 JSON) |
| Smash-rate backtest | `smash_backtest/` | No README (2 JSON) |
| Real field stacking | `real_field_stacking/` | No README (1 CSV) |

## Historical (superseded)

| Topic | Folder | Notes |
|---|---|---|
| Sim v0.1.1 scoring/efficiency review | [sim_v_0_1_1_review/](sim_v_0_1_1_review/scoring_efficiency_diagnostics.md) | Generated 2026-05-17 on the v0.1.1 sim. Superseded by the clock_physics_v020 audit |
| Score-deficiency diagnostics | [score_deficiency/](score_deficiency/score_deficiency_diagnostics.md) | `diagnose_score_deficiency.py`, `analyze_kickoffs_2024.py`. Folder name is misleading: it also holds the 2024 kickoff EDA and matchup multipliers |

## Housekeeping to do

1. **Loose files at the root** (`run_block_*.csv`, `run_defense_*.csv`, `pass_block_*.csv`, `qb_scramble_rate_2025.md`, `display_cross_tabs.R`). The team-season CSVs are live inputs to `build_trench_dna_composites.py`, `build_trench_dna_pass_composites.py` and `fit_trench_multiplier_distributions.py`, so moving them breaks the trench DNA builds unless those scripts are updated in the same change. Leave them until that is done.
2. **11 folders have no README.** The charts exist but the question, data window and generating script are not recorded.
3. **Rerun the Stale? rows** with the current engine: `redzone_efficiency`, `3rd_down_check` and the sack parts of `chaos`.
4. `scripts/eda/` has 43 scripts and about 30 folders. Some scripts write only to `docs/audit/`, not here. See [scripts/eda/README.md](../../scripts/eda/README.md).
