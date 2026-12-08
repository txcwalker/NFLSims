# Goal-to-go distance fix: before/after audit

Status: complete | 2026-10-23 | branch `fix/goal-to-go-distance`

Fix: `_cap_distance_to_goal()` in `src/nfl_sim/game_engine.py`, called once at the end of `simulate_play_step`. Bug and diagnosis: [docs/eda_outputs/touchdown_lengths/README.md](../../eda_outputs/touchdown_lengths/README.md). Test: `tests/test_goal_to_go_distance.py`.

Full audit (`run_weeks_1_to_4_2025.py`, 64 games x 1000), same engine except the fix. Real = `historical_eda_metrics.json`.

| Metric | Before | After | Change | Real |
|---|---|---|---|---|
| pass TDs / game | 1.662 | **1.468** | -11.7% | 1.458 |
| sacks / game | 2.464 | 2.430 | -1.4% | 2.411 |
| pass yards / game | 228.69 | 227.28 | -0.6% | 234.67 |
| completion % | 63.58 | 63.49 | -0.1% | n/a |
| offensive snaps / game | 122.85 | 122.58 | -0.2% | 123.82 |
| total snaps / game | 153.11 | 152.67 | -0.3% | 154.79 |
| penalties accepted / game | 12.27 | 12.22 | -0.5% | 12.00 |

Nothing else moved enough to need recalibration. Pass TDs per game went from 14% over real to on target.

Files: `baseline_pre_fix_metrics.json`, `post_fix_metrics.json`.
