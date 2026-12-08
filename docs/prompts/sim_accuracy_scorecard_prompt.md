# Task prompt: build the sim accuracy scorecard (handoff from the showdown field study)

Paste this to start a new conversation. Read, in order: `AGENTS.md` (§0, §8), `DEVELOPMENT.md`, then
`docs/eda_outputs/showdown_field_study/README.md` (what was found and why this task exists).

## Why
The showdown field study showed the sim's projections are the weak link: lineup-ranking skill is far below what the sim believes (AUC for the
real top 1% of 0.52-0.56 vs ~0.73-0.78 if calibrated), player points correlate 0.48 with outcomes against a 0.59 noise ceiling, and the sim's
game margin is worse than Vegas (MAE 10.9 vs 9.4) with compressed totals (slope 0.41 on Vegas totals). Before changing the engine we need a
fixed yardstick that tells us how accurate we can expect to be and whether a change helped, **without grading on DFS results alone**.

## What to build (Cam approved the design; he wants the three layers + naive baselines)
A repeatable scorecard, one script (+ a markdown report), under `scripts/evaluation/` (suggested: `sim_accuracy_scorecard.py`, reuse the
logic in `scripts/evaluation/showdown_field_study/phase3b_ceiling.py`, `phase3b_calibration.py`, `phase3b_volume_eff.py`; actuals via
`src/evaluation/player_actuals.py`, sims via `data/interim/dfs_week_N_{players,games}.parquet`, graded table via
`scripts/evaluation/showdown_field_study/build_player_eval_cache.py`). Weeks 1..N parameterised; every number reported with its sample size.

**Layer 1 - inputs we can check cleanly (volume):** team plays and pass rate (PROE) per team-game; player targets, carries, pass attempts
(and snaps/routes if a source exists). Metrics: correlation, MAE, top-k identification (of each week's top-k projected at a position, how many
finish top-k) - each shown as *real* vs *noise ceiling* (a perfectly calibrated sim scored against its own draws, see `phase3b_ceiling.py`).
**Layer 2 - conversion:** yards per opportunity, TD rate, catch rate; judged over many games (they are noisy, they did not persist week to week).
**Layer 3 - final distribution calibration:** share of actuals outside the sim's q10/q90, PIT histogram and sd (0.289 = calibrated), by position
and projection bucket, plus team DK totals and game total/margin (PIT, MAE vs Vegas).

**Baselines every metric must be compared against (not yet built - do this first):**
1. The player's trailing average (last 4 games, and season-to-date) as a projection.
2. DK salary as a market proxy (data/dfs_ownership/ salary history; `data/dfs_ownership/_processed/salary_history.parquet`).
3. For games: the Vegas line/total. If the sim does not beat a baseline on a layer, say so plainly.
Report skill = improvement over each baseline AND distance to the ceiling.

## Deliverables
- The script, a short `docs/eda_outputs/sim_accuracy_scorecard/README.md` (what it measures, how to read it, first results), and a test for the
  pure metric functions in `tests/` (hand-computed small cases; run the full suite).
- First results on weeks 1-7, plus a forward check on week 8+ once actuals exist.
- Keep it read-only with respect to the engine; no changes to `game_engine.py`.
- Update `WORKLOG.md` (and AGENTS/DEVELOPMENT if new files/commands). Relative links only, no absolute paths, no version numbers in filenames.

## Constraints / gotchas
- Use `venv\Scripts\python.exe` (Python 3.12), not bare `python`.
- Kicker rows do not exist in the sim; DST exist; restrict player metrics to QB/RB/WR/TE with projection >= 5 DK unless stated.
- nflverse `spread_line > 0` = home favoured; sim parquet `spread` is away-minus-home (opposite). Normalise to home-minus-away.
- Schedule/game_id matching: use the unordered team pair; `LAR` vs `LA` differ between folders.
- Sim iteration files are the latest sims (kicked-off games are locked, so they are the pre-kickoff sims).
- Check in with Cam after the baselines (first step) before building all three layers; he prefers discussion, pros/cons and a recommendation before big steps.

## Out of scope (separate threads)
Fixing the totals compression, tail recalibration, a production Vegas-anchor switch, structural-efficiency inputs: decide these AFTER the scorecard
exists, using it as the yardstick. Showdown-specific leftovers stay in the showdown study thread.
