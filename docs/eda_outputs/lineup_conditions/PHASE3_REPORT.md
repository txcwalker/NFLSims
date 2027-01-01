# Phase 3 report: API endpoint and the Tipping points card

Date 2026-12-18. What shipped (locally, uncommitted):
- [src/api/tipping_points_job.py](../../../src/api/tipping_points_job.py): finds the game's ONE-GAME ETR Showdown export, runs the Phase 2 engine at 600 draws in a **detached subprocess** (`python -m src.api.tipping_points_job`), writes a cache keyed on (file path, file mtime, draws, engine version) under `data/interim/lineup_conditions/cache/` (gitignored: it carries ETR numbers). A re-dropped ETR file recomputes by itself. Statuses: ready / running / unavailable / failed (with retry).
- `POST /api/tipping_points` in [src/api/app.py](../../../src/api/app.py) (`{away_team, home_team, week, retry}`; polls the same call).
- `getTippingPoints` in [frontend/src/api.js](../../../frontend/src/api.js) (failure is `{status:'failed'}`, never empty data) and [TippingPointsCard.jsx](../../../frontend/src/components/TippingPointsCard.jsx), mounted above the player pool in [ShowdownOptimizer.jsx](../../../frontend/src/pages/ShowdownOptimizer.jsx), collapsed by default. Works in both Our Sims and ETR mode (it reads the ETR file itself). Nothing is read from or written to optimizer state.
- Tests: [tests/test_tipping_points_job.py](../../../tests/test_tipping_points_job.py) (9: refusal, run-once, stale marker, cache, re-dropped file, failure/retry, corrupt cache, payload shape). Whole suite: 854 passed.

## What the card shows
One row per player: salary, ETR projection; for CAPTAIN: ownership, score where he is the optimal captain, score where a lineup built around him stays within 8.5% of the best possible (the top-1% line), and his chance of reaching the optimal level; for FLEX: ownership, optimal RANGE (above its top end he is better as captain), top-1% score, chance in range. A legend explains each term; the footer gives draws, the ETR file name and its save time ("ownership moves between Wednesday and Sunday").

## Checked
- Endpoint over HTTP: ready (cached, 100.7 s first run for week 14 MIN @ NE), unavailable (KC @ DEN, no file).
- Browser (Showdown Optimizer, week 14, MIN @ NE): card renders the 29-player table; KC @ CIN shows "The ETR file found covers more than this game; tipping points need the one-game Showdown export" (only the main-slate file exists for it).
- Not browser-tested: the 'running' view (the cache already existed) and 'failed' view; both are covered by the job tests, the UI branches are straightforward.

## Decisions / limits
- Primetime-only falls out of the data: only one-game ETR Showdown exports qualify, so the card says so on any other game rather than guessing from a slate file.
- The optimal-captain column shows whole points (it moves about 1 point between runs); other columns one decimal.
- A multi-user or hosted build would start a CPU-heavy job per request; fine for local use (DFS site is local), revisit if this is ever published (the Bankroll/Post Mortem pages are already dev-only).
- The cache is not shipped: a fresh clone recomputes (~2 minutes) on first open.
- Numbers are not yet checked against finished slates (Phase 4).
