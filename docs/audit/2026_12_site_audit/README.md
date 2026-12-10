# Site audit, December 2026

Both sites, audited 2026-12-08 on the working copy after PR #4 was merged. Findings 1 and 3 were
fixed the same day; the rest are open. Pick the numbers you want done.

**How to read "evidence":** *seen* = observed in the browser, *measured* = checked against the
source files, *code* = read in the code but not triggered.

## Already handled, needs a commit

**Week 14 would not load.** `data/frozen/2026/week_14/meta.json` was invalid JSON, so
`/api/week_projections` and `/api/week_sim_results` returned errors for week 14. Two page loads
saving at once shared one temporary file name. Another session repaired the file and changed
[week_freeze.py](../../../src/api/week_freeze.py) and its test. Week 14 loads again, but when this
was written those code changes were **not committed**.

## Ranked findings

| # | Finding | Evidence | Size |
|---|---|---|---|
| 1 | **Fixed.** Optimizer shows placeholder players when week data fails to load | seen | medium |
| 2 | Game Explorer drops the first game's sim after a week change | seen, weeks 12 and 13 | small |
| 3 | **Fixed.** A failed load can be autosaved over saved optimizer work | code | small |
| 4 | Injury Report and roster toggle can hang on "Running..." | code | small |
| 5 | Game Center "EPA per play" ignores points scored | seen + code | medium |
| 6 | Rest of Season odds are older than the page says | measured | small |
| 7 | DFS Summary fills gaps with invented values | seen | small |
| 8 | Single-game win probability gives every tie to the home team | measured | small |
| 9 | Analytics site shows "no data" when a request fails | seen | small |
| 10 | "New sims finished" banner appears when no sims ran | seen + code | small |
| 11 | Weekly Summary and Cash Lineups open on Week 1 | seen + code | small |
| 12 | Rankings takes about two minutes on a cold load | measured | medium |
| 13 | Opening a page writes data | seen | needs a decision |
| 14 | Contest payout tables stop at week 5 | measured | data entry |

Recommendation: 1 to 4 first (they can cost lineups or saved work), then 5 and 6 (wrong numbers on
screen).

### 1. Placeholder players after a failed load

While week 14 was broken, the Optimizer and ETR Optimizer showed a full player pool built from the
static roster file: one default salary and one flat projection per position, and players on old
teams. "Generate" stayed enabled. The only warning said to run simulations, and the navbar still
said it was connected. The ETR page said it was showing sim projections, which was not true.

- Cause: the last-resort branch of `buildPlayerPool` in
  [optimizerShared.js](../../../frontend/src/optimizerShared.js#L449).
- Same family (code only): `safeFetch` in [api.js](../../../frontend/src/api.js#L13) returns mock
  weeks, games, rosters and sim results after its retries, and `optimizeLineups` returns random
  made-up lineups if the solver request fails.
- Showdown, Leverage and DFS Summary showed empty states ("run a game", "0 players") with no error.
- Suggested fix: show an error with a retry button, and disable Generate. Remove the mock fallbacks.

### 2. First game's sim disappears

Change the week in Game Explorer: the first game's card shows no SIM line, and that game is missing
from the Showdown Optimizer's game list. The roster request finishes after the week's results have
loaded, but still holds the old empty value and writes it back over them
([Simulator.jsx](../../../frontend/src/pages/Simulator.jsx#L995)).

### 3. Autosave over saved work

`getWorkspaceSlot` and `getOptimizerState` in [api.js](../../../frontend/src/api.js#L1080) return
empty data when the request fails, the same as "nothing saved yet". The autosave then runs as soon as
the page is ready (opening the Optimizer sends a save with no click), so it can replace a real slot
with a blank one. Not triggered, to avoid touching saved data.

### 4. Hang on "Running..."

`resim_games` raises `SystemExit` when the week has no sim yet, or a matchup is not on the schedule
([resim_games_2026.py](../../../scripts/simulation_runners/resim_games_2026.py#L65)). `SystemExit`
is not caught by `except Exception`, so it passes through
[injury_apply.py](../../../scripts/roster_management/injury_apply.py#L140) and
[injury_report_job.py](../../../src/api/injury_report_job.py#L89): the background thread dies and the
status stays "running" until the API restarts. The roster-toggle job in
[app.py](../../../src/api/app.py#L4015) has the same catch. Fix: raise an ordinary exception.

### 5. EPA per play

For the week 13 Monday game, the team that won by 26 with no turnovers shows a negative figure. The
calculation compares field-position value from one play to the next and never adds points
([app.py](../../../src/api/app.py#L4418)), so a touchdown counts as handing the opponent the ball.
Fix: credit scoring plays, or hide the row until then.

### 6. Rest of Season odds

The page is headed Week 14, says it includes real results through the last completed week, and says
"Sims last run Dec 6". Standings, playoff and draft odds actually come from
`docs/reports/rest_of_season_picture_2026.json`, built Dec 2 with 179 games played. 193 had been
played, so all of week 13 is missing. Fix: show the file's own "as of" week, and rerun the weekly
rest-of-season refresh.

### 7. DFS Summary placeholders

Players with no salary show the minimum salary, missing ownership shows as a bare "%" or a default
number, and the opponent column reads "vs --" for every simulated game, which can put an unpriced
player at the top of the list looking cheap
([DfsSummary.jsx](../../../frontend/src/pages/DfsSummary.jsx#L532)). The page is not in the navbar
but the "Slate DFS Summary" button opens it.

### 8. Ties

[app.py](../../../src/api/app.py#L5921) sets home win probability to one minus away win probability,
so ties count for the home team (about 1.4 points per game). The Evaluation grading splits ties, so
the two disagree. Separately, 1.35% of simulated games end tied against 1 of 193 real ones, which
may be worth a look in the engine's overtime logic.

### 9. Analytics site on a failed request

On first load, while the API was still starting, Home said "No games found for this date" and "No
data yet", and did not retry. A reload of the page content filled it in.
[api.js](../../../frontend_analysis/src/api.js) returns empty values on any error.

### 10. Sim banner

The DFS banner says "New sims finished at <time>" whenever a roster file changes, even if the week's
sims are days old, and the time has no date. See [App.jsx](../../../frontend/src/App.jsx).

### 11. Default week

[SlateLeaders.jsx](../../../frontend/src/pages/SlateLeaders.jsx#L87) and
[CashLineups.jsx](../../../frontend/src/pages/CashLineups.jsx#L62) start at week 1 instead of the
current week.

### 12. Rankings load time

116 seconds for the first request after an API start, 3 seconds after. The page says about 30.

### 13. Page loads that write

- Loading week data saves frozen snapshots and slate pins (tracked files).
- Opening an optimizer page saves a workspace slot.
- Opening Bankroll re-grades paper entries. `run_grading` with a week argument would replace the whole
  results file with that one week; no current caller passes one.

Decide which of these should happen only on a button press.

### 14. Payout tables

`payouts.json` exists for weeks 1 to 5 only. Contest Structures stops there, and later weeks'
payout-based results rest on estimates.

## Cleanup, last

- WAR page is a wireframe with made-up numbers.
- Static claims on both home pages (run time; the analytics card's playoff iteration count does not
  match the 3,000 seasons the season page describes).
- Testing Lab and Bot Test Feed are still in the analytics navbar. The bot feed's entries are from an
  August dry run, and show no date.
- Unused mock constants in the analytics `api.js`.
- Game Center opened by URL without a game shows "Syncing" forever. Finished games show an empty
  quarter label and a leftover down-and-distance.
- Debug `console.log` lines in DFS Summary; a chart sizing warning on the analytics site.
- The `venv` was moved after it was created, so launchers such as `pytest.exe` do nothing. Use
  `python -m pytest`, or rebuild the venv.
- `AGENTS.md` points to `../LOCALHOST_PORT_REGISTRY.md`, which does not exist.

## Checked and matching

- Current Season standings, points for and against: all 32 teams match the schedule file.
- League leaders match nflverse player totals.
- Week 13 sim scores: all 14 games match between the frozen snapshot and the sim files.
- Week 13 salaries: all 242 priced non-defense players match the pre-lock snapshot.
- All other pages opened without failed requests or console errors.

## Not covered

Nothing that changes data was clicked: Run Injury Report, line or season refreshes, roster toggles,
resims, week freeze, saves. Lineup generation, Run Engine, the 4th-down calculator, FanDuel mode and
narrow screens were not tested. Another session was editing `App.jsx`, `Optimizer.jsx`,
`ShowdownOptimizer.jsx` and `pagesConfig.js` during the audit, so those pages may have changed.
