# Rolling Availability Season Sim — Offseason Plan

**Status (2026-11-06): PARKED until the 2027 offseason.** Stage 1 ("one set of sims for the current week + past weeks") is DONE and
live; everything below is the not-yet-built Stage 2 and what sits after it. Nothing here is started.
**Owner call:** Cam. **Origin:** the 2026-11-06 conversation about why Rest of Season and the DFS site disagreed.

---

## 1. Goal (Cam's words, tidied)

The season-long / Rest of Season sims should play out the way a real season does:

1. **QB switches happen on a roll, week by week.** After each simulated week, every team with a pending QB change rolls
   for it until it happens (if it happens). The roll is MORE likely when the team is losing and/or the QB is playing badly,
   LESS likely when the team is winning and/or the QB is playing well. When a rookie/backup QB (e.g. Carson Beck) is
   starting, his skill players should get worse, because the sim uses his real inputs.
2. **Injuries are all-or-nothing.** A player on IR has NO fractional share of his stats. Each week from his earliest
   return week he either plays (full role) or doesn't. Never "33% of Charbonnet."
3. **Mostly automated.** The availability data and roll inputs are built by scripts; hand edits are exceptions, not the
   workflow.
4. **Same numbers everywhere (standing rule, [AGENTS.md](../../AGENTS.md) §8).** The DFS site, Current Season and Rest of Season
   show one set of sims. For the current week that means the DFS sims; for future weeks, the season-long machinery below.
5. **Later (separate project): in-season injury risk** — every player carries a small per-game chance of missing time.

Cam's examples for scale: Arizona's QB switch (Brissett -> Beck) might be ~10% per week for weeks 8-10, 20% in week 11, +10% each
week after; Charbonnet (SEA, IR) 0% until week 5 and certain by week 11. Those were *probability curves*; the decision on
2026-11-06 was to realize them as **weekly rolls inside each simulated season path**, not as blended shares.

## 2. Where things stand (verified 2026-11-06)

| Piece | State |
|---|---|
| Current week, Rest of Season | Uses the DFS sim rows. [scripts/simulation_runners/dfs_week_overlay.py](../../scripts/simulation_runners/dfs_week_overlay.py), called by `run_full_season_sim_2026.py` and `generate_matchup_win_probabilities_2026.py`. Tests: [tests/test_dfs_week_overlay.py](../../tests/test_dfs_week_overlay.py). |
| Past weeks, Matchups tab | DFS frozen pre-kickoff snapshots (`data/frozen/2026/week_NN/sim_results.json`). |
| Future weeks (current+1 .. 18) | STILL the season-long roster tree (`data/current_rosters/*_traits_2026.json`): no injuries, no QB swaps, blended through the last refreshed week. This is the gap this plan closes. |
| Week-aware roster trees | `scripts/roster_management/build_season_week_rosters_v_0_1_0.py` builds `data/current_rosters/week_NN/`. HARD step cutoffs only (a `return_week`, and `qb_swaps_2026.csv`'s single `effective_week`). Switched OFF (`NFLSIM_WEEK_AWARE`, default 0) 2026-09-08 after a playoff-phase crash that was never diagnosed. Trees are stale (last built 2026-09-06), ~1.8 MB/week, gitignored. |
| OOM history | The week-aware path once cached 18 x 32 roster trees in `BatchSimulator._json_cache` and ran out of memory; fixed in `batch.py` (per-week/DFS roster paths are not cached). Details: [2026_09_06_benchmark_results.md](2026_09_06_benchmark_results.md). |
| QB swap data today | [data/overrides/2026/qb_swaps_2026.csv](../../data/overrides/2026/qb_swaps_2026.csv): 4 rows (ARI wk12 Beck, ATL wk4 Penix, CLE wk5 Sanders, LV wk5 Mendoza). Cam says ~10 teams really needed curves, including MIA, NYJ, CAR and AFC teams (excluding JAX) -- **exact list not yet given; confirm in the offseason.** |
| Injury data today | `roster_slot` (`ir`/`pup`/`nfi`) + a single `return_week` per player on the 32 `data/overrides/2026/season_long/{TEAM}.csv` sheets. 99 = season-ending. |

### Sizing from the current sheets (2026-11-06, before the offseason roster expansion)
- 25 injured players with a real role (>4% target+carry share, or a QB) and `return_week >= 9`; 8 of them are season-ending (99),
  leaving ~17 that need return timing.
- 13 teams have 1-2 such uncertain-return players; 4 teams have a pending QB swap.
- If every combination of (QB state x injured-player-returned set) were pre-simulated for weeks 10-18: ~457 game pools vs 136 today.
  At ~15 s per 1,000-iteration pool (measured: the 2026-11-06 season refresh spent ~38 min on 150 games) that is ~1.9 h worst case.
- The count doubles per tracked uncertain player per team, so tracking all 53 + practice squad (OL, defense, non-fantasy skill)
  makes exhaustive pre-simulation impossible. The design below avoids it.

## 3. Why the current architecture can't do this

Today the season sim runs each of the 272 games once (1,000 iterations) and the 100-season Monte Carlo SAMPLES from those pools.
That assumes one roster state per game. A rolling system makes every season path its own story (Arizona's QB switches in week 10
of path 37 but week 13 of path 38), so a game's result distribution depends on the roster state THAT path has reached. This
path-dependence is almost certainly what made the earlier week-aware attempt expensive in time and storage.

Do NOT implement the ramps as blended shares for QBs: "10% Beck" is a 10% chance Beck starts, not a quarterback who is 10% Beck.
(Weather analogy: a 40% chance of rain is rain on 4 days in 10, not a drizzle every day.) Cam also rejected fractional shares for injuries.

## 4. Proposed design

### 4.1 Roster state and the weekly roll
- A team's **state** = (starting QB, set of material players currently unavailable). Material = role above a threshold OR a
  trench/defensive player whose effect the offseason EDA shows matters.
- After each simulated week in a path, for every team: roll each pending QB switch; roll each IR/PUP/NFI player's return from his
  earliest return week onward. Returns are all-or-nothing and persist for the rest of that path (no re-injury until the in-season
  risk layer exists).
- **QB roll odds** start as a hand-set base curve per team (what `qb_swaps_2026.csv` becomes) and are modulated by that path's
  results: team record / point differential so far, and the QB's own performance read from the SAME sampled iteration that produced
  the game result (the players parquet carries per-iteration QB stat lines). Losing/poor -> more likely; winning/good -> less.
  The first version should use a simple, auditable modulation (logistic on recent margin and QB efficiency); learning it from data is Phase 4.
- **Return roll odds:** from the earliest return week, a per-week hazard so the cumulative curve hits ~certain by the latest
  expected week (Charbonnet-style: 0 until wk 5, ~certain by wk 11). Hand/automation-set per player.

### 4.2 Game pools by state (the cost control)
- A **pool** = 1,000-iteration sim of one game under one (home state, away state) pair, cached on a key of
  (game_id, home state hash, away state hash, engine/roster-input version). Simulate **lazily** the first time any path reaches that
  pair; most combinations never occur. Teams with no uncertainty share the single pool the season sim already makes.
- Roster trees for a state are built the same way the DFS tree is (season-long base + the week-sheet logic: unavailable players
  zeroed and their share redistributed pro rata among active same-position teammates; QB via `starter_override`).
  Reuse `resolve_week_rows` / `apply_sheet_to_traits`, do not fork them.
- Keep only summary results per path (record, points, playoff outcome, per-player season totals). Do NOT store per-path rosters
  or per-path per-game rows.
- Current-week games keep reading the DFS parquet (real news beats a forecast). When a future week becomes current, the DFS
  compile takes over and the forecast is discarded. Past weeks stay frozen.

### 4.3 Offseason-scale fallback: additive deltas (test first)
If exact lazy pools are still too heavy once all 53 + practice-squad players are tracked, test whether a player's/QB's effect
is additive: simulate each swap/injury ONCE (e.g. Beck instead of Brissett costs ARI X points of margin and Y of total), then shift
the baseline pool's scores by the sum of the active deltas. This is cheap and storage-light but approximate (assumes the effect does not
depend on the opponent or on other absences). The Phase 0 test decides which method is used.

### 4.4 Automation (Cam: "mostly made by scripts")
Inputs the scripts should assemble, with hand edits only as exceptions in one override file:
- QB depth chart + benching signals; IR/PUP/NFI lists with return windows; practice-squad/53-man membership.
- Existing pipelines to build on: `scrape_team_status.py` + `diff_team_status.py` (official team sites: roster/depth/injury),
  `scrape_nfl_rosters_v_0_1_0.py` (nfl.com 53-man), `src/scrapers/dk_injury_report.py` (DK status + blurbs), the roster/status
  ledgers (`dfs_status_ledger.py`), and nflverse injury reports (candidate; verify coverage).
- **Sources still to find (offseason research item):** return-timeline estimates for IR players, and status for non-fantasy
  players (OL, DL/LB/DB, backup TE/WR) incl. the practice squad. Cam's reason: 2-3 targets/game from "irrelevant" players, and
  trench/defensive units, change how games play over a season.
- Default when no curve exists: current behavior (hard `return_week`, existing `qb_swaps_2026.csv` effective week) so nothing breaks.

## 5. Phases (each ends with a check-in, tests separate from implementation)

| # | Phase | Output / done when |
|---|---|---|
| 0 | **Groundwork.** (a) Diagnose the undiagnosed playoff-phase crash behind `WEEK_AWARE_ROSTERS`. (b) Additivity test (section 4.3) on 4-6 QB swaps and a few injuries. (c) Measure real rates from nflverse history: QB benching vs record/performance, IR return timing by injury type, per-position games-missed rate. | Crash root-caused; additivity verdict (yes/no/partly); measured rate tables in `docs/eda_outputs/`. |
| 1 | **Data layer.** Availability/curve file(s) + generators, 53-man + practice-squad tracking, source decisions. | Every team has a complete, script-built state table; hand-override file only holds exceptions. |
| 2 | **QB-only rolling.** Path-dependent season MC with QB roll + lazy state pools (or deltas per Phase 0). | A season with no uncertainty reproduces today's output exactly; QB-swap teams' win odds move in the expected direction. |
| 3 | **Injury returns, all-or-nothing.** Add the return roll for material players. | Same invariants; run-time and storage inside the budget set in Phase 0. |
| 4 | **Learned roll models.** Replace hand base curves with ones fitted to Phase 0's measured rates. | Backtest on 2021-2025 beats the hand curves. |
| 5 | **In-season injury risk** (separate project: EDA, model, extensive testing). Every player gets a per-game availability hazard by position/usage; reuses Phase 2-3 machinery. | Projections stay calibrated vs Vegas totals and real win totals. |

Rough order of effort: 0 small, 1 medium (mostly sourcing), 2 large, 3 medium, 4-5 each a project of their own.

## 6. Acceptance tests to write alongside the code
- Determinism: same seed -> identical season outputs; cache key changes whenever a roster input or `game_engine.py` changes.
- Invariants: a path with no uncertain players equals the current single-pool sim; the current week always equals the DFS parquet
  ([tests/test_dfs_week_overlay.py](../../tests/test_dfs_week_overlay.py) pattern); frozen past weeks never change.
- Mechanics: a returned player never becomes unavailable again within a path; a QB switch persists once rolled; roll probabilities are
  monotone (worse record or QB play never lowers the switch chance).
- Budget: wall-clock and on-disk size of a full refresh vs the Phase 0 limits.
- Re-run the standard engine verification sequence in AGENTS.md §7 and `scripts/audit_play_continuity.py` after any `game_engine.py` touch.

## 7. Risks and known weak spots
- Playoff-phase crash (undiagnosed) and the OOM history: the new loop passes through the same code; keep roster trees out of class-level caches.
- The season Monte Carlo today samples games independently; the rolling design fixes the QB/injury correlation across a path
  but the rest of the independence assumptions remain.
- Roll-model circularity: a QB's chance of being benched depends on his sim performance, which depends on the sim's QB inputs.
  Validate against real benching history before trusting win totals.
- Injury risk applied to everyone will lower aggregate projections; recalibrate against Vegas totals (Phase 5).
- QB cpoe is already over-weighted ~2x vs real games ([AGENTS.md](../../AGENTS.md) §8); a QB swap's modeled effect inherits that. Fix or account for it first.
- Hand-set return weeks are guesses by nature; the automation should record its source and date so stale ones are visible.

## 8. Open questions for Cam (offseason)
1. The final list of ~10 QB situations (MIA, NYJ, CAR, which AFC teams exactly) and each one's base curve.
2. Is "material player" a share threshold, or should the offseason EDA decide per position (OL/DL/LB/DB)?
3. How should a player returning from IR be treated in his first week (snap/usage ramp), or is "full role immediately" fine for v1?
4. Where should the per-path summaries live, and how many seasons per refresh (today 100)?

## 9. Pointers
- Conversation record and Stage 1 details: [WORKLOG.md](../../WORKLOG.md) 2026-11-06 part 2 and part 3.
- Why the two roster trees differ and how they are built: [window_blend_rollout_plan.md](window_blend_rollout_plan.md) section 0.
- Week sheets / return weeks: [DEVELOPMENT.md](../../DEVELOPMENT.md) section 5.
