# RUNBOOK.md — Recurring Manual Operations

# Status: live | 2026-11-10

The chores that currently have to be run **by hand** to keep the NFL sims, DFS
projections, and ownership model current during the season. These are
operations, not roadmap work (roadmap → `PROJECT_ROADMAP.md` / `GOAL_TRACKER.md`).

**The NFL week starts Tuesday** (the day after MNF).

Every task has a **Mode**: `manual` (someone has to run it) or `automated`
(it runs on a schedule and is only listed so its health can be checked). The goal
is to move as many rows to `automated` as possible. This file is the list of
automation candidates. When a task gets automated, flip its Mode and write the
decision in [DECISIONS.md](DECISIONS.md).

All commands run from the repo root with `venv\Scripts\python.exe` (see AGENTS.md §8,
where a bare `python` can pick up the wrong interpreter). `<W>` = the week being
prepared, `<W-1>` = the week that just finished.

---

## Weekly — Tuesday (close out last week, build next week)

Run top to bottom. Order matters: each group feeds the next.

### A. Last week's real data

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| A1 | Refresh player/team DNA from last week's real PBP + NGS. **Keep `--blend-mode two-store`**: without it only the season-long store updates and the DFS week is built from a stale `dfs_base` | `scripts/roster_management/refresh_weekly_dna_v_0_1_0.py 2026 <W-1> --blend-mode two-store` | manual | nflverse has published `<W-1>` data | (also rewrites the two files in A1b)
| A1b | Refresh ONLY live team PROE (nflverse `pass_oe`) + team pace / no-huddle tendencies -- same files A1 writes, for a standalone re-pull | `scripts/roster_management/refresh_live_proe_v_0_1_0.py 2026 <W-1>` then `scripts/roster_management/refresh_team_pace_v_0_1_0.py 2026 <W-1>` (writes `data/dna/proe_live_2026.json`, `data/dna/team_pace_2026.json`) | manual | nflverse has published `<W-1>` data |
| A2 | Rebuild real season-to-date standings / stats / leaders (Current Season page) | `scripts/simulation_runners/build_actual_season_stats_2026.py` | manual | — |
| A3 | Rerun the rest-of-season sim + all season reports + playoff/draft odds (Rest of Season page, Home page odds). ~30-57 min | `scripts/simulation_runners/refresh_rest_of_season_2026.py` (NOT `regenerate_2026_reports.py`, which skips the picture build and leaves playoff/bye/champion odds and the Playoff Picture / Draft Order tabs stale; never `run_full_season_sim_2026.py` alone) | manual | A1, C3 (so the current week's DFS sim is overlaid) |
| A4 | Refresh the 4th Down Explorer "Browse All" index (adds newly completed games, a few minutes). Use `--rebuild` after any change to `decision_engine.py`, `espn_adapter.py` or `conversion_gains.json` | `scripts/audit/fourth_down/build_fourth_down_index.py [--rebuild]` (writes gitignored `data/fourth_down_index/2026.json`; the tab's own refresh button does the same) | manual | games final on ESPN |

### B. Ownership model (retrain on the newest settled slates)

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| B1 | Download DK **Export Full Standings** CSV for each contest to track, save it into its slate folder | draftkings.com → contest → Export → Full Standings. Naming: `data/dfs_ownership/README.md` step 2 | manual (browser) | contests settled |
| B2 | Rebuild the ownership dataset | `scripts/dfs_ownership/build_ownership_dataset.py` | manual | B1 |
| B3 | Settle paper trades / analyze the field / sim replay (Evaluation page) | `scripts/dfs_ownership/score_paper_entries.py --year 2026 --week <W-1>`, then `eval_field.py` and `sim_replay_field.py` with the same flags | manual | B2 (sim replay also needs the `<W-1>` week sim on disk) |
| B4 | Retrain both ownership models (classic + showdown) | `scripts/dfs_ownership/train_ownership_model.py` (always saves, prints a coverage caveat; see its docstring) | manual | B2 |
| B5 | *(optional)* Backtest the heuristic against actuals | `scripts/dfs_ownership/calibrate_ownership_model.py` | manual | B2 |

### C. Build next week's DFS projections

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| C1 | Build the `<W>` override sheets from season_long + status ledger | `scripts/roster_management/build_week_overrides_v_0_1_0.py <W>` | manual | A1 |
| C1a | Hand-check the `<W>` share sheets: every column sums to 1.0, no out/practice-squad player holds share, review SPIKE flags (C1 now normalizes shares automatically) | `scripts/roster_management/audit_week_shares_v_0_1_0.py <W> [TEAM] [--flags-only]` | manual | C1 |
| C2 | Compile the sheets into the DFS roster tree (also applies the hand-edited `data/overrides/2026/qb_rate_overrides.csv` -- QB cpoe / air yards / sack / scramble overrides) | `scripts/roster_management/apply_team_week_overrides_v_0_1_0.py <W>` | manual | C1 |
| C3 | Run the week sim (feeds optimizers + ownership inputs) | `scripts/simulation_runners/run_week_sim_2026.py <W>` (10k iterations default) | manual | C2 |
| C4 | **Shortcut for A1 + C1 → C3 + verify.** One command: refresh DNA through `<W-1>`, build sheets, compile rosters, run the sim, confirm the DFS API lists week `<W>` (flags `--skip-refresh`, `--skip-sim`). The DFS site picks the week up on its own: `/api/weeks` lists every week that has both `dfs_week_N_*.parquet` files, so no code edit or restart is needed (hardcoded list removed 2026-10-13) | `scripts/roster_management/setup_week_v_0_1_0.py <W>` (refreshes with `--blend-mode two-store` and aborts via `check_store_freshness()` if the season-long or `dfs_base` store has `max_week` below `<W-1>`; if you skip `setup_week`, check `max_week` in all three roster stores yourself) | manual | nflverse has published `<W-1>` data |
| C5 | **Quick site refresh after any week sim or resim** (seconds): copy the current week's DFS rows into the season parquets, then rebuild the Matchups file so Rest of Season / Current Season show the same week-`<W>` numbers as the DFS site. Standings and odds still need A3 | `scripts/simulation_runners/dfs_week_overlay.py` then `scripts/simulation_runners/generate_matchup_win_probabilities_2026.py` | manual | C3 (or a D1 resim) |
| C6 | **Create the week's data folders** (do this before Wednesday 8 PM, when the ETR file arrives). Makes `data/etr/week <W>/{main_slate,TNF,SNF,MNF}/` and, for whatever DK has posted, the ownership slate folders. Then drop each ETR export into its folder | `scripts/dfs_ownership/snapshot_slate_salaries.py --week <W>` (same command as D3; safe to rerun, existing ETR folders and files are left alone) | manual | — |

---

## Daily — Wednesday through Sunday (and Monday before MNF)

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| D1 | **Injury news**: check practice reports / designations, then set Active/Inactive | Run Tools > **Injury Report**, then clear its **Roster check** notices (stale sims, starting QB, DK-says-out; also `roster_check.py`). IR players stay held until `ir_tracker.py release`. Check the news (manual). Toggle in the DFS site's **Game Explorer** (writes the sticky `data/overrides/2026/dfs_status_ledger.json`). Then C1 → C2 for the week, and `resim_games_2026.py <W> <AWAY>_<HOME> ...` for affected games only (cheaper than a full C3), then C5 so the analytics site's Matchups follow | manual | C3 done once this week |
| D2 | **Vegas lines**: pull the latest consensus spread / total / moneylines | DFS site navbar **Refresh Vegas** button (`POST /api/refresh_vegas_lines`), which overwrites `data/external/schedule_2026.csv` from nflverse | manual | DFS API (8002) running |
| D3 | **Pre-lock salary snapshot** (slate days only): freeze DK pool + Vegas as ownership features | `scripts/dfs_ownership/snapshot_slate_salaries.py --week <W>` (one run saves showdown, main and smaller Classic slates; no `--main` needed. Rerun before each new lock; locked Classic slates keep their saved prices. Missed a Classic slate: `--backfill --no-showdown`; missed a showdown game: `--backfill --game <AWAY>_<HOME>`. Plain `--backfill` overwrites saved showdown files with a late fetch) | manual | D2 (Vegas is read from the schedule CSV) |
| D4 | **DK standings to export** (daily, and after each slate day): pulls the DK lobby, tops up the durable contest watchlist, and rebuilds the click-through page `data/postmortem/export_worklist.html` with only the contests on the shortlist (rules in `contest_watch.is_wanted`: named tournaments from $20K up, qualifiers, the $15-and-under Ultimate Main Event satellites, and Showdown only for Thu/Sun-night/Mon-night and isolated games). `--open` opens it in Chrome/Edge, where each section has an **Open next 10** button (allow pop-ups once); click **Export Lineups to CSV** on each tab, leave the zips in Downloads. DK keeps a settled contest's file ~10 days, so rows turn red at 2 days left. If the page is open in Word the run writes a time-stamped copy instead. `--all` lists everything; `--week N` limits to one week | `scripts/dfs_ownership/contest_watch_daily.py --open` | manual (browser clicks) | — |
| D5 | **Check the downloads** before filing them: removes double downloads (identical copies deleted, differing ones moved to `Downloads/duplicate_standings`), compares Downloads with the shortlist, and opens `data/postmortem/download_check.html`: **READY** or **NOT READY**, with a link to each missing contest (plus which never filled and which are still live). Rerun until READY. `--skip <id>` gives up on a contest that will never exist | `scripts/dfs_ownership/contest_watch_daily.py --dedupe --open` | manual | D4 |
| D6 | **File the downloaded standings** (once D5 says READY): reads `contest-standings-<id>.zip` from Downloads, looks up each contest, saves `<name>_<fee>_<N>max.csv` + its payout table under the right week and slate, then rebuilds the worklist. Safe to rerun; contests already on disk are skipped. `--archive-zips` moves filed zips to `Downloads/imported_standings` | `scripts/dfs_ownership/contest_watch_daily.py --import --archive-zips` | manual | D5 (feeds B1/B2) |

**Game-day order (Thu / Sun / Mon):** D2 → D1 (final inactives ~90 min before kick) → resim affected games → D3 before lock.

---

## Monthly / as-needed

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| M1 | Check roster sheets for players who left their team (trades / cuts) | `scripts/roster_management/audit_2026_roster_staleness.py` (report only) | manual | — |
| M2 | Refresh the nfl.com 53-man roster cache | `scripts/roster_management/scrape_nfl_rosters_v_0_1_0.py` | manual | — |
| M3 | Back up critical untracked assets | `scripts/data_utils/backup_critical_assets.py` (needs B2 credentials, see WORKLOG) | manual | — |

---

## Planned — prediction markets (priority: ASAP, see DECISIONS.md 2026-09-23)

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| P1 | Pull Kalshi / Polymarket NFL game prices | **Not built.** Design options in `docs/implementation_plans/sim_vs_market_comparison_plan.md` (Option C) | automated (target: hourly, daily minimum) | — |

The analytics Home page's **Awards Watch** (MVP / OPOY / ROY) is built to show this feed (`AwardsWatch.jsx`); until P1 exists it shows "Odds feed not connected yet."

| # | Task | How | Mode | Depends on |
|---|---|---|---|---|
| P2 | Weekly **Featured article** on the analytics Home page (hand-written piece on a key decision from a recent game) | **Not built.** `FeaturedArticle.jsx` takes an `article` prop; Phase 2 (markdown store + API endpoint) is not written, so the slot shows its placeholder | manual (writing) | — |

Must be **automated from day one**. A manual pull defeats the purpose for a price
that moves. If hourly isn't feasible, daily is the floor.

---

## Automation candidates (ranked by payoff ÷ effort; a suggestion, not a decision)

1. **D2 Vegas refresh.** One nflverse call, already a function (`src/data_pipeline/vegas_lines_refresh.py`). Easiest win. Doing it alongside P1 means one scheduler for all "market" data.
2. **P1 prediction markets.** Required automated anyway.
3. **A1 → A2 → C1 → C2 → C3 Tuesday chain.** Deterministic scripts, but A1 waits on nflverse publishing, so it needs a "data available yet?" check before running.
4. **B2 → B4 ownership retrain.** Scriptable, but B1 (DK export) is a manual browser download. Automating B1 is the real blocker (see `docs/todo/dk_contest_api.md`).
5. **D1 injury news.** Hardest. Reading news is judgment; an automated feed could *flag* designation changes, but the Active/Inactive call stays human.
