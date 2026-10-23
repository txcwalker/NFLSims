# AGENTS.md — NFLSims AI Handoff Contract
<!-- Token-efficient AI-to-AI handoff. Updated: 2026-09-04 (all 32 teams reviewed + applied; apply_team_season_overrides now syncs traits.json's player SET, not just values, to the sheets -- fixed a real deleted/added-player gap) -->

---

## 0. Current Priorities (active as of last session)

<!-- Audit H2 (2026-09-22): this section used to be ~68 lines of full session
narrative, every bullet ending "Full detail: WORKLOG.md <date> entry" -- i.e.
100% duplicated there. Trimmed to a pointer + the genuinely-still-open
constraints, pulled forward as of the 2026-09-04 session (the last time this
section was updated) and NOT re-verified against current calibration --
confirm before trusting any specific number below as still true. -->

**Full session-by-session history lives in [WORKLOG.md](WORKLOG.md)** (reverse-chronological, one entry per session). This section is deliberately short now — read WORKLOG for the detail behind any item below.

**A 2026-09 full-repo audit ran just before Week 1** — see [docs/audit/2026_09_audit/](docs/audit/2026_09_audit/) (phase_0 through phase_7 + `fix_pass_plan.md`, the batched remediation plan). Safety/tooling/docs batches (A, C, H) are being worked through starting 2026-09-22; dead-code removal (B), the engine test suite + validation benchmark (D, F), and publish-prep (G) are deliberately deferred until later in the season — do not assume any Batch B/D/F/G item is done without checking `fix_pass_plan.md` directly.

**Known open threads, not yet re-verified as of this trim:**
- Completion % was running ~68% vs. the calibrated 64.40% target as of the 2026-07-22 session (same root-cause family as the sack drift below — Phase 1's DNA rebuild touching `catch_rate`/`adot`/`contested_catch_rate`/etc.), not yet investigated. The audit's E1 item (dropback-label retrain, done 2026-09-09) targets pass *volume*, not completion % directly — check current state before assuming this is fixed.
- Sack rate was recalibrated to ~2.39-2.41/game (target 2.41) as of 2026-07-22 via `SACK_PROB_CALIBRATION_MULT = 0.494`, but an earlier 2026-07-21 note flagged sacks running "~5-15% hot" pre-recalibration as a possible future Gate 2 retrain candidate — status unclear, re-check before trusting either number.
- Air yards gap (−4.4% to −7.3% by zone/depth) — open as of Round 11, same orphaned-training-script fix pattern that fixed YAC (Round 9) would likely apply if tackled.
- PAT/2-point-conversion modeling — every TD still awards a flat +7 unconditionally, no PAT/2pt logic anywhere in the engine (`docs/models/README.md` §2.14). Was flagged "must land before season launch" — season has now started with this still not built; needs a decision on priority, not a silent fix.
- **Goal-to-go distance cap added 2026-10-23 (branch `fix/goal-to-go-distance`, not yet merged).** `_cap_distance_to_goal()` in `game_engine.py` runs at the end of `simulate_play_step`; before it, `distance` was reset to 10 on every first down/kickoff/possession change regardless of field position (69.5% of sim snaps inside the 10 had distance > yardline). Pass TDs/game 1.662 -> 1.468 (real 1.458), pass rate at the 1: 55% -> 31% (real 29%). Test: `tests/test_goal_to_go_distance.py`; before/after: [docs/audit/goal_to_go_fix/README.md](docs/audit/goal_to_go_fix/README.md). **Still open:** goal-line rush TD rate from the 3-5 is far below real (7-20% vs 20-34%) and snaps at the 1 are 41% too frequent, so the 1-yd TD share is still ~21% vs 15.5% real. See [docs/eda_outputs/touchdown_lengths/README.md](docs/eda_outputs/touchdown_lengths/README.md).
- Throwaway mechanism rework — deferred, parameters already agreed (target ~5% of dropbacks, 75/25 pressure/clean-pocket split). See §11.6.
- Injury stoppages / other administrative clock stoppages (replay review, etc.) — deferred to v0.4.0, not started, do not start without Cam's go-ahead.
- `data/overrides/2026/` (the real roster hand-tune source of truth) was untracked as of 2026-09-04 and flagged as "should probably get committed" — check `git status` before assuming it's safe.
- Coach-aggression-scales-off-`deep_shot_rate` design (`self.coach_aggression`) — Cam's not fully sold on it, still live, deferred to off-season revisit.

**Resolved, kept for context:** OT reachability, kneel-down on 4th down, fumble-vs-TD ordering, punt-return re-clipping, YAC calibration (Round 9), the v0.4.0 trench-tier rebuild (run + pass, both sides), the Q2→Q3 quarter-transition state-corruption bug (Round 13), and the Python 3.8→3.12 migration are all done — see WORKLOG for any of these if you need the mechanism, not just the fact.

---

## 1. Repo Layout (active code only)

```
src/
  api/app.py                          ← FastAPI — analytics backend (port 8000)
  live/espn_adapter.py                ← ESPN scraper + play-state parser
  nfl_sim/
    game_engine.py                    ← Monte Carlo play engine (vectorized, N games in parallel). MOST ACTIVE FILE — see §11.
    model_registry.py                 ← Singleton loading all trained models; game_engine.py calls self.registry.*
    batch.py                          ← BatchSimulator wraps NFLGameEngine + StatAggregator for N-iteration batch runs
    nfl_positional_evaluator.py       ← KEP/EP evaluator; evaluate_one_step (one-play KEP delta) + suggest_lines (PV chains)
    week1_2025.py                     ← nfl_data_py loader for Week 1 2025 schedule + PBP; computes home_kep per play
    models/
      win_probability/                ← WP XGBoost model + calibration artifacts
      clock_pace_v_0_1_0/              ← NEW (clock_physics_v020): empirical bootstrap pools for snap-to-snap runoff, keyed by (quarter/time-window x score-margin tier). pace_pools.json is generated, not hand-edited — rebuild via scripts/eda/analyze_clock_pace_grid.py.
      positional_ep_v_0_1_0/
        train_positional_ep.py        ← EP model training script
        positional_ep_inference.py    ← EP inference wrapper
        positional_ep_model.json      ← Trained XGBoost artifact (531 KB)
        metadata.json                 ← Version, features, training metrics

scripts/
  simulation_runners/sim_run_status.py         ← 2026-09-23: "sims running" marker (data/interim/dfs_week_N_running.json, via run_marker()) + atomic_to_parquet() used by run_week_sim_2026.py / resim_games_2026.py / app.py's roster-toggle job. Read by GET /api/sim_status, which App.jsx polls every 20s to auto-refresh the DFS site (week results, projections, score charts) when a new run lands. Any NEW writer of dfs_week_N_*.parquet should use both helpers. 2026-09-25: also holds the KICKOFF LOCK (`kickoff_ts`/`has_kicked_off`/`SIM_RUN_AT_COL`) -- both writers carry kicked-off games' rows forward instead of re-simming (resim raises if every requested game is locked; `--force` overrides) and stamp `sim_run_at` on fresh rows. A new writer must honor it too, or the Evaluation tab ends up grading post-kickoff predictions.
  simulation_runners/run_weeks_1_to_4_2025.py  ← Full batch audit driver. Writes docs/audit/v_0_2_0_audit/sim_post_cal_metrics.json + docs/boxscores/week_N/. THE way to measure any game_engine.py change at scale.
  eda/run_historical_eda.py                    ← Real 2021-2025 comparison metrics → historical_eda_metrics.json (the "ground truth" the sim is compared against)
  eda/analyze_clock_pace_grid.py                ← Rebuilds src/nfl_sim/models/clock_pace_v_0_1_0/pace_pools.json from real pbp data
  print_play_by_play_v020.py                    ← Non-interactive single-game (N=1) play-by-play dump for manual clock/mechanic verification. Different from (and supersedes for clock work) the legacy scripts/play_by_play_runner.py, which drives the old sequential engine and is interactive.
  eda/build_trench_dna_composites.py            ← Run-blocking/run-defense composites (2026-07-21) into data/dna/trench_dna.json
  eda/build_trench_dna_pass_composites.py       ← Pass-blocking/pass-rush composites (2026-07-21) into data/dna/trench_dna.json, feeds Gate 2b
  model_training/measure_rush_organic_tail_rates.py  ← Measures organic negative/explosive rush rates from real simulated games (gate forced to 0) — used to calibrate the rush trench gate
  eda/analyze_kicking_timing.py                 ← Kickoff touchback rate + kickoff/punt/FG live-play timing vs. real 2021-2025 PBP (2026-07-21), same game_clock_elapsed methodology as analyze_clock_pace_grid.py. Output: docs/eda_outputs/kicking_timing/
  eda/analyze_scramble_yardage.py               ← QB scramble yardage vs. real 2020-2025 PBP (2026-07-21), using nfl_data_py's qb_scramble column directly. Output: docs/eda_outputs/qb_scramble_yardage/

  roster_management/                            ← 2026 Roster & DNA Blending Pipeline (2026-07-22), see §0. Build order matters -- see WORKLOG.md's 2026-07-22 entry for the full phase sequence.
    build_full_name_dna.py                      ← Rebuilds qb/rb/wr/te/skill_dna.json from nfl_data_py, seasons 2021-2025. Seeded (np.random.seed(2026)) for reproducibility -- was NOT seeded before this session, a real gotcha if this file is ever gitignored+regenerated (see §10).
    merge_trench_dna_legacy.py                  ← Merges R-script-built legacy trench fields (def_pressure_rate/def_sack_rate/sack_rate_allowed) into trench_dna.json without disturbing the v0.4.0 composite z-score fields a separate pipeline owns.
    merge_coach_proe.py                         ← Restores coach_dna.json's "proe" field from git history (coordinator_atlas.json, retired but never actually committed as deleted) -- rerun any time coach_dna.json gets rebuilt from scratch, see §0's regression note.
    merge_2026_coach_placeholders.py             ← Adds coach_dna.json entries for the 5 first-time-2026-HC gaps with no real HC-level nflfastR history (Kubiak/LV aliased from Mike Macdonald's real 2-season SEA-OC-tenure entry; Minter/BAL, Hafley/MIA, Brady/BUF, Monken/CLE set to a freshly-computed league-average placeholder, each flagged via an added "_note" field). SUPERSEDED for 4 of those 5 by build_2026_ooc_proxies.py below (Hafley/MIA is the only one still on the league-average placeholder from this script) -- run this one first, then build_2026_ooc_proxies.py to overwrite Minter/Brady/Monken/Kubiak with real proxies. Rerun any time coach_dna.json gets rebuilt from scratch (run alongside merge_coach_proe.py).
    build_2026_ooc_proxies.py                    ← 2026-08-20: replaces 4 of merge_2026_coach_placeholders.py's placeholders with real team+season-filtered PBP proxies, using coaching history Cam supplied (nflfastR only credits the HC of record, never the actual OC, so these have to be built from the OC's real team+season(s) directly): Mike LaFleur/ARI ← LA/2023-2025 (Rams OC); Jesse Minter/BAL ← CHI/2025 (proxying real OC Declan Doyle, since Minter himself is a DC); Joe Brady/BUF ← BUF/2023-2025; Todd Monken/CLE ← BAL/2023-2025; Klint Kubiak/LV ← NO/2024 + SEA/2025 (CORRECTS the prior Macdonald alias, which wrongly assumed Kubiak was in Seattle for 2024 too -- he was actually Saints OC that year). Also overwrites the matching rows in coach_coordinator_levers_2026.csv. Hafley/MIA untouched (no real-history info supplied yet, still league-average). Rerun any time coach_dna.json gets rebuilt from scratch, AFTER merge_2026_coach_placeholders.py.
    build_2026_rosters_v_0_1_0.py                ← Builds data/current_rosters/{TEAM}_traits_2026.json (QB/RB/WR/TE only). QA gate: every round-1 offensive skill-position draft pick must appear by name or the build fails loudly. Self-heals players missing from nfl_data_py's roster feed by patching them in from draft data.
    build_2026_trench_shell_v_0_1_0.py           ← Establishes trench_dna.json's "2026" season entry (carries forward 2025, freezes a preseason_projection baseline).
    build_rookie_projections_v_0_1_0.py          ← Generates data/dna/rookie_projections_2026.json's placeholder skeleton (usage/efficiency curves) for every entry_year==2026 rookie. Values are explicitly-flagged placeholders for Cam to hand-edit, not real projections. SUPERSEDED 2026-08-20: Cam had add_2026_missing_skill_players.py (below) promote all 214 skill-position entries this had produced to the flat/no-ramp track instead -- rookie_projections_2026.json is now just an empty `_metadata` shell. Only re-populates if this script is rerun after a future full roster rebuild.
    add_2026_missing_skill_players.py            ← 2026-08-20: (1) hand-adds skill-position free-agent signings nfl_data_py's live 2026 roster feed doesn't have under ANY team yet, via a NEW_SIGNINGS dict meant to keep growing (skips rather than errors on a name already present, so it's safe to add one more and rerun) -- so far: Najee Harris→NYG (RB, real 2024 PIT stats -- Cam's call, not his 2025 LAC year), Stefon Diggs→WAS (WR, real 2025 NE stats), Deebo Samuel→SF (WR, real 2025 WAS stats), Keenan Allen→IND (WR, real 2024+2025 CHI+LAC stats POOLED across both seasons -- Cam's call, both were real volume; pooling raw plays rather than averaging two yearly rates naturally volume-weights it). target_share/carry_share forced to 0 per Cam's instruction (a new team's share isn't inferrable from old-team data), other fields from real PBP+NGS via the exact per-player formulas build_full_name_dna.py already uses, just restricted to the specified season(s). (2) Promotes every remaining curve-based 2026 rookie (214 of them) to the flat track the same way build_2026_rosters_v_0_1_0.enrich_player() already freezes veterans' preseason_projection -- and correspondingly deletes each from rookie_projections_2026.json, since refresh_weekly_dna_v_0_1_0.py's is_rookie check keys off THAT file's membership, not preseason_projection's presence (confirmed by reading blend_one_player() before writing this). A small number of rookies (8, e.g. Jeremiyah Love/ARI) already had real hand-tuned non-zero shares from earlier sessions -- those are preserved as-is by the freeze, not zeroed; the rest were already 0.0 from build time and stay that way. Run export_preseason_overrides_v_0_1_0.py 2026 + export_zone_usage_overrides_v_0_1_0.py afterward to regenerate both flat CSVs (913 rows each now, up from 695).
    pull_2026_rookie_college_stats.py            ← 2026-08-20: replaces position-average placeholders on the 80 DRAFTED 2026 skill-position rookies (not the 145 UDFA rookies) with real 2024+2025 college production from the CollegeFootballData.com (CFBD) API. Joins our roster's (round, pick) draft_capital directly to CFBD's /draft/picks college_athlete_id -- no name-matching needed. REQUIRES venv_cfbd/ (gitignored, separate from the main venv/ -- `cfbd` pins pydantic<2, which conflicts with the main venv's pydantic 2.x FastAPI backend if installed there; see .gitignore's 2026-08-20 note). Needs CFBD_API_KEY in the repo-root .env (free key, no card, https://collegefootballdata.com/key) -- Cam is getting one. Only ~161 API calls total, nowhere near the free tier's 1,000/month. IMPORTANT: CFBD's college data doesn't have an NFL-Next-Gen-Stats equivalent (no separation/YAC/air-yards tracking), so only `ypc` (RB rushing yards/carry) is realistically computable from it -- everything else on a promoted rookie stays on its position-average default. Stat-name mapping (STAT_NAME_MAP) is UNVERIFIED against a live response (written from CFBD's documented conventions, no API key was available while writing this) -- the script prints raw category/stat names for the first 3 matched players specifically so the first real run can confirm/correct it.
    audit_2026_roster_staleness.py               ← 2026-08-20: the mirror image of add_2026_missing_skill_players.py -- checks preseason_overrides_2026.csv's 913 rows against nfl.import_seasonal_rosters([2026]) for players who've actually LEFT their listed team (trade/cut/retired) rather than ones missing. Cross-checks active/reserve status AND any-status-on-any-team before flagging a "departure" (a raw name-only lookup would false-positive on real feed quirks -- confirmed one team-code mismatch, AZ vs ARI, hardcoded as a fix, and one position-code mismatch, Barion Brown/NO tagged "KR" not "WR" in this table, both real but not real departures). Read-only/report-only, never edits files itself -- first run found 0 real departures, all 5 "not found" flags were either players add_2026_missing_skill_players.py had just hand-added (feed hasn't caught up) or Brown's KR quirk.
    refresh_weekly_dna_v_0_1_0.py                ← THE weekly production job. Pulls real PBP+NGS through the completed week, blends per the taper/steady-state formula (see §0), detects starter changes, writes updated current_rosters + trench_dna.json. NOT scheduled/automated. Usage: `python refresh_weekly_dna_v_0_1_0.py <year> <completed_week> [--blend-mode legacy|window]` -- default `legacy` (above); `window` (2026-10-07) swaps veteran flat fields, red-zone/goal-line target/carry share and TEAM_RATE_FIELDS to the 5-input last-4+season blend (rookies/NGS/trench composites stay legacy). Verified end-to-end only on temp copies, not yet used for real sims.
    add_hand_edit_column_v_0_1_0.py               ← 2026-10-07: adds/marks the `hand_edit` column on the 32 season_long sheets (TRUE = sheet share wins over the live blend; blank = follow the blend). Idempotent, never clears a flag; review list in data/overrides/2026/_hand_edit_migration.md. Reseeding with export_team_season_overrides LOSES flags -- rerun this after.
    regenerate_dna_v_0_1_0.py                    ← Orchestrator: reruns build_full_name_dna.py + the R script + build_2026_rosters_v_0_1_0.py in the right order. Run after a fresh clone to rebuild everything §10 gitignores. Does NOT touch trench_dna.json (stays tracked, see §10).
    validate_rosters.py                          ← Schema/field-presence QA, generalized to take a year arg: `python validate_rosters.py 2026`.
    scrape_nfl_rosters_v_0_1_0.py                ← 2026-09-03: stdlib scrape of the 32 nfl.com/teams/{slug}/roster pages -> data/overrides/2026/_nfl_com_roster.csv (cached roster-status source, exactly 53 ACT/team; run to refresh).
    roster_feed_v_0_1_0.py                       ← 2026-09-03: shared roster-status helpers. build_feed_index() (reads _nfl_com_roster.csv), resolve_status() (exact match_key then skill-only lastname+initial fuzzy), clean_name(), match_key(), NFL_STATUS_TO_SLOT, RETURN_WEEK_SEED. nfl_data_py only for a best-effort player_id bridge.
    export_team_season_overrides_v_0_1_0.py      ← 2026-09-03: (re)seed the 32 data/overrides/2026/season_long/{TEAM}.csv (26 cols incl. rz_/gl_ shares) from preseason_overrides_2026.csv + zone_usage_overrides_2026.csv + _nfl_com_roster.csv (drop zero-role cuts, keep role-cuts flagged as roster_slot=cut, add nfl.com-new players at 0/0, fill roster_slot/return_week). OVERWRITES. Preserves every hand-tuned value; prints review flags.
    build_week_overrides_v_0_1_0.py <week> [TEAM] ← 2026-09-02: data/overrides/2026/week_NN/{TEAM}.csv from the season_long sheets -- reserve players not back by `week` (and cut players) zeroed, share redistributed pro-rata to active same-position players.
    build_roster_md_v_0_1_0.py                   ← 2026-09-02: docs/rosters/2026/{TEAM}.md readable roster snapshot from the season_long sheets.
    apply_team_season_overrides_v_0_1_0.py       ← 2026-09-04: concat the 32 season_long sheets -> regenerate preseason_overrides_2026.csv + zone_usage_overrides_2026.csv -> apply_preseason_overrides(2026) + apply_zone_usage_overrides(2026) -> sync_roster_membership() (zeroes traits.json players no longer in any sheet, enrich_player-creates new ones, re-sorts by position) -- the LAST step is what makes traits.json's player SET, not just values, match the sheets. Idempotent, this IS what makes the sim reflect the sheets (game_engine.py only ever reads current_rosters/*_traits_{year}.json, never a CSV).
    apply_team_week_overrides_v_0_1_0.py <week>  ← 2026-09-04: compiles data/overrides/2026/week_NN/{TEAM}.csv -> current_rosters/dfs/{TEAM}_traits_2026.json, SEPARATE from the season-long file. Base = fresh copy of the CURRENT season-long traits.json (all static fields come along free), that week's 15 flat + 4 rz/gl fields overlaid via apply_sheet_helpers_v_0_1_0.apply_sheet_to_traits(). Only the current week's JSON is kept -- overwritten every run, no per-week history. Sim it via NFLGameEngine(..., rosters_dir="data/current_rosters/dfs").
    dfs_status_ledger.py                          ← 2026-09-22: persistent, STICKY Game Explorer Active/Inactive toggles (data/overrides/2026/dfs_status_ledger.json). Latest entry at/before a week wins, so a toggle carries into later weeks; "active" on an IR/PUP player overrides that stint (dfs_status=force_active), never a cut/left_team player. Read by build_week_overrides_v_0_1_0.build_team_week_rows (ledger=) and written by POST /api/dfs/roster_status. `python dfs_status_ledger.py seed <week>` imports a pre-ledger week's sheet "out"s (opt-in, not yet run).
    scrape_team_status.py                         ← 2026-10-07 (injury monitor Phase 1): scrapes each team's OFFICIAL site (roster / depth-chart / injury-report, all NFL Digital platform) -> data/overrides/2026/_team_status/latest/{TEAM}.json, rotating the prior run to previous/. Quirks handled: GB summary-less depth tables w/ jersey prefixes, CIN LOT/ROT slots; HOU has no depth chart in HTML -> falls back to ESPN depthcharts JSON (`depth_source` field). Injury pages are EMPTY until reports post (Thu-night teams Wed, rest Wed-Fri) -- empty != scrape failure. Injury page shows own + opponent tables (cross_check() compares both copies). Not scheduled.
    diff_team_status.py                           ← 2026-10-07 (Phase 2): diffs previous vs latest -> changes_latest.json + changes_log.jsonl, prints the `resim_games_2026.py` commands for unkicked games with MATERIAL changes (modeled positions only: skill, OL, DL/edge). Does not run sims (Phase 5). out_probability(): Out/Doubtful 1.0; Questionable + last practice day DNP 0.75; else 0.5; unpublished = None. data/overrides/2026/_team_status/manual_overrides.json holds hand corrections (PHI: Lane Johnson retired, Markel Bell starts RT) -- delete entries once sites catch up. Phases 3 (ledger sync) and 4 (OL/DL deduction) deliberately waiting on more observed data. Tests: tests/test_team_status.py.
    apply_sheet_helpers_v_0_1_0.py                ← 2026-09-04: shared apply_sheet_to_traits() (create-missing via enrich_player / zero-removed / overlay-values) used by apply_team_week_overrides_v_0_1_0.py. apply_team_season_overrides_v_0_1_0.py's own sync_roster_membership() does the same job inline (not yet refactored onto this -- left alone since it's already verified working).

src/data_pipeline/                              ← Pure-function blending engine (2026-07-22), see §0. No I/O except rolling_stats_v_0_1_0's PBP/NGS reads.
  rolling_stats_v_0_1_0.py                      ← PBP/NGS -> per-week L4/season-to-date rolling stats, player + team + zone-split (primary/redzone/goalline, with a small-sample fallback to the flat value -- MIN_ZONE_SAMPLES=5). contested_catch_rate deliberately excluded, see §0.
  dna_blender_v_0_1_0.py                        ← taper_weights()/steady_state_blend()/blend_player_dna()/blend_team_dna() -- the actual (2/3 L4 + 1/3 season, tapered over games 1-5) formula.
  rookie_curves_v_0_1_0.py                      ← interpolate_curve()/resolve_rookie_curves() -- parametric ramp for a rookie's own projection input, separate from the taper above.
  window_blend_v_0_1_0.py                       ← 2026-10-07: pure math for the 5-input (season + last 4 qualifying games) blend: SCHEMES flat/ramp_a/ramp_b, missed-game/min-volume rules, zone_blend(). Not wired into anything on its own.
  window_blend_apply_v_0_1_0.py                 ← 2026-10-07: glue from PBP to window_blend (flat fields + team rates; PRESEASON_ANCHOR is all 0.0 since 2026-10-07 -- Cam: from 4 games on preseason must have ZERO influence; zone shares pooled last 8 team games, no gate). Only used when refresh_weekly_dna runs `--blend-mode window`. Backtest: docs/eda_outputs/window_blend_backtest/ (scripts/evaluation/backtest_window_blend_v_0_1_0.py; PBP cache via cache_backtest_pbp.py).
  week_roster_v_0_1_0.py                        ← 2026-09-02: resolve_week_rows(rows, week) -- takes the flat rows of a data/overrides/2026/season_long/{TEAM}.csv and returns that week's rows (reserve players not back by `week`, and cut players, zeroed + share redistributed pro-rata to active same-position). parse_return_week(), is_available(). Not wired into any sim yet. See §0.

src/api/week_freeze.py                          ← 2026-10-08: WEEK FREEZE. Write-once snapshots of /api/week_projections + /api/week_sim_results to data/frozen/{year}/week_NN/{projections,sim_results,meta}.json (tracked in git -- cannot be regenerated). Lock = first kickoff of the main slate (earliest Sunday game >= 13:00 ET). app.py's two routes serve the snapshot when present and auto-freeze on the first request after lock (source='live'); `POST /api/freeze_week?week=N[&force=true]` snapshots the CURRENT live payloads (source='backfill' -- weeks 1-4 were backfilled this way, so they reflect the files as of 2026-10-08, not literally what was on screen). A frozen week ignores draft_group_id and is never recomputed; to change one, re-freeze with force=true. Tests: tests/test_week_freeze.py.
src/evaluation/                                 ← 2026-09-25: Evaluation tab grading: "Game Lines" + (same day) "Player Projections". Served live by GET /api/eval/game_lines (app.py, cached on input mtimes) -> frontend/src/components/GameLinesEval.jsx. 2026-09-29: the old single Evaluation tab is now a navbar "Evaluation" dropdown -- Game Lines / Player Projections / Rankings, each a page rendered by frontend/src/pages/EvaluationPage.jsx (pagesConfig category `eval`); showdown Field Analysis + field Sim Replay moved to the Sim Replays page (components/ShowdownFieldEval.jsx); paper trades live on Bankroll only.
  line_history.py                               ← Append-only Vegas line ledger data/eval/{year}/line_history.csv (written by vegas_lines_refresh.py on every pull, dedupe-on-change) + hand-edited line_overrides.csv (true book open/close; wins per field). resolve_open_close(): open = earliest PRE-kickoff capture, close = latest capture at any time.
  game_line_eval.py                             ← grade_game()/build_eval()/summarize()/tier_breakdown()/running_by_week(). Sim line = MEAN of sims; side picks use the full distribution (P(cover) vs P(other side), pushes excluded). Agreement tiers = |our line - Vegas| (<=1 / <=2.5 / >2.5 pts; ML <=3/<=7/>7 win-prob pts). Moneyline value bet only if sim prob > vig-INCLUSIVE break-even, paid at real odds.
  player_actuals.py                             ← Real per-player-game 2026 stat lines from nflverse's `stats_player` release (stats_player_week_{year}.csv) -- NOT nfl_data_py.import_weekly_data, which still 404s for 2026 (deprecated lib, retired `player_stats` release). Renamed to sim stat names; DK via the sim's own calculate_fantasy_points (-1 per ANY fumble, like the sim; real DK is fumbles lost). Cache data/eval/{year}/player_actuals_week.parquet (gitignored, re-downloadable). Refreshed by hand / POST /api/eval/refresh_player_actuals.
  player_proj_eval.py                           ← build_player_eval()/summarize_players(). Per QB/RB/WR/TE player-game: sim mean + q10..q90, actual, percentile finish (mid-rank PIT inside the player's own sim runs), miss. Joins by GSIS id from roster traits files, normalized-name fallback. Projected-but-no-stat-line and real-but-unprojected are separate lists, never graded as zeros; games without actuals are excluded entirely. Served by GET /api/eval/player_projections (~30s cold for 3 weeks of 10K sims, cached on mtimes) -> frontend/src/components/PlayerProjectionsEval.jsx.
  cash_lineup_eval.py                           ← 2026-09-30: grades each completed week's 10 cash-optimal builds (the Cash Lineups page's own, saved pool overrides applied) + hand-entered benchmark cash lineups (data/eval/{year}/benchmark_cash_lineups.json -- Adam Levitan's, weeks 1-3 so far; add a week by editing the file) vs real DK points. Actuals = the week's archived main-slate standings CSVs' Player/FPTS block, taking each player from the MOST RECENTLY DOWNLOADED file (CSVs are frozen at download time and some get grabbed mid-slate -- wk1 2026 mostly 4:46pm ET); cross-checked vs ESPN finals, identical except 2-pt conversions (DK right). nflverse fallback for unrostered players. Relies on file mtimes -- a fresh clone resets them. Sim %ile = actual inside that exact lineup's per-iteration sim scores (sim_replay_field._load_sim_scores). Served by GET /api/eval/cash_lineups (app.py, cached on input mtimes) -> frontend/src/pages/CashLineups.jsx (results strip, per-player actuals, gold benchmark row, top-build-vs-benchmark card).
  tournament_pool_eval.py                       ← 2026-10-09: grades EVERY pre-lock Optimizer lineup (played or not) vs the real $1 First Down field (firstdown_1_20max.csv, rescored with latest actuals; payouts.json table, scaled from the nearest saved week when a week has none). Unique lineups (sorted player keys) with n_generated; calibration of predicted ITM/top1/EV on VALID lineups only; "stale" = holds a player unavailable by lock ("ruled out" per week override sheet, or "field abandoned": field <1% vs pool-expected >=5% AND he didn't play -- a dropped player who scored is an ownership miss, not stale). Post-lock builds are excluded (hindsight). Output data/eval/{year}/tournament_pool/week_NN.json (regenerable). `scripts/evaluation/run_tournament_pool_eval.py <weeks>`; served by GET /api/eval/tournament_pool -> frontend/src/components/TournamentPoolEval.jsx (Evaluation > Lineup Pool). Tests: tests/test_tournament_pool_eval.py. optimizer_store.PRUNE_ENABLED = False so throwaway autosaves survive (a week is ~40 MB, builds are NOT in git). Not built: hindsight-ceiling lineup, stale-lineup "repair" re-optimization.
scripts/evaluation/seed_line_history.py         ← One-time (rerunnable, dedupes) ledger backfill from schedule_2026.csv's git history. Also creates line_overrides.csv if missing.

src/nfl_sim/models/chaos_v_0_1_0/
  train_gate2b_trench_correction.py    ← Trains Gate 2b (sack-probability correction using pass_block_off_z/pass_def_z); mirrors train_gate4.py's structure
  gate_2b_trench_correction.joblib     ← Trained Gate 2b artifact

docs/
  audit/game_engine_cleanup/README.md  ← 2026-07-21 audit: 9 critical bugs, dead/write-only code, optimization opportunities — task brief for most of the 2026-07-21 session, see §0.
  audit/clock_physics_v020/            ← Active audit doc (7 rounds). Read before touching clock/pace/completion-rate code.
  audit/v_0_2_0_audit/                 ← Generated comparison JSONs (sim_post_cal_metrics.json, historical_eda_metrics.json) + weeks 1-4 game/standings/leader summaries. Regenerated by the scripts above, not hand-edited.
  boxscores/week_1..week_18/           ← Generated per-game boxscores. NOT git-tracked (confirmed — 0 files under version control). Local-only output.

frontend_analysis/                    ← Analytics/strategy site (port 5174)
  vite.config.js                      ← Proxy: /api → http://127.0.0.1:8000
  src/
    api.js                            ← API_BASE='/api'; safeFetch + all mock data
    pagesConfig.js                    ← Page registry; add new pages here + App.jsx
    pages/
      GameSummary.jsx                 ← Main game view: WP graph, 4th down, chess tab
      HistoricalLab.jsx               ← Testing lab: Week 1 2025 chess evaluator (remove before launch)

frontend/                             ← DFS site (port 5173; API on 8002)
  vite.config.js                      ← Proxy: /api → http://127.0.0.1:8002
  src/optimizerShared.js              ← 2026-10-08: colors/styles/buildPlayerPool/DK export helpers shared by Optimizer, Shortlist (was inline in Optimizer.jsx)
  src/components/ClassicLineupAnalysis.jsx ← 2026-10-08: the Classic results view (summary, FLEX split, lineup table, exposure drill-down) extracted from Optimizer.jsx; reused by pages/Shortlist.jsx. Any results-view change goes HERE, not in Optimizer.jsx. Backend: src/api/shortlist_store.py (data/optimizer/<season>/week_NN/shortlist_<format>.json, tracked).

tests/
  README.md                           ← Directory overview (added 2026-07-15)
  test_positional_evaluator.py        ← 18 unit tests (KEPConverter, EP model, evaluator). Must stay green through any game_engine.py edit.
  test_efsd_evaluator.py              ← EFSD evaluator tests
  test_live_pipeline.py               ← Live game-day pipeline tests

requirements.txt                      ← Pinned dependency set, validated on Python 3.12 (added 2026-07-15; see WORKLOG.md). venv/ = 3.12.13; venv_py38_old/ is the retired 3.8 fallback, delete once 3.12 is fully trusted.
```

**Module docstrings** (top-of-file summary + entry point + pointer to companion `.md`) exist on: `game_engine.py`, `model_registry.py`, `batch.py`, `visuals.py`, `script_chainer.py`, `api/app.py`, and the 4 `data_pipeline/*.py` files — added 2026-07-15. **Function-level Input/Output/Purpose docstrings are still largely absent** across `src/`; being added case-by-case, not as one pass (see §0).

---

## 2. Frozen / Legacy Zones

- `legacy/` — do not modify; kept for archival reference. **Not purely archival, though:** `src/nfl_sim/batch.py` actively imports `legacy.game_engine_sequential.SequentialNFLGameEngine` as its sequential (`vectorized=False`) fallback, so that one file is a live dependency. Its data + model binaries (2.35GB) are gitignored; only code is committed. The retired air_yards/yac `train.py`+`evaluate.py` footgun scripts were moved here in the repo-audit dead-code pass (each carries a RETIRED header) — the real trainers are `src/nfl_sim/models/*/train_zone_split.py`.
- `R/` (root) — **ACTIVE, not deprecated.** This is the live game-day 4th-down bot: `src/live/main.py` shells out to `Rscript R/simulators/fourth_down/run_one_sim.R`, and both GitHub Actions workflows (`nfl_live.yml`, `nfl_manuel.yml`) run R directly. Python is authoritative for the *simulation engine* (`src/nfl_sim/`), but the *live 4th-down bot* remains R. Only the R under `legacy/` is retired.
- `frontend/src/pages/InDevelopment.jsx` — chess code removed; no chess page in pagesConfig.js. Do not re-add chess to the DFS site.
- `scripts/play_by_play_runner.py` — drives the OLD `legacy.game_engine_sequential.SequentialNFLGameEngine`, not the current vectorized engine. Interactive (blocks on stdin). Do not use for verifying current engine behavior — use `scripts/print_play_by_play_v020.py` instead.
- **Model Development Standard** — the model-audit gate referenced by `PROJECT_ROADMAP.md`/`GOAL_TRACKER.md`. Not a file in this repo — it's Cam's cross-project modeling standard, kept outside any single project's GitHub history. Written 2026-07-15; still a work in progress. Not all models comply yet — see the §0 note above.

---

## 3. Port Architecture

| Service | Port | Start command |
|---|---|---|
| Analytics API | 8000 | `python -m uvicorn src.api.app:app --host 0.0.0.0 --port 8000` |
| DFS API | 8002 | `.\start_backend_api.bat` |
| Analytics frontend | 5174 | `cd frontend_analysis && npm run dev` |
| DFS frontend | 5173 | `cd frontend && npm run dev` |

Both frontends proxy `/api` to their respective backends via vite config. Never hardcode `localhost:8000` in frontend JS — use relative `/api/` paths.

---

## 4. Key API Endpoints (port 8000)

| Endpoint | Purpose |
|---|---|
| `GET /api/positional-evaluator` | Slider/manual tool — takes down, distance, yardline_100, clock, score_differential, timeouts, n_sims; returns EP, KEP, ranked concept delta_kep list |
| `GET /api/games/{game_id}/positional-eval` | Play-stream — scrapes ESPN PBP for a live game_id, runs evaluator on each play, returns `evaluations[]` array |
| `GET /api/games/{game_id}/play-by-play` | Raw PBP plays for WP timeline |
| `GET /api/games/{game_id}/fourth-downs` | 4th-down decision rows |
| `POST /api/fourth-down-evaluate` | Evaluate a 4th-down situation |
| `GET /api/historical/week1-2025` | Returns 16 Week 1 2025 game records from nfl_data_py (schedule, scores) |
| `GET /api/historical/plays/{game_id}` | Returns scrimmage plays for a game with home_kep + ep pre-computed per play |
| `GET /api/historical/suggest-lines` | One-step KEP: evaluates current state, returns top N concept chains (principal variations, depth 2) |

All endpoints fall back gracefully: 502 = ESPN fetch failed; 404 = route not found. Frontend `safeFetch` catches non-ok HTTP and uses mock data instead.

---

## 5. Chess Evaluator System (KEP/EP)

**Concept:** Measures positional value in "Kickoff-Equivalent Points" — the score margin at kickoff that yields the same win probability as the current game state. Analogous to centipawns in chess.

**Data flow:**
1. `PositionalEvaluator.evaluate(state)` — rolls out N_SIMS drives from the given state
2. Each drive uses `first_play_concept` classification (from `game_engine.py` snapshot attributes) to bucket drives by opening call: Run / Screen / Short / Medium / Deep
3. `KEPConverter.wp_to_kep(wp)` inverts the WP model (isotonic regression ensures monotonicity) to get KEP
4. Returns `ep_start`, `kep_start`, and per-concept `delta_kep` (concept mean KEP − baseline KEP)
5. All positive delta_kep = concept improves position; all-zero = ceiling/floor hit (blowout — doesn't matter)

**Frontend (GameSummary.jsx chess tab):**
- Chart: Recharts dual-line (KEP solid, EP dashed) over the play timeline
- Detail panel: selected play's EP, KEP, natural-language advantage string, and PLAY CONCEPT RECOMMENDATION ranked bars
- Concept fetch: fires on `[selectedPlayId, activeTab, chessEval]` change; falls back to last evaluation when selectedPlayId is null (race condition guard)

**One-step KEP (current implementation, Historical Lab):**
- `evaluate_one_step()` simulates exactly one scrimmage play per lane, then computes KEP of the resulting state
- Three cases: mid-drive (possession kept, no score) → WP→KEP from new state; scored/terminal → `_drive_end_kep`; turnover → opponent's KEP from exact turnover yardline
- `mean_next_state` captured per concept for chaining into suggested lines
- `suggest_lines()` chains `evaluate_one_step` calls: best concept step 1, then evaluates from `mean_next_state` for step 2 etc.

**KEP reference frame:** home-team reference. `home_kep = kep_off if posteam == home_team else -kep_off`. Positive = home team winning. Sign never flips on possession change — smooth Lichess-style charts, no sine waves.

---

## 6. Mock Data (frontend_analysis/src/api.js)

Five mock games are defined for development without live ESPN:

| game_id | Matchup | Scenario |
|---|---|---|
| live_game_1 | PHI vs KC | Q4 close game |
| live_game_2 | SF vs LAR | Q3 medium leverage |
| live_game_3 | DET vs GB | Q4 critical |
| live_game_4 | MIA @ BUF | **Blowout** — BUF +21, Q3 4:00; KEP arc from 0→+24 ceiling |
| live_game_5 | LAC @ KC | **10-14pt game** — KC +7, Q4 2:00 late-game tension |

live_game_4 and live_game_5 were added to demonstrate KEP ceiling/floor behavior and mid-range leverage scenarios.

---

## 7. Test Commands

Runtime is Python **3.12.13** via `venv/` (pinned in [requirements.txt](requirements.txt); rebuilt from 3.8 on 2026-07-15). **Activate `venv` (or invoke `venv\Scripts\python.exe` directly) before running ANY command below or importing `src.nfl_sim.*` — a bare `python`/`python3` on PATH can resolve to an unrelated system install (see §8 gotcha) that silently fails on the pinned model artifacts.**

```bash
# Full test suite -- 208 tests as of 2026-09-25 (bare `pytest` now works too,
# scoped to tests/ via pyproject.toml -- see audit fix-pass C1)
python -m pytest tests/ -v

# Run all positional evaluator tests — must stay green through any game_engine.py edit
python -m pytest tests/test_positional_evaluator.py -v

# 2026 DNA blending pipeline tests (taper_weights/steady_state_blend/blend_player_dna,
# interpolate_curve/resolve_rookie_curves, rolling_average, classify_zone) — 30 tests, pure functions
python -m pytest tests/test_dna_blender.py -v

# Evaluation: game-line grading (43, hand-computed) + player projections (15) + kickoff lock (11, runs the real
# sim writers against a fake simulator in a temp dir) + cash lineups (6) -- after any src/evaluation/ or sim-writer change
python -m pytest tests/test_game_line_eval.py tests/test_kickoff_lock.py tests/test_player_proj_eval.py tests/test_cash_lineup_eval.py tests/test_tournament_pool_eval.py -v

# Weekly DNA refresh (run by hand after each week's games -- NOT scheduled/automated)
python scripts/roster_management/refresh_weekly_dna_v_0_1_0.py <year> <completed_week>

# Rebuild the gitignored DNA files from scratch (after a fresh clone, or any time you
# don't trust what's on disk) -- see §10. Does NOT touch trench_dna.json.
python scripts/roster_management/regenerate_dna_v_0_1_0.py

# Syntax check after any game_engine.py edit (cheap, do this first)
python -m py_compile src/nfl_sim/game_engine.py

# Full batch audit — the way to measure any clock/pace/passing-model change at scale
# (64 games x 1000 iterations; writes docs/audit/v_0_2_0_audit/sim_post_cal_metrics.json,
# compare against historical_eda_metrics.json in the same dir). Takes several minutes.
python scripts/simulation_runners/run_weeks_1_to_4_2025.py

# Rebuild the real-2021-2025 comparison baseline (only needed if the definition of a
# tracked metric changes, not for every game_engine.py edit)
python scripts/eda/run_historical_eda.py

# Single-game (N=1) play-by-play dump for manual clock/mechanic verification —
# non-interactive, unlike the legacy scripts/play_by_play_runner.py
python scripts/print_play_by_play_v020.py

# Human-readable football-narrative play-by-play for a single game (N=1) —
# "Mahomes complete to Kelce for 12 yards" instead of a raw state-diff log
python scripts/print_readable_play_by_play.py [AWAY] [HOME]

# Regression test: field position must move by exactly the recorded gain on
# any possession-unchanged normal play. Rerun after any change touching
# quarter transitions, clock handling, or possession-switching logic — this
# is what caught the Round 13 quarter-transition state-corruption bug.
python -c "from scripts.audit_play_continuity import audit; audit(n_games=1000, max_steps=250)"

# Rebuild clock_pace_v_0_1_0/pace_pools.json from real pbp data (only if the grid's
# bucket definitions change, e.g. quarter/time-window/margin-tier boundaries)
python scripts/eda/analyze_clock_pace_grid.py

# Start analytics API
python -m uvicorn src.api.app:app --host 0.0.0.0 --port 8000

# Quick endpoint smoke test
curl "http://localhost:8000/api/positional-evaluator?down=1&distance=10&yardline_100=75&clock=1800&score_differential=0&posteam_timeouts=3&defteam_timeouts=3&n_sims=100"
```

**Standard verification sequence for any `game_engine.py` change:** `py_compile` → `pytest tests/test_positional_evaluator.py` → smoke test (small N via `NFLGameEngine(team, team, year=2025, N=20-500)` directly, or `BatchSimulator`) → full batch audit if the change could plausibly affect play count, pace, or completion rate.

---

## 8. Fragile Areas / Gotchas

- **Week-sheet shares are normalized to 1.0 per column (2026-10-13).** `normalize_team_shares` runs last in `build_team_week_rows`; practice-squad rows are zeroed. Hand-check with `scripts/roster_management/audit_week_shares_v_0_1_0.py <week>` (SUM/GHOST/SPIKE/BIGSHARE flags). Compiled DFS rosters only change after `apply_team_week_overrides` is rerun.
- **Week sheets follow the live blend; only `hand_edit=TRUE` rows and OUT redistribution override it (2026-10-07).** `build_week_overrides` fills every non-hand-edit share column (target/carry + rz_/gl_) from `data/current_rosters/{TEAM}_traits_2026.json` before redistribution; before this, ~half the players got their frozen PRESEASON share in the DFS tree because the sheets carry preseason numbers and `apply_team_week_overrides` overlays anything differing from live. Order matters: refresh -> build_week_overrides -> apply_team_week_overrides -> sims. `apply_team_season_overrides` overwrites the blend with preseason values and now warns -- rerun the refresh after it. Plan + status: [docs/implementation_plans/window_blend_rollout_plan.md](docs/implementation_plans/window_blend_rollout_plan.md).
- **Preseason has ZERO influence once a player has 4 games (2026-10-07, Cam).** Window mode: anchors all 0.0 (`PRESEASON_ANCHOR`); a game under the min-volume bar falls back to the player's OWN pooled 2026 rate (`fill_value`), not preseason; a share he never earned (on the field, no carries) is 0.0; zone catch_rate/cpoe with too few zone plays use his flat 2026 value. Preseason still fills for players with < 4 games and for stats with no 2026 sample (NGS `avg_separation_yds` for low-target players, `ypc` for non-rushers). Verified with a x1.5-preseason perturbation test on temp copies: team fields 0 moves, 4-game players move only on those two. Static DNA fields with no 2026 source (contested_catch_rate, top_speed, route profile...) are untouched. Cost: no regression to the mean -- extreme 4-game values compound (Week 5 BAL: Lamar cpoe 8.2, Flowers catch 82%, ATL def sack rate .037 -> Lamar 31 DK / 3.3 pTD). Revisit in the offseason (backtest favored a 50% anchor on efficiency stats, but with prior-season actuals as the preseason, not hand inputs).
- **QB `carry_share` = DESIGNED runs only (sneaks, tush pushes, QB draws); scrambles are `scramble_rate` (2026-10-07; real-data version 2026-10-08).** PBP carry share counts scrambles, so using it raw double counts (sim QB rush att/g 3.98 vs real 3.03). `rolling_stats_v_0_1_0` now builds QB carry_share (flat + zones) from non-scramble runs (`qb_scramble != 1`), and `window_blend_apply` pools zone counts the same way -- so QBs use REAL 2026 designed-run data in both blend modes (an earlier same-day version pinned QBs to preseason; Cam rightly objected, preseason is a guess). Denominator stays all team run plays. Sanity check after any input change: sim QB rush att/g vs real (3.03/g, 16.7 yds, 0.20 rush TD/g in 2026 wk1-4).
- **The legacy refresh used to alias `traits["splits"]` to `preseason_projection["splits"]` (fixed 2026-10-08, `test_refresh_blend_one_player.py`).** The blend carried the nested `splits` dict through, so every refresh overwrote the "frozen" preseason zone values with blended ones -- in the live files 8,924 of 8,926 preseason split values equal the current ones, i.e. the true preseason zone values are GONE from `current_rosters` (the season_long sheets still hold them). Consequences still in the data until restored via `apply_team_season_overrides` + a rerun of the refresh: zone anchors drift week to week; QB zone carry_share is inflated for some QBs (e.g. PIT Rodgers goal-line 1.0 vs sheet 0.03); the `hand_edit` migration list's rz_/gl_ flags are partly this drift, not real hand edits. Not yet restored (needs Cam's go -- changes Week 5 numbers).
- **6 coach-tendency levers are computed, stored, hand-editable, and read by nothing (audit S3-9, 2026-09).** `no_huddle_rate`, `sec_per_play`, `air_yards_tendency`, `screen_rate`, `play_action_rate`, `rpo_rate`, `conservative_score_bias` live in `data/dna/coach_coordinator_levers_2026.csv` / `coach_dna.json` / `{TEAM}_traits_2026.json` but are consumed by nothing in `src/nfl_sim/` or `src/api/` — hand-tuning any of them has zero sim effect. Only `proe` and `deep_shot_rate` are live. Cam's call: keep them, may wire in later — don't "fix" by deleting. Full detail: [data/dna/coach_coordinator_levers_2026_notes.md](data/dna/coach_coordinator_levers_2026_notes.md).
- **Game-line sign conventions (Evaluation tab, 2026-09-25).** nflverse `spread_line > 0` = HOME favored and `result` = home − away; the sim parquet's `spread` column is the OPPOSITE (away − home). `src/evaluation/` normalizes everything to home-perspective `margin = home − away` — don't mix the raw columns. The UI's Actual column uses line notation (winner gets the minus: `BUF -10` = BUF won by 10).
- **`data/eval/{year}/line_history.csv` and `line_overrides.csv` must be committed.** schedule_{year}.csv is overwritten on every Vegas refresh, so once a line moves the ledger is the only record of the opener — it cannot be regenerated. nflverse's line can also differ from the real book close (ATL@GB 2026 wk3: nflverse GB -5.5/42.5 vs book -4.5/43.5) — that's what the overrides file is for.
- **Bare `python` on PATH is NOT this project's environment — activate `venv/` first.** Confirmed 2026-07-22: a shell that hasn't activated `venv/` can resolve `python` to an unrelated system install (e.g. a Windows-Store Python 3.8 stub with numpy 1.24.4/joblib 1.4.2) instead of this repo's `venv/` (Python 3.12.13, numpy 2.5.1, joblib 1.5.3 — matches `requirements.txt` exactly). Symptom: `ModelRegistry()` / `ChaosModelV010.__init__` raises `ModuleNotFoundError: No module named 'numpy._core'` when `joblib.load()` hits a `.joblib` artifact pickled under numpy 2.x — this looks like a real numpy/joblib version-mismatch bug but isn't one; it's purely a wrong-interpreter problem and disappears once `venv\Scripts\python.exe` is used. There's also a `venv_py38_old/` in the repo root (retired 3.8 fallback, not yet deleted — see §0/§2) that some `py -3.8` invocations could land on and produce the same symptom. Always confirm the active interpreter is `venv/` before treating a model-load failure as a real bug. **Cost of getting this wrong (2026-07-22): an entire session's worth of `game_engine.py` changes (Phase 7) got verified via isolated logic-replication against real data instead of the actual engine, because this wasn't discovered until near the end — the isolated checks were all correct, but a real end-to-end batch run (only possible once `venv/` was used) immediately surfaced an unrelated real regression (see §11.14) that no amount of isolated-function testing could have caught. If a model-load error blocks verification, fix the interpreter, don't fall back to a weaker verification method and move on.**
- **A field silently merged into a DNA file by a one-time script (not the file's regular builder) will get wiped the next time that file is fully rebuilt, with no error.** `coach_dna.json`'s `"proe"` field is the concrete example (2026-07-22, see §0/§11.14): merged in from `coordinator_atlas.json` on 2026-07-16 by a script that ran once and was never re-run; `coach_dna.json`'s actual builder (`R/scripts/build_dna_registry_v_0_1_0.R`'s `build_coach_dna()`) never produced that field itself. Rebuilding `coach_dna.json` from scratch silently dropped it — no crash, no warning, `get_coach_proe()` just started returning `0.0` (a valid-looking default) for every team. **General lesson: before doing a full rebuild of any generated data file, check whether every field in the CURRENT file is actually reproduced by the script about to run it, not just assume "rebuild = safe, it's the same file."** `merge_coach_proe.py` is now a permanent, rerunnable fix for this specific case.
- **A 2-3-matchup manual spot-check is not a substitute for the full official audit, in either direction — it can both invent regressions that aren't real and hide the true magnitude of ones that are.** Round 17 (2026-07-22, §11.14) hit both failure modes in the same session: (1) `completion_rate_pct` looked elevated (~68%) from a KC/BUF-only spot-check (both real-world elite-accuracy QBs, not representative) — the full 64-game audit showed it was fine (63.89% vs. 64.40% target) all along, a phantom regression. (2) `sacks_per_game` is defined per-team everywhere in this codebase, but an early spot-check summed both teams before dividing by game count — a 2x measurement error that made a real +32.5% drift look like +165%, leading to a recalibration that badly overcorrected (confirmed only once the full official audit ran with the bad value in place and returned `sacks_per_game: 1.133` against a `2.41` target). **General lesson: run `scripts/simulation_runners/run_weeks_1_to_4_2025.py` (or equivalent full-scale audit) BEFORE concluding a regression exists or attempting any recalibration — not after, as a "let's confirm the fix" afterthought.** It's the only measurement in this codebase proven to match the real historical convention key-for-key (`docs/audit/v_0_2_0_audit/sim_post_cal_metrics.json` vs. `historical_eda_metrics.json`, same keys, direct comparison).
- **WP model inversion at kickoff (t=3600):** Known calibration quirk; KEP values at game start may be slightly off. Clamp is ±24. Does not affect relative concept ranking.
- **CORS:** `app.py` allows origins 5173 and 5174. If ports change, update `ALLOWED_ORIGINS` in app.py or set env var.
- **selectedPlayId race condition:** GameSummary.jsx initializes selectedPlayId=null; `loadAllGameDetails` is async. The concept useEffect uses `?? evals[evals.length-1]` fallback to handle null selectedPlayId when chess tab is opened before data loads.
- **Recharts programmatic clicks:** Native DOM MouseEvents dispatched to SVG elements do NOT trigger Recharts' synthetic event handler. Use React state changes (setSelectedPlayId) instead.
- **InDevelopment.jsx (DFS site):** Chess code was removed. There is no `id: 'chess'` page in pagesConfig.js — do not add one without explicit instruction.
- **HistoricalLab.jsx:** Marked "TESTING LAB — REMOVE BEFORE LAUNCH". Routed as `historical-lab` in pagesConfig.js. Remove from pagesConfig.js + App.jsx before going to production.
- **`receive_2h_ko` missing from nfl_data_py:** This field is not in the PBP dataset. `week1_2025.py` defaults it to 0.0 for all plays. Do not try to populate it from nfl_data_py.
- **`src/nfl_sim/data/` must not exist as a Python package:** The YAC model's path-walker traverses up from `__file__` looking for the first directory named `data/`. A `data/` subpackage under `src/nfl_sim/` intercepts the walk and breaks the YAC model. Keep `week1_2025.py` directly in `src/nfl_sim/`, never in a `src/nfl_sim/data/` subdir.
- **HistoricalLab chart click UX (unresolved):** Dot onClick handlers are attached directly to SVG circles in the `dot` render function AND via `activeDot onClick`. Programmatic SVG dispatch does not trigger these (Recharts limitation). Real user clicks should work but behavior was not fully verified. If clicks still feel unreliable, replace with a scrollable play list below the chart — each row is a clickable play showing clock, situation, and KEP. This was the recommendation in the original AGENTS.md note about Recharts.
- **week1_2025.py score fields:** `posteam_score` and `defteam_score` are the running scores per play. `home_score`/`away_score` from nfl_data_py PBP = FINAL game score stored on every row — do NOT use these for display. Derive running home/away score as: `home_score_now = posteam_score if posteam == home_team else defteam_score`.
- **HistoricalLab silent fetch failure:** If the frontend loads before the backend warms up (~10s on first request due to model + PBP loading), the plays fetch fails silently (`.catch(() => {})`), leaving the chart in "No data" state. Fix: hard-refresh the browser after backend is ready. Permanent fix: add error state + retry button to HistoricalLab.
- **Suggested lines direction:** Lines are converted from offense-reference KEP to home-team reference before display. Home possession → sort descending (optimizing for +). Away possession → sort ascending (optimizing for −). BEST badge = play most beneficial to the possessing team in home-KEP terms.
- **Quarter-transition logic (`game_engine.py`) — moved 2026-07-21, was `_run_clock`, now `_resolve_quarter_transitions`.** Was BROKEN for years — `end_game` was computed by re-reading `self.quarter` AFTER it had already been incremented for Q3→Q4 transitions, so those lanes immediately satisfied `quarter >= 4` and the game was marked over the instant Q4 *began*, never simulating any of the 4th quarter. Fixed by capturing `pre_quarter = self.quarter.copy()` before any mutation and using that for both the increment-check and the game-over check. **General lesson: any time a decision needs the PRE-mutation state of an array that gets mutated earlier in the same code path, capture a `.copy()` first — don't re-read the live array.** As of 2026-07-21, this whole block (including the OT-entry coinflip) lives in `_resolve_quarter_transitions(active)`, called exactly once per `simulate_play_step` (via `self.step_start_active`) instead of once per clock-consuming category inside `_run_clock` — the split was needed because the coinflip's own `np.random` draw was reordering relative to other randomness when the per-category `_run_clock` calls were consolidated for performance (see §11.13).
- **Quarter-transition code runs AFTER the current play's state has already been applied — it must not blindly overwrite that state (Round 13).** The Second Half Kickoff Logic used to unconditionally reset `yardline_100`/`down`/`distance`/`possession_is_away` for any lane crossing into Q3, silently discarding whatever the just-resolved play in `simulate_play_step` had actually produced (real gain, first down, everything) — on roughly half of all simulated games. This is the same root pattern as the entry above (state set earlier in a step getting stomped by code that runs later in the same step, called from a different method) — **third occurrence of this exact bug shape in this file.** Fixed by deferring to the existing `needs_kickoff`-triggered kickoff-resolution code (which already computes the correct post-kickoff state on its own, the same deferred pattern used for every touchdown/field-goal kickoff) instead of pre-empting it. Caught by `scripts/audit_play_continuity.py` — rerun this after any future change to quarter-transition, clock, or possession-switching logic. (This logic also now lives in `_resolve_quarter_transitions`, not `_run_clock` — see the entry above.)
- **Hoisting pattern for Phase-7-referenced masks:** `td_mask`, `turnover_down`, `is_oob`, `has_accepted_penalty` etc. must be initialized to `np.zeros(self.N, dtype=bool)` (or the array their branch would have produced) BEFORE the conditional block that normally sets them, not just inside it — Phase 7 (clock management) references them unconditionally later in the same `simulate_play_step` call, and if the originating branch had zero active lanes this step, an un-hoisted local would raise `NameError`.
- **`clock_stopped` must be reset to `False` BEFORE the (now single, combined) `_run_clock` call, not after:** `_run_clock` can internally set `clock_stopped=True` for lanes that cross the two-minute-warning threshold during that call. Code that unconditionally does `self.clock_stopped[mask] = False` *after* the call stomps on that. Caught as a real bug in the `regular_clock` and OOB `normal_oob` branches — both reset to `False` before the call.
- **Any XGBoost model wired in via the raw-booster `inplace_predict` pattern (bypassing sklearn's `predict_proba`) must pass `iteration_range` if the model was trained with early stopping** — otherwise it silently uses more (worse) trees than what was actually validated. Found 2026-07-21 affecting Gate 4 and Gate 2b (`src/nfl_sim/models/chaos_v_0_1_0/inference.py`) and the 4th-down conversion model (`src/nfl_sim/models/fourth_down_conversion_v_0_1_0/inference.py`) — all three now store `iteration_range = (0, model.best_iteration + 1)` at load time and pass it on every `inplace_predict` call. Gate 2 has no `best_iteration` (not trained with early stopping) and needs no equivalent — check `getattr(model, 'best_iteration', None)` before assuming a new gate needs this.
- **`fumble_rate` is not a field in any DNA file** (`rb_dna.json`/`wr_dna.json`/`te_dna.json` — confirmed via grep, 2026-07-21). A per-carrier fumble-probability multiplier keyed off this field existed in `game_engine.py` for an unknown amount of time and was mathematically always exactly 1.0 for every player, every play — removed. General fumble probability is now a flat, real-data-adjacent constant per play type (not player-differentiated); sack-fumbles use a separate flat real-data rate (`SACK_FUMBLE_RATE = 0.1253`). Don't reintroduce a per-player fumble-rate DNA lookup without first adding the underlying field to the DNA schema.
- **The completion-probability model's `b0` mathematically cancels out** in the open-field catch path (`game_engine.py`, `is_open` branch). `delta_wr` is built as `logit(zone_baseline) - logit(sigmoid(b0 + b1*adot_val))`, and since `logit(sigmoid(x)) = x`, the `b0` terms cancel completely when substituted into `logit_p = b0 + b1*ay_val + delta_wr + sep_bonus`. **Do not try to "calibrate completion rate by shifting b0" — it's a no-op.** Use a separate, explicitly-labeled probability-space offset instead (see `OPEN_FIELD_CALIBRATION_OFFSET` in the code, added clock_physics_v020 Round 7).
- **QB CPOE must be applied in probability space, not logit space:** CPOE is itself a probability-space quantity (percentage points of completion rate over expected). Adding it inside a logit sum before the sigmoid compresses its effect (~1/3 of intended magnitude at typical completion rates). Apply it as `sigmoid(logit_p) + cpoe/100` after the sigmoid, matching the contested-catch path's pattern, not `sigmoid(logit_p + cpoe/100)`.
- **`docs/boxscores/` is not git-tracked** (confirmed: 0 files under version control there) — local-only generated output, regenerated by `run_weeks_1_to_4_2025.py`. Don't assume it reflects what's on GitHub.
- **`player_df` (from `BatchSimulator.run_batch`) can have multiple rows sharing the literal name `"Defense"`** — both teams' DST unit uses this as a generic placeholder `Player` name. A naive `groupby(['game_id','Player'])` will treat different teams' defenses as duplicates. Always include `Team` in the groupby key when aggregating player stats, or use the existing `StatAggregator` rather than reimplementing aggregation ad hoc.
- **The pace grid (`analyze_clock_pace_grid.py`) must exclude out-of-bounds-terminated plays** from its general pool — OOB is modeled as its own explicit mechanism in `game_engine.py` (roll a probability, draw from the pace pool, subtract a reduction). If OOB plays are also blended into the general pool, the OOB timing effect gets double-counted. This was tried both ways in clock_physics_v020 (see Round 1 vs. Round 2 in the audit doc) — the current, correct state excludes OOB from the pool.
- **`train.py` in `air_yards_v_0_1_1/` and (as of Round 9, historical only) `yac_model_v_0_1_1/` do NOT reproduce the currently-deployed models — and this pattern extends to `rush_yards_v_0_1_0` too.** All three models' `metadata.json` were stamped `"version": "V.0.2.0"` and ship zone-specific `{primary,redzone,goalline}_*` artifacts using DNA-filter features (`cpoe_by_filter`/`target_share_by_filter`/`carry_share_by_filter`) — but the training scripts that originally produced those zone-split artifacts were never committed to this repo. Not lost history: `git ls-files src/nfl_sim/models/` returns zero tracked files, period — nothing under `models/` or `data/` (gitignored outright) has ever been in git, so there was nothing to find. `air_yards_v_0_1_1/train.py` and `yac_model_v_0_1_1/train.py` are leftovers from an earlier, single-model (non-zone-split) generation with a different feature set — their EDA outputs (`docs/eda_outputs/{air_yards,yac}/evaluation_v_0_1_1/`) confirm they really were run once, just superseded. `rush_yards_v_0_1_0/` doesn't even have a leftover script. **`yac_model_v_0_1_1/train_zone_split.py` (Round 9) is now the correct, working replacement for YAC** — it reproduces the deployed zone-split architecture and is safe to rerun. `air_yards_v_0_1_1/train.py` and `rush_yards_v_0_1_0` still have no working equivalent — don't run `air_yards_v_0_1_1/train.py` expecting it to refresh the live model, it would silently replace it with a differently-shaped one. See clock_physics_v020 Rounds 8-9 / AGENTS.md §11.7.
- **`game_engine.py`'s YAC computation bypasses `YACModelV011.predict()` entirely** — it calls `self.registry.yac_model._boosters[zone].inplace_predict(X_yac_zone)` directly with a manually-built feature matrix. The dead `receiver_dna`/`qb_dna` injection block that used to sit at init (comment: "Dynamically inject V.0.2.0 player DNA") was **removed in the repo-audit dead-code pass** — it set attributes nothing read (`YACModelV011.predict()` reads `self.skill_dna`/`self.qb_dna`, different names, and is never called from the hot path). The real DNA lookups happen via `self.precomputed_skill_target_share` etc.
- **`off_score`/`def_score` naming trap — RESOLVED 2026-07-21.** These field names used to mean away/home in `game_engine.py`'s `get_game_summaries` and `batch.py`'s legacy worker (both always away/home in practice, since `team_off`/`team_def` are always passed positionally as `away_team`/`home_team`) — genuinely mislabeled, since nothing there is real offense/defense (that flips every possession change). Renamed to **`away_score`/`home_score`** everywhere in the simulation path: `game_engine.py`, `batch.py`, `app.py`, and the 4 live `scripts/simulation_runners/*.py` + `diagnose_scoring_efficiency.py`. **`src/live/` (`espn_adapter.py`, `posting_policy.py`) deliberately keeps `off_score`/`def_score`** — there it correctly means real, dynamic possession-based offense/defense (`posteam_score`/`defteam_score`), a different and legitimate concept; confirmed zero import/data crossover between `src/live/` and the simulation path (verified via `app.py`, the one file that touches both — it does so through non-colliding field names, `off`/`def` for the live positional-eval endpoint vs. `away_score`/`home_score` for sim output). `legacy/` left untouched (archival, still uses the old names). **Known residual risk:** `data/interim/sim_results_2025_{games,players}.parquet` (generated by `run_full_season_sim_2025.py`, gitignored, not regenerated by this change) may still have OLD column names baked in on disk if it was last generated before this rename — regenerate it before assuming `app.py`'s `/api/week_projections` (or anything else reading that cache) sees the new names.

---

## 9. EFSD — Next Iteration of KEP (planned, not yet built)

**Problem with current KEP:** Inverts the WP model to find "what kickoff margin yields this same WP?" — it's a nonlinear rescaling of WP. Circular. WP defines WP.

**EFSD = Expected Final Score Differential.** Train an XGBoost regressor to predict `final_home_score - final_away_score` from game state features. The model output IS the metric — no WP in the chain, no inversion step.

**Training recipe (modeled on `train_positional_ep.py`):**
1. Pull multi-season PBP from nfl_data_py
2. Join each play to its game's final score margin (home − away)
3. Features: same as WP model (`score_differential`, `game_seconds_remaining`, `down`, `ydstogo`, `yardline_100`, timeouts, `receive_2h_ko`)
4. Target: `final_home_score - final_away_score` (home-team reference)
5. Train XGBoost regressor. Output file: `src/nfl_sim/models/efsd_v_0_1_0/`

**Key properties:**
- Continuous output despite discrete NFL margins (regression = weighted average, not mode)
- No artificial ±24 ceiling
- Time-invariant bands: EFSD already encodes clock; same EFSD in two different game states = genuinely equivalent expected outcome
- If output looks "stepped" around 3/7/10/14, apply Gaussian target smoothing (σ ≈ 1.5 pts) during training

**Preliminary band hypothesis (validate empirically on holdout set):**
| Band | EFSD | Football meaning | Target win rate |
|---|---|---|---|
| Even | ±3 | Within a field goal | ~50% |
| Advantage | ±3 to ±8 | One possession edge | 60–70% |
| Clear advantage | ±8 to ±16 | Two possessions | 75–85% |
| Decisive | ±16+ | Three+ possessions | 90%+ |

Validation: bucket holdout predictions by EFSD range, check actual win rates. Adjust band boundaries until calibrated.

---

## 10. Generated Artifacts (do not commit to source control)

**Note (2026-07-15):** all 11 trained model families under `src/nfl_sim/models/` (joblib + xgboost-native json) are now git-tracked as of the repo audit — this section is about *other* generated artifacts (data caches, EDA outputs, docs) that remain intentionally gitignored, not the models themselves. See §0.

**Note (2026-07-22):** `data/dna/qb_dna.json`/`rb_dna.json`/`wr_dna.json`/`te_dna.json`/`skill_dna.json`/`coach_dna.json` and `data/current_rosters/*_traits_2026.json` are now gitignored too — large and mechanically regeneratable via `scripts/roster_management/regenerate_dna_v_0_1_0.py`. This is a repo-size decision only, not a privacy one: the repo is public and stays public (site + 4th-down bot), so gitignoring data doesn't hide methodology — the code computing it is already visible regardless. `data/dna/trench_dna.json`, `rookie_projections_2026.json`, `team_to_coach_2026.json`, `trench_tiers_2026.json`, and the 2025 equivalents of all of these stay tracked (either small and judgment-bearing, or — `trench_dna.json` specifically — not fully regeneratable by a verified script yet, its composite z-score fields depend on an EDA CSV chain, see §0's Phase 1 bullet).

- `src/nfl_sim/models/positional_ep_v_0_1_0/positional_ep_model.json` — trained model (already committed, update only on retrain)
- `src/nfl_sim/models/clock_pace_v_0_1_0/pace_pools.json` + `metadata.json` — generated by `scripts/eda/analyze_clock_pace_grid.py`; large (~465KB), do not hand-edit
- `docs/audit/v_0_2_0_audit/sim_post_cal_metrics.json` — regenerated every time `run_weeks_1_to_4_2025.py` runs; treat as ephemeral output, not source of truth (the doc's narrative in `docs/audit/clock_physics_v020/README.md` captures the meaningful before/after deltas)
- `docs/audit/v_0_2_0_audit/historical_eda_metrics.json` — regenerated by `run_historical_eda.py`; only changes if the real-data pull or metric definitions change
- `docs/boxscores/week_1..week_18/` — generated per-game boxscores, confirmed NOT git-tracked
- `data/interim/sim_results_2025_{games,players}.parquet` — the full 18-week/272-game/N=1000 season dataset (Round 16), regenerated by `scripts/simulation_runners/run_full_season_sim_2025.py`. This is what `src/api/app.py` serves by default (`/api/week_projections`, `/api/games`, etc.) — regenerate after any `game_engine.py` change that should be reflected in the frontend tools. Also not git-tracked (`data/` is gitignored). `data/interim/week_N_full_projections.json` self-heals (recomputed automatically when the parquet's mtime is newer), don't hand-edit.
- `src/nfl_sim/models/{yac_model_v_0_1_1,air_yards_v_0_1_1}/_train_cache.parquet` — cached prepared training dataframes written by each folder's `train_zone_split.py` to speed up repeat runs (objective/feature experiments); delete freely, regenerated from a live `nfl_data_py` pull on next run without it
- `frontend_analysis/node_modules/`, `frontend/node_modules/` — npm installs
- `venv/` — Python virtual environment

---

## 11. Game Engine — Clock Physics & Passing Model (clock_physics_v020, active development)

**Full history:** [docs/audit/clock_physics_v020/README.md](docs/audit/clock_physics_v020/README.md) — 7 rounds, read before touching any of this. Triggered by a roadmap review noticing "we might be missing a couple plays a game."

### 11.1 What's been built (current state of `game_engine.py`'s clock model)

- **Pace model:** `_sample_pace_runoff()` bootstrap-samples snap-to-snap runoff from real empirical pools (`clock_pace_v_0_1_0`), keyed by (quarter/time-window × score-margin tier), replacing an old flat `randint(18,30)` that was measurably wrong (real running-clock mean is ~32-38s, not ~23.5s). Currently has a cumulative **+2s calibration nudge** baked into the return value (Rounds 3-4), justified by residual play-count overshoot, not a real-data measurement.
- **Out-of-bounds:** explicit per-play roll (situational rates by quarter/score-margin, not flat — see the doc's Round 4 table), with two regimes: outside the last 2:00 of Q2 / 5:00 of Q4, OOB shaves 1-5s off the normal pace draw (play-type-specific); inside that window, full stop (clock holds until snap, confirmed via web search against the actual NFL rule).
- **Two-minute warning:** automatic free stoppage, clamped exactly to 2:00 remaining the first time either quarter's clock would cross below it. `self.two_minute_warning_used` resets on quarter transition.
- **Squeeze plays: removed (Round 10).** Used to let teams rush the snap to deliberately fit an extra play in before the warning (Cam's original explicit spec — Q2 flat 95%, Q4 leading 0%/trailing 2+ scores 100%-50%/tied-or-trailing-1-score 30% baseline). Cam decided this was "greedy for an extra play" and had it removed — regular-clock plays in the warning zone now just use the normal `_sample_pace_runoff` pool, which already reflects real hurry-up pace via its own fine-grained time-window buckets. See §11.8.
- **Clock-stop bug fixes:** scoring plays, turnover-on-downs, punts, and field goals now correctly stop the clock (several of these were silent bugs before this session — see §8 fragile-areas entries).
- **The Q4 game_over bug** (see §8) meant the engine never simulated a 4th quarter before this session. This was the single largest fix in terms of impact.

### 11.2 What's been built (completion-rate / passing model, Round 6-7)

- **Screen catch rate recalibrated:** was hardcoded 80%(RB)/95%(WR-TE); real data showed 82.68%/80.01%. Now 83%/80%. The 95% figure was the dominant driver of the whole completion-rate overshoot.
- **QB CPOE fixed to apply in probability space**, not logit space (see §8 — this was silently compressing QB skill differentiation to ~1/3 of intended effect).
- **Baseline calibration offset** (`OPEN_FIELD_CALIBRATION_OFFSET = 0.075`) added to close the remaining gap to the confirmed real 2025 completion-rate target (**64.40%**, computed from real season QB stats, weighted CMP/ATT). Landed at 64.15% — within 0.25pp.
- **Deep-zone completion and zone distribution (screen/standard/deep %) were already accurate** — confirmed via real-data comparison, not touched.

### 11.3 Known interaction: fixing completion rate moved play count again

Fixing the completion-rate bugs (Round 7) increased offensive/total snap overshoot back up (+4.4%→+6.8%, +3.3%→+6.2%) after Rounds 1-6 had brought it down to +2-4%. Mechanism: fewer completions → more incomplete passes → more plays needed per drive to reach the same eventual outcome. **Not a bug in either fix** — both are independently correct — but it means the play-count tuning is not settled. Re-measure before assuming Round 4-6's pace calibration is still appropriate. (Squeeze-play, mentioned here in earlier drafts, was removed in Round 10 — see §11.8.)

### 11.4 Deferred to v0.4.0 (sacks)

Sacks are empirically fixed as of Round 15 (net sacks/game 2.410 vs. real 2.41, +0.2% — see §11.12) via a calibration multiplier, not an architectural fix. The deeper architectural work is still deferred to v0.4.0, but **the plan changed 2026-07-13, and it's important to be precise about which trench file it touches:**

- **Gate 2 (sacks) already uses `trench_dna.json`'s raw metrics, not `trench_tiers_2025.json`.** `sack_rate_allowed`, `def_pressure_rate`, `def_sack_rate` (Cam's stated priorities) are already live Gate 2 features today (`game_engine.py`, inside the per-play sack-feature block) — no migration needed there. The originally-planned "add explicit trench-tier (pass_block_tier vs. pass_rush_tier) matchup to chaos gate 2" is superseded; Gate 2 was never going to use the tier file anyway.
- **`trench_tiers_2025.json`'s 1-5 tier grades (unclear provenance — see `docs/sims/inputs/README.md` §4.1) feed a *different* part of the engine entirely**: the static run-block/pass-block multipliers computed once at engine `__init__` (`run_diff_*_off`/`pass_diff_*_off` from `run_block_tier`/`pass_block_tier`/`run_stuff_tier`/`pass_rush_tier`). **Correction (2026-07-16):** the previously-claimed `qb_cpoe_z` "box density" feature "re-read live by the rush-yards model" was never actually true — traced the real `X_run_zone` feature stack directly and found `box_density_z` (fed from `qb_cpoe_z`) was dead code, never reaching the model; removed in the 2026-07-16 dead-code pass along with 4 other dead rush-yards z-scores. **This is the part Cam wants moved onto raw `trench_dna.json` metrics instead** (or an equivalent continuous replacement) — separate work from the sacks model. **Scoping finding (2026-07-16): `trench_dna.json` has no run-blocking/run-stopping fields at all** (it's 100% pass-game data — sacks, pressure, air yards) — the pass-side of this multiplier has a plausible raw-data replacement, but the run-side needs genuinely new data (e.g. yards-before-contact/stuff-rate) that doesn't exist anywhere in the current DNA files yet. Not a simple file swap; see `docs/sims/inputs/README.md` §5 bug #1.
- **`avg_time_to_throw_sec`/air-yards variables** are accepted as a proxy for time-to-throw/time-to-pressure in the absence of real pressure-timing data (see the TTT→air-yards idea, `FUTURE_DEVELOPMENT.md`).
- A **new candidate Gate 2 feature, `blitz_rate`, is real and buildable** (via `nfl_data_py.import_ftn_data()`'s `n_blitzers` field, 2022+) but deliberately deferred until more seasons accumulate (~2027-2028) — see `FUTURE_DEVELOPMENT.md`'s "Trench Data Pipeline" section for the full investigation.

Bundled with the injury/administrative-stoppage work below since both are v0.4.0 scope.

### 11.5 Ruled out (don't re-investigate without new evidence)

- OOB reduction magnitude being wrong — confirmed real via play-type-controlled comparison (runs save ~2.18s, passes ~4.24s going OOB), not a confound.
- Yards-per-play / big-play rate being systematically off — checked directly (pre-Round-8), both matched real closely; the completion-rate problem was the actual issue at the time, not yardage. **Superseded by Round 8**: yards-per-*completion* (a different cut) is off — YAC under-prediction, see §11.7. This wasn't visible until completion rate was fixed in Round 7.
- Drive count being wrong — matched real almost exactly (21.31 vs 21.70/game); the play-count overshoot lives entirely in plays-per-drive, not drive frequency.
- "b0 shift" as a completion-rate calibration lever — mathematically a no-op, see §8.

### 11.6 Deferred, parameters agreed (throwaway mechanism)

Target: ~5% of all dropbacks should be throwaways, 75% pressure-related / 25% clean-pocket-no-good-look. Real-data EDA to pin down the exact rate hit a wall — nflfastR's play descriptions only inconsistently flag throwaways in text, undercounting badly with no reliable numeric heuristic to fill the gap. Current mechanism (`is_throwaway = real_sacks & rand<0.20`) only fires as a sack-escape — needs a clean-pocket path independent of `sack_prob` added.

### 11.7 Rounds 8-9: YAC model under-predicts — diagnosed and fixed

Full writeup: Rounds 8-9 in [docs/audit/clock_physics_v020/README.md](docs/audit/clock_physics_v020/README.md). Summary:

- Round 8 diagnosed a −14.4% overall YAC shortfall (worst on deep balls and screens) plus an opposite-direction goalline/redzone over-prediction, and found the deployed YAC/air-yards/rush-yards models all have the same problem: no training script in the repo reproduces them (`yac_model_v_0_1_1/train.py` and `air_yards_v_0_1_1/train.py` train a different, non-zone-split architecture; `rush_yards_v_0_1_0` has no training script at all). Turned out this isn't lost history — `git ls-files src/nfl_sim/models/` returns zero tracked files, ever; nothing under `models/` or `data/` was ever committed, so there was never a commit to find.
- Round 9 wrote a new script, `src/nfl_sim/models/yac_model_v_0_1_1/train_zone_split.py` (live `nfl_data_py` pull + `data/dna/*.json` joins, 2020+, `GroupShuffleSplit` by `game_id`, 70/15/15), and found **two compounding root causes, neither of them a feature gap**:
  1. **Objective function.** The model (and the orphaned original) used `reg:absoluteerror` (median-targeting). YAC is right-skewed, so a median-fit model systematically undershoots the mean — and the mean is what season-long aggregates depend on. Switching to `reg:squarederror` closed almost the entire gap on its own (primary zone: −30.9% → −0.9% on held-out test data).
  2. **Noise-floor inflation**, only visible once the model itself was fixed: `game_engine.py`'s post-model noise injection used a flat minimum scale (6.0 yards) regardless of context. Combined with flooring negative draws at zero, this mechanically inflates the mean wherever real YAC is small — goalline (~0.9-yd mean) got hit hardest (+237% over real, barely moved by the model fix alone), redzone less so, primary negligible. Fixed by scaling the noise to the play's own predicted YAC (`base_scale = max(0.75, yac * 1.25)`) instead of a flat constant.
  3. One experimental feature added and kept: `room_after_catch` (`yardline_100 − air_yards`, i.e. distance from the catch spot to the goal line) — meaningful feature importance (13-88% depending on zone), helps the goalline/redzone case specifically.
- Player-skill traits (elusiveness, broken_tackle_rate, top_speed_mph, avg_separation_yds) were deliberately left out this round — checked NGS coverage first (`avg_separation` has solid history back to 2016 for qualifying pass-catchers; `top_speed_mph` isn't in the standard NGS dataset at all and its `skill_dna.json` source is unclear) — situational-only features for now, `avg_separation_yds` flagged as worth revisiting given the coverage check came back better than expected.
- **Result:** overall YAC −14.4% → −1.6%; pass yards/game −13.0% → −6.2%. **But offensive/total snap-count overshoot did NOT improve** (+6.8%→+7.2%, +6.2%→+6.6%) — the hypothesis that fixing YAC would also fix snap-count was only half right; it's now confirmed a separate problem. See §11.8 (Round 10) for what was tried next.

### 11.8 Round 10: Squeeze-Play Removed — Partial Fix for Snap-Count

Full writeup: Round 10 in the audit doc. Squeeze-play mechanic removed entirely (Cam's call — realistic hurry-up pace stays via the empirical pace pools' own time-window buckets, but no more deliberate "guarantee an extra down" roll). Measured, isolated effect: offensive snaps +7.2%→+5.4%, total snaps +6.6%→+4.7% (~2.3-2.9 fewer combined plays/game — Cam's "a couple of plays" instinct was right, more accurate than Round 5's rougher estimate). **~6-7 combined plays/game still unexplained.** Ranked list of untried options: (1) re-measure plays-per-drive vs. drive count now that completion rate/YAC/squeeze have all changed since Round 5's measurement, (2) air_yards retrain (still −4.4% to −7.3% short, same template as `train_zone_split.py`), (3) sacks recalibration (deferred v0.4.0, currently −29% under real — more sacks could shorten drives), (4) revisit the Round 3-4 pace-pool "+2s calibration nudge" now that upstream models are far more accurate than when it was added, (5) turnover rate (interception gate has a flat `*0.80` scalar, not re-checked recently), (6) administrative stoppages (deferred v0.4.0 — consumes clock without being a play, a direct lever for this exact problem).

### 11.9 Rounds 11-12: Air Yards Retrain + Sacks Diagnosis

Full writeup: Rounds 11-12 in the audit doc. Air yards: same fix pattern as YAC (`air_yards_v_0_1_1/train_zone_split.py`, live pull + DNA joins + grouped split), but the orphaned original already used mean-targeting, so no big win — pass yards/game and snap count both stayed flat. Real bug found and fixed along the way: goalline's 3-way gate has no "deep" class in training data at all (physically can't legally gain 20+ air yards from inside your own 5), which crashes both explicit and auto-inferred `num_class`; fixed with a per-zone/per-level fallback-donor system (`fallback_donor` map in the script) — **the donor must be the adjacent zone by field position** (`redzone` for `goalline`), not a blanket `primary` fallback, which was tried first and made goalline air_yards measurably worse (primary's gate has never seen a play from inside the 5 and extrapolates badly on `yardline_100`).

Sacks: diagnosis only this round, no fix yet. Three findings: (1) `data/dna/trench_tiers_2025.json` already has the `pass_block_tier`/`pass_rush_tier` matchup data the v0.4.0 plan wanted, sitting unused; (2) gate 2's `off_sack_rate_l4`/`def_sack_rate_l4` features are fed literal duplicates of season-aggregate values at inference (`game_engine.py`'s Gate 2 feature construction), not real recent-form data; (3) most promising lever — after gate 2's raw sack probability rolls, ~24% of resulting "sacks" get converted to QB scrambles/throwaways before being counted (`(1-0.05)×(1-0.20)≈0.76`), closely matching the observed −29-31% shortfall. Recommended order: test the diversion hypothesis first (cheap, no retrain), then the L4 fix, then the trench-tier retrain.
- New additive instrumentation in `game_engine.py` (same pattern as the existing Positional Evaluator Hook, §8): `last_play_pre_yardline_100`, `last_play_is_complete_pass`, `last_play_yac`, `last_play_gain`. Diagnostic script: `scripts/eda/analyze_pass_yardage_breakdown.py` (drives `NFLGameEngine` directly, not `BatchSimulator`, since the latter doesn't expose per-play internals) — rerun this after any future YAC/air-yards change to confirm the fix held.
- `yac_model_v_0_1_1/train.py` (the orphaned single-model script) is still in the folder alongside the new `train_zone_split.py` for historical reference — don't confuse the two; `train_zone_split.py` is what produces the currently-deployed `{primary,redzone,goalline}_yac_reg.joblib` files.

### 11.10 Round 13: Quarter-Transition State Corruption (found and fixed)

Full writeup: Round 13 in the audit doc. Triggered by Cam spotting repeated identical down/distance/yardline lines (different players/gains) in a readable single-game play-by-play and asking for a real audit rather than a clock-physics explanation — it was a real bug.

`game_engine.py`'s Second Half Kickoff Logic (inside `_run_clock`, called after the current play's real state has already been applied for the step) used to unconditionally overwrite `yardline_100`/`down`/`distance`/`possession_is_away` for any lane crossing into Q3 — discarding the just-resolved play's real result on roughly half of all simulated games (every game hits the Q2→Q3 boundary exactly once; the bug fires whenever that specific step is a real snap rather than a kickoff/kneel). It was also redundant: the kickoff-resolution code already computes the correct post-kickoff state on its own next call, the same deferred pattern used for every touchdown/field-goal kickoff — the fix was to stop pre-empting that and just set `needs_kickoff=True`, same as everywhere else. A second, smaller fix was needed for possession specifically: a score or turnover-on-downs landing on that same boundary play already correctly flips possession earlier in the step, so the forced "home team receives" default now only applies when possession is unchanged from the start of the step (tracked via a new `self.step_start_possession_is_away` snapshot, since `_run_clock` is a separate method and needs an instance attribute to see it).

New permanent regression test: `scripts/audit_play_continuity.py` — checks that field position always moves by exactly the recorded gain on a possession-unchanged, non-sack/interception/lost-fumble/penalty play. Went from 95 violations (200 games) to 1 (1000 games, and that 1 is a diagnostic-only artifact of stale hooks on an early-return code path, not a real bug). **Season-level snap counts barely moved** (offensive +5.2%→+5.2%, total +4.6%→+4.5%) — the bug replaced "rest of a truncated drive" with "one phantom fresh drive," which nets out close to a wash. Doesn't explain the still-open overshoot (§0/§11.8's options list stands), but was a real correctness bug worth fixing on its own terms.

New additive hooks from this round's investigation (also used by the new readable play-by-play script): `last_play_target_name`, `last_play_rusher_name`, `last_play_is_normal_play`, plus `self.step_start_possession_is_away` (not a `last_play_*` hook — a per-step snapshot consumed by `_run_clock`). New script: `scripts/print_readable_play_by_play.py` — football-narrative play-by-play for a single game (N=1), unlike `print_play_by_play_v020.py`'s raw state-diff log. Known limitation: its 4th-down-decision labeling can show a hypothetical "run/pass for N yards" when the real outcome was a kick — the decision engine appears to evaluate a hypothetical go-for-it option internally even when it decides to kick, and the narrator picks up that hypothetical. Not fixed this round (cosmetic, script-only).

### 11.11 Round 14: Sacks Diversion Hypothesis — Tested

Full writeup: Round 14 in the audit doc. New diagnostic counters `self.gross_sacks` (gate 2's raw `has_sack` roll) and `self.net_sacks` (`actual_sacks`, post-diversion) — whole-game, both teams combined, divide by 2 for a per-team-game figure comparable to real. New script: `scripts/eda/test_sacks_diversion_hypothesis.py`.

Result: gross (pre-diversion) 2.094/game vs. real 2.41 (−13.1%); net (post-diversion) 1.661/game vs. real 2.41 (−31.1%). The diversion pipeline removes 20.7% of gross — closely matching Round 12's theoretical ~24% estimate, so that part of the hypothesis holds. But the raw model is *also* independently under-calibrated (−13.1% before any diversion at all) — the "raw model is already correct, diversion is pure redundant double-counting" framing from Round 12 was too clean. Two compounding gaps, not one: removing/reducing the diversion would only close about half the shortfall; the raw model needs calibrating up too (probability-space offset, or fixing the L4 duplicate-feature bug / adding trench-tier matchup data, both still on the table from Round 12). Nothing changed in the engine this round beyond the two diagnostic counters — decision point for Cam on which lever(s) to pull next.

### 11.12 Round 15: Sacks Fixed

Full writeup: Round 15 in the audit doc. Two changes in `game_engine.py`'s Gate 2 block: throwaway-diversion rate `0.20 → 0.06` (the flat arbitrary constant; `scramble_rate`, real per-QB roster data, left untouched), plus `SACK_PROB_CALIBRATION_MULT = 1.24` multiplicatively applied to gate 2's raw `sack_prob` (same pattern as gate 4's existing `* 0.80`). Tuned empirically via `scripts/eda/test_sacks_diversion_hypothesis.py` — a first pass at 1.30 overshot (net 2.528, +4.9%), scaled down to 1.24 landed at 2.410 vs. real 2.41 (+0.2%).

Season-level cascading effects (full batch audit): sacks/game −29.1%→+0.2%; offensive snaps +5.2%→+4.2%; total snaps +4.6%→+3.8% (a bonus improvement, not the target of this round); completion rate 64.37%→64.81% (fewer zero-yard throwaway "attempts" now that more convert to sacks — minor, not chased further); pass yards/game −8.1%→−10.2% (sacks now correctly subtract real negative yardage instead of some being zero-yard throwaways — an expected trade-off tied to the already-open air-yards gap from Round 11, not a new bug).

**Deliberately deferred to v0.4.0, not fixed this round:** the L4 duplicate-feature bug (Round 12 Finding 2) and the trench-tier matchup addition (Round 12 Finding 1, the original plan's ask) — both need real per-week trench data that doesn't exist in the current pipeline (`trench_dna.json` is season-level only, no week granularity), so fixing the L4 issue properly is the same data-build as the tier-matchup work. Also still separately deferred: the throwaway-mechanism rework itself (§11.6/Round 6, target ~5% of all dropbacks with a clean-pocket path) — cutting the flat throwaway rate today moves further from that eventual target; reconcile the two when that work happens.

### 11.13 2026-07-21: `game_engine.py` optimization pass + `_run_clock` architecture split

Task brief: [docs/audit/game_engine_cleanup/README.md](docs/audit/game_engine_cleanup/README.md)'s "Optimization opportunities" section (all 8 items addressed). Full detail: [WORKLOG.md](WORKLOG.md) 2026-07-21 entry, §0 above.

- **Precompute hoisting.** New `_precompute_matchup_tables()` (called once from `__init__`, re-callable — designed so a future season-sim mode that rolls last-4-games DNA week-to-week can call it again after mutating `self.dna`/`self.rosters`, without needing new constructor plumbing): per-team/per-zone CPOE/target-share/carry-share tables (`self.zone_cpoe`/`self.zone_target_share`/`self.zone_carry_share`), team-level trench/sack-gate features (`self.team_sack_features`), and per-receiver DNA trait dicts (`self.receiver_traits`, with `self.default_receiver_traits` as the fallback matching the old inline defaults exactly). Two new module-level helpers, `_zone_scalar_vector`/`_zone_split_vector`, collapsed a by-zone lookup loop that was independently duplicated across 5 call sites (Phase 3 play-selection, sack-gate, air-yards, YAC, run-resolution) — the audit only flagged 2 of these (air-yards/YAC) as duplicated; there were 3 more. `get_safe_float` moved to module level (was redefined as a closure inside the per-receiver loop). `receivers_cache`/`rusher_cache` now store real `np.array`s instead of converting fresh (`np.array(recs)[idx]`) every play.
- **Fumble mechanics reworked** — see the §8 entry on `fumble_rate` above for the DNA-field finding. Sack-fumble rate is now `SACK_FUMBLE_RATE = 0.1253` (2020-2025 real PBP, 963/7687 sacks), replacing a mislabeled `qb_fumble_rate` variable (it read the QB's `sack_rate` DNA field, not a fumble-rate field) that was scaling a base ~5.79% rate per-QB. Cam's explicit call: use the raw real rate with no calibration dampener, unlike every other rate in this file.
- **4th-down model pandas bypass + the iteration_range bug** — see the §8 entry on early-stopped XGBoost models above.
- **`_run_clock` call-count reduction, then an architecture fix.** The audit flagged `_run_clock` as called "8-10x/step" — traced to 15 call sites total: 6 early "special play" branches (kneel/spike/kickoff/punt/FG-made/FG-missed) plus 9 Phase-7 clock-management categories, all disjoint by construction but each independently paying `_run_clock`'s fixed full-N overhead. Consolidated the 9 Phase-7 calls into 1 (`combined_seconds` array written per-category, one call at the end) — cut the redundant work, but this **broke exact seeded reproducibility**: `_run_clock`'s internal OT-entry coinflip (`np.random.rand` for who receives the new OT period's kickoff) used to fire interleaved between the 9 calls and now fired once at the end, reordering the random stream on any step touching a quarter/OT boundary (measured: ~500 of ~1178 `_run_clock` calls in a 3000-game batch). Verified statistically instead (large-N tie-rate/OT-rate A/B, consistent with noise) rather than via exact parity for this one change. **Root-caused and fixed properly**: split `_run_clock` into pure runoff + two-minute-warning mechanics (unchanged), and moved all quarter/OT-period-transition handling (including the coinflip) into a new `_resolve_quarter_transitions(active)` method called exactly once per `simulate_play_step`, after every clock call for that step, via a new `self.step_start_active` snapshot (mirrors the existing `self.step_start_possession_is_away` pattern — same "separate method needs pre-narrowing state" reason). Restores full bit-for-bit determinism (verified: same seed run twice → identical output) — the coinflip now fires from exactly one fixed point per step regardless of which of the 7 remaining `_run_clock` call sites actually caused a lane's clock to hit zero.
- **Performance verdict: modest, and don't oversell it.** Items above (precompute + Phase 7 consolidation) measured ~3.5% faster on a 3000-game batch. Directly instrumented `_run_clock`'s own cumulative cost post-consolidation: ~1% of total game time. It was never the dominant cost despite being called 8-10x/step — the call-count reduction and the architecture split were worth doing for correctness/clarity, not because they were expected to move the needle on speed. If a real performance win is wanted next, profile `simulate_play_step` itself rather than assuming `_run_clock` is still the lever.

### 11.14 2026-07-22: Model inputs rewired to `self.rosters` (Phase 7) + sacks recalibration Round 17

Full detail: [WORKLOG.md](WORKLOG.md) 2026-07-22 entry, §0 above.

- **`_precompute_matchup_tables()` and `__init__`'s `precomputed_qb_cpoe`/`precomputed_skill_target_share`/`precomputed_skill_carry_share` now source from `self.rosters` (live, per-game, weekly-blended) instead of `self.dna['qb']`/`self.dna['skill']` (static career average) or — for the zone-split `_by_filter` features specifically — the `ModelRegistry` singleton (process-level, shared/stale across every concurrent game).** `self.dna['qb']`/`self.dna['skill']` kept as a defensive fallback only if a player/field is genuinely missing from `self.rosters`. Confirmed via isolated logic-replication against real 2025 data (couldn't run the full engine at the time — didn't yet know about the `venv/` interpreter gotcha, see §8): Mahomes's live roster CPOE (3.40) vs. static career average (2.96); `adot` (roster) vs. `avg_target_depth_yds` (DNA/nested-splits name) resolved correctly, not silently falling through to the wrong source.
- **Sacks recalibration, Round 17 — including a real measurement mistake made and caught mid-round, documented here rather than quietly fixed.** First real end-to-end batch run this session (after discovering the `venv/` interpreter fix, §8) found `sacks_taken` summed across both teams at ~6.3-6.4/game. **`sacks_per_game` is a per-TEAM-per-game metric everywhere else in this codebase** (`run_historical_eda.py` computes it as `game_stats['sacks'].mean()`, explicitly labeled "Sacks per Team-Game"; `run_weeks_1_to_4_2025.py` divides by `32 teams × 4 weeks`, not `4 weeks` alone) — comparing a **combined-both-teams** figure against the per-team `2.41` target, as the first pass here did, is a 2x measurement error. Correctly halved, the real starting point was ~3.19/team (**+32.5% high, not +165%**) — a real but much smaller problem than first thought. **First recalibration attempt (`1.24` → `0.494`) was computed from the wrong (combined) baseline and badly overcorrected** — confirmed by a full official 64-game audit run *with* `0.494` in place: `sacks_per_game: 1.133` (**-53% low**, not the ~2.4 the 8-matchup spot-check using the wrong convention suggested). **Final: `SACK_PROB_CALIBRATION_MULT = 1.134`**, reached over 3 successive full official 64-game audit runs (each one used to solve for the next candidate, not just spot-checks): `0.494` → `1.133` (-53%), `1.051` → `2.235` (-7.3%), `1.134` → **`2.384` vs. real `2.4106` (-1.1%, matching Round 15's own original precision)**. Confirmed final — no more open questions on this specific number.
- **Root cause of the *original* (smaller, +32.5%) drift still not fully decomposed** — traced to this session's own Phase 1 (DNA rebuild): `trench_dna.json`'s `def_pressure_rate`/`def_sack_rate`/`sack_rate_allowed` used to silently default to a flat `0.15`/`0.06`/`0.06` for every 2025 team-game (the bug Phase 1 fixed), meaning Round 15's `SACK_PROB_CALIBRATION_MULT=1.24` was calibrated against a world with **zero cross-team variance** in those 3 features. Forcing the flat defaults back on only explained a modest fraction of the raw-model-output shift; `qb_cpoe` checked and ruled out as a further contributor. Not chased further given the actual drift turned out much smaller than first measured — an empirical recalibration was the right call here, same as Round 15's own approach.
- **Retracted: completion % is NOT elevated — the "regression" was a sample-selection artifact, not a real issue.** A small 2-3-matchup manual spot-check (repeatedly using KC/BUF, i.e. Mahomes/Allen — both real-world elite-accuracy QBs) showed ~68% and was initially treated as a second open regression alongside sacks. **The full official 64-game audit shows `completion_rate_pct: 63.89%` — within 0.5pp of the Round 6/7-calibrated target (64.40%), i.e. fine.** Don't trust a 2-3-matchup hand-picked sample as representative of league-wide calibration — this and the sacks measurement mistake above are the same underlying lesson, see the new §8 entry.


### 11.15 2026-10-08: QB rate overrides, live PROE, team pace, pace-pool cleanup

Full detail: [WORKLOG.md](WORKLOG.md) 2026-10-08 entry; [docs/audit/clock_physics_v020/README.md](docs/audit/clock_physics_v020/README.md) Round 18; [docs/implementation_plans/defense_components_plan.md](docs/implementation_plans/defense_components_plan.md).

- **Week 5 spreads were small-sample QB CPOE, not a bug.** Live four-game CPOE (Bagent +14.3 on 6 career attempts, Winston -9.5, Willis -9.1) x `QB_CPOE_COMPLETION_GAIN`=1.4 (engine tuned for -3.2..+6.1) produced 41%-80% completion rates. Hand values now live in `data/overrides/2026/qb_rate_overrides.csv` (team, player, field, value, effective_week, end_week): applied by `apply_qb_rate_overrides` at the DFS week compile (`apply_team_week_overrides_v_0_1_0.py`), because week sheets can only carry shares. Fields: cpoe, avg_air_yards_per_att, sack_rate, scramble_rate; cpoe is also written to the redzone/goalline splits. A clamp rule for all QBs (about -4..+6) is proposed, not built.
- **Live PROE.** `refresh_live_proe_v_0_1_0.py` -> `data/dna/proe_live_2026.json` (mean nflverse `pass_oe`); `proe_overlay.get_coach_proe` blends it with the coach's historical PROE by the existing k=8 shrinkage when the caller passes no current-season value. Hooked into `refresh_weekly_dna_v_0_1_0.py`. Effect on totals is small.
- **Team pace.** `refresh_team_pace_v_0_1_0.py` -> `data/dna/team_pace_2026.json`; `PACE_MODE_DEFAULT='pace'` in `game_engine.py` (env `NFL_SIM_PACE_MODE` = off|pace|nh|both). The pbp cache `data/interim/_team_pace_pbp_cache.parquet` refreshes itself when behind the completed week.
- **Pace pool was contaminated and has been rebuilt** (PAT / penalty no-play / special-teams rows cut; 91,571 values). `PACE_NUDGE_SECONDS` is now 3 (was a hardcoded +5). Rerun `analyze_clock_pace_grid.py` only if bucket definitions change, and re-fit the nudge (`NFL_SIM_PACE_NUDGE`) after any pool rebuild.
- **Defense is the main remaining modelling gap and is mostly noise at NFL sample sizes**: even 9-game opponent-adjusted defensive ratings have split-half reliability ~0.23, last season's rating predicts nothing (r ~ 0), schedule adjustment does not improve prediction, and EPA/target allowed to WR/TE/RB carries no usable signal. See the plan doc for the Stage 1 design that follows from this.


# Shared local-port policy

Before adding or changing a local development service, read the shared
[`LOCALHOST_PORT_REGISTRY.md`](../LOCALHOST_PORT_REGISTRY.md), reserve the port
there, and update the registry in the same change. Run
`powershell -ExecutionPolicy Bypass -File ../tools/check-localhost-ports.ps1`
before finishing port-related work.
