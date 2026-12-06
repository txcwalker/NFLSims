# Sim Input Inventory (2026-10-28)

**Purpose:** step 1 of the two-store reorganization (season-long store + DFS store, every sim-read stat updated weekly). Lists every input the game engine actually reads, where it enters, where its 2026 data comes from, and whether the weekly refresh updates it today. Built by tracing `src/nfl_sim/game_engine.py` and each model's `metadata.json` features -- not from the DNA file schemas (many stored fields are never read).

**Decisions already made (Cam, 2026-10-27/28):** DFS blend = season average 20% + each of the last 4 games 20% (preseason weight 100/60/40/20/0% through Week 5); season-long = same recipe through Week 5, then plain season-to-date; rate stats volume-weighted; QB CPOE capped at the median yearly min/max of the last 5 seasons (about -7.0 / +6.6, QBs with 8+ starts); `QB_CPOE_COMPLETION_GAIN` set to 1.0. Game outliers are left in (no trimming).

**Verification status:** field-use counts come from grep of the engine plus the model feature lists; items marked *(verify)* were not traced end-to-end.

## Build status

- **Done 2026-10-28 (slice 1):** week sheets now fill every tunable stat from the live blend, not just shares (`build_week_overrides_v_0_1_0.py`: `EFFICIENCY_COLS`, `fill_live_shares`); QB hand overrides show in the sheet cells (`apply_qb_overrides_to_rows`); the compile overlays a sheet value that differs from live for any tunable stat, and a hand-edited QB `cpoe` also reaches the red-zone / goal-line values (`apply_team_week_overrides_v_0_1_0.py`); QB CPOE is capped at -7.02 / +6.64 where the engine reads it (`QB_CPOE_CAP`, `game_engine.py`); `QB_CPOE_COMPLETION_GAIN` = 1.0. Tests: `tests/test_week_sheet_efficiency.py`.
- **Done 2026-10-28 (slice 2):** two-store refresh (`refresh_weekly_dna_v_0_1_0.py --blend-mode two-store`): DFS store in `data/current_rosters/dfs_base/` (20% season + 4 x 20% last games), season store in `data/current_rosters/` (same recipe through completed week 4, `season_only` from week 5); volume-weighted game slots (full credit at 2x the minimum volume, remainder to the player's own pooled value); NGS stats (time to throw, separation) on the same recipe; week sheets and the compile read `dfs_base/`. Team-level trench stats are still one shared file (DFS recipe).
- **Not done:** per-field hand-edit flags, folding `qb_rate_overrides.csv` into the sheets, a second team-level (trench) store, zone catch_rate / cpoe still on the legacy blend. Superseded list from slice 1 follows: the second (season-long) store, the 20/20/20/20/20 volume-weighted blend wired into both stores, per-field hand-edit flags, folding `qb_rate_overrides.csv` into the sheets, regenerating the Week 8 sheets and DFS rosters.

## Player inputs the sim reads

| Field | Enters the sim at | 2026 source | Weekly refresh updates it? | Notes |
|---|---|---|---|---|
| `cpoe` (QB; zone splits primary/redzone/goalline) | completion probability (open + contested paths), play selection, air yards, YAC, rush yards (all as `cpoe_by_filter`), Gate 2 sacks, Gate 4 INT | nflfastR PBP | Yes | The most widely used QB input. Hand overrides: `qb_rate_overrides.csv`. Cap + gain change above. |
| `avg_time_to_throw_sec` (QB) | Gate 2 sacks; `play_ttt` feature in the air-yards model | NGS passing (2026 data present through Week 7) | Yes | Overridable. |
| `avg_air_yards_per_att` (QB) | air-yards model | PBP | Yes | |
| `scramble_rate` (QB) | sack-to-scramble diversion | PBP | Yes | |
| `sack_rate` (QB) | **not read by the engine** (only appears in a comment) *(verify)* | PBP | Yes | If confirmed, the `sack_rate` override in `qb_rate_overrides.csv` has no sim effect. Sack outcomes come from the offensive line (`sack_rate_allowed`) and defense instead. |
| `target_share` / `carry_share` (all players, incl. QB designed runs; zone splits) | who gets the target / carry; also model features `target_share_by_filter`, `carry_share_by_filter` | PBP | Yes | Sheets already show the live blend. |
| `catch_rate` (+ redzone / goalline) | completion probability | PBP | Yes | |
| `adot` (read as `avg_target_depth_yds`) | completion curve, air yards | PBP | Yes | Small samples swing hard (a WR at 21 adot). |
| `deep_target_rate` | air-yards model | PBP | Yes | |
| `avg_separation_yds` | completion separation bonus | NGS receiving | Yes | Falls back to preseason for low-target players. |
| `contested_catch_rate` | contested-catch path | none for 2026 | No | Deliberately excluded (no 2026 source). Static. |
| `elusiveness`, `broken_tackle_rate` | YAC noise scale only | PBP | Yes | Small effect. |

## Stored but never read by the engine

`ypc`, `yac_per_rec`, `top_speed_mph`, `route_profile`, `avg_cushion_yds`, `avg_time_to_los`, `rush_yards_over_expected_per_att`, `rush_pct_over_expected`, `percent_attempts_gte_eight_defenders`, `pressure_rate`, `under_pressure_cpoe`, `deep_ball_rate`, `play_action_rate`, `ngs_aggressiveness_index`, `draft_capital`, `rookie`. The blend updates some of these (`ypc`, `yac_per_rec`) but the sim ignores them. **Notable gap:** the rush-yards model takes only field position, down/distance, time, score, QB CPOE and the rusher's *shares* -- a back's own efficiency (`ypc`, elusiveness) never changes his yards. Rusher quality enters only through how often he carries.

## Team / trench / coach inputs

| Field | Enters the sim at | Source | Weekly refresh updates it? |
|---|---|---|---|
| `def_pressure_rate`, `def_sack_rate`, `sack_rate_allowed` (+ `_l4`) | Gate 2 sacks | PBP, `trench_dna.json` | Yes (`refresh_team_defense`) |
| `run_block_off_z`, `run_def_z` | rush matchup gate | `trench_dna.json` composites | Per the refresh docstring *(verify)* |
| `pass_block_off_z`, `pass_def_z` | Gate 2b, completion defense term | `trench_dna.json` composites | Per the refresh docstring *(verify)* |
| `run/pass_block_tier`, `rush/stuff_tier` (static multipliers at init) | engine `__init__` | `trench_tiers_2026.json` | No -- static 1-5 grades *(verify)* |
| coach `proe` | play selection | live PROE blended with coach history | Yes |
| coach `deep_shot_rate` | deep-shot / aggression lever | `coach_dna.json` | No |
| team pace | clock runoff | `team_pace_2026.json` | Yes |
| six coach levers (`no_huddle_rate`, `sec_per_play`, etc.) | nothing | CSV / JSON | n/a -- unread by design |

Models with no player inputs (WP, EP, clock pools, FG, 4th-down conversion) need no weekly input updates.

## Findings that matter for the build

1. **Sheets vs sim:** `build_week_overrides` fills only the share columns from the live blend; all efficiency columns (CPOE, catch rate, adot, TTT, separation...) are preseason copies, and the compile ignores them. This is why the sheets and the sim disagree on CPOE.
2. **Update coverage is mostly there:** every sim-read player stat except `contested_catch_rate` is already updated by the refresh. The work is mainly *exposing* them in the sheets and adding the second store, plus volume weighting.
3. **Possible dead overrides:** QB `sack_rate` (above). Check before hand-setting it again.
4. **Rusher efficiency gap** (above) is a modelling choice to decide on, separate from the reorganization.
5. **Static items to decide on:** `deep_shot_rate`, the trench tier grades, `contested_catch_rate`.
6. Which blend mode (`legacy` vs `window`) produced the current files has not been checked.
