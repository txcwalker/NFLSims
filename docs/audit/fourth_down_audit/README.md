# 4th-Down Explorer Audit (2026-11-07)

Status: **pass 2 complete.** Display, zone-policy, input (score / timeouts / second-half kickoff), transition (goal-to-go, missed-FG spot, real conversion landing spots) and manual-calculator fixes are in on branch `fix/fourth-down-audit` (uncommitted). The WP model itself was NOT changed. Remaining Go-vs-coach gap is open for a decision (see bottom).
Scope: the Python engine ([src/live/decision_engine.py](../../../src/live/decision_engine.py)) that serves `GET /api/games/{id}/fourth-downs`, `POST /api/fourth-down-evaluate`, the 4th Down Explorer and Game Center. The R original (`R/simulators/fourth_down/fourth_down_decision.R`) was not touched and now diverges (still a 50-yd FG default, no timeouts / 2H-kickoff handling).
Reproduce: run the scripts in [scripts/audit/fourth_down/](../../../scripts/audit/fourth_down/) in the order at the bottom. Raw outputs of every table quoted here sit next to this file (`*_output.txt`, `*_after_fixes.txt`).

## What Cam reported
Clicking through JAX @ BAL: 0% WP on some options, and the tool seemed to only ever recommend Go.

## What was wrong, and what changed

| # | Problem | Fix |
|---|---|---|
| 1 | "0%" was a display artifact: `app.py` turned `None` (not modeled) into `0`. | Suppressed options return `wp: null`; UI shows "—" + reason; badge ignores them. |
| 2 | Policy: FG capped at 50 yds, punts evaluated from the opponent's 5. | Cam's rules: no punt at `yardline_100 <= 35`; no FG beyond a 65-yd kick. Env-overridable (`NO_PUNT_INSIDE`, `NO_FG_MAXDIST`). |
| 3 | `receive_2h_ko` was never supplied (constant 0). **Root cause of the kick bias** (below). | Parser derives the true flag (the team that kicked off the game receives the 2nd-half kick; first half only); engine flips it on possession change, ignores it in the 2nd half, and averages over 0/1 when unknown (manual calculator). |
| 4 | ESPN play `homeScore/awayScore` are POST-play, so FG/TD decisions were evaluated with the kick's own points already counted. | Parser uses the previous entry's score (pre-snap). Validated against nflverse on 342 real snaps: score 100% exact. |
| 5 | Timeouts were always 3/3 (`x or 3` also turned a real 0 into 3). | Parsed from "Timeout #N by TEAM" plays (3/half, 2/OT, alias abbreviations like HST = HOU). 98% / 97% exact vs nflverse (misses are likely lost challenges). |
| 6 | After a conversion inside the 10 the engine set `ydstogo = 10` (impossible; same bug the sim had until 2026-10-23). | Distance = min(10, yards to goal) after every play (mirrors `game_engine._cap_distance_to_goal`). |
| 7 | Conversion always "+1 yd past the sticks"; real mean is +6, 16% are TDs. | Engine averages WP over 20 real landing spots per distance bucket and field zone ([conversion_gains.json](../../../src/nfl_sim/models/fourth_down_conversion_v_0_1_0/conversion_gains.json), built by [build_conversion_gain_table.py](../../../scripts/audit/fourth_down/build_conversion_gain_table.py)). It is a quantile table from real plays, not a play simulator: the engine is closed-form and has no per-play yardage draw. |
| 8 | Missed FG: opponent starts at the LOS; real kick spot is 7 yds behind it. | Receiver yardline = min(80, 100 - (yl + 7)). |
| 9 | Timeout / "no play" / penalty entries listed as extra 4th-down scenarios. | `app.py` skips them. |
| 10 | Manual Calculator showed invented numbers (the endpoint did not exist; `api.js` fell back to a mock). | `POST /api/fourth-down-evaluate` runs the same engine; the page now has timeout and 2nd-half-kickoff inputs, shows suppressed options as "—", and shows errors instead of fake numbers. |

## Root cause of the Go-vs-kick tilt (the `receive_2h_ko` finding)
Test: for every real 2021-25 4th down (n = 20,269), compare each branch's WP with how often the team that took that branch won, and with nflfastR's independent post-play WP.

The kicks hand the ball to the opponent, so their value is `1 - WP(opponent's first-snap state)`. At those states the WP model looked too generous to the team with the ball (our 54.3% vs actual 52.7%). Isolating it (`flip_bias_output.txt`), most of it came from feeding `receive_2h_ko = 0` always: mean predicted first-half WP 55.1% vs actual 51.6%, and 51.8% once the real flag is supplied. That is an input bug, not a model flaw, and it explains why the bias was biggest in the first half.

| branch | n | engine - actual win rate, BEFORE | AFTER |
|---|---|---|---|
| Go | 4,175 | +0.9 | +1.0 |
| Punt | 10,982 | -1.7 | -0.5 |
| FG | 5,099 | -2.2 | -0.9 |

Versus nflfastR realized post-play WP: Go -0.3, Punt -1.1 (was -2.3), FG -1.4 (was -2.7). First half only (actual win rate): Go +2.3 -> +1.9, Punt -3.0 -> -0.7, FG -3.0 -> -0.7. A residual ~1-1.5 pt kick undervaluation remains; the WP model's training split is documented as random (not grouped by game), which would make its own test metrics optimistic, but no training script is in the repo, so this is unverified.

## What is healthy (do not touch)
- **Conversion model**: calibrated within about 1-3 pts by distance (4th & 1: 66.5% vs 67.2%), also on the 2025 holdout.
- **FG model**: calibrated through 49 yds; underrates 50+ (50-54: 63.8% vs 71.8% actual; 55-59: 52% vs 61.5%) because kickers improved. Small, mildly favors Go. Refresh candidate.
- **Go branch** matches realized WP (-0.3 pts overall; worst bucket "opp 11-20" -1.6).
- **Punt field position** within a yard of reality; clock deductions (punt 10 s) match.
- **WP shape**: the tie -> +1 step and the FG +3 swing (~10-11 pts) match realized values.

## Where the engine still disagrees with coaches (open)
After the fixes the engine says Go on 56.7% of 4th downs, punt 27.4%, FG 15.9%; coaches went 20.6% / 54.2% / 25.2%. Exact agreement 56.1% (was 53.6%). The Go *share* barely moved: the larger real landing spots raise Go's value about as much as the `receive_2h_ko` correction lowers it, so the two fixes roughly cancel on the rate while making each branch's WP honest.

Cells 40+ pts from coaches (`engine_vs_history_after_fixes.txt`): mostly 4th & 2-5 from your own side of the field (engine 78-88% Go vs coaches 13-24%; own 1-34 4th & 1-3 engine 79-89% vs coaches 7-32%) and 4th & 4-9 inside the opponent 20 (engine 48-69% Go, coaches 7-18%, who kick).

Why this is not obviously a bug: every branch WP now matches realized outcomes within ~1.5 pts, and the Go branch matches best. The gap is the usual "analytics says go, coaches punt" result; Cam's view is that a gap should exist (team style, psychology). Still unexplained is how much of the own-territory 4th & 1-3 gap is real vs. an artifact of the 1-1.5 pt residual kick undervaluation, since median best-vs-second-best margin is only ~2.5 pts.

## Verdicts, break-even and flags (2026-11-09)
- **Verdict per option** ([decision_engine.grade_options](../../../src/live/decision_engine.py)), by win-probability points behind the best option: `best` (the leader, when the runner-up is more than 1.5 pts behind), `toss_up` (every option within 1.5 pts of the leader, when the runner-up is that close), `acceptable` (up to 5 pts behind), `wrong` (more). Bands are `FD_TOSSUP_PTS` / `FD_ACCEPTABLE_PTS`; 1.5 is tied to the measured ~1-1.5 pt per-branch error. The coach's actual choice gets the same grade (`coach_grade`, `coach_regret`); kneels/spikes and options the engine does not model are left ungraded.
- **Break-even** (`break_even()`): Go EV is linear in the conversion probability, so Go ties the best kick at p = (kick - fail) / (success - fail). The API returns it with the model's rate, the cushion in pts, and the conversion range inside which Go and the kick are a toss-up. Shown as a gauge on the card.
- **Flags**: a Flag button on every 4th-down card (Game Center tab and the Explorer) saves the card snapshot to `data/fourth_down_flags/flags.json` (git-tracked on purpose, hand-made marks cannot be regenerated). The Explorer's "Flagged" tab lists flags across all games and weeks with a note box and a Reviewed checkbox. API: `GET/PUT /api/fourth-down-flags`, `DELETE /api/fourth-down-flags/{game_id}/{play_id}`. Code: [src/api/fourth_down_flags.py](../../../src/api/fourth_down_flags.py), [FourthDownCard.jsx](../../../frontend_analysis/src/components/FourthDownCard.jsx), [FlaggedFourthDowns.jsx](../../../frontend_analysis/src/components/FlaggedFourthDowns.jsx). Tests: `tests/test_fourth_down_flags.py`, grading tests in `tests/test_fourth_down_engine.py`.
- **Browse all** (Explorer tab, 2026-11-09): every 4th down of every completed 2026 game, sortable by week, team, coach decision, our suggestion, our tag (grade of the coach's choice), "behind best" (pts the coach's choice trails ours) and margin (best vs runner-up), with filters (week, team, coach did, we suggest, tag, behind >= x, text, coach differed, flagged only) and the verdict card + Flag for the selected row. Data = a cache, [src/api/fourth_down_index.py](../../../src/api/fourth_down_index.py) -> `data/fourth_down_index/2026.json` (gitignored, ~2.5 MB, 135 games / ~1,950 plays after week 9). Each completed game is fetched from ESPN and graded once, by the same `_build_fourth_down_cards` the Game Center tab uses. Refresh from the tab ("Update new games" adds newly finished games; "Rebuild all" re-grades everything and is required after an engine change, the tab shows a banner when the engine fingerprint changed) or `scripts/audit/fourth_down/build_fourth_down_index.py [--rebuild]` (~2-4 min). API: `GET /api/fourth-down-index`, `GET /api/fourth-down-index/status`, `POST /api/fourth-down-index/refresh?rebuild=`. Tests: `tests/test_fourth_down_index.py`.
- Found while building the index: ESPN files rushing attempts as type "Rush", which `infer_called_action` missed (no "run" substring), so every rushing go-for-it had no `called_action` (the live bot too); fixed. The two-minute warning was also listed as a 4th down (27 phantom rows); now skipped.
- Baseline grid (Q2/Q3, own and opponent 30, one-score games): [baseline_scenarios.txt](baseline_scenarios.txt), script [baseline_scenarios.py](../../../scripts/audit/fourth_down/baseline_scenarios.py).
- Spots worth flagging first (CIN @ ATL, 2026-11-08): 4th & 5 at own 46 with 1:05 left in Q2 (break-even 3.5%: a failed Go and a punt are valued almost the same, which looks wrong near the end of a half, since the WP model has no half-clock feature); and 4th & 6 at own 35 in Q2 (break-even 21% vs ~50% in the tied-Q3 baseline).

## Not done / known limits
- Lost-challenge timeouts are not detected (2-3% of snaps off by one).
- Clock use is a fixed 5 / 8 / 10 s per Go / FG / punt; late-game clock strategy is not modeled.
- The live bot (`src/live/main.py`) shares the changed parser and engine; it was not run end-to-end against a live game after these changes.
- Manual calculator and the explorer UI were built (`vite build` passes) and the endpoint was smoke-tested with `TestClient`, but not eyeballed in a browser.
- ESPN fixtures in `tests/test_fourth_down_engine.py` are small hand-built dicts shaped like the feed; no real payload is saved in the repo.

## Decisions needed from Cam
1. **Residual kick undervaluation (~1-1.5 pts):** (a) leave it, the mechanism is now identified and mostly fixed; (b) a small isotonic recalibration layer inside the 4th-down engine only, documented as a stopgap; (c) retrain the WP model with game-grouped splits + calibration + the correct `receive_2h_ko`, shipped as a separate candidate (it also feeds the KEP/positional evaluator, so A/B it). No training script exists in the repo, so (c) means writing one.
2. Whether to refresh the FG model for 50+ yard kicks.
3. Commit the branch (nothing is committed yet).

## Tests
`tests/test_fourth_down_engine.py` (21 tests: zero timeouts, rk flip/ignore/average, goal-to-go cap, suppression returns None, missed-FG spot, EV mixture identity, gain-table shape, ESPN pre-play score / alias timeouts / half reset / official TV timeout / sequence sort). Together with `tests/test_live_pipeline.py` and `tests/test_positional_evaluator.py`: 47 passed.

## Reproduction order
1. `build_pbp_cache.py` (network, ~2 min)  2. `audit_components.py`  3. `audit_transitions.py`  4. `audit_wp_shape.py`  5. `build_conversion_gain_table.py`
6. `run_engine_on_history.py` (~5 min)  7. `audit_engine_vs_history.py`  8. `audit_flip_bias.py`  9. `audit_whatif_and_case.py`  10. `validate_espn_context.py`
Caches go to `data/interim/` (gitignored).
