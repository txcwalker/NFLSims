# EDA: Touchdown Length and 1-Yard TD Share

Status: complete | run 2026-10-23 | data through 2026 Week 7
Scripts: [scripts/eda/analyze_touchdown_lengths.py](../../../scripts/eda/analyze_touchdown_lengths.py) (real), [scripts/eda/analyze_sim_touchdown_lengths.py](../../../scripts/eda/analyze_sim_touchdown_lengths.py) (sim)
Refresh: `venv\Scripts\python.exe scripts/eda/analyze_touchdown_lengths.py` (auto-refreshes the 2026 cache when new weeks are complete; `--refresh` forces a full re-pull)

## Question

How often is an offensive TD a 1-yard TD, how is TD length distributed, and do any teams deviate from the league norm by more than chance?

## Definitions

- **Offensive TD**: regular-season rush or pass TD scored by the possessing team. Returns and defensive TDs are excluded.
- **Length**: `yardline_100` at the snap, which equals yards gained for scrimmage TDs.
- **Baseline**: 2021-2025 (5 complete seasons). 2026 is shown separately (7 weeks, 466 TDs).

## Findings

**1-yard TD share is stable at about 15.5% of offensive TDs.** There are 1,001 one-yard TDs in 6,447 TDs for 2021-2025.

| Season | TDs | 1-yd TDs | 1-yd share | Median length |
|---|---|---|---|---|
| 2021 | 1,345 | 220 | 16.4% | 7 |
| 2022 | 1,237 | 191 | 15.4% | 7 |
| 2023 | 1,224 | 193 | 15.8% | 8 |
| 2024 | 1,320 | 205 | 15.5% | 7 |
| 2025 | 1,321 | 192 | 14.5% | 8 |
| **2021-25** | **6,447** | **1,001** | **15.5%** | **7** |
| 2026 (wk 1-7) | 466 | 79 | 17.0% | 7 |

2026's 17.0% is within noise of the baseline (about 0.85 standard errors above it at n=466).

**It is a rushing story.** About 30% of rush TDs are 1-yard plays versus about 6% of pass TDs (see `one_yard_by_season_kind.csv`). Pass TDs have a median length of 11 yards and rush TDs a median of 3-4.

**Shape of the distribution** ([td_length_histogram.png](td_length_histogram.png)): a sharp spike at 1 yard, then a long right tail. The mean is 14.2 yards and the median 7. Bucket shares: 1 yd 15.5%, 2-3 yd 14.6%, 4-9 yd 26.1%, 10-19 yd 19.7%, 20-39 yd 14.5%, 40+ yd 9.6%.

**Team deviations** ([team_one_yard_share.png](team_one_yard_share.png), `team_deviation_*.csv`):

- **Offense: no team's 1-yard share differs from the league by more than chance** (0 of 32 at p<0.05). The extremes are PHI at 20.1% (p=0.052) and NO at 10.4% (p=0.065).
- **Defense allowed:** DEN allowed only 7.1% 1-yd TDs (12 of 168, p=0.002) and PHI allowed 21.4% (p=0.03). With 32 teams we expect about 1.6 false positives at p<0.05, and 4 teams cleared it. Only DEN is close to a multiple-comparison-corrected threshold (0.05/32 = 0.0016), and it narrowly misses it.
- **Median length:** NO's offense has a median TD length of 11 versus 7 league-wide (Mann-Whitney p=0.002), the single most notable deviation. They score from farther out and rarely from the 1.
- **Team-season spread** is slightly wider than pure chance (variance 0.0044 vs 0.0035 simulated, p=0.012), so a small real team/scheme effect may exist, but it is not strong enough to identify individual teams from 5 years of data.

## Sim vs real (run 2026-10-23)

Sample: the 64 real 2025 Week 1-4 matchups x 60 iterations (3,840 games, 17,915 offensive TDs), 2025 DNA, current engine. Real = the 2021-2025 baseline above. TDs are detected as a +7 score change for the possessing team on a pass/run play, since the engine has no TD hook (details in the script docstring). Two sim TDs came from the 0-yard line and were dropped.

| | Real 2021-25 | Sim |
|---|---|---|
| Offensive TDs per game (both teams) | 4.74 | 4.67 |
| 1-yard share of TDs | 15.5% | **19.8%** |
| Median length | 7 | 7 |
| Mean length | 14.2 | 12.3 |
| Rush share of TDs | 38.5% | **28.2%** |
| 1-yd share of rush TDs | 30.4% | 35.7% |
| 1-yd share of pass TDs | 6.2% | **13.6%** |

| Length bucket | Real | Sim | Diff (pp) |
|---|---|---|---|
| 1 yd | 15.5% | 19.8% | +4.3 |
| 2-3 yd | 14.6% | 16.0% | +1.4 |
| 4-9 yd | 26.1% | 24.2% | -1.9 |
| 10-19 yd | 19.7% | 18.1% | -1.5 |
| 20-39 yd | 14.5% | 15.3% | +0.7 |
| 40+ yd | 9.6% | 6.6% | -3.0 |

Chart: [sim_vs_real_histogram.png](sim_vs_real_histogram.png) (log scale). The distributions differ with overwhelming significance (KS p~4e-14), but at 17,915 sim TDs that is true of any small gap, so judge by size, not p-value.

**What it says**
1. **Total TD volume is right** (4.67 vs 4.74 per game). The problem is the mix, not the count.
2. **Too many 1-yard TDs, and the excess is passing.** Converting to share of all TDs: sim 1-yard pass TDs are about 9.8% of all TDs against 3.8% real (+6.0pp), while sim 1-yard rush TDs are about 10.0% against 11.7% real (-1.7pp). Rushing from the 1 is slightly under-produced and passing from the 1 is heavily over-produced.
3. **Too few long TDs.** 40+ yard TDs are 6.6% against 9.6% real, which pulls the mean down from 14.2 to 12.3 while the median stays at 7. This fits the known air-yards shortfall (-4% to -7%, AGENTS.md section 0) but this EDA did not test that link.
4. **Rush share of TDs is 28% against 38.5% real.** The sim is a pass-heavy scoring engine near the goal line.

**Diagnosed below:** the 1-yard pass excess comes from the engine's down-and-distance bookkeeping. The sample is Week 1-4 matchups only, so it carries that mix of teams.

Rerun: `venv\Scripts\python.exe scripts/eda/analyze_sim_touchdown_lengths.py 60` (about 1 hour at N=60; add `--from-raw` to recompute stats from the saved `sim_tds_raw.csv.gz` without re-simulating).

## Diagnosis: why the sim over-produces 1-yard passing TDs (run 2026-10-23)

Script: [scripts/eda/analyze_goalline_plays.py](../../../scripts/eda/analyze_goalline_plays.py). Every sim scrimmage play from the 10-yard line in (19,565 plays, 1,920 games, same 64 Week 1-4 matchups x 30) against real 2021-25 (12,831 plays). Output: `goalline_by_yardline.csv`, `goalline_by_down_inside5.csv`, `goalline_summary.json`, `goalline_sim_raw.csv.gz`.

**Root cause: the engine never converts "10 to go" into "goal to go".** After a first down, a kickoff or a possession change, `self.distance` is set to 10 regardless of field position (`game_engine.py` lines 2721, 3281 and the kickoff block; only the penalty paths at 2614/2621 cap it with `min(10, yardline_100)`). So a team that first-downs to the 3-yard line is "1st and 10 at the 3", and after a 2-yard gain it is "2nd and 8 at the 1".

| | Real | Sim |
|---|---|---|
| Snaps inside the 10 with distance > yardline | 0.0% | **69.5%** |
| Snaps at the 1-yard line with distance = 1 | 100% | **12.5%** |

The play-selection model buckets by down and distance (`2_med`, `3_long`, ...), so a sim offense at the 1 that thinks it needs 8 yards passes far more than a real one that needs 1.

| At the 1-yard line | Real | Sim, all snaps | Sim, only distance = 1 |
|---|---|---|---|
| Pass rate | 28.7% | **55.3%** | 26.8% |
| Pass TDs per game | 0.196 | **0.456** | not isolated |
| Run TDs per game | 0.546 | 0.466 | not isolated |

When the sim's distance is consistent with the field position, its pass rate at the 1 matches real (26.8% vs 28.7%). The whole passing excess comes from the inconsistent state, not from the play-selection model or the completion model.

The same artifact explains smaller gaps elsewhere inside the 5: sim run TD rate per carry is too low from the 4 and 5 (11.1% and 7.8% against 25.0% and 20.2% real), and sim pass rate is 5-14 points high from the 1 through the 3. Sim snaps at the 1 are also 34% more frequent than real (1.86 vs 1.39 per game), because drives stall at the 1 instead of being converted.

**Likely knock-on effects not yet measured:** 4th-down decisions (a "4th and 7" at the 1 kicks instead of going for it), TD-vs-field-goal split, red-zone scoring (the stale `redzone_efficiency` report), and the first-down check (`play_gain >= distance`).

**Fix (applied 2026-10-23, see the section below):** cap `distance` at `yardline_100` wherever it is set to 10 or decremented (first down, kickoff, `_switch_possession`, and after each play), the way the penalty code already does. It changes scoring and play-calling inside the 10, so it needs a full audit run and probably a recheck of the completion/sack/pace calibrations that were tuned with the bug in place.

## After the fix (run 2026-10-23, branch `fix/goal-to-go-distance`)

Same method as above (64 Week 1-4 matchups; goal-line plays x30, TD lengths x40). Pre-fix outputs are kept in `pre_fix/`. Full audit before/after: [docs/audit/goal_to_go_fix/README.md](../../audit/goal_to_go_fix/README.md).

| | Real | Sim before | Sim after |
|---|---|---|---|
| Snaps inside the 10 with distance > yardline | 0% | 69.5% | **0.09%** |
| Pass rate at the 1-yard line | 28.7% | 55.3% | **31.0%** |
| Pass rate on 1st down inside the 5 | 32.4% | 42.7% | 29.4% |
| Pass rate on 3rd down inside the 5 | 64.5% | 80.2% | 59.2% |
| Pass TDs per game (full audit) | 1.458 | 1.662 | **1.468** |
| Rush share of offensive TDs | 38.5% | 28.2% | **36.7%** |
| 1-yd share of pass TDs | 6.2% | 13.6% | 8.5% |

**The bug is fixed and the passing mix now matches real.** But the headline 1-yard TD share did not come down: it is 21.4% against 15.5% real (was 19.8%). Two pre-existing issues the bug had been masking now dominate:

1. **Too many snaps at the 1-yard line:** 1.96 per game against 1.39 real (the pre-fix sim had 1.86).
2. **Goal-line rushing from the 3-5 yard line scores too rarely:** TD rate per carry is 19.9% / 11.3% / 6.9% at the 3 / 4 / 5 against 34.3% / 25.0% / 20.2% real. Drives stall short of the goal and finish with a 1-yard run (1-yd share of rush TDs is 43.7% vs 30.4% real). Sim rush TDs per team-game are about 8% under real.

Also still open and unrelated to this fix: 40+ yard TDs are 6.2% against 9.6% real.

Next investigation: the goal-line zone rush-yards model (`rush_yards_v_0_1_0`, goalline zone) and the run-resolution path.

## Takeaways for the sim

1. Done, see the sim section above: the engine over-produces 1-yard passing TDs and under-produces 40+ yard TDs.
2. The 1-yard passing excess is an engine bookkeeping bug (no goal-to-go distance cap), not a modeling problem. See the diagnosis section.
3. Do not add per-team goal-line tendencies off this data. Offensive deviations are indistinguishable from noise.
4. NO and DEN are the only candidates worth a closer look, and only with more seasons or a goal-to-go-specific cut.

## Not examined (possible follow-ups)

- 1-yard TD share per goal-to-go opportunity (the true conversion rate) instead of per TD. Per-TD share is affected by how often a team scores from long range.
- Including playoffs, or splitting by QB mobility.

## Files

`goalline_by_yardline.csv`, `goalline_by_down_inside5.csv`, `goalline_summary.json`, `goalline_sim_raw.csv.gz`, `sim_vs_real_summary.json`, `sim_vs_real_buckets.csv`, `sim_vs_real_histogram.png`, `sim_tds_raw.csv.gz` (raw sim TDs), `summary.json`, `one_yard_by_season.csv`, `one_yard_by_season_kind.csv`, `td_length_histogram_2021_2025.csv`, `team_deviation_offense.csv`, `team_deviation_defense.csv`, `team_current_season.csv`, `td_length_histogram.png`, `team_one_yard_share.png`
