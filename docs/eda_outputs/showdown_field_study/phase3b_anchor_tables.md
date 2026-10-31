# Showdown field study - Phase 3b anchor test

### A - Game level (107 games, wk 1-7): the sim's totals are compressed
_total_sd_across_games: how much game totals differ from each other. The raw sim's spread is far narrower than Vegas's, which is far narrower than reality's._

| index | mae_margin | mae_total | mean_total | total_sd_across_games | min_ess_pct | mean_ess_pct |
|---|---|---|---|---|---|---|
| raw | 10.905 | 11.274 | 43.827 | 3.575 | 100.0 | 100.0 |
| M | 9.407 | 11.34 | 43.694 | 3.621 | 40.109 | 87.924 |
| T | 10.975 | 10.575 | 45.042 | 4.466 | 40.954 | 90.314 |
| MT | 9.407 | 10.575 | 45.042 | 4.466 | 29.558 | 78.748 |
| MT50 | 9.947 | 10.843 | 44.435 | 3.499 | 72.303 | 93.636 |
| Vegas | 9.407 | 10.575 | 45.042 | 4.466 |  |  |
| actual |  |  | 46.037 | 14.123 |  |  |

### A2 - Does the sim spread its totals the way Vegas does?

| index | corr(sim total, Vegas total) | slope of sim total on Vegas total | sim max game total | Vegas max total | # games Vegas total >= 48 | # games sim mean total >= 48 |
|---|---|---|---|---|---|---|
| 0 | 0.508 | 0.407 | 56.885 | 55.5 | 26 | 12 |

### B - Player level (proj >= 5, graded games with Vegas lines): do anchored projections score better?
_mae/rmse/corr: lower/lower/higher is better. A calibrated sim has pit_sd 0.289 and 10/10 in the tails._

| index | n | mae | rmse | bias | corr | pct_above_q90 | pct_below_q10 | pit_sd |
|---|---|---|---|---|---|---|---|---|
| raw | 1254.0 | 6.223 | 7.933 | -0.203 | 0.481 | 12.281 | 13.716 | 0.311 |
| M | 1254.0 | 6.149 | 7.832 | -0.163 | 0.496 | 12.041 | 13.477 | 0.31 |
| T | 1254.0 | 6.207 | 7.862 | -0.374 | 0.496 | 11.324 | 13.796 | 0.309 |
| MT | 1254.0 | 6.129 | 7.755 | -0.352 | 0.512 | 11.005 | 13.317 | 0.307 |
| MT50 | 1254.0 | 6.162 | 7.826 | -0.28 | 0.499 | 11.404 | 13.477 | 0.309 |

### C - Lineup level: AUC for the real top 1% under each anchoring (0.5 = no skill; calibrated-sim expectation ~0.73 mean / ~0.78 P(top1))

| variant | mean | ptop1 | n_contests |
|---|---|---|---|
| raw | 0.52 | 0.547 | 134 |
| M | 0.561 | 0.556 | 134 |
| T | 0.522 | 0.55 | 134 |
| MT | 0.562 | 0.56 | 134 |
| MT50 | 0.538 | 0.555 | 134 |
