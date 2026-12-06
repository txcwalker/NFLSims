# Sim accuracy scorecard - step 1: baselines
Population: QB/RB/WR/TE, sim proj >= 5 DK, real stat line; 1254 player-games, weeks [np.int64(1), np.int64(2), np.int64(3), np.int64(4), np.int64(5), np.int64(6), np.int64(7)].

### Coverage by week (rows each baseline can project)
_Week 1 has no prior games; salary only exists for weeks 1-3 (classic pre-lock snapshots)._

| week | n | has_trail4 | has_salary |
|---|---|---|---|
| 1 | 191 | 0 | 144 |
| 2 | 191 | 186 | 157 |
| 3 | 189 | 184 | 156 |
| 4 | 190 | 188 | 0 |
| 5 | 167 | 166 | 0 |
| 6 | 168 | 166 | 0 |
| 7 | 158 | 157 | 0 |

### A. Sim vs trailing averages, weeks 2-7 (n=1047 player-games, weeks [np.int64(2), np.int64(3), np.int64(4), np.int64(5), np.int64(6), np.int64(7)])
_topk_hit_pct = mean over week x position of share of the projected top-k (QB12/RB12/WR24/TE12) that finish top-k; chance is ~k/pool._

| method | n | corr | mae | bias | topk_hit_pct |
|---|---|---|---|---|---|
| sim | 1047 | 0.476 | 6.196 | 0.204 | 52.951 |
| trailing-4 avg | 1047 | 0.422 | 6.788 | -0.061 | 51.736 |
| season-to-date avg | 1047 | 0.423 | 6.757 | -0.134 | 52.604 |

### A. Sim vs trailing averages, weeks 2-7 - sim minus baseline (positive = sim better), week-clustered bootstrap
_neg_mae diff > 0 means the sim has the lower MAE. share_sim_better is the share of 500 resamples where the sim wins._

| sim_minus | metric | diff | se | share_sim_better |
|---|---|---|---|---|
| trailing-4 avg | corr | 0.054 | 0.036 | 0.902 |
| trailing-4 avg | neg_mae | 0.592 | 0.261 | 0.988 |
| season-to-date avg | corr | 0.054 | 0.036 | 0.914 |
| season-to-date avg | neg_mae | 0.561 | 0.263 | 0.984 |

### A - by position

| pos | method | n | corr | mae |
|---|---|---|---|---|
| QB | sim | 179 | 0.244 | 6.62 |
| QB | trailing-4 avg | 179 | 0.196 | 7.284 |
| QB | season-to-date avg | 179 | 0.194 | 7.238 |
| RB | sim | 293 | 0.539 | 5.809 |
| RB | trailing-4 avg | 293 | 0.505 | 6.359 |
| RB | season-to-date avg | 293 | 0.501 | 6.364 |
| WR | sim | 425 | 0.401 | 6.421 |
| WR | trailing-4 avg | 425 | 0.373 | 6.906 |
| WR | season-to-date avg | 425 | 0.378 | 6.846 |
| TE | sim | 150 | 0.289 | 5.808 |
| TE | trailing-4 avg | 150 | 0.226 | 6.702 |
| TE | season-to-date avg | 150 | 0.223 | 6.697 |

### A2. Same, only players with >= 3 prior games (n=616 player-games, weeks [np.int64(4), np.int64(5), np.int64(6), np.int64(7)])
_topk_hit_pct = mean over week x position of share of the projected top-k (QB12/RB12/WR24/TE12) that finish top-k; chance is ~k/pool._

| method | n | corr | mae | bias | topk_hit_pct |
|---|---|---|---|---|---|
| sim | 616 | 0.43 | 6.337 | -0.062 | 56.25 |
| trailing-4 avg | 616 | 0.43 | 6.565 | 0.105 | 54.167 |
| season-to-date avg | 616 | 0.43 | 6.511 | -0.018 | 55.99 |

### A2. Same, only players with >= 3 prior games - sim minus baseline (positive = sim better), week-clustered bootstrap
_neg_mae diff > 0 means the sim has the lower MAE. share_sim_better is the share of 500 resamples where the sim wins._

| sim_minus | metric | diff | se | share_sim_better |
|---|---|---|---|---|
| trailing-4 avg | corr | 0.0 | 0.026 | 0.56 |
| trailing-4 avg | neg_mae | 0.228 | 0.135 | 0.998 |
| season-to-date avg | corr | -0.001 | 0.025 | 0.444 |
| season-to-date avg | neg_mae | 0.174 | 0.112 | 0.968 |

### B. Sim vs DK salary, weeks 1-3 (n=457 player-games, weeks [np.int64(1), np.int64(2), np.int64(3)])
_topk_hit_pct = mean over week x position of share of the projected top-k (QB12/RB12/WR24/TE12) that finish top-k; chance is ~k/pool._

| method | n | corr | mae | bias | topk_hit_pct |
|---|---|---|---|---|---|
| sim | 457 | 0.537 | 5.8 | 0.551 | 56.25 |
| salary line (LOWO) | 457 | 0.532 | 5.672 | -0.01 | 55.208 |

### B. Sim vs DK salary, weeks 1-3 - sim minus baseline (positive = sim better), week-clustered bootstrap
_neg_mae diff > 0 means the sim has the lower MAE. share_sim_better is the share of 500 resamples where the sim wins._

| sim_minus | metric | diff | se | share_sim_better |
|---|---|---|---|---|
| salary line (LOWO) | corr | 0.006 | 0.023 | 0.744 |
| salary line (LOWO) | neg_mae | -0.128 | 0.099 | 0.154 |

### C. All three, weeks 2-3 (only weeks where every method exists) (n=304 player-games, weeks [np.int64(2), np.int64(3)])
_topk_hit_pct = mean over week x position of share of the projected top-k (QB12/RB12/WR24/TE12) that finish top-k; chance is ~k/pool._

| method | n | corr | mae | bias | topk_hit_pct |
|---|---|---|---|---|---|
| sim | 304 | 0.546 | 5.526 | 1.091 | 56.771 |
| trailing-4 avg | 304 | 0.396 | 7.058 | 0.624 | 55.208 |
| salary line (LOWO) | 304 | 0.56 | 5.391 | 0.756 | 53.646 |

### C. All three, weeks 2-3 (only weeks where every method exists) - sim minus baseline (positive = sim better), week-clustered bootstrap
_neg_mae diff > 0 means the sim has the lower MAE. share_sim_better is the share of 500 resamples where the sim wins._

| sim_minus | metric | diff | se | share_sim_better |
|---|---|---|---|---|
| trailing-4 avg | corr | 0.15 | 0.021 | 1.0 |
| trailing-4 avg | neg_mae | 1.531 | 0.117 | 1.0 |
| salary line (LOWO) | corr | -0.015 | 0.031 | 0.29 |
| salary line (LOWO) | neg_mae | -0.135 | 0.12 | 0.29 |
