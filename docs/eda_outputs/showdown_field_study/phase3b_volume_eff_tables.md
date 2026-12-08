# Showdown field study - Phase 3b volume vs efficiency

### A - Where does the DK-point miss live? (proj >= 5, wk 1-7)
_share_var_*: variance of the miss attributed to each part (covariance split evenly). sd columns are in DK points._

| index | n | mean_opps_proj | mean_opps_actual | sd_miss | sd_volume | sd_efficiency | share_var_volume | share_var_efficiency | corr_vol_eff | mean_vol | mean_eff |
|---|---|---|---|---|---|---|---|---|---|---|---|
| all | 1254.0 | 13.201 | 13.388 | 7.933 | 5.306 | 6.155 | 42.27 | 57.73 | -0.048 | 0.244 | -0.447 |

### A - by position

| Pos | n | mean_opps_proj | mean_opps_actual | sd_miss | sd_volume | sd_efficiency | share_var_volume | share_var_efficiency | corr_vol_eff | mean_vol | mean_eff |
|---|---|---|---|---|---|---|---|---|---|---|---|
| QB | 213.0 | 35.057 | 35.859 | 8.015 | 4.709 | 7.376 | 24.921 | 75.079 | -0.178 | 0.283 | -0.751 |
| RB | 350.0 | 14.413 | 14.354 | 7.601 | 4.674 | 5.701 | 40.781 | 59.219 | 0.064 | 0.071 | -0.362 |
| TE | 179.0 | 5.139 | 5.57 | 7.564 | 5.184 | 5.055 | 51.16 | 48.84 | 0.091 | 1.066 | -0.389 |
| WR | 512.0 | 6.099 | 6.111 | 8.243 | 5.938 | 6.26 | 47.114 | 52.886 | -0.087 | 0.059 | -0.399 |

### A - by projection bucket

| bucket | n | mean_opps_proj | mean_opps_actual | sd_miss | sd_volume | sd_efficiency | share_var_volume | share_var_efficiency | corr_vol_eff | mean_vol | mean_eff |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 5-8 | 334.0 | 4.853 | 5.377 | 6.051 | 4.343 | 4.001 | 53.892 | 46.108 | 0.05 | 1.04 | -0.533 |
| 8-12 | 336.0 | 8.644 | 8.557 | 7.45 | 5.346 | 5.85 | 44.917 | 55.083 | -0.117 | -0.152 | 0.199 |
| 12-16 | 286.0 | 16.75 | 17.434 | 8.942 | 5.812 | 6.8 | 42.203 | 57.797 | -0.001 | 0.706 | -0.517 |
| 16+ | 298.0 | 24.29 | 23.93 | 9.066 | 5.577 | 7.622 | 33.579 | 66.421 | -0.082 | -0.645 | -1.013 |

### B - Biggest repeat misses (over-projected): volume vs efficiency, DK pts per game

| Player | Pos | games | proj | actual | miss | vol | eff | opps_proj | opps_act | ppo_proj | ppo_act |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Saquon Barkley | RB | 4 | 16.957 | 5.5 | -11.457 | -5.829 | -5.627 | 20.189 | 10.75 | 0.84 | 0.473 |
| Kyler Murray | QB | 5 | 18.787 | 11.136 | -7.651 | -1.266 | -6.384 | 34.225 | 30.0 | 0.547 | 0.332 |
| Jordan Addison | WR | 5 | 14.577 | 7.5 | -7.077 | -2.598 | -4.479 | 7.709 | 5.4 | 1.878 | 1.083 |
| Travis Hunter | WR | 4 | 7.005 | 0.525 | -6.48 | -3.477 | -3.003 | 4.776 | 0.5 | 1.468 | 0.262 |
| Isaiah Williams | WR | 4 | 7.663 | 1.6 | -6.063 | -3.117 | -2.946 | 4.015 | 1.5 | 1.925 | 0.729 |
| Tyjae Spears | RB | 5 | 8.945 | 3.26 | -5.685 | -4.03 | -1.655 | 10.609 | 4.8 | 0.861 | 0.623 |
| Quentin Johnston | WR | 5 | 10.585 | 4.96 | -5.625 | -1.959 | -3.666 | 5.976 | 4.8 | 1.778 | 1.217 |
| DeeJay Dallas | RB | 4 | 7.444 | 1.825 | -5.619 | -8.429 | 2.81 | 9.558 | 1.5 | 0.781 | 1.325 |
| Jalen Hurts | QB | 5 | 21.779 | 16.204 | -5.575 | -0.807 | -4.768 | 36.09 | 35.4 | 0.601 | 0.47 |
| Jeremiyah Love | RB | 5 | 15.682 | 10.22 | -5.462 | -1.579 | -3.883 | 18.906 | 16.2 | 0.832 | 0.587 |

### B - Biggest repeat misses (under-projected): volume vs efficiency, DK pts per game

| Player | Pos | games | proj | actual | miss | vol | eff | opps_proj | opps_act | ppo_proj | ppo_act |
|---|---|---|---|---|---|---|---|---|---|---|---|
| Jaxon Smith-Njigba | WR | 7 | 19.92 | 30.594 | 10.675 | 3.044 | 7.631 | 10.018 | 11.571 | 1.982 | 2.675 |
| Kenneth Walker | RB | 6 | 16.238 | 26.617 | 10.379 | 4.346 | 6.033 | 19.879 | 24.5 | 0.814 | 1.087 |
| Isaiah Likely | TE | 6 | 8.727 | 17.7 | 8.973 | 6.803 | 2.17 | 5.755 | 9.667 | 1.549 | 1.766 |
| Kyle Monangai | RB | 4 | 8.037 | 16.325 | 8.288 | 6.01 | 2.279 | 9.818 | 16.25 | 0.819 | 0.978 |
| Brock Bowers | TE | 5 | 13.273 | 20.5 | 7.227 | 3.656 | 3.571 | 8.298 | 10.2 | 1.604 | 1.962 |
| Kirk Cousins | QB | 7 | 12.808 | 19.783 | 6.975 | 2.032 | 4.943 | 33.818 | 38.857 | 0.376 | 0.514 |
| CeeDee Lamb | WR | 7 | 16.625 | 23.214 | 6.589 | 5.638 | 0.951 | 8.663 | 11.857 | 1.923 | 2.019 |
| James Cook | RB | 6 | 14.163 | 20.433 | 6.271 | 4.068 | 2.202 | 17.294 | 21.833 | 0.816 | 0.931 |
| Puka Nacua | WR | 5 | 17.995 | 23.92 | 5.925 | 7.055 | -1.13 | 9.306 | 13.4 | 1.923 | 1.824 |
| Amon-Ra St Brown | WR | 6 | 16.508 | 22.233 | 5.725 | 6.119 | -0.394 | 8.429 | 11.5 | 1.963 | 1.872 |

### C - Does a player's earlier miss predict his next miss? (players with >=1 prior game, no look-ahead)
_Positive correlations mean misses are persistent (forecastable); ~0 means they are game-to-game noise._

| index | value |
|---|---|
| corr(prior mean miss, this miss) | 0.084 |
| corr(prior efficiency, this efficiency) | -0.009 |
| corr(prior volume, this volume) | 0.156 |
| n | 977.0 |

### C - Backtest: projection + shrunk average of the player's earlier misses (K = games of prior weight on the sim)
_Lower mae/rmse than 'no correction' = form/efficiency information the sim is not using. Small K = trust recent misses more._

| shrink_K | mae | rmse | bias |
|---|---|---|---|
| 1 | 6.691 | 8.597 | -0.232 |
| 2 | 6.513 | 8.331 | -0.224 |
| 3 | 6.43 | 8.209 | -0.215 |
| 5 | 6.361 | 8.1 | -0.2 |
| 8 | 6.323 | 8.041 | -0.184 |
| 15 | 6.294 | 8.003 | -0.166 |
| no correction | 6.284 | 7.997 | -0.129 |

### C - Which component carries the signal? (K=5)

| correction_uses | mae | rmse |
|---|---|---|
| miss | 6.361 | 8.1 |
| eff | 6.355 | 8.101 |
| vol | 6.28 | 7.995 |
