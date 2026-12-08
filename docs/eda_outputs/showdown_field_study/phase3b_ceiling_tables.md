# Showdown field study - Phase 3b noise ceiling

### 1 - Projection accuracy vs the noise ceiling (corr of projected mean with the outcome, per stat)
_sim_ceiling_corr = what a perfectly calibrated sim scores against its own draws. z<-2 means reality is clearly less predictable than the sim thinks. mae_ratio>1 means larger real errors than the sim expects._

| stat | n | real_corr | sim_ceiling_corr | sim_ceiling_sd | z_real_vs_ceiling | real_mae | sim_expected_mae | mae_ratio |
|---|---|---|---|---|---|---|---|---|
| dk_score | 1254 | 0.481 | 0.586 | 0.019 | -5.458 | 6.223 | 5.433000087738037 | 1.145 |
| targets | 1041 | 0.59 | 0.725 | 0.015 | -9.23 | 2.097 | 1.6959999799728394 | 1.237 |
| rAtt | 350 | 0.64 | 0.789 | 0.017 | -8.701 | 4.199 | 3.0920000076293945 | 1.358 |
| pAtt | 213 | 0.211 | 0.31 | 0.06 | -1.631 | 6.919 | 5.013999938964844 | 1.38 |
| rec | 1041 | 0.512 | 0.646 | 0.019 | -6.967 | 1.651 | 1.3910000324249268 | 1.187 |
| recYds | 1041 | 0.533 | 0.585 | 0.023 | -2.265 | 22.118 | 20.920000076293945 | 1.057 |
| rYds | 350 | 0.556 | 0.652 | 0.028 | -3.458 | 24.204 | 20.437000274658203 | 1.184 |
| pYds | 213 | 0.182 | 0.423 | 0.053 | -4.578 | 61.648 | 49.97700119018555 | 1.234 |

### 2 - Top-k identification: of each week's top-k projected players, how many finish in the actual top-k?
_random_hit_pct = chance level for the player pool of that position. 'sim_ceiling' is the same test against the sim's own draws._

| pos | stat | k | weeks | real_hit_pct | sim_ceiling_hit_pct | random_hit_pct |
|---|---|---|---|---|---|---|
| RB | dk_score | 12 | 7 | 45.238 | 52.798 | 24.0 |
| RB | targets | 12 | 7 | 53.571 | 54.435 | 24.0 |
| RB | rAtt | 12 | 7 | 50.0 | 61.339 | 24.0 |
| WR | dk_score | 24 | 7 | 53.571 | 58.274 | 32.812 |
| WR | targets | 24 | 7 | 55.952 | 64.509 | 32.812 |
| TE | dk_score | 12 | 7 | 55.952 | 62.47 | 46.927 |
| TE | targets | 12 | 7 | 60.714 | 66.726 | 46.927 |
| QB | dk_score | 12 | 7 | 52.381 | 58.69 | 39.437 |
| QB | pAtt | 12 | 7 | 50.0 | 52.054 | 39.437 |

### 3 - Does hitting the volume deliver the points? (opportunities = RB: carries+targets, WR/TE: targets, QB: pass+rush att)
_volume_proj_corr: how well projected opportunities track actual ones (real vs ceiling). volume_miss_vs_points_miss: correlation of the volume surprise with the points surprise. Lower real than sim means points are decoupled from volume more than the sim thinks._

| pos | n | volume_proj_corr_real | volume_proj_corr_ceiling | volume_miss_vs_points_miss_real | same_in_sim | sim_sd |
|---|---|---|---|---|---|---|
| RB | 350 | 0.68 | 0.806 | 0.665 | 0.574 | 0.039 |
| WR | 512 | 0.486 | 0.668 | 0.674 | 0.607 | 0.032 |
| TE | 179 | 0.381 | 0.569 | 0.749 | 0.632 | 0.052 |
| QB | 213 | 0.029 | 0.329 | 0.452 | 0.264 | 0.062 |
