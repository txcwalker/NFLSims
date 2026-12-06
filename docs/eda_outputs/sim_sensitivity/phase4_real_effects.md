# Sim sensitivity -- Phase 4a: what real games say (seasons 2021-2025, n=2718 team-games)

Points scored per team-game regressed on standardized point-in-time features (own offense + opponent defense), home flag included. R^2 = 0.099. Game-clustered SEs. Home field = +2.04 pts. Prior season blended in with a 4-game pseudo-count.

| feature | 1 sigma | margin pts per +1 sigma | SE | VIF |
|---|---|---|---|---|
| off_proe | 2.6413 | +1.36 | 0.25 | 1.9 |
| off_sack_rate_allowed | 0.0163 | -0.93 | 0.20 | 1.3 |
| off_ypc | 0.4091 | +0.92 | 0.20 | 1.1 |
| off_cpoe | 2.9475 | +0.71 | 0.23 | 1.6 |
| def_cpoe_allowed | 2.6253 | -0.69 | 0.19 | 1.1 |
| def_hit_rate | 0.0204 | +0.64 | 0.23 | 1.7 |
| def_ypc_allowed | 0.3851 | -0.47 | 0.18 | 1.0 |
| def_sack_rate | 0.0120 | -0.17 | 0.24 | 1.8 |
| off_air_yards | 0.7187 | +0.08 | 0.19 | 1.1 |

## Noise correction (calibration slope)

c = slope of a team's realized single-game value on its pre-game estimate. c = 1 means the estimate is a calibrated read of true talent; c < 1 means it over-states real differences between teams, so the raw slope is attenuated by c and the corrected slope is raw / c. Margin sign: positive = good for the team the feature describes.

| feature | c (SE) | pts per unit, raw | pts per unit, corrected (SE) | corrected pts per sim-sigma |
|---|---|---|---|---|
| off_proe | 0.65 (0.04) | +0.5153 | +0.7972 (0.16) | +2.38 |
| off_sack_rate_allowed | 0.62 (0.05) | -57.3 | -92.81 (21) | -3.06 |
| off_ypc | 0.45 (0.06) | +2.245 | +5.011 (1.3) |  |
| off_cpoe | 0.52 (0.06) | +0.2406 | +0.4584 (0.16) | +2.03 |
| def_cpoe_allowed | 0.40 (0.06) | -0.2614 | -0.6589 (0.21) |  |
| def_hit_rate | 0.43 (0.06) | +31.68 | +74.47 (29) | +1.44 |
| def_ypc_allowed | 0.36 (0.07) | -1.232 | -3.458 (1.4) |  |
| def_sack_rate | 0.23 (0.07) | -14.29 | -61.41 (86) | -1.06 |
| off_air_yards | 0.54 (0.06) | +0.1121 | +0.2087 (0.48) |  |

Caveats: observational and attenuated by feature noise (so real effects look SMALLER than a true causal dial); features are team-level proxies (no QB/OL/WR1 split in PBP). Compare rankings and order of magnitude with the sim, not exact values.
