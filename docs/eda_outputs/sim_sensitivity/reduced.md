# Sim sensitivity -- reduced

Config: `{"baseline": "neutral", "games": ["DAL@NYG"], "n": 3000, "side": "home", "groups": "team,player,dials", "only": "", "seed": 1000, "n_specs": 52}`

Effects are points, from the perturbed team's view (margin = own - opp). `down`/`up` = input moved -1/+1 step (see spec for the step size). `margin_se` = paired standard error; treat |effect| < 2 x SE as noise.

| spec | group | margin down | margin up | total down | total up | margin SE |
|---|---|---|---|---|---|---|
| QB cpoe | team | -4.57 | +4.27 | -1.28 | +1.44 | 0.36 |
| WR1 catch_rate | player | -1.88 | +1.93 | -0.33 | +0.98 | 0.34 |
| Bundle OL pass-block quality | team | -1.96 | +1.39 | -0.30 | +0.86 | 0.35 |
| Trench sack_rate_allowed | team | +1.61 | -1.57 | +0.94 | -0.73 | 0.35 |
| Catchers catch_rate | team | -1.49 | +1.46 | -0.83 | +0.92 | 0.35 |
| Bundle DL pass-rush quality | team | -1.51 | +1.33 | +0.39 | -0.90 | 0.35 |
| WR1 deep_target_rate | player | -1.24 | +0.72 | -1.08 | +0.71 | 0.35 |
| WR1 adot | player | -1.05 | +0.65 | +0.05 | +0.98 | 0.35 |
| Trench run_def_z | team | -0.81 | +0.73 | +0.82 | -0.47 | 0.35 |
| Trench run_block_off_z | team | -0.55 | +0.83 | -0.01 | +0.49 | 0.35 |
| QB scramble_rate | team | -0.45 | +0.51 | -0.50 | +0.48 | 0.35 |
| Catchers deep_target_rate | team | -0.79 | -0.03 | -0.80 | +1.10 | 0.35 |
| Trench pass_block_off_z | team | -0.49 | +0.19 | +0.39 | +0.69 | 0.35 |
| WR1 target_share | player | -0.32 | +0.34 | +0.50 | +0.32 | 0.35 |
| QB avg_air_yards_per_att | team | -0.41 | +0.23 | -0.20 | +0.79 | 0.36 |
| Trench pass_def_z | team | -0.44 | +0.20 | +0.52 | -0.27 | 0.35 |
| Trench def_sack_rate | team | -0.91 | -0.37 | +0.45 | -0.04 | 0.36 |
| Dial SKILL_SHRINK | dials | +0.46 | -0.06 | +0.08 | +0.13 | 0.36 |
| Coach deep_shot_rate | team | +0.09 | -0.38 | -0.41 | +0.07 | 0.35 |
| RB1 catch_rate | player | -0.22 | +0.21 | +0.44 | +0.02 | 0.35 |
| Catchers adot | team | -0.25 | +0.16 | -0.07 | +0.30 | 0.35 |
| WR1 contested_catch_rate | player | -0.25 | +0.14 | -0.15 | +0.33 | 0.33 |
| RBs broken_tackle_rate | team | -0.22 | +0.17 | +0.14 | +0.22 | 0.35 |
| RB1 broken_tackle_rate | player | +0.08 | -0.23 | +0.30 | +0.15 | 0.34 |
| Catchers elusiveness | team | +0.00 | +0.31 | +0.00 | +0.33 | 0.17 |
| WR1 avg_separation_yds | player | -0.14 | +0.14 | -0.18 | +0.32 | 0.34 |
| Catchers avg_separation_yds | team | +0.01 | -0.23 | +0.28 | +0.37 | 0.33 |
| Coach proe | team | -0.24 | -0.01 | +0.23 | +0.76 | 0.35 |
| Catchers broken_tackle_rate | team | -0.24 | -0.02 | -0.04 | +0.62 | 0.35 |
| RBs catch_rate | team | -0.34 | -0.12 | -0.01 | +0.79 | 0.35 |
| Dial PRESSURE_THROWAWAY_DIVERT | dials | +0.12 | +0.27 | -0.09 | +0.28 | 0.35 |
| Catchers contested_catch_rate | team | -0.12 | +0.02 | +0.34 | -0.13 | 0.34 |
| Dial CLEAN_POCKET_THROWAWAY_RATE | dials | -0.20 | -0.06 | +0.10 | +0.22 | 0.35 |
| Dial OPEN_FIELD_CALIBRATION_OFFSET | dials | +0.04 | +0.16 | +1.06 | -0.28 | 0.35 |
| TE1 target_share | player | +0.20 | +0.32 | -0.21 | -0.02 | 0.35 |
| Dial SEP_BONUS_SCALE | dials | -0.02 | +0.08 | -0.19 | +0.48 | 0.35 |
| RBs elusiveness | team | +0.00 | +0.10 | +0.00 | -0.07 | 0.17 |
| Dial PACE_NUDGE_SECONDS | dials | -0.20 | -0.28 | +1.44 | -0.69 | 0.35 |
| WR1 broken_tackle_rate | player | -0.04 | +0.04 | -0.38 | -0.18 | 0.35 |
| Dial QB_CPOE_COMPLETION_GAIN | dials | +0.41 | +0.34 | -0.10 | -0.02 | 0.35 |
| RB1 adot | player | +0.00 | -0.07 | +0.00 | -0.22 | 0.17 |
| Trench def_pressure_rate | team | +0.07 | +0.11 | -0.00 | -0.30 | 0.35 |
| RB1 carry_share | player | +0.24 | +0.27 | -0.62 | +0.43 | 0.35 |
| WR1 elusiveness | player | +0.00 | +0.02 | +0.00 | +0.70 | 0.18 |
| RB1 elusiveness | player | +0.00 | -0.02 | +0.00 | +0.34 | 0.17 |
| QB avg_time_to_throw_sec | team | -0.05 | -0.04 | +0.28 | +0.51 | 0.35 |
| Dial ADOT_ANCHOR_COMPRESS | dials | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
| Dial PASS_DEF_COMPLETION_SCALE | dials | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
| Dial PROE_FADE_SLOPE | dials | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
| RBs adot | team | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
| Dial TRENCH_TAIL_GAIN | dials | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
| QB sack_rate | team | +0.00 | +0.00 | +0.00 | +0.00 | 0.00 |
