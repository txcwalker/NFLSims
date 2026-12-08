# Sim attribution -- Week 11 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.22 (home field), total 42.9.

## TEN @ DAL
Sim margin +3.5 (home-away) / total 39.8  |  Vegas +8.5 / 55.5  |  noise floor +/-0.70 margin, 0.39 total; interaction residual +5.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| TEN | QB | -4.10 | -0.98 | -2.54 | +1.56 |
| DAL | PASS_CATCHERS | -3.05 | -2.09 | -2.57 | +0.48 |
| DAL | DL_PASS | +1.27 | -0.87 | +0.20 | -1.07 |
| DAL | QB | +1.25 | -0.31 | +0.47 | -0.78 |
| TEN | OL_PASS | +1.09 | +0.06 | +0.58 | -0.52 |
| DAL | DL_RUN | -1.06 | +0.06 | -0.50 | +0.56 |
| TEN | COACH | +0.88 | +0.00 | +0.44 | -0.44 |
| TEN | RB | +0.60 | +0.00 | +0.30 | -0.30 |
| TEN | OL_RUN | +0.52 | +0.04 | +0.28 | -0.24 |
| TEN | PASS_CATCHERS | +0.50 | +0.53 | +0.51 | +0.02 |
| DAL | RB | -0.49 | +0.75 | +0.13 | +0.62 |
| DAL | OL_PASS | -0.41 | -0.44 | -0.42 | -0.02 |
| TEN | DL_PASS | +0.39 | +0.08 | +0.24 | -0.16 |
| DAL | OL_RUN | +0.32 | +0.92 | +0.62 | +0.30 |
| DAL | COACH | -0.20 | +0.04 | -0.08 | +0.12 |
| TEN | DL_RUN | -0.17 | +0.46 | +0.14 | +0.31 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.68 | 0.65 |
| PASS_CATCHERS | 1.78 | 1.31 |
| DL_PASS | 0.83 | 0.47 |
| OL_PASS | 0.75 | 0.25 |
| DL_RUN | 0.61 | 0.26 |
| RB | 0.54 | 0.37 |
| COACH | 0.54 | 0.02 |
| OL_RUN | 0.42 | 0.48 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.34 | +0.02 |
| DL_PASS | +0.83 | -0.40 |
| DL_RUN | -0.61 | +0.26 |
| OL_PASS | +0.34 | -0.19 |
| OL_RUN | +0.42 | +0.48 |
| PASS_CATCHERS | -1.28 | -0.78 |
| QB | -1.42 | -0.65 |
| RB | +0.05 | +0.37 |
