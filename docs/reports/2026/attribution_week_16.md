# Sim attribution -- Week 16 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.09 (home field), total 43.9.

## HOU @ PHI
Sim margin -3.1 (home-away) / total 42.7  |  Vegas -6.5 / 41.5  |  noise floor +/-0.02 margin, 0.48 total; interaction residual +2.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PHI | QB | -2.01 | -0.25 | -1.13 | +0.88 |
| HOU | OL_RUN | -1.63 | -1.01 | -1.32 | +0.31 |
| PHI | OL_PASS | -1.38 | -0.20 | -0.79 | +0.59 |
| PHI | RB | -1.35 | -0.13 | -0.74 | +0.61 |
| PHI | DL_RUN | -1.09 | +1.11 | +0.01 | +1.10 |
| HOU | PASS_CATCHERS | +0.71 | +0.93 | +0.82 | +0.11 |
| HOU | OL_PASS | +0.68 | +0.63 | +0.66 | -0.02 |
| HOU | COACH | +0.62 | +0.61 | +0.61 | -0.00 |
| HOU | RB | -0.41 | -0.16 | -0.28 | +0.12 |
| PHI | COACH | -0.31 | -0.43 | -0.37 | -0.06 |
| PHI | DL_PASS | +0.17 | -0.21 | -0.02 | -0.19 |
| HOU | DL_PASS | -0.17 | +0.14 | -0.01 | +0.16 |
| PHI | PASS_CATCHERS | +0.12 | +0.92 | +0.52 | +0.40 |
| HOU | QB | -0.05 | +0.29 | +0.12 | +0.17 |
| HOU | DL_RUN | +0.01 | +0.07 | +0.04 | +0.03 |
| PHI | OL_RUN | +0.00 | +0.01 | +0.00 | +0.00 |

## GB @ CHI
Sim margin -0.6 (home-away) / total 50.9  |  Vegas +4.5 / 49.5  |  noise floor +/-0.41 margin, 0.67 total; interaction residual +4.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | PASS_CATCHERS | +1.52 | +1.40 | +1.46 | -0.06 |
| GB | OL_PASS | +1.08 | +1.06 | +1.07 | -0.01 |
| GB | DL_PASS | -1.05 | +1.36 | +0.15 | +1.20 |
| GB | RB | +1.01 | +0.30 | +0.66 | -0.35 |
| GB | OL_RUN | +0.96 | +0.94 | +0.95 | -0.01 |
| CHI | PASS_CATCHERS | +0.82 | +2.07 | +1.45 | +0.63 |
| CHI | QB | -0.70 | +1.06 | +0.18 | +0.88 |
| CHI | DL_PASS | -0.67 | +0.84 | +0.09 | +0.75 |
| GB | DL_RUN | -0.67 | +1.34 | +0.34 | +1.00 |
| GB | COACH | +0.59 | +1.36 | +0.97 | +0.39 |
| CHI | DL_RUN | -0.56 | +0.77 | +0.11 | +0.67 |
| GB | QB | +0.27 | -0.34 | -0.04 | -0.31 |
| CHI | OL_RUN | +0.27 | +0.55 | +0.41 | +0.14 |
| CHI | COACH | -0.23 | +0.32 | +0.05 | +0.27 |
| CHI | RB | +0.21 | +1.30 | +0.76 | +0.54 |
| CHI | OL_PASS | +0.13 | +0.23 | +0.18 | +0.05 |

## BUF @ DEN
Sim margin -0.8 (home-away) / total 46.8  |  Vegas -2.5 / 48.5  |  noise floor +/-0.41 margin, 0.16 total; interaction residual -3.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BUF | QB | +2.89 | -1.78 | +0.55 | -2.33 |
| BUF | OL_RUN | +1.76 | +0.99 | +1.38 | -0.39 |
| BUF | DL_PASS | -1.73 | +0.17 | -0.78 | +0.95 |
| DEN | DL_PASS | +1.47 | -0.75 | +0.36 | -1.11 |
| DEN | OL_PASS | +1.24 | +0.85 | +1.04 | -0.20 |
| DEN | RB | +1.02 | +0.26 | +0.64 | -0.38 |
| BUF | OL_PASS | +0.99 | +0.79 | +0.89 | -0.10 |
| BUF | DL_RUN | -0.94 | +0.22 | -0.36 | +0.58 |
| BUF | COACH | -0.82 | -0.00 | -0.41 | +0.41 |
| DEN | PASS_CATCHERS | +0.66 | -0.26 | +0.20 | -0.46 |
| BUF | PASS_CATCHERS | -0.61 | +0.46 | -0.08 | +0.53 |
| DEN | DL_RUN | +0.44 | +0.20 | +0.32 | -0.12 |
| DEN | OL_RUN | -0.34 | -0.61 | -0.48 | -0.13 |
| BUF | RB | -0.19 | -0.23 | -0.21 | -0.02 |
| DEN | COACH | +0.14 | +0.00 | +0.07 | -0.07 |
| DEN | QB | -0.13 | -0.79 | -0.46 | -0.33 |

## LA @ SEA
Sim margin +2.7 (home-away) / total 43.1  |  Vegas +4.5 / 40.5  |  noise floor +/-0.70 margin, 0.38 total; interaction residual +4.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LA | OL_RUN | +2.62 | +1.32 | +1.97 | -0.65 |
| LA | DL_PASS | -2.48 | +1.28 | -0.60 | +1.88 |
| SEA | QB | +1.90 | +0.44 | +1.17 | -0.73 |
| LA | OL_PASS | +1.35 | +0.47 | +0.91 | -0.44 |
| SEA | PASS_CATCHERS | -1.15 | -1.01 | -1.08 | +0.07 |
| SEA | RB | -0.99 | -0.54 | -0.77 | +0.22 |
| SEA | DL_PASS | +0.93 | -0.07 | +0.43 | -0.50 |
| SEA | OL_PASS | -0.91 | -0.31 | -0.61 | +0.30 |
| SEA | DL_RUN | +0.82 | -1.27 | -0.22 | -1.04 |
| LA | QB | +0.66 | -1.43 | -0.39 | -1.05 |
| LA | PASS_CATCHERS | -0.51 | -1.34 | -0.92 | -0.41 |
| LA | RB | -0.44 | -0.55 | -0.50 | -0.06 |
| SEA | COACH | -0.24 | -0.67 | -0.46 | -0.21 |
| LA | COACH | +0.19 | -0.49 | -0.15 | -0.34 |
| SEA | OL_RUN | -0.12 | -0.57 | -0.34 | -0.22 |
| LA | DL_RUN | +0.05 | -0.03 | +0.01 | -0.04 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| DL_PASS | 1.08 | 0.60 |
| QB | 1.08 | 0.80 |
| OL_PASS | 0.97 | 0.57 |
| OL_RUN | 0.96 | 0.75 |
| PASS_CATCHERS | 0.76 | 1.05 |
| RB | 0.70 | 0.43 |
| DL_RUN | 0.57 | 0.63 |
| COACH | 0.39 | 0.48 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | -0.01 | +0.09 |
| DL_PASS | -0.44 | +0.34 |
| DL_RUN | -0.24 | +0.30 |
| OL_PASS | +0.40 | +0.44 |
| OL_RUN | +0.44 | +0.20 |
| PASS_CATCHERS | +0.19 | +0.40 |
| QB | +0.35 | -0.35 |
| RB | -0.14 | +0.03 |
