# Sim attribution -- Week 14 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.38 (home field), total 43.9.

## MIN @ NE
Sim margin -8.2 (home-away) / total 44.8  |  Vegas -4.5 / 39.5  |  noise floor +/-0.81 margin, 0.05 total; interaction residual +4.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIN | DL_PASS | +3.26 | -1.90 | +0.68 | -2.58 |
| NE | QB | -3.16 | +0.11 | -1.53 | +1.63 |
| NE | OL_PASS | -2.93 | -1.96 | -2.44 | +0.48 |
| MIN | QB | +2.46 | -0.39 | +1.04 | -1.42 |
| NE | PASS_CATCHERS | +2.21 | +1.45 | +1.83 | -0.38 |
| NE | DL_RUN | -0.91 | +0.31 | -0.30 | +0.61 |
| MIN | DL_RUN | -0.86 | +0.27 | -0.30 | +0.57 |
| MIN | PASS_CATCHERS | +0.77 | -0.18 | +0.29 | -0.47 |
| MIN | OL_PASS | +0.75 | +0.64 | +0.69 | -0.05 |
| NE | RB | -0.46 | -0.18 | -0.32 | +0.14 |
| NE | DL_PASS | -0.33 | -0.20 | -0.26 | +0.06 |
| MIN | RB | +0.30 | -0.14 | +0.08 | -0.22 |
| MIN | COACH | +0.27 | -0.01 | +0.13 | -0.14 |
| NE | OL_RUN | +0.10 | -0.34 | -0.12 | -0.22 |
| NE | COACH | -0.08 | -0.03 | -0.05 | +0.03 |
| MIN | OL_RUN | -0.02 | -0.66 | -0.34 | -0.32 |

## TB @ BAL
Sim margin +0.2 (home-away) / total 38.1  |  Vegas +2.5 / 43.5  |  noise floor +/-0.04 margin, 0.27 total; interaction residual -0.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BAL | QB | -1.07 | -1.71 | -1.39 | -0.32 |
| BAL | DL_PASS | +1.01 | -0.69 | +0.16 | -0.85 |
| TB | PASS_CATCHERS | -0.88 | -1.06 | -0.97 | -0.09 |
| TB | DL_RUN | +0.77 | -0.56 | +0.11 | -0.67 |
| TB | RB | +0.63 | -0.27 | +0.18 | -0.45 |
| TB | DL_PASS | -0.62 | -0.21 | -0.42 | +0.21 |
| BAL | PASS_CATCHERS | -0.51 | -0.55 | -0.53 | -0.02 |
| TB | OL_PASS | -0.34 | -0.70 | -0.52 | -0.18 |
| BAL | OL_PASS | +0.33 | -0.20 | +0.07 | -0.27 |
| BAL | DL_RUN | +0.24 | -0.53 | -0.14 | -0.39 |
| TB | OL_RUN | +0.21 | -0.08 | +0.06 | -0.14 |
| BAL | RB | +0.19 | +0.19 | +0.19 | +0.00 |
| BAL | OL_RUN | +0.18 | +0.24 | +0.21 | +0.03 |
| TB | QB | +0.09 | -0.25 | -0.08 | -0.17 |
| BAL | COACH | +0.05 | -0.13 | -0.04 | -0.09 |
| TB | COACH | -0.03 | -1.18 | -0.60 | -0.58 |

## NO @ CAR
Sim margin +2.1 (home-away) / total 39.3  |  Vegas +5.5 / 45.5  |  noise floor +/-0.11 margin, 0.58 total; interaction residual +1.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NO | QB | -3.34 | -0.78 | -2.06 | +1.28 |
| NO | DL_PASS | +2.09 | -0.66 | +0.72 | -1.38 |
| CAR | QB | -2.01 | -0.71 | -1.36 | +0.65 |
| NO | PASS_CATCHERS | -1.18 | +0.07 | -0.56 | +0.62 |
| CAR | PASS_CATCHERS | -1.02 | -0.81 | -0.92 | +0.11 |
| CAR | OL_PASS | -0.96 | +0.13 | -0.42 | +0.54 |
| NO | OL_RUN | -0.83 | -0.45 | -0.64 | +0.19 |
| NO | OL_PASS | -0.76 | -0.13 | -0.44 | +0.32 |
| CAR | DL_PASS | +0.37 | -0.29 | +0.04 | -0.33 |
| NO | DL_RUN | +0.29 | +0.12 | +0.21 | -0.08 |
| NO | COACH | +0.28 | -0.03 | +0.12 | -0.15 |
| CAR | OL_RUN | +0.27 | -0.00 | +0.13 | -0.14 |
| CAR | COACH | +0.23 | +0.71 | +0.47 | +0.24 |
| NO | RB | -0.07 | +0.06 | -0.01 | +0.07 |
| CAR | DL_RUN | +0.07 | +0.15 | +0.11 | +0.04 |
| CAR | RB | -0.06 | +0.70 | +0.32 | +0.38 |

## ATL @ CLE
Sim margin +4.3 (home-away) / total 36.0  |  Vegas +4.5 / 36.5  |  noise floor +/-0.99 margin, 0.12 total; interaction residual +0.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CLE | DL_PASS | +3.38 | -2.10 | +0.64 | -2.74 |
| CLE | QB | -2.71 | -0.64 | -1.68 | +1.03 |
| ATL | QB | -2.18 | -1.18 | -1.68 | +0.50 |
| CLE | DL_RUN | +1.80 | -0.81 | +0.49 | -1.30 |
| ATL | PASS_CATCHERS | -1.12 | -0.92 | -1.02 | +0.10 |
| ATL | RB | -0.71 | -0.16 | -0.44 | +0.28 |
| ATL | OL_PASS | +0.67 | +0.13 | +0.40 | -0.27 |
| ATL | DL_PASS | +0.63 | -0.00 | +0.32 | -0.32 |
| CLE | PASS_CATCHERS | -0.39 | +0.57 | +0.09 | +0.48 |
| ATL | COACH | +0.38 | -0.47 | -0.04 | -0.43 |
| CLE | OL_PASS | -0.32 | -0.38 | -0.35 | -0.03 |
| ATL | DL_RUN | +0.29 | +0.04 | +0.16 | -0.13 |
| CLE | OL_RUN | -0.20 | -0.08 | -0.14 | +0.06 |
| CLE | RB | -0.17 | +0.60 | +0.21 | +0.39 |
| ATL | OL_RUN | -0.14 | -0.36 | -0.25 | -0.11 |
| CLE | COACH | +0.00 | -0.14 | -0.07 | -0.07 |

## TEN @ DET
Sim margin +3.1 (home-away) / total 47.9  |  Vegas +7.5 / 54.5  |  noise floor +/-0.23 margin, 0.59 total; interaction residual -1.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DET | QB | +2.22 | -0.58 | +0.82 | -1.40 |
| TEN | QB | +1.55 | +1.50 | +1.53 | -0.02 |
| DET | DL_RUN | +1.42 | -0.64 | +0.39 | -1.03 |
| DET | OL_PASS | +1.35 | +0.62 | +0.98 | -0.37 |
| TEN | PASS_CATCHERS | +1.22 | +1.30 | +1.26 | +0.04 |
| TEN | DL_PASS | -1.02 | +0.55 | -0.24 | +0.79 |
| DET | PASS_CATCHERS | +0.87 | +0.74 | +0.80 | -0.07 |
| DET | OL_RUN | +0.80 | +0.35 | +0.57 | -0.23 |
| DET | DL_PASS | -0.64 | +0.59 | -0.03 | +0.61 |
| DET | RB | +0.56 | +0.50 | +0.53 | -0.03 |
| TEN | OL_RUN | +0.24 | +0.09 | +0.17 | -0.07 |
| TEN | COACH | -0.15 | -0.86 | -0.50 | -0.36 |
| TEN | OL_PASS | -0.11 | +0.46 | +0.18 | +0.28 |
| TEN | DL_RUN | -0.08 | -0.65 | -0.37 | -0.29 |
| TEN | RB | -0.05 | +0.11 | +0.03 | +0.08 |
| DET | COACH | +0.02 | -0.67 | -0.32 | -0.35 |

## CHI @ MIA
Sim margin -9.9 (home-away) / total 41.9  |  Vegas -16.5 / 43.5  |  noise floor +/-0.55 margin, 0.09 total; interaction residual +5.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | QB | -3.73 | -2.08 | -2.91 | +0.83 |
| MIA | PASS_CATCHERS | -3.34 | -1.02 | -2.18 | +1.16 |
| CHI | PASS_CATCHERS | +1.74 | +0.63 | +1.19 | -0.56 |
| CHI | OL_RUN | +1.42 | +0.92 | +1.17 | -0.25 |
| MIA | OL_PASS | -1.31 | -0.23 | -0.77 | +0.54 |
| MIA | DL_RUN | -1.21 | +0.18 | -0.51 | +0.70 |
| CHI | RB | +0.75 | -0.36 | +0.19 | -0.55 |
| MIA | OL_RUN | -0.74 | -0.54 | -0.64 | +0.10 |
| CHI | OL_PASS | +0.38 | +0.21 | +0.29 | -0.09 |
| CHI | QB | +0.33 | +0.09 | +0.21 | -0.12 |
| MIA | DL_PASS | -0.27 | -0.17 | -0.22 | +0.05 |
| CHI | DL_RUN | -0.27 | +0.37 | +0.05 | +0.32 |
| MIA | COACH | +0.26 | -0.82 | -0.28 | -0.54 |
| CHI | DL_PASS | +0.18 | +0.02 | +0.10 | -0.08 |
| CHI | COACH | +0.18 | -0.11 | +0.03 | -0.15 |
| MIA | RB | -0.16 | -0.07 | -0.12 | +0.05 |

## DEN @ NYJ
Sim margin -1.8 (home-away) / total 41.2  |  Vegas -3.0 / 42.5  |  noise floor +/-0.39 margin, 0.14 total; interaction residual +10.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DEN | DL_PASS | +3.00 | -1.54 | +0.73 | -2.27 |
| DEN | OL_PASS | +2.27 | +0.60 | +1.43 | -0.84 |
| NYJ | OL_PASS | -1.86 | -0.18 | -1.02 | +0.84 |
| NYJ | DL_RUN | -1.69 | +0.69 | -0.50 | +1.19 |
| DEN | RB | +1.44 | +0.64 | +1.04 | -0.40 |
| NYJ | OL_RUN | -1.21 | -0.32 | -0.77 | +0.45 |
| DEN | OL_RUN | +0.86 | +0.10 | +0.48 | -0.38 |
| DEN | COACH | +0.81 | -0.67 | +0.07 | -0.74 |
| NYJ | DL_PASS | +0.65 | -1.08 | -0.22 | -0.86 |
| NYJ | QB | +0.52 | -0.07 | +0.23 | -0.29 |
| NYJ | PASS_CATCHERS | +0.43 | -0.35 | +0.04 | -0.39 |
| NYJ | RB | -0.43 | +0.85 | +0.21 | +0.64 |
| NYJ | COACH | -0.43 | -0.84 | -0.63 | -0.21 |
| DEN | QB | -0.24 | -0.98 | -0.61 | -0.37 |
| DEN | PASS_CATCHERS | -0.06 | -0.55 | -0.31 | -0.25 |
| DEN | DL_RUN | -0.05 | +0.40 | +0.17 | +0.23 |

## IND @ PHI
Sim margin +1.0 (home-away) / total 36.4  |  Vegas +3.0 / 41.5  |  noise floor +/-0.50 margin, 0.62 total; interaction residual +0.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -4.37 | -1.23 | -2.80 | +1.57 |
| IND | PASS_CATCHERS | -3.92 | -2.01 | -2.97 | +0.95 |
| PHI | QB | -2.10 | -0.38 | -1.24 | +0.86 |
| PHI | OL_PASS | -1.82 | -1.08 | -1.45 | +0.37 |
| IND | OL_PASS | +1.65 | -0.17 | +0.74 | -0.91 |
| PHI | DL_PASS | +1.54 | -2.35 | -0.41 | -1.94 |
| PHI | DL_RUN | -1.39 | +0.23 | -0.58 | +0.81 |
| PHI | OL_RUN | -1.03 | -1.34 | -1.18 | -0.15 |
| IND | DL_PASS | +0.56 | -1.30 | -0.37 | -0.93 |
| PHI | COACH | +0.50 | -0.85 | -0.17 | -0.68 |
| IND | COACH | +0.50 | -1.50 | -0.50 | -1.00 |
| PHI | RB | -0.49 | -0.59 | -0.54 | -0.05 |
| PHI | PASS_CATCHERS | -0.41 | -0.57 | -0.49 | -0.08 |
| IND | RB | -0.34 | -0.79 | -0.57 | -0.22 |
| IND | DL_RUN | -0.17 | -0.39 | -0.28 | -0.11 |
| IND | OL_RUN | -0.14 | -0.11 | -0.13 | +0.02 |

## HOU @ WAS
Sim margin -4.2 (home-away) / total 44.5  |  Vegas -2.5 / 44.5  |  noise floor +/-0.21 margin, 0.49 total; interaction residual +6.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +3.23 | -0.00 | +1.61 | -1.62 |
| HOU | PASS_CATCHERS | +1.53 | +0.19 | +0.86 | -0.67 |
| HOU | OL_PASS | +1.24 | -0.13 | +0.55 | -0.69 |
| WAS | DL_PASS | -1.12 | -0.10 | -0.61 | +0.51 |
| HOU | DL_RUN | +0.98 | -0.41 | +0.28 | -0.70 |
| WAS | QB | -0.85 | +0.75 | -0.05 | +0.80 |
| HOU | COACH | +0.83 | -0.07 | +0.38 | -0.45 |
| WAS | OL_RUN | +0.47 | +0.30 | +0.39 | -0.09 |
| WAS | RB | -0.39 | +0.53 | +0.07 | +0.46 |
| WAS | PASS_CATCHERS | -0.38 | +0.31 | -0.04 | +0.35 |
| WAS | COACH | -0.38 | -0.32 | -0.35 | +0.03 |
| WAS | DL_RUN | -0.13 | -0.26 | -0.19 | -0.07 |
| HOU | DL_PASS | +0.11 | -0.38 | -0.13 | -0.25 |
| HOU | OL_RUN | +0.10 | -0.44 | -0.17 | -0.27 |
| WAS | OL_PASS | +0.07 | +0.37 | +0.22 | +0.15 |
| HOU | RB | -0.05 | -0.53 | -0.29 | -0.24 |

## LAC @ LV
Sim margin -3.4 (home-away) / total 38.7  |  Vegas +3.0 / 43.5  |  noise floor +/-0.30 margin, 0.32 total; interaction residual -0.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LV | OL_RUN | -2.11 | -0.24 | -1.18 | +0.93 |
| LAC | QB | +2.01 | +0.45 | +1.23 | -0.78 |
| LV | QB | -1.60 | -0.20 | -0.90 | +0.70 |
| LAC | PASS_CATCHERS | -1.44 | -1.16 | -1.30 | +0.14 |
| LV | PASS_CATCHERS | -1.30 | -0.80 | -1.05 | +0.25 |
| LAC | DL_PASS | -1.21 | +0.93 | -0.14 | +1.07 |
| LV | OL_PASS | -1.11 | +0.36 | -0.37 | +0.74 |
| LAC | OL_RUN | -1.02 | -0.13 | -0.57 | +0.45 |
| LAC | OL_PASS | -0.85 | +0.60 | -0.12 | +0.73 |
| LAC | COACH | -0.85 | -0.16 | -0.50 | +0.35 |
| LAC | RB | -0.53 | -0.14 | -0.34 | +0.19 |
| LV | DL_PASS | -0.26 | +1.10 | +0.42 | +0.68 |
| LV | DL_RUN | -0.19 | +0.86 | +0.34 | +0.52 |
| LV | COACH | -0.09 | -0.32 | -0.21 | -0.11 |
| LAC | DL_RUN | -0.06 | +0.66 | +0.30 | +0.36 |
| LV | RB | -0.06 | +0.79 | +0.36 | +0.42 |

## KC @ CIN
Sim margin +5.7 (home-away) / total 48.3  |  Vegas -2.5 / 47.5  |  noise floor +/-0.19 margin, 0.51 total; interaction residual -1.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +6.23 | +2.38 | +4.30 | -1.92 |
| KC | QB | +2.46 | -0.81 | +0.83 | -1.63 |
| KC | OL_PASS | +1.38 | +0.29 | +0.83 | -0.55 |
| KC | DL_RUN | -1.26 | +0.16 | -0.55 | +0.71 |
| KC | PASS_CATCHERS | -0.97 | -1.07 | -1.02 | -0.05 |
| KC | RB | -0.55 | +0.63 | +0.04 | +0.59 |
| KC | DL_PASS | -0.46 | -0.26 | -0.36 | +0.10 |
| CIN | DL_PASS | +0.35 | -0.99 | -0.32 | -0.67 |
| CIN | DL_RUN | +0.28 | -0.06 | +0.11 | -0.17 |
| CIN | PASS_CATCHERS | +0.25 | -1.83 | -0.79 | -1.04 |
| CIN | COACH | +0.24 | +0.52 | +0.38 | +0.14 |
| CIN | OL_PASS | +0.23 | -0.62 | -0.19 | -0.43 |
| CIN | RB | -0.23 | -0.32 | -0.27 | -0.05 |
| CIN | OL_RUN | +0.21 | -0.07 | +0.07 | -0.14 |
| KC | COACH | -0.14 | +0.40 | +0.13 | +0.27 |
| KC | OL_RUN | -0.07 | -0.72 | -0.40 | -0.33 |

## NYG @ SEA
Sim margin +7.6 (home-away) / total 40.1  |  Vegas +7.0 / 40.5  |  noise floor +/-0.32 margin, 0.03 total; interaction residual +2.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NYG | QB | -5.40 | -0.80 | -3.10 | +2.30 |
| SEA | DL_RUN | +2.05 | -1.49 | +0.28 | -1.77 |
| SEA | RB | -1.17 | +0.28 | -0.45 | +0.72 |
| NYG | PASS_CATCHERS | -1.14 | -0.07 | -0.61 | +0.53 |
| SEA | DL_PASS | +1.09 | -0.40 | +0.34 | -0.74 |
| NYG | OL_RUN | +1.08 | +0.20 | +0.64 | -0.44 |
| NYG | DL_RUN | +0.80 | -0.60 | +0.10 | -0.70 |
| NYG | DL_PASS | -0.62 | +0.05 | -0.28 | +0.34 |
| SEA | OL_PASS | -0.61 | -0.53 | -0.57 | +0.04 |
| SEA | PASS_CATCHERS | -0.38 | -0.07 | -0.22 | +0.16 |
| NYG | OL_PASS | +0.38 | +0.35 | +0.36 | -0.01 |
| SEA | COACH | -0.33 | -0.60 | -0.46 | -0.13 |
| NYG | RB | +0.27 | -0.38 | -0.06 | -0.33 |
| NYG | COACH | +0.07 | -0.60 | -0.27 | -0.33 |
| SEA | QB | -0.02 | -0.36 | -0.19 | -0.17 |
| SEA | OL_RUN | -0.00 | +0.17 | +0.09 | +0.09 |

## LA @ SF
Sim margin +3.6 (home-away) / total 45.0  |  Vegas +5.5 / 46.5  |  noise floor +/-0.40 margin, 0.56 total; interaction residual +6.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +4.45 | +0.40 | +2.42 | -2.02 |
| SF | PASS_CATCHERS | -1.98 | -0.33 | -1.16 | +0.83 |
| LA | OL_PASS | +1.69 | +0.50 | +1.09 | -0.59 |
| LA | OL_RUN | +1.65 | +0.96 | +1.30 | -0.34 |
| LA | DL_PASS | -1.56 | +0.69 | -0.43 | +1.12 |
| LA | DL_RUN | +1.20 | -0.90 | +0.15 | -1.05 |
| LA | QB | +0.89 | -0.50 | +0.20 | -0.70 |
| SF | DL_PASS | +0.87 | -0.66 | +0.10 | -0.77 |
| LA | PASS_CATCHERS | +0.84 | -0.47 | +0.19 | -0.65 |
| SF | OL_RUN | -0.51 | -0.08 | -0.30 | +0.21 |
| SF | DL_RUN | -0.24 | -0.52 | -0.38 | -0.14 |
| LA | COACH | +0.23 | -0.86 | -0.32 | -0.54 |
| SF | COACH | +0.13 | -0.10 | +0.02 | -0.12 |
| LA | RB | +0.12 | -0.51 | -0.19 | -0.32 |
| SF | RB | +0.03 | +0.85 | +0.44 | +0.41 |
| SF | OL_PASS | +0.02 | +0.51 | +0.26 | +0.24 |

## BUF @ GB
Sim margin +0.2 (home-away) / total 49.4  |  Vegas -2.5 / 49.5  |  noise floor +/-0.16 margin, 0.10 total; interaction residual -2.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | QB | +5.63 | +3.73 | +4.68 | -0.95 |
| BUF | OL_RUN | +2.78 | +1.83 | +2.31 | -0.48 |
| BUF | QB | -2.72 | -2.24 | -2.48 | +0.24 |
| GB | PASS_CATCHERS | +2.37 | +2.72 | +2.54 | +0.17 |
| GB | DL_RUN | -2.01 | +1.71 | -0.15 | +1.86 |
| BUF | DL_PASS | +1.67 | -0.68 | +0.50 | -1.18 |
| GB | OL_PASS | -1.12 | +0.13 | -0.50 | +0.62 |
| GB | COACH | +0.61 | +1.25 | +0.93 | +0.32 |
| BUF | RB | +0.46 | +0.78 | +0.62 | +0.16 |
| BUF | PASS_CATCHERS | +0.33 | +0.92 | +0.62 | +0.29 |
| GB | OL_RUN | +0.29 | -0.03 | +0.13 | -0.16 |
| BUF | DL_RUN | -0.28 | +0.60 | +0.16 | +0.44 |
| BUF | COACH | +0.26 | -0.10 | +0.08 | -0.18 |
| GB | RB | +0.21 | +0.37 | +0.29 | +0.08 |
| BUF | OL_PASS | -0.20 | +0.35 | +0.08 | +0.28 |
| GB | DL_PASS | -0.18 | +0.48 | +0.15 | +0.33 |

## PIT @ JAX
Sim margin +3.8 (home-away) / total 44.0  |  Vegas +6.5 / 39.5  |  noise floor +/-0.37 margin, 0.53 total; interaction residual -2.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PIT | QB | -1.88 | -0.57 | -1.23 | +0.66 |
| PIT | PASS_CATCHERS | -1.45 | -1.30 | -1.38 | +0.07 |
| JAX | QB | +1.39 | +0.43 | +0.91 | -0.48 |
| PIT | DL_PASS | -1.34 | +0.18 | -0.58 | +0.76 |
| JAX | OL_PASS | +1.18 | +0.37 | +0.77 | -0.41 |
| JAX | OL_RUN | -1.02 | -0.52 | -0.77 | +0.25 |
| JAX | DL_PASS | -0.67 | -0.09 | -0.38 | +0.29 |
| JAX | DL_RUN | +0.54 | -1.05 | -0.26 | -0.79 |
| PIT | RB | -0.51 | -0.10 | -0.30 | +0.21 |
| PIT | COACH | -0.29 | -0.82 | -0.56 | -0.27 |
| JAX | PASS_CATCHERS | +0.28 | -0.65 | -0.19 | -0.47 |
| JAX | RB | -0.24 | +0.86 | +0.31 | +0.55 |
| JAX | COACH | +0.24 | -0.69 | -0.23 | -0.46 |
| PIT | OL_RUN | +0.18 | -0.53 | -0.17 | -0.36 |
| PIT | OL_PASS | +0.13 | -0.27 | -0.07 | -0.20 |
| PIT | DL_RUN | +0.05 | -0.70 | -0.32 | -0.37 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.36 | 0.88 |
| PASS_CATCHERS | 1.16 | 0.82 |
| DL_PASS | 1.04 | 0.69 |
| OL_PASS | 0.93 | 0.44 |
| DL_RUN | 0.72 | 0.54 |
| OL_RUN | 0.66 | 0.41 |
| RB | 0.39 | 0.44 |
| COACH | 0.30 | 0.53 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.11 | -0.34 |
| DL_PASS | +0.35 | -0.38 |
| DL_RUN | -0.00 | -0.09 |
| OL_PASS | -0.02 | +0.00 |
| OL_RUN | +0.06 | -0.06 |
| PASS_CATCHERS | -0.30 | -0.23 |
| QB | -0.13 | -0.22 |
| RB | -0.06 | +0.14 |
