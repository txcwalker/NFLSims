# Sim attribution -- Week 13 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin +0.25 (home field), total 43.3.

## DET @ ATL
Sim margin -10.0 (home-away) / total 38.6  |  Vegas -6.5 / 53.5  |  noise floor +/-0.43 margin, 0.23 total; interaction residual -1.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ATL | QB | -4.32 | -1.05 | -2.68 | +1.64 |
| ATL | PASS_CATCHERS | -4.11 | -1.88 | -3.00 | +1.12 |
| ATL | DL_PASS | +2.17 | -0.92 | +0.63 | -1.55 |
| ATL | OL_PASS | +1.48 | +0.81 | +1.15 | -0.34 |
| ATL | DL_RUN | -1.48 | +1.18 | -0.15 | +1.33 |
| ATL | OL_RUN | +1.41 | +1.07 | +1.24 | -0.17 |
| DET | DL_PASS | +1.23 | +0.03 | +0.63 | -0.60 |
| ATL | COACH | +1.22 | -0.46 | +0.38 | -0.84 |
| DET | QB | +1.22 | +0.20 | +0.71 | -0.51 |
| DET | OL_PASS | +1.15 | +0.30 | +0.72 | -0.43 |
| DET | PASS_CATCHERS | +1.14 | +0.92 | +1.03 | -0.11 |
| DET | DL_RUN | +0.30 | +0.17 | +0.24 | -0.06 |
| DET | RB | -0.07 | +0.41 | +0.17 | +0.24 |
| DET | COACH | -0.06 | -0.13 | -0.09 | -0.03 |
| ATL | RB | +0.05 | +0.26 | +0.15 | +0.11 |
| DET | OL_RUN | +0.01 | +0.47 | +0.24 | +0.23 |

## JAX @ CHI
Sim margin +6.7 (home-away) / total 47.0  |  Vegas +3.0 / 43.5  |  noise floor +/-0.21 margin, 0.45 total; interaction residual -1.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CHI | QB | +2.23 | +1.38 | +1.81 | -0.43 |
| CHI | PASS_CATCHERS | +2.18 | +0.72 | +1.45 | -0.73 |
| JAX | OL_PASS | +1.93 | +1.16 | +1.54 | -0.38 |
| CHI | OL_RUN | +1.42 | +0.30 | +0.86 | -0.56 |
| JAX | OL_RUN | -1.24 | -0.98 | -1.11 | +0.13 |
| CHI | OL_PASS | +1.19 | -0.20 | +0.50 | -0.69 |
| JAX | PASS_CATCHERS | -1.15 | -1.07 | -1.11 | +0.04 |
| JAX | RB | -1.10 | -0.55 | -0.82 | +0.27 |
| CHI | DL_RUN | -1.06 | -0.20 | -0.63 | +0.43 |
| CHI | DL_PASS | -0.85 | -0.18 | -0.51 | +0.34 |
| JAX | DL_PASS | -0.68 | -0.09 | -0.39 | +0.30 |
| JAX | DL_RUN | +0.26 | -0.46 | -0.10 | -0.36 |
| JAX | QB | -0.24 | -0.74 | -0.49 | -0.25 |
| CHI | COACH | +0.22 | -0.65 | -0.22 | -0.44 |
| CHI | RB | -0.15 | -0.86 | -0.51 | -0.35 |
| JAX | COACH | -0.11 | -0.34 | -0.23 | -0.12 |

## CIN @ CLE
Sim margin -13.4 (home-away) / total 45.1  |  Vegas -7.0 / 40.5  |  noise floor +/-0.33 margin, 0.45 total; interaction residual -3.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +6.61 | +1.54 | +4.08 | -2.53 |
| CLE | QB | -5.10 | -0.30 | -2.70 | +2.40 |
| CIN | PASS_CATCHERS | +2.34 | +0.93 | +1.64 | -0.71 |
| CLE | DL_RUN | +1.96 | -1.38 | +0.29 | -1.67 |
| CLE | DL_PASS | +1.80 | -1.56 | +0.12 | -1.68 |
| CIN | DL_RUN | -1.05 | +0.05 | -0.50 | +0.55 |
| CIN | OL_PASS | +0.93 | +0.37 | +0.65 | -0.28 |
| CIN | DL_PASS | -0.87 | +0.54 | -0.17 | +0.71 |
| CIN | COACH | +0.80 | +1.07 | +0.94 | +0.13 |
| CLE | COACH | +0.73 | +0.05 | +0.39 | -0.34 |
| CIN | OL_RUN | +0.66 | +0.05 | +0.36 | -0.30 |
| CLE | OL_PASS | -0.53 | -0.13 | -0.33 | +0.20 |
| CLE | RB | +0.27 | +0.36 | +0.31 | +0.04 |
| CLE | PASS_CATCHERS | +0.22 | +0.41 | +0.32 | +0.09 |
| CIN | RB | -0.11 | +0.08 | -0.01 | +0.10 |
| CLE | OL_RUN | -0.09 | -0.97 | -0.53 | -0.44 |

## GB @ NO
Sim margin -10.7 (home-away) / total 43.0  |  Vegas -5.5 / 43.5  |  noise floor +/-0.64 margin, 0.26 total; interaction residual -3.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NO | QB | -5.52 | -2.93 | -4.23 | +1.29 |
| GB | QB | +5.26 | +3.54 | +4.40 | -0.86 |
| NO | DL_PASS | +4.09 | -2.01 | +1.04 | -3.05 |
| GB | PASS_CATCHERS | +2.88 | +2.93 | +2.90 | +0.03 |
| GB | DL_RUN | -1.93 | +1.63 | -0.15 | +1.78 |
| NO | OL_RUN | -1.27 | -0.79 | -1.03 | +0.24 |
| NO | PASS_CATCHERS | -1.10 | -0.12 | -0.61 | +0.49 |
| GB | OL_PASS | -0.86 | -0.07 | -0.46 | +0.39 |
| NO | OL_PASS | -0.80 | -0.37 | -0.58 | +0.22 |
| NO | DL_RUN | +0.67 | +0.18 | +0.43 | -0.24 |
| GB | OL_RUN | -0.58 | +0.24 | -0.17 | +0.41 |
| NO | RB | +0.57 | +0.46 | +0.51 | -0.06 |
| GB | DL_PASS | -0.40 | +0.31 | -0.04 | +0.36 |
| GB | COACH | -0.37 | +0.13 | -0.12 | +0.25 |
| NO | COACH | -0.29 | +0.37 | +0.04 | +0.33 |
| GB | RB | +0.05 | +0.43 | +0.24 | +0.19 |

## SF @ NYG
Sim margin -9.9 (home-away) / total 45.7  |  Vegas -6.5 / 45.5  |  noise floor +/-0.58 margin, 0.73 total; interaction residual +5.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +5.68 | -0.13 | +2.77 | -2.90 |
| NYG | OL_RUN | -1.49 | -0.95 | -1.22 | +0.27 |
| SF | DL_PASS | +1.40 | -0.50 | +0.45 | -0.95 |
| SF | OL_PASS | +1.17 | -0.25 | +0.46 | -0.71 |
| SF | PASS_CATCHERS | +1.00 | +0.04 | +0.52 | -0.48 |
| SF | OL_RUN | +0.98 | +0.47 | +0.72 | -0.25 |
| NYG | COACH | -0.94 | -0.58 | -0.76 | +0.18 |
| SF | RB | +0.77 | -0.57 | +0.10 | -0.67 |
| SF | DL_RUN | +0.65 | -0.44 | +0.11 | -0.54 |
| NYG | OL_PASS | -0.55 | -0.33 | -0.44 | +0.11 |
| NYG | DL_RUN | +0.43 | -0.76 | -0.17 | -0.60 |
| NYG | RB | -0.38 | -0.42 | -0.40 | -0.02 |
| NYG | PASS_CATCHERS | -0.31 | +0.83 | +0.26 | +0.57 |
| SF | COACH | +0.20 | -0.31 | -0.05 | -0.25 |
| NYG | DL_PASS | +0.13 | +0.00 | +0.06 | -0.06 |
| NYG | QB | -0.11 | +1.55 | +0.72 | +0.83 |

## LAC @ TB
Sim margin -1.4 (home-away) / total 37.4  |  Vegas +6.0 / 41.5  |  noise floor +/-0.38 margin, 0.01 total; interaction residual -4.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LAC | QB | -2.86 | -0.98 | -1.92 | +0.94 |
| TB | DL_PASS | -1.61 | +0.44 | -0.58 | +1.02 |
| LAC | PASS_CATCHERS | -1.44 | -0.67 | -1.05 | +0.38 |
| TB | QB | -1.42 | -0.38 | -0.90 | +0.52 |
| LAC | DL_PASS | -1.23 | +0.89 | -0.17 | +1.06 |
| TB | PASS_CATCHERS | -1.18 | -0.35 | -0.77 | +0.42 |
| LAC | OL_PASS | -0.92 | -0.21 | -0.57 | +0.36 |
| TB | OL_PASS | -0.45 | -0.22 | -0.33 | +0.11 |
| LAC | OL_RUN | -0.37 | +0.10 | -0.14 | +0.23 |
| TB | DL_RUN | -0.36 | +0.14 | -0.11 | +0.25 |
| TB | COACH | +0.25 | -0.87 | -0.31 | -0.56 |
| LAC | RB | -0.23 | +0.26 | +0.01 | +0.24 |
| LAC | COACH | -0.21 | -0.78 | -0.50 | -0.28 |
| TB | OL_RUN | -0.18 | +0.47 | +0.14 | +0.33 |
| TB | RB | +0.12 | -0.16 | -0.02 | -0.14 |
| LAC | DL_RUN | +0.02 | +0.24 | +0.13 | +0.11 |

## WAS @ TEN
Sim margin -7.9 (home-away) / total 46.3  |  Vegas -3.5 / 43.5  |  noise floor +/-0.37 margin, 0.32 total; interaction residual +2.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| TEN | QB | -3.44 | -1.29 | -2.37 | +1.07 |
| WAS | QB | +2.78 | +2.42 | +2.60 | -0.18 |
| TEN | DL_PASS | -2.23 | +1.16 | -0.53 | +1.70 |
| WAS | DL_PASS | -0.91 | +0.80 | -0.06 | +0.86 |
| TEN | PASS_CATCHERS | -0.80 | -0.47 | -0.64 | +0.16 |
| WAS | PASS_CATCHERS | +0.76 | +0.53 | +0.64 | -0.12 |
| TEN | OL_RUN | +0.75 | +0.07 | +0.41 | -0.34 |
| WAS | RB | +0.74 | +0.34 | +0.54 | -0.20 |
| WAS | DL_RUN | +0.56 | -0.75 | -0.10 | -0.65 |
| TEN | OL_PASS | -0.52 | -0.29 | -0.41 | +0.11 |
| WAS | OL_PASS | +0.48 | +0.21 | +0.34 | -0.14 |
| WAS | OL_RUN | -0.33 | -0.00 | -0.17 | +0.16 |
| TEN | COACH | -0.21 | -0.74 | -0.47 | -0.26 |
| TEN | RB | -0.18 | +0.23 | +0.02 | +0.21 |
| WAS | COACH | -0.10 | -0.38 | -0.24 | -0.14 |
| TEN | DL_RUN | -0.07 | -0.44 | -0.25 | -0.18 |

## PHI @ ARI
Sim margin -4.6 (home-away) / total 37.9  |  Vegas -3.5 / 37.5  |  noise floor +/-0.09 margin, 0.27 total; interaction residual +2.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ARI | DL_PASS | -3.15 | +1.57 | -0.79 | +2.36 |
| ARI | OL_PASS | -2.78 | -0.50 | -1.64 | +1.14 |
| PHI | DL_PASS | +2.36 | -1.28 | +0.54 | -1.82 |
| PHI | PASS_CATCHERS | -2.22 | -1.63 | -1.93 | +0.29 |
| PHI | DL_RUN | +1.31 | -0.78 | +0.27 | -1.04 |
| PHI | OL_RUN | -0.97 | -0.55 | -0.76 | +0.21 |
| PHI | OL_PASS | -0.71 | -0.82 | -0.77 | -0.05 |
| ARI | OL_RUN | -0.71 | -0.22 | -0.46 | +0.24 |
| ARI | DL_RUN | -0.64 | +0.42 | -0.11 | +0.53 |
| ARI | COACH | -0.63 | -0.59 | -0.61 | +0.02 |
| ARI | RB | +0.58 | +0.49 | +0.54 | -0.04 |
| ARI | PASS_CATCHERS | -0.22 | +0.74 | +0.26 | +0.48 |
| PHI | QB | +0.12 | +0.57 | +0.34 | +0.23 |
| PHI | RB | -0.11 | +0.06 | -0.03 | +0.09 |
| ARI | QB | +0.07 | -0.35 | -0.14 | -0.21 |
| PHI | COACH | +0.03 | -0.60 | -0.28 | -0.31 |

## MIA @ DEN
Sim margin -1.1 (home-away) / total 43.5  |  Vegas +16.5 / 36.5  |  noise floor +/-0.19 margin, 0.12 total; interaction residual -1.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DEN | QB | -1.90 | -1.10 | -1.50 | +0.40 |
| DEN | OL_PASS | +1.85 | +1.65 | +1.75 | -0.10 |
| DEN | PASS_CATCHERS | -1.49 | -0.45 | -0.97 | +0.52 |
| DEN | RB | +1.15 | +1.60 | +1.38 | +0.22 |
| MIA | PASS_CATCHERS | +1.00 | +2.14 | +1.57 | +0.57 |
| DEN | DL_PASS | +0.84 | -0.60 | +0.12 | -0.72 |
| DEN | DL_RUN | -0.75 | +0.34 | -0.20 | +0.54 |
| DEN | COACH | +0.54 | +0.01 | +0.27 | -0.26 |
| MIA | RB | -0.52 | -0.35 | -0.44 | +0.09 |
| MIA | DL_PASS | -0.41 | +0.22 | -0.09 | +0.31 |
| MIA | OL_PASS | -0.32 | +0.03 | -0.15 | +0.17 |
| MIA | COACH | +0.31 | -1.15 | -0.42 | -0.73 |
| DEN | OL_RUN | -0.20 | +0.19 | -0.01 | +0.20 |
| MIA | DL_RUN | +0.14 | +0.36 | +0.25 | +0.11 |
| MIA | QB | -0.10 | +0.47 | +0.18 | +0.29 |
| MIA | OL_RUN | +0.10 | -0.46 | -0.18 | -0.28 |

## CAR @ MIN
Sim margin +6.7 (home-away) / total 37.5  |  Vegas +7.0 / 44.5  |  noise floor +/-0.13 margin, 0.31 total; interaction residual +8.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CAR | QB | -5.74 | -1.15 | -3.44 | +2.30 |
| CAR | OL_PASS | +2.12 | +1.18 | +1.65 | -0.47 |
| MIN | DL_PASS | +1.63 | -1.64 | -0.01 | -1.64 |
| MIN | PASS_CATCHERS | -1.32 | -1.65 | -1.49 | -0.16 |
| CAR | DL_RUN | +1.30 | -1.13 | +0.09 | -1.21 |
| CAR | RB | +0.96 | -0.14 | +0.41 | -0.55 |
| MIN | DL_RUN | -0.78 | +0.23 | -0.27 | +0.51 |
| CAR | DL_PASS | +0.75 | -0.47 | +0.14 | -0.61 |
| MIN | COACH | -0.74 | -0.15 | -0.45 | +0.29 |
| CAR | PASS_CATCHERS | -0.65 | -0.72 | -0.69 | -0.03 |
| CAR | OL_RUN | +0.63 | +0.18 | +0.41 | -0.23 |
| CAR | COACH | +0.58 | -0.07 | +0.25 | -0.32 |
| MIN | RB | -0.57 | +0.03 | -0.27 | +0.30 |
| MIN | QB | +0.50 | +0.12 | +0.31 | -0.19 |
| MIN | OL_RUN | -0.36 | +0.08 | -0.14 | +0.22 |
| MIN | OL_PASS | -0.23 | +0.30 | +0.03 | +0.26 |

## HOU @ PIT
Sim margin -10.2 (home-away) / total 41.4  |  Vegas -1.5 / 36.5  |  noise floor +/-0.13 margin, 0.27 total; interaction residual +1.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +4.17 | +1.35 | +2.76 | -1.41 |
| PIT | QB | -3.43 | -0.80 | -2.11 | +1.32 |
| HOU | DL_PASS | +1.55 | -0.55 | +0.50 | -1.05 |
| PIT | DL_PASS | -1.42 | +0.76 | -0.33 | +1.09 |
| PIT | RB | +0.77 | +0.49 | +0.63 | -0.14 |
| HOU | DL_RUN | +0.72 | -0.28 | +0.22 | -0.50 |
| PIT | PASS_CATCHERS | -0.64 | -0.07 | -0.36 | +0.29 |
| HOU | PASS_CATCHERS | +0.53 | +0.72 | +0.62 | +0.10 |
| HOU | OL_RUN | -0.35 | -0.19 | -0.27 | +0.08 |
| HOU | OL_PASS | +0.30 | +0.11 | +0.20 | -0.10 |
| HOU | RB | +0.29 | +0.73 | +0.51 | +0.22 |
| PIT | DL_RUN | +0.27 | -0.77 | -0.25 | -0.52 |
| PIT | COACH | +0.25 | -0.19 | +0.03 | -0.22 |
| PIT | OL_PASS | -0.15 | -0.33 | -0.24 | -0.09 |
| HOU | COACH | +0.06 | -0.51 | -0.23 | -0.28 |
| PIT | OL_RUN | +0.02 | +0.22 | +0.12 | +0.10 |

## DAL @ SEA
Sim margin -7.0 (home-away) / total 35.9  |  Vegas +6.5 / 51.5  |  noise floor +/-0.08 margin, 0.40 total; interaction residual -1.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SEA | QB | -2.66 | -0.95 | -1.80 | +0.85 |
| DAL | DL_PASS | +2.08 | -1.19 | +0.45 | -1.64 |
| SEA | DL_RUN | +2.02 | -1.71 | +0.16 | -1.87 |
| SEA | OL_PASS | -1.93 | -0.04 | -0.98 | +0.95 |
| DAL | PASS_CATCHERS | -1.73 | -1.36 | -1.54 | +0.18 |
| SEA | DL_PASS | +1.62 | -0.11 | +0.75 | -0.87 |
| SEA | PASS_CATCHERS | -1.46 | -0.93 | -1.19 | +0.26 |
| DAL | OL_RUN | +1.14 | +0.96 | +1.05 | -0.09 |
| DAL | OL_PASS | +0.83 | +0.67 | +0.75 | -0.08 |
| DAL | COACH | +0.82 | -0.12 | +0.35 | -0.47 |
| DAL | DL_RUN | -0.77 | +0.15 | -0.31 | +0.46 |
| SEA | RB | -0.47 | +0.78 | +0.16 | +0.63 |
| DAL | QB | +0.45 | +0.05 | +0.25 | -0.20 |
| SEA | COACH | +0.39 | -0.32 | +0.03 | -0.36 |
| DAL | RB | +0.22 | +0.44 | +0.33 | +0.11 |
| SEA | OL_RUN | -0.21 | +0.02 | -0.09 | +0.11 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.75 | 1.06 |
| DL_PASS | 1.48 | 0.74 |
| PASS_CATCHERS | 1.33 | 0.93 |
| OL_PASS | 1.01 | 0.44 |
| DL_RUN | 0.81 | 0.59 |
| OL_RUN | 0.64 | 0.42 |
| RB | 0.44 | 0.44 |
| COACH | 0.42 | 0.44 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.11 | -0.30 |
| DL_PASS | +0.33 | -0.18 |
| DL_RUN | +0.07 | -0.17 |
| OL_PASS | +0.11 | +0.13 |
| OL_RUN | -0.05 | -0.01 |
| PASS_CATCHERS | -0.32 | -0.02 |
| QB | -0.32 | +0.04 |
| RB | +0.11 | +0.18 |
