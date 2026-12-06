# Sim attribution -- Week 10 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.67 (home field), total 43.3.

## WAS @ NYG
Sim margin -2.4 (home-away) / total 48.7  |  Vegas +1.5 / 40.5  |  noise floor +/-0.15 margin, 0.34 total; interaction residual +6.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| WAS | QB | +2.66 | +3.05 | +2.85 | +0.20 |
| WAS | PASS_CATCHERS | +2.18 | +2.04 | +2.11 | -0.07 |
| NYG | OL_PASS | -1.94 | -0.39 | -1.16 | +0.78 |
| NYG | DL_PASS | -1.04 | +0.07 | -0.48 | +0.56 |
| WAS | DL_PASS | +0.64 | +0.55 | +0.60 | -0.05 |
| WAS | RB | +0.52 | +0.43 | +0.48 | -0.04 |
| WAS | OL_PASS | -0.45 | -0.54 | -0.50 | -0.05 |
| WAS | OL_RUN | +0.42 | +0.00 | +0.21 | -0.21 |
| NYG | OL_RUN | -0.41 | +0.24 | -0.09 | +0.33 |
| NYG | PASS_CATCHERS | +0.41 | +2.07 | +1.24 | +0.83 |
| NYG | DL_RUN | +0.37 | -0.61 | -0.12 | -0.49 |
| NYG | COACH | -0.33 | -0.18 | -0.25 | +0.07 |
| NYG | QB | +0.27 | +3.21 | +1.74 | +1.47 |
| WAS | COACH | -0.24 | -0.65 | -0.44 | -0.21 |
| NYG | RB | -0.21 | +0.28 | +0.04 | +0.25 |
| WAS | DL_RUN | +0.17 | +0.33 | +0.25 | +0.08 |

## NE @ DET
Sim margin -3.4 (home-away) / total 43.7  |  Vegas +2.5 / 49.5  |  noise floor +/-0.14 margin, 0.48 total; interaction residual +1.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DET | QB | +3.11 | -0.43 | +1.34 | -1.77 |
| NE | PASS_CATCHERS | +2.10 | +1.15 | +1.62 | -0.48 |
| DET | OL_PASS | -1.47 | -0.27 | -0.87 | +0.60 |
| NE | RB | +1.24 | +0.92 | +1.08 | -0.16 |
| NE | OL_RUN | +0.90 | +0.74 | +0.82 | -0.08 |
| NE | DL_RUN | +0.67 | +0.33 | +0.50 | -0.17 |
| DET | COACH | -0.47 | -0.25 | -0.36 | +0.11 |
| DET | OL_RUN | -0.39 | -0.58 | -0.48 | -0.10 |
| NE | QB | +0.38 | +1.46 | +0.92 | +0.54 |
| DET | PASS_CATCHERS | +0.37 | -0.08 | +0.15 | -0.22 |
| DET | DL_RUN | +0.28 | -0.54 | -0.13 | -0.41 |
| NE | OL_PASS | -0.21 | -0.02 | -0.12 | +0.09 |
| DET | RB | +0.10 | +0.98 | +0.54 | +0.44 |
| NE | DL_PASS | +0.07 | -0.48 | -0.20 | -0.27 |
| NE | COACH | +0.01 | -0.46 | -0.22 | -0.23 |
| DET | DL_PASS | -0.00 | +0.13 | +0.06 | +0.07 |

## KC @ ATL
Sim margin -11.9 (home-away) / total 46.2  |  Vegas -3.0 / 47.5  |  noise floor +/-0.30 margin, 0.80 total; interaction residual -4.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| KC | QB | +3.95 | +0.35 | +2.15 | -1.80 |
| ATL | PASS_CATCHERS | -3.55 | -2.05 | -2.80 | +0.75 |
| ATL | QB | -2.51 | -1.55 | -2.03 | +0.48 |
| ATL | OL_PASS | +1.51 | -0.26 | +0.62 | -0.89 |
| KC | DL_PASS | -1.18 | +0.14 | -0.52 | +0.66 |
| KC | RB | +0.73 | +1.50 | +1.12 | +0.39 |
| KC | DL_RUN | -0.67 | -0.47 | -0.57 | +0.10 |
| ATL | DL_RUN | -0.57 | -0.16 | -0.36 | +0.21 |
| KC | OL_PASS | +0.56 | -0.87 | -0.15 | -0.72 |
| ATL | DL_PASS | +0.47 | -0.86 | -0.19 | -0.66 |
| ATL | RB | +0.41 | -1.01 | -0.30 | -0.71 |
| ATL | OL_RUN | -0.17 | -0.91 | -0.54 | -0.37 |
| ATL | COACH | +0.14 | -0.99 | -0.42 | -0.57 |
| KC | COACH | +0.11 | +0.37 | +0.24 | +0.13 |
| KC | PASS_CATCHERS | -0.08 | +0.41 | +0.17 | +0.24 |
| KC | OL_RUN | +0.03 | +0.21 | +0.12 | +0.09 |

## HOU @ CLE
Sim margin -7.9 (home-away) / total 44.3  |  Vegas -4.5 / 40.5  |  noise floor +/-0.27 margin, 0.23 total; interaction residual +1.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +4.27 | +1.22 | +2.74 | -1.52 |
| CLE | OL_PASS | -2.45 | -1.64 | -2.05 | +0.40 |
| HOU | OL_PASS | +1.67 | +0.76 | +1.22 | -0.45 |
| HOU | PASS_CATCHERS | +0.88 | +0.42 | +0.65 | -0.23 |
| HOU | OL_RUN | -0.81 | -0.57 | -0.69 | +0.12 |
| CLE | QB | -0.79 | +0.49 | -0.15 | +0.64 |
| HOU | DL_PASS | +0.72 | -0.48 | +0.12 | -0.60 |
| CLE | RB | +0.66 | +0.66 | +0.66 | -0.00 |
| CLE | COACH | +0.64 | -0.13 | +0.25 | -0.38 |
| CLE | DL_PASS | +0.62 | -0.25 | +0.19 | -0.43 |
| CLE | DL_RUN | -0.40 | +0.18 | -0.11 | +0.29 |
| HOU | RB | -0.38 | -0.12 | -0.25 | +0.13 |
| HOU | DL_RUN | +0.22 | +0.86 | +0.54 | +0.32 |
| CLE | OL_RUN | -0.08 | +0.26 | +0.09 | +0.17 |
| HOU | COACH | +0.07 | +0.06 | +0.07 | -0.00 |
| CLE | PASS_CATCHERS | -0.00 | +0.35 | +0.17 | +0.18 |

## MIN @ GB
Sim margin +10.2 (home-away) / total 47.2  |  Vegas +2.5 / 42.5  |  noise floor +/-0.67 margin, 0.05 total; interaction residual -4.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | QB | +4.78 | +2.82 | +3.80 | -0.98 |
| GB | PASS_CATCHERS | +3.13 | +2.76 | +2.94 | -0.19 |
| GB | OL_PASS | +2.29 | +0.98 | +1.64 | -0.66 |
| MIN | DL_PASS | +2.24 | -1.68 | +0.28 | -1.96 |
| MIN | PASS_CATCHERS | -2.19 | -1.50 | -1.84 | +0.35 |
| MIN | DL_RUN | -1.43 | +0.42 | -0.51 | +0.93 |
| MIN | OL_PASS | -1.08 | -0.97 | -1.02 | +0.06 |
| GB | RB | +0.60 | +0.20 | +0.40 | -0.20 |
| GB | OL_RUN | -0.46 | -0.58 | -0.52 | -0.06 |
| MIN | OL_RUN | -0.42 | -0.40 | -0.41 | +0.01 |
| MIN | RB | -0.34 | -0.23 | -0.29 | +0.05 |
| MIN | COACH | -0.26 | -0.19 | -0.22 | +0.04 |
| MIN | QB | +0.20 | -0.09 | +0.05 | -0.14 |
| GB | COACH | +0.19 | +0.62 | +0.41 | +0.21 |
| GB | DL_RUN | +0.15 | -0.24 | -0.04 | -0.19 |
| GB | DL_PASS | -0.13 | -0.06 | -0.09 | +0.03 |

## MIA @ IND
Sim margin -1.0 (home-away) / total 39.7  |  Vegas +3.5 / 38.5  |  noise floor +/-0.21 margin, 0.19 total; interaction residual +2.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | QB | -4.73 | -3.18 | -3.95 | +0.77 |
| IND | QB | -3.96 | -1.72 | -2.84 | +1.12 |
| IND | PASS_CATCHERS | -2.17 | -0.36 | -1.27 | +0.91 |
| IND | OL_PASS | -1.33 | -0.18 | -0.76 | +0.58 |
| MIA | PASS_CATCHERS | +1.18 | +1.36 | +1.27 | +0.09 |
| IND | DL_RUN | -1.10 | +0.77 | -0.16 | +0.93 |
| MIA | OL_PASS | -1.00 | -0.74 | -0.87 | +0.13 |
| IND | OL_RUN | +1.00 | +0.57 | +0.79 | -0.21 |
| MIA | RB | -0.65 | +0.16 | -0.25 | +0.40 |
| MIA | DL_RUN | -0.27 | +0.23 | -0.02 | +0.25 |
| MIA | COACH | +0.21 | -0.82 | -0.31 | -0.52 |
| MIA | OL_RUN | -0.18 | +0.22 | +0.02 | +0.20 |
| MIA | DL_PASS | +0.17 | +0.52 | +0.34 | +0.17 |
| IND | RB | -0.15 | +0.28 | +0.07 | +0.22 |
| IND | COACH | +0.08 | -0.14 | -0.03 | -0.11 |
| IND | DL_PASS | -0.01 | -0.30 | -0.16 | -0.15 |

## CAR @ NO
Sim margin +4.1 (home-away) / total 37.2  |  Vegas +2.5 / 48.5  |  noise floor +/-0.41 margin, 0.80 total; interaction residual +3.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CAR | QB | -3.84 | -1.66 | -2.75 | +1.09 |
| NO | QB | -3.23 | -1.43 | -2.33 | +0.90 |
| CAR | DL_PASS | -2.00 | +0.35 | -0.83 | +1.17 |
| NO | DL_RUN | -1.17 | +0.44 | -0.36 | +0.81 |
| CAR | DL_RUN | +1.10 | -0.77 | +0.16 | -0.94 |
| CAR | OL_PASS | -1.01 | -0.71 | -0.86 | +0.15 |
| CAR | PASS_CATCHERS | -0.94 | -1.43 | -1.19 | -0.25 |
| NO | COACH | -0.86 | -0.19 | -0.52 | +0.34 |
| NO | PASS_CATCHERS | -0.62 | -0.74 | -0.68 | -0.06 |
| NO | RB | -0.49 | -0.47 | -0.48 | +0.01 |
| NO | DL_PASS | +0.44 | -1.13 | -0.35 | -0.79 |
| CAR | RB | +0.43 | +0.03 | +0.23 | -0.20 |
| CAR | OL_RUN | -0.32 | -0.49 | -0.41 | -0.09 |
| NO | OL_PASS | +0.22 | -0.10 | +0.06 | -0.16 |
| CAR | COACH | +0.22 | -0.12 | +0.05 | -0.17 |
| NO | OL_RUN | -0.12 | -0.17 | -0.15 | -0.03 |

## LA @ ARI
Sim margin -5.7 (home-away) / total 42.6  |  Vegas -9.5 / 39.5  |  noise floor +/-0.55 margin, 0.03 total; interaction residual +1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LA | OL_PASS | +1.98 | +0.60 | +1.29 | -0.69 |
| ARI | QB | -1.65 | -0.63 | -1.14 | +0.51 |
| LA | DL_RUN | +1.58 | -0.53 | +0.53 | -1.06 |
| LA | OL_RUN | +1.47 | +0.73 | +1.10 | -0.37 |
| LA | DL_PASS | -0.95 | +0.13 | -0.41 | +0.54 |
| ARI | OL_PASS | -0.72 | -0.31 | -0.52 | +0.21 |
| LA | QB | -0.65 | -1.51 | -1.08 | -0.43 |
| ARI | DL_RUN | -0.63 | +0.46 | -0.08 | +0.54 |
| ARI | DL_PASS | -0.62 | +0.20 | -0.21 | +0.41 |
| LA | PASS_CATCHERS | +0.52 | +1.12 | +0.82 | +0.30 |
| LA | RB | +0.34 | +0.47 | +0.40 | +0.07 |
| LA | COACH | -0.26 | +0.06 | -0.10 | +0.16 |
| ARI | OL_RUN | -0.19 | -0.59 | -0.39 | -0.20 |
| ARI | PASS_CATCHERS | -0.09 | +0.68 | +0.29 | +0.38 |
| ARI | RB | +0.06 | +0.27 | +0.17 | +0.11 |
| ARI | COACH | +0.02 | +0.25 | +0.13 | +0.11 |

## SEA @ LV
Sim margin -4.6 (home-away) / total 43.5  |  Vegas -6.5 / 40.5  |  noise floor +/-0.13 margin, 0.05 total; interaction residual +1.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LV | DL_RUN | -2.99 | +1.79 | -0.60 | +2.39 |
| SEA | PASS_CATCHERS | -2.17 | -1.77 | -1.97 | +0.20 |
| LV | QB | -1.82 | -0.17 | -1.00 | +0.83 |
| LV | OL_PASS | +1.69 | +1.13 | +1.41 | -0.28 |
| LV | DL_PASS | -1.45 | +0.44 | -0.50 | +0.95 |
| SEA | DL_RUN | +1.05 | -0.96 | +0.05 | -1.00 |
| SEA | QB | +0.94 | -0.03 | +0.46 | -0.49 |
| SEA | OL_PASS | +0.89 | +0.01 | +0.45 | -0.44 |
| LV | OL_RUN | -0.88 | -0.38 | -0.63 | +0.25 |
| SEA | RB | -0.61 | +0.53 | -0.04 | +0.57 |
| SEA | OL_RUN | +0.53 | +0.46 | +0.49 | -0.03 |
| SEA | COACH | +0.50 | -0.48 | +0.01 | -0.49 |
| SEA | DL_PASS | +0.43 | +0.23 | +0.33 | -0.10 |
| LV | RB | +0.30 | -0.11 | +0.09 | -0.21 |
| LV | PASS_CATCHERS | -0.22 | -0.60 | -0.41 | -0.19 |
| LV | COACH | +0.07 | -0.69 | -0.31 | -0.38 |

## SF @ DAL
Sim margin -4.8 (home-away) / total 42.6  |  Vegas -4.5 / 55.5  |  noise floor +/-0.01 margin, 0.37 total; interaction residual -1.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +4.03 | +1.55 | +2.79 | -1.24 |
| DAL | PASS_CATCHERS | -1.66 | -2.74 | -2.20 | -0.54 |
| SF | OL_RUN | +1.41 | +0.26 | +0.84 | -0.57 |
| DAL | QB | +1.28 | +0.30 | +0.79 | -0.49 |
| SF | DL_PASS | -1.08 | +0.66 | -0.21 | +0.87 |
| SF | DL_RUN | +0.97 | -0.85 | +0.06 | -0.91 |
| DAL | DL_PASS | +0.94 | -0.46 | +0.24 | -0.70 |
| SF | PASS_CATCHERS | -0.89 | -0.19 | -0.54 | +0.35 |
| DAL | OL_PASS | +0.80 | -0.54 | +0.13 | -0.67 |
| DAL | OL_RUN | +0.43 | +0.27 | +0.35 | -0.08 |
| SF | COACH | +0.40 | -0.43 | -0.01 | -0.41 |
| SF | OL_PASS | +0.37 | -0.29 | +0.04 | -0.33 |
| DAL | RB | +0.15 | -0.44 | -0.14 | -0.29 |
| DAL | COACH | +0.15 | -0.27 | -0.06 | -0.21 |
| DAL | DL_RUN | +0.03 | -0.52 | -0.24 | -0.28 |
| SF | RB | +0.02 | -0.42 | -0.20 | -0.22 |

## PIT @ CIN
Sim margin +13.1 (home-away) / total 43.4  |  Vegas +3.5 / 49.5  |  noise floor +/-0.44 margin, 0.40 total; interaction residual +4.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +7.36 | +1.39 | +4.37 | -2.99 |
| PIT | QB | -3.25 | -1.90 | -2.58 | +0.68 |
| PIT | DL_RUN | +2.67 | -2.49 | +0.09 | -2.58 |
| CIN | PASS_CATCHERS | +1.80 | +1.16 | +1.48 | -0.32 |
| PIT | OL_RUN | +1.04 | -0.55 | +0.25 | -0.79 |
| CIN | COACH | +0.85 | +0.50 | +0.68 | -0.17 |
| PIT | PASS_CATCHERS | -0.69 | -0.93 | -0.81 | -0.12 |
| PIT | DL_PASS | +0.67 | -0.31 | +0.18 | -0.49 |
| PIT | RB | +0.66 | +0.21 | +0.43 | -0.23 |
| CIN | OL_RUN | -0.25 | -0.44 | -0.35 | -0.09 |
| PIT | OL_PASS | +0.22 | -0.65 | -0.21 | -0.43 |
| CIN | DL_RUN | -0.15 | -0.82 | -0.49 | -0.33 |
| CIN | OL_PASS | -0.14 | -0.10 | -0.12 | +0.02 |
| CIN | RB | +0.11 | -0.26 | -0.08 | -0.19 |
| CIN | DL_PASS | -0.09 | +0.28 | +0.10 | +0.18 |
| PIT | COACH | +0.06 | -0.25 | -0.10 | -0.15 |

## LAC @ BAL
Sim margin +5.3 (home-away) / total 38.5  |  Vegas +4.5 / 38.5  |  noise floor +/-0.13 margin, 0.33 total; interaction residual +3.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LAC | QB | -2.44 | -0.73 | -1.59 | +0.86 |
| LAC | DL_PASS | -2.42 | +1.49 | -0.47 | +1.96 |
| BAL | QB | -1.69 | -1.50 | -1.59 | +0.09 |
| BAL | PASS_CATCHERS | -1.62 | -1.03 | -1.32 | +0.29 |
| BAL | DL_PASS | -1.43 | +0.20 | -0.61 | +0.81 |
| BAL | OL_RUN | -1.16 | -0.98 | -1.07 | +0.09 |
| LAC | PASS_CATCHERS | -0.96 | -1.21 | -1.09 | -0.13 |
| LAC | OL_PASS | -0.72 | -0.27 | -0.50 | +0.22 |
| LAC | DL_RUN | -0.62 | +0.21 | -0.21 | +0.42 |
| LAC | OL_RUN | +0.46 | -0.46 | -0.00 | -0.46 |
| LAC | RB | -0.38 | +0.08 | -0.15 | +0.23 |
| BAL | COACH | -0.31 | -0.78 | -0.55 | -0.23 |
| BAL | RB | +0.28 | +0.02 | +0.15 | -0.13 |
| BAL | OL_PASS | -0.21 | -0.78 | -0.49 | -0.28 |
| BAL | DL_RUN | +0.17 | -0.25 | -0.04 | -0.21 |
| LAC | COACH | +0.10 | -0.49 | -0.19 | -0.29 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.66 | 1.35 |
| PASS_CATCHERS | 1.27 | 1.17 |
| OL_PASS | 1.04 | 0.55 |
| DL_PASS | 0.83 | 0.47 |
| DL_RUN | 0.81 | 0.63 |
| OL_RUN | 0.56 | 0.46 |
| RB | 0.41 | 0.42 |
| COACH | 0.27 | 0.39 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.05 | -0.24 |
| DL_PASS | -0.21 | -0.03 |
| DL_RUN | -0.02 | -0.13 |
| OL_PASS | -0.02 | -0.26 |
| OL_RUN | +0.08 | -0.13 |
| PASS_CATCHERS | -0.22 | -0.05 |
| QB | +0.11 | -0.03 |
| RB | +0.14 | +0.17 |
