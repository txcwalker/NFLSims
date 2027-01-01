# Sim attribution -- Week 17 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin +0.52 (home field), total 43.6.

## BAL @ CIN
Sim margin +5.7 (home-away) / total 42.3  |  Vegas +nan / nan  |  noise floor +/-0.28 margin, 0.05 total; interaction residual -2.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +3.81 | +2.03 | +2.92 | -0.89 |
| BAL | OL_RUN | -1.58 | -0.74 | -1.16 | +0.42 |
| CIN | OL_PASS | +1.46 | +0.50 | +0.98 | -0.48 |
| BAL | QB | -1.26 | -1.76 | -1.51 | -0.25 |
| CIN | COACH | +0.95 | +0.91 | +0.93 | -0.02 |
| CIN | OL_RUN | +0.93 | +0.32 | +0.62 | -0.31 |
| BAL | DL_RUN | +0.90 | -0.39 | +0.26 | -0.65 |
| CIN | DL_PASS | -0.78 | -0.01 | -0.40 | +0.39 |
| BAL | DL_PASS | +0.68 | -0.42 | +0.13 | -0.55 |
| CIN | PASS_CATCHERS | -0.66 | -1.29 | -0.97 | -0.32 |
| CIN | DL_RUN | -0.47 | +0.83 | +0.18 | +0.65 |
| BAL | OL_PASS | -0.45 | -0.00 | -0.23 | +0.23 |
| BAL | PASS_CATCHERS | -0.38 | +0.76 | +0.19 | +0.57 |
| CIN | RB | +0.33 | -0.30 | +0.02 | -0.32 |
| BAL | RB | +0.13 | +0.07 | +0.10 | -0.03 |
| BAL | COACH | -0.05 | -0.71 | -0.38 | -0.33 |

## NO @ ATL
Sim margin -4.1 (home-away) / total 41.3  |  Vegas +nan / nan  |  noise floor +/-0.12 margin, 0.45 total; interaction residual +0.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ATL | QB | -3.81 | -1.14 | -2.48 | +1.33 |
| NO | DL_RUN | -2.31 | +1.52 | -0.39 | +1.92 |
| ATL | PASS_CATCHERS | -1.89 | -0.63 | -1.26 | +0.63 |
| ATL | OL_RUN | -1.85 | -0.27 | -1.06 | +0.79 |
| ATL | DL_PASS | -1.42 | +0.59 | -0.42 | +1.01 |
| NO | PASS_CATCHERS | -0.55 | +0.01 | -0.27 | +0.28 |
| NO | DL_PASS | +0.48 | -0.35 | +0.06 | -0.42 |
| NO | RB | -0.47 | +0.31 | -0.08 | +0.39 |
| ATL | COACH | +0.40 | -0.14 | +0.13 | -0.27 |
| NO | OL_PASS | -0.28 | -0.27 | -0.27 | +0.01 |
| ATL | DL_RUN | +0.21 | +0.09 | +0.15 | -0.06 |
| NO | OL_RUN | +0.20 | +0.20 | +0.20 | -0.00 |
| NO | COACH | -0.14 | +0.28 | +0.07 | +0.21 |
| NO | QB | -0.09 | +0.70 | +0.31 | +0.39 |
| ATL | OL_PASS | +0.08 | +0.78 | +0.43 | +0.35 |
| ATL | RB | -0.03 | +0.32 | +0.15 | +0.17 |

## SEA @ CAR
Sim margin -4.0 (home-away) / total 43.0  |  Vegas +nan / nan  |  noise floor +/-0.19 margin, 0.76 total; interaction residual +1.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SEA | QB | +2.43 | +0.55 | +1.49 | -0.94 |
| CAR | QB | -1.68 | -2.38 | -2.03 | -0.35 |
| CAR | DL_PASS | -1.36 | -0.12 | -0.74 | +0.62 |
| SEA | DL_PASS | +0.90 | -1.45 | -0.28 | -1.17 |
| SEA | OL_PASS | +0.76 | -1.01 | -0.12 | -0.89 |
| CAR | OL_RUN | +0.72 | +0.20 | +0.46 | -0.26 |
| SEA | RB | -0.39 | -0.89 | -0.64 | -0.25 |
| CAR | OL_PASS | +0.38 | -1.11 | -0.37 | -0.74 |
| SEA | DL_RUN | +0.37 | -0.77 | -0.20 | -0.57 |
| CAR | PASS_CATCHERS | +0.31 | +0.99 | +0.65 | +0.34 |
| SEA | PASS_CATCHERS | -0.25 | -2.00 | -1.12 | -0.88 |
| SEA | OL_RUN | +0.12 | -0.87 | -0.38 | -0.50 |
| CAR | DL_RUN | -0.09 | -0.28 | -0.18 | -0.10 |
| CAR | RB | +0.08 | -0.70 | -0.31 | -0.39 |
| CAR | COACH | +0.01 | -1.38 | -0.69 | -0.69 |
| SEA | COACH | -0.00 | -1.76 | -0.88 | -0.88 |

## IND @ CLE
Sim margin +11.5 (home-away) / total 41.7  |  Vegas +nan / nan  |  noise floor +/-0.23 margin, 0.17 total; interaction residual -7.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -5.84 | -0.38 | -3.11 | +2.73 |
| IND | PASS_CATCHERS | -4.81 | -2.09 | -3.45 | +1.36 |
| IND | DL_RUN | -3.37 | +2.18 | -0.59 | +2.78 |
| CLE | QB | +2.19 | +1.39 | +1.79 | -0.40 |
| CLE | OL_PASS | -1.10 | -0.29 | -0.69 | +0.40 |
| CLE | DL_PASS | +1.07 | -0.61 | +0.23 | -0.84 |
| CLE | RB | +0.96 | +0.53 | +0.74 | -0.21 |
| CLE | DL_RUN | +0.66 | +0.21 | +0.43 | -0.23 |
| IND | OL_PASS | +0.53 | +0.87 | +0.70 | +0.17 |
| CLE | COACH | +0.51 | -0.27 | +0.12 | -0.39 |
| IND | COACH | +0.50 | +0.06 | +0.28 | -0.22 |
| IND | DL_PASS | -0.50 | +0.39 | -0.05 | +0.45 |
| CLE | OL_RUN | +0.31 | +0.43 | +0.37 | +0.06 |
| IND | OL_RUN | +0.15 | +0.14 | +0.15 | -0.00 |
| CLE | PASS_CATCHERS | +0.13 | -0.01 | +0.06 | -0.07 |
| IND | RB | -0.06 | +0.78 | +0.36 | +0.42 |

## NYG @ DAL
Sim margin +4.5 (home-away) / total 44.2  |  Vegas +nan / nan  |  noise floor +/-0.28 margin, 0.24 total; interaction residual +4.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NYG | QB | -4.68 | +0.03 | -2.33 | +2.35 |
| DAL | DL_RUN | -3.43 | +1.91 | -0.76 | +2.67 |
| DAL | QB | +3.20 | +0.54 | +1.87 | -1.33 |
| NYG | PASS_CATCHERS | -1.99 | -0.13 | -1.06 | +0.93 |
| NYG | DL_PASS | +1.63 | -0.50 | +0.57 | -1.07 |
| DAL | OL_PASS | -0.93 | -0.46 | -0.70 | +0.24 |
| DAL | PASS_CATCHERS | -0.88 | -0.84 | -0.86 | +0.02 |
| NYG | COACH | +0.87 | -0.10 | +0.39 | -0.49 |
| DAL | DL_PASS | -0.70 | +0.06 | -0.32 | +0.38 |
| NYG | DL_RUN | +0.50 | -0.08 | +0.21 | -0.29 |
| NYG | OL_RUN | +0.46 | +0.59 | +0.52 | +0.06 |
| DAL | OL_RUN | +0.43 | +0.33 | +0.38 | -0.05 |
| NYG | OL_PASS | +0.41 | -0.13 | +0.14 | -0.27 |
| NYG | RB | +0.31 | +0.00 | +0.16 | -0.15 |
| DAL | RB | -0.14 | -0.12 | -0.13 | +0.01 |
| DAL | COACH | -0.09 | +0.22 | +0.06 | +0.16 |

## WAS @ JAX
Sim margin -9.9 (home-away) / total 44.8  |  Vegas +nan / nan  |  noise floor +/-0.10 margin, 0.06 total; interaction residual +3.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| JAX | QB | -5.50 | -0.83 | -3.17 | +2.33 |
| WAS | OL_RUN | +2.42 | +1.95 | +2.19 | -0.24 |
| JAX | PASS_CATCHERS | -2.14 | -0.77 | -1.46 | +0.68 |
| WAS | QB | +1.63 | +1.55 | +1.59 | -0.04 |
| WAS | PASS_CATCHERS | +1.58 | +1.65 | +1.61 | +0.04 |
| JAX | DL_RUN | +1.20 | -1.24 | -0.02 | -1.22 |
| JAX | DL_PASS | -1.08 | +1.18 | +0.05 | +1.13 |
| WAS | DL_PASS | -0.85 | -0.08 | -0.46 | +0.39 |
| JAX | OL_RUN | -0.81 | +0.00 | -0.40 | +0.40 |
| WAS | DL_RUN | +0.70 | -0.49 | +0.11 | -0.60 |
| JAX | OL_PASS | +0.47 | -0.08 | +0.20 | -0.27 |
| WAS | RB | +0.41 | +0.05 | +0.23 | -0.18 |
| WAS | COACH | -0.13 | -0.72 | -0.42 | -0.29 |
| WAS | OL_PASS | -0.08 | +0.37 | +0.15 | +0.22 |
| JAX | RB | +0.01 | +0.40 | +0.21 | +0.20 |
| JAX | COACH | +0.01 | -0.06 | -0.03 | -0.03 |

## KC @ LAC
Sim margin -0.7 (home-away) / total 39.5  |  Vegas +nan / nan  |  noise floor +/-0.14 margin, 0.29 total; interaction residual -2.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| KC | PASS_CATCHERS | -2.20 | -1.34 | -1.77 | +0.43 |
| KC | DL_PASS | +1.65 | -0.95 | +0.35 | -1.30 |
| LAC | OL_PASS | -1.28 | +0.00 | -0.64 | +0.64 |
| LAC | QB | +1.18 | +0.05 | +0.61 | -0.57 |
| LAC | DL_RUN | +1.00 | -0.78 | +0.11 | -0.89 |
| LAC | RB | -0.58 | -0.22 | -0.40 | +0.18 |
| KC | RB | +0.53 | +0.24 | +0.38 | -0.14 |
| KC | DL_RUN | -0.49 | +0.70 | +0.11 | +0.59 |
| KC | QB | -0.43 | -1.65 | -1.04 | -0.61 |
| KC | OL_PASS | +0.17 | -0.27 | -0.05 | -0.22 |
| LAC | PASS_CATCHERS | -0.17 | -0.92 | -0.54 | -0.38 |
| LAC | COACH | +0.10 | -0.07 | +0.02 | -0.08 |
| KC | OL_RUN | -0.06 | -0.41 | -0.24 | -0.17 |
| KC | COACH | +0.04 | +0.98 | +0.51 | +0.47 |
| LAC | DL_PASS | +0.03 | -0.34 | -0.16 | -0.18 |
| LAC | OL_RUN | -0.01 | +0.02 | +0.01 | +0.01 |

## BUF @ MIA
Sim margin -14.0 (home-away) / total 46.1  |  Vegas +nan / nan  |  noise floor +/-0.35 margin, 0.45 total; interaction residual -1.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BUF | QB | +4.41 | +1.68 | +3.04 | -1.37 |
| MIA | QB | -3.97 | -1.49 | -2.73 | +1.24 |
| BUF | OL_RUN | +1.85 | +0.75 | +1.30 | -0.55 |
| MIA | OL_PASS | -1.43 | -0.46 | -0.94 | +0.49 |
| MIA | PASS_CATCHERS | -1.41 | -0.24 | -0.83 | +0.58 |
| BUF | DL_PASS | -1.35 | +0.01 | -0.67 | +0.68 |
| BUF | OL_PASS | +1.24 | +0.29 | +0.76 | -0.48 |
| MIA | OL_RUN | -0.79 | -0.41 | -0.60 | +0.19 |
| BUF | PASS_CATCHERS | +0.79 | +0.75 | +0.77 | -0.02 |
| BUF | DL_RUN | -0.76 | +0.10 | -0.33 | +0.43 |
| MIA | COACH | +0.53 | -0.94 | -0.20 | -0.74 |
| BUF | COACH | -0.25 | +0.19 | -0.03 | +0.22 |
| BUF | RB | +0.24 | +0.07 | +0.15 | -0.09 |
| MIA | DL_RUN | +0.24 | -0.46 | -0.11 | -0.35 |
| MIA | RB | +0.22 | +0.10 | +0.16 | -0.06 |
| MIA | DL_PASS | -0.09 | -0.27 | -0.18 | -0.09 |

## DEN @ NE
Sim margin -12.8 (home-away) / total 43.2  |  Vegas +nan / nan  |  noise floor +/-0.63 margin, 0.25 total; interaction residual -7.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NE | OL_PASS | -2.45 | -1.60 | -2.03 | +0.43 |
| NE | QB | -2.10 | -0.97 | -1.54 | +0.56 |
| DEN | DL_PASS | +1.46 | -1.80 | -0.17 | -1.63 |
| DEN | OL_PASS | +1.31 | +0.40 | +0.85 | -0.46 |
| DEN | OL_RUN | -0.75 | -0.50 | -0.62 | +0.13 |
| NE | PASS_CATCHERS | +0.63 | -0.08 | +0.28 | -0.36 |
| NE | COACH | +0.63 | -0.75 | -0.06 | -0.69 |
| NE | DL_PASS | -0.53 | +0.07 | -0.23 | +0.30 |
| NE | RB | +0.36 | -0.29 | +0.04 | -0.33 |
| DEN | DL_RUN | +0.34 | -0.31 | +0.02 | -0.33 |
| DEN | PASS_CATCHERS | +0.30 | +0.27 | +0.29 | -0.02 |
| DEN | COACH | +0.29 | -0.39 | -0.05 | -0.34 |
| DEN | RB | -0.23 | +0.05 | -0.09 | +0.14 |
| NE | DL_RUN | -0.13 | +0.03 | -0.05 | +0.08 |
| NE | OL_RUN | +0.08 | -0.19 | -0.06 | -0.13 |
| DEN | QB | -0.07 | +0.69 | +0.31 | +0.38 |

## MIN @ NYJ
Sim margin +2.8 (home-away) / total 41.2  |  Vegas +nan / nan  |  noise floor +/-0.20 margin, 0.77 total; interaction residual -0.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIN | DL_PASS | +1.73 | -0.44 | +0.65 | -1.09 |
| NYJ | PASS_CATCHERS | +1.53 | -0.24 | +0.64 | -0.89 |
| MIN | QB | +1.47 | -0.45 | +0.51 | -0.96 |
| MIN | DL_RUN | -1.27 | +0.75 | -0.26 | +1.01 |
| NYJ | DL_PASS | +1.10 | -1.14 | -0.02 | -1.12 |
| NYJ | DL_RUN | +1.09 | -1.01 | +0.04 | -1.05 |
| NYJ | QB | +0.95 | +0.15 | +0.55 | -0.40 |
| NYJ | OL_RUN | -0.37 | -0.54 | -0.45 | -0.09 |
| MIN | COACH | +0.26 | -0.25 | +0.00 | -0.26 |
| MIN | OL_PASS | -0.21 | -0.57 | -0.39 | -0.18 |
| MIN | PASS_CATCHERS | -0.13 | -1.37 | -0.75 | -0.62 |
| NYJ | RB | +0.12 | -0.11 | +0.00 | -0.12 |
| MIN | OL_RUN | +0.12 | -0.38 | -0.13 | -0.25 |
| NYJ | OL_PASS | -0.10 | -0.38 | -0.24 | -0.14 |
| NYJ | COACH | +0.09 | -1.06 | -0.49 | -0.57 |
| MIN | RB | +0.08 | -0.14 | -0.03 | -0.11 |

## LA @ TB
Sim margin +2.6 (home-away) / total 41.3  |  Vegas +nan / nan  |  noise floor +/-0.45 margin, 0.39 total; interaction residual +2.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| TB | PASS_CATCHERS | -1.93 | -1.95 | -1.94 | -0.01 |
| TB | QB | +1.65 | +1.86 | +1.75 | +0.11 |
| LA | OL_RUN | +1.60 | +1.64 | +1.62 | +0.02 |
| TB | DL_RUN | +1.59 | -1.40 | +0.10 | -1.50 |
| LA | DL_PASS | -1.18 | +0.61 | -0.28 | +0.89 |
| LA | PASS_CATCHERS | -1.15 | -1.51 | -1.33 | -0.18 |
| TB | DL_PASS | -0.92 | -0.14 | -0.53 | +0.39 |
| TB | OL_RUN | -0.63 | +0.27 | -0.18 | +0.45 |
| LA | OL_PASS | +0.62 | +0.53 | +0.57 | -0.04 |
| LA | DL_RUN | -0.35 | -0.20 | -0.27 | +0.08 |
| TB | COACH | -0.32 | -0.53 | -0.42 | -0.10 |
| LA | QB | -0.19 | -0.56 | -0.38 | -0.18 |
| TB | RB | -0.16 | +0.18 | +0.01 | +0.17 |
| LA | COACH | +0.14 | -0.02 | +0.06 | -0.08 |
| LA | RB | +0.11 | +0.14 | +0.12 | +0.01 |
| TB | OL_PASS | -0.10 | +0.51 | +0.21 | +0.31 |

## PIT @ TEN
Sim margin +1.6 (home-away) / total 46.0  |  Vegas +nan / nan  |  noise floor +/-0.07 margin, 1.18 total; interaction residual +0.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PIT | DL_PASS | -2.01 | +1.52 | -0.25 | +1.77 |
| PIT | OL_RUN | -1.29 | -0.36 | -0.82 | +0.46 |
| PIT | DL_RUN | +1.22 | -0.43 | +0.40 | -0.83 |
| PIT | OL_PASS | +1.19 | +1.22 | +1.21 | +0.01 |
| PIT | QB | +1.18 | +2.75 | +1.96 | +0.78 |
| TEN | PASS_CATCHERS | +0.88 | +1.21 | +1.04 | +0.17 |
| PIT | PASS_CATCHERS | -0.65 | +0.19 | -0.23 | +0.42 |
| TEN | DL_PASS | -0.56 | +0.61 | +0.02 | +0.59 |
| TEN | DL_RUN | -0.43 | +0.54 | +0.05 | +0.49 |
| PIT | COACH | -0.31 | +0.03 | -0.14 | +0.17 |
| TEN | COACH | -0.26 | -0.09 | -0.18 | +0.08 |
| TEN | OL_RUN | +0.24 | +0.29 | +0.27 | +0.03 |
| TEN | QB | +0.20 | +0.98 | +0.59 | +0.39 |
| TEN | OL_PASS | -0.16 | +0.19 | +0.02 | +0.17 |
| PIT | RB | +0.11 | +0.18 | +0.15 | +0.04 |
| TEN | RB | -0.02 | +0.27 | +0.12 | +0.15 |

## LV @ ARI
Sim margin +3.3 (home-away) / total 41.2  |  Vegas +nan / nan  |  noise floor +/-0.56 margin, 0.36 total; interaction residual +2.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LV | QB | -2.01 | -0.50 | -1.26 | +0.75 |
| ARI | QB | -1.71 | -1.27 | -1.49 | +0.22 |
| LV | PASS_CATCHERS | -1.50 | -2.15 | -1.82 | -0.33 |
| LV | OL_PASS | -1.34 | -0.54 | -0.94 | +0.40 |
| ARI | DL_PASS | -1.31 | +0.04 | -0.64 | +0.68 |
| ARI | DL_RUN | +0.62 | -0.66 | -0.02 | -0.64 |
| ARI | RB | -0.62 | -0.72 | -0.67 | -0.05 |
| LV | DL_RUN | +0.56 | -0.83 | -0.13 | -0.69 |
| LV | OL_RUN | +0.30 | -0.12 | +0.09 | -0.21 |
| LV | RB | +0.25 | +0.56 | +0.40 | +0.15 |
| ARI | OL_RUN | -0.12 | -0.30 | -0.21 | -0.09 |
| ARI | COACH | -0.09 | -0.95 | -0.52 | -0.43 |
| LV | COACH | +0.08 | -0.73 | -0.33 | -0.41 |
| ARI | PASS_CATCHERS | -0.07 | +2.01 | +0.97 | +1.04 |
| LV | DL_PASS | +0.06 | -0.03 | +0.02 | -0.04 |
| ARI | OL_PASS | -0.02 | -0.64 | -0.33 | -0.31 |

## DET @ CHI
Sim margin -0.0 (home-away) / total 44.2  |  Vegas +nan / nan  |  noise floor +/-0.05 margin, 0.23 total; interaction residual -0.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DET | QB | +2.66 | -0.81 | +0.93 | -1.74 |
| CHI | QB | +2.24 | +2.78 | +2.51 | +0.27 |
| CHI | DL_RUN | +0.72 | -0.47 | +0.12 | -0.60 |
| DET | DL_RUN | +0.69 | -0.59 | +0.05 | -0.64 |
| DET | OL_RUN | -0.66 | -0.16 | -0.41 | +0.25 |
| CHI | DL_PASS | +0.66 | -0.39 | +0.14 | -0.53 |
| CHI | PASS_CATCHERS | +0.52 | +0.48 | +0.50 | -0.02 |
| DET | RB | +0.48 | -0.42 | +0.03 | -0.45 |
| DET | PASS_CATCHERS | +0.40 | -0.04 | +0.18 | -0.22 |
| DET | DL_PASS | -0.37 | +0.48 | +0.06 | +0.43 |
| CHI | RB | +0.34 | +0.35 | +0.34 | +0.01 |
| DET | OL_PASS | +0.24 | -0.67 | -0.21 | -0.45 |
| CHI | COACH | -0.21 | +0.13 | -0.04 | +0.17 |
| CHI | OL_PASS | -0.20 | -0.12 | -0.16 | +0.04 |
| DET | COACH | +0.13 | -0.11 | +0.01 | -0.12 |
| CHI | OL_RUN | -0.11 | +0.14 | +0.01 | +0.13 |

## PHI @ SF
Sim margin +10.8 (home-away) / total 42.7  |  Vegas +nan / nan  |  noise floor +/-0.22 margin, 0.15 total; interaction residual +1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +3.55 | +0.99 | +2.27 | -1.28 |
| PHI | QB | -2.67 | -1.14 | -1.91 | +0.76 |
| PHI | OL_PASS | -1.25 | -0.49 | -0.87 | +0.38 |
| PHI | PASS_CATCHERS | -1.00 | -0.01 | -0.50 | +0.49 |
| PHI | DL_RUN | -0.78 | +0.62 | -0.08 | +0.70 |
| SF | RB | +0.73 | +1.04 | +0.89 | +0.16 |
| SF | OL_RUN | -0.68 | -0.56 | -0.62 | +0.06 |
| SF | DL_PASS | -0.58 | +0.46 | -0.06 | +0.52 |
| SF | PASS_CATCHERS | -0.45 | -0.24 | -0.35 | +0.10 |
| PHI | RB | -0.44 | -0.61 | -0.52 | -0.08 |
| SF | DL_RUN | -0.35 | +0.88 | +0.27 | +0.61 |
| PHI | DL_PASS | +0.31 | +0.32 | +0.31 | +0.00 |
| SF | OL_PASS | +0.21 | +0.07 | +0.14 | -0.07 |
| PHI | COACH | -0.20 | -0.50 | -0.35 | -0.15 |
| PHI | OL_RUN | +0.12 | -0.08 | +0.02 | -0.10 |
| SF | COACH | +0.12 | +0.62 | +0.37 | +0.25 |

## HOU @ GB
Sim margin +6.1 (home-away) / total 44.2  |  Vegas +nan / nan  |  noise floor +/-0.49 margin, 0.06 total; interaction residual -6.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | QB | +2.33 | +1.05 | +1.69 | -0.64 |
| GB | DL_PASS | +2.07 | -1.23 | +0.42 | -1.65 |
| GB | PASS_CATCHERS | +2.01 | +1.13 | +1.57 | -0.44 |
| GB | OL_PASS | +1.31 | +0.84 | +1.07 | -0.24 |
| HOU | QB | -1.23 | -0.67 | -0.95 | +0.28 |
| HOU | OL_RUN | -1.07 | -0.63 | -0.85 | +0.22 |
| HOU | DL_RUN | -1.00 | +0.92 | -0.04 | +0.96 |
| HOU | PASS_CATCHERS | -0.83 | -0.60 | -0.71 | +0.12 |
| GB | OL_RUN | +0.64 | +0.08 | +0.36 | -0.28 |
| HOU | OL_PASS | +0.60 | -0.00 | +0.30 | -0.30 |
| HOU | RB | -0.56 | -0.02 | -0.29 | +0.27 |
| HOU | COACH | -0.23 | +0.50 | +0.13 | +0.37 |
| GB | COACH | -0.21 | +0.48 | +0.14 | +0.35 |
| GB | DL_RUN | -0.08 | +0.59 | +0.26 | +0.34 |
| HOU | DL_PASS | +0.07 | -0.31 | -0.12 | -0.19 |
| GB | RB | -0.03 | -0.44 | -0.24 | -0.20 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.26 | 1.12 |
| PASS_CATCHERS | 1.07 | 0.87 |
| DL_PASS | 0.92 | 0.53 |
| DL_RUN | 0.87 | 0.70 |
| OL_PASS | 0.70 | 0.49 |
| OL_RUN | 0.67 | 0.43 |
| RB | 0.30 | 0.33 |
| COACH | 0.25 | 0.50 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.10 | -0.22 |
| DL_PASS | -0.05 | -0.13 |
| DL_RUN | -0.08 | +0.05 |
| OL_PASS | -0.01 | -0.08 |
| OL_RUN | -0.00 | +0.03 |
| PASS_CATCHERS | -0.50 | -0.28 |
| QB | -0.07 | +0.12 |
| RB | +0.06 | +0.02 |
