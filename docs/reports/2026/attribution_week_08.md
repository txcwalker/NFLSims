# Sim attribution -- Week 8 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.78 (home field), total 44.8.

## CAR @ GB
Sim margin +8.6 (home-away) / total 45.8  |  Vegas +3.5 / 47.5  |  noise floor +/-0.13 margin, 0.01 total; interaction residual -3.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CAR | QB | -2.73 | -0.51 | -1.62 | +1.11 |
| GB | QB | +2.58 | +0.82 | +1.70 | -0.88 |
| GB | PASS_CATCHERS | +2.19 | +2.13 | +2.16 | -0.03 |
| CAR | PASS_CATCHERS | -1.70 | -0.83 | -1.26 | +0.43 |
| GB | OL_PASS | +1.42 | +1.01 | +1.22 | -0.21 |
| GB | OL_RUN | -0.96 | -0.35 | -0.65 | +0.31 |
| CAR | DL_PASS | -0.88 | +0.09 | -0.39 | +0.49 |
| CAR | COACH | -0.55 | -0.12 | -0.33 | +0.21 |
| CAR | RB | +0.54 | +0.93 | +0.74 | +0.20 |
| GB | COACH | +0.54 | +0.64 | +0.59 | +0.05 |
| GB | DL_RUN | +0.39 | +0.31 | +0.35 | -0.04 |
| GB | RB | +0.29 | -0.04 | +0.13 | -0.17 |
| CAR | OL_RUN | -0.15 | -0.39 | -0.27 | -0.12 |
| CAR | DL_RUN | +0.10 | +0.14 | +0.12 | +0.02 |
| CAR | OL_PASS | -0.10 | +0.10 | -0.00 | +0.10 |
| GB | DL_PASS | -0.02 | +0.38 | +0.18 | +0.20 |

## BAL @ BUF
Sim margin +0.1 (home-away) / total 50.2  |  Vegas +3.5 / 54.5  |  noise floor +/-0.20 margin, 0.08 total; interaction residual -1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BAL | QB | +4.65 | +2.89 | +3.77 | -0.88 |
| BUF | QB | +3.51 | +2.14 | +2.83 | -0.68 |
| BUF | DL_PASS | -1.63 | +1.52 | -0.05 | +1.58 |
| BUF | RB | +1.20 | +1.53 | +1.37 | +0.16 |
| BAL | OL_RUN | -1.13 | -0.07 | -0.60 | +0.53 |
| BAL | OL_PASS | -0.91 | -0.58 | -0.74 | +0.16 |
| BUF | OL_RUN | +0.76 | +0.45 | +0.60 | -0.15 |
| BAL | COACH | -0.76 | -0.79 | -0.77 | -0.02 |
| BUF | COACH | +0.62 | -0.17 | +0.23 | -0.39 |
| BAL | DL_PASS | +0.46 | -0.42 | +0.02 | -0.44 |
| BUF | DL_RUN | +0.39 | -0.35 | +0.02 | -0.37 |
| BUF | PASS_CATCHERS | +0.38 | +0.42 | +0.40 | +0.02 |
| BAL | DL_RUN | +0.35 | -0.57 | -0.11 | -0.46 |
| BUF | OL_PASS | -0.30 | -0.09 | -0.19 | +0.11 |
| BAL | PASS_CATCHERS | +0.17 | +0.61 | +0.39 | +0.22 |
| BAL | RB | -0.02 | +0.55 | +0.26 | +0.29 |

## TEN @ CIN
Sim margin +18.2 (home-away) / total 45.3  |  Vegas +12.5 / 46.5  |  noise floor +/-0.54 margin, 0.27 total; interaction residual +3.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +5.93 | +1.40 | +3.67 | -2.26 |
| TEN | QB | -4.43 | -0.46 | -2.44 | +1.99 |
| TEN | PASS_CATCHERS | -2.20 | -0.58 | -1.39 | +0.81 |
| CIN | DL_PASS | +1.66 | -0.32 | +0.67 | -0.99 |
| CIN | OL_PASS | +1.54 | +1.49 | +1.51 | -0.02 |
| CIN | OL_RUN | +1.31 | +0.66 | +0.99 | -0.32 |
| CIN | PASS_CATCHERS | +1.23 | +0.49 | +0.86 | -0.37 |
| TEN | COACH | +0.98 | -0.54 | +0.22 | -0.76 |
| TEN | DL_RUN | -0.64 | +0.66 | +0.01 | +0.65 |
| TEN | OL_RUN | +0.62 | +0.20 | +0.41 | -0.21 |
| TEN | RB | +0.37 | +0.28 | +0.33 | -0.04 |
| CIN | RB | -0.34 | +0.39 | +0.02 | +0.37 |
| TEN | DL_PASS | +0.33 | -0.34 | -0.00 | -0.34 |
| TEN | OL_PASS | +0.22 | +0.55 | +0.39 | +0.17 |
| CIN | COACH | +0.06 | +0.79 | +0.43 | +0.36 |
| CIN | DL_RUN | -0.05 | +0.33 | +0.14 | +0.19 |

## ARI @ DAL
Sim margin +2.6 (home-away) / total 41.2  |  Vegas +7.0 / 54.5  |  noise floor +/-0.23 margin, 0.73 total; interaction residual -2.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DAL | PASS_CATCHERS | -2.33 | -2.70 | -2.52 | -0.18 |
| ARI | DL_RUN | -1.28 | +0.52 | -0.38 | +0.90 |
| DAL | OL_PASS | +1.24 | +0.69 | +0.96 | -0.28 |
| ARI | QB | -1.17 | -1.33 | -1.25 | -0.08 |
| ARI | PASS_CATCHERS | -0.79 | -0.78 | -0.78 | +0.01 |
| DAL | QB | -0.49 | -0.95 | -0.72 | -0.23 |
| ARI | OL_RUN | -0.47 | -0.56 | -0.51 | -0.05 |
| DAL | OL_RUN | +0.41 | -0.40 | +0.01 | -0.41 |
| DAL | RB | +0.38 | -0.59 | -0.11 | -0.48 |
| DAL | COACH | +0.37 | +0.55 | +0.46 | +0.09 |
| ARI | DL_PASS | -0.29 | -0.49 | -0.39 | -0.10 |
| ARI | OL_PASS | -0.26 | +0.08 | -0.09 | +0.17 |
| ARI | COACH | -0.25 | +0.14 | -0.05 | +0.20 |
| DAL | DL_PASS | +0.22 | +0.04 | +0.13 | -0.09 |
| DAL | DL_RUN | +0.07 | +0.22 | +0.14 | +0.07 |
| ARI | RB | +0.04 | +0.02 | +0.03 | -0.01 |

## MIN @ DET
Sim margin -1.2 (home-away) / total 42.1  |  Vegas +3.0 / 46.5  |  noise floor +/-0.17 margin, 0.33 total; interaction residual -0.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIN | QB | +2.94 | +1.51 | +2.23 | -0.71 |
| MIN | DL_PASS | +2.00 | -0.73 | +0.63 | -1.36 |
| MIN | OL_PASS | -1.34 | +0.11 | -0.62 | +0.72 |
| DET | DL_PASS | +0.75 | +0.02 | +0.39 | -0.36 |
| DET | DL_RUN | +0.52 | +0.79 | +0.65 | +0.13 |
| DET | QB | +0.44 | +0.48 | +0.46 | +0.02 |
| MIN | OL_RUN | +0.29 | +0.55 | +0.42 | +0.13 |
| DET | OL_RUN | +0.26 | +0.61 | +0.44 | +0.18 |
| MIN | DL_RUN | -0.26 | +0.30 | +0.02 | +0.28 |
| DET | RB | +0.25 | +0.73 | +0.49 | +0.24 |
| MIN | RB | -0.24 | +1.00 | +0.38 | +0.62 |
| DET | COACH | +0.24 | +0.18 | +0.21 | -0.03 |
| MIN | COACH | -0.18 | +0.09 | -0.04 | +0.14 |
| MIN | PASS_CATCHERS | +0.17 | +0.44 | +0.31 | +0.13 |
| DET | PASS_CATCHERS | -0.13 | +0.32 | +0.10 | +0.22 |
| DET | OL_PASS | -0.13 | +0.01 | -0.06 | +0.07 |

## IND @ JAX
Sim margin +10.2 (home-away) / total 41.0  |  Vegas +10.0 / 46.5  |  noise floor +/-0.03 margin, 0.07 total; interaction residual +0.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -5.11 | -1.07 | -3.09 | +2.02 |
| IND | PASS_CATCHERS | -3.47 | -1.75 | -2.61 | +0.86 |
| JAX | DL_RUN | +2.02 | -0.71 | +0.65 | -1.37 |
| IND | DL_RUN | -1.05 | +0.55 | -0.25 | +0.80 |
| JAX | PASS_CATCHERS | -0.97 | -0.66 | -0.81 | +0.16 |
| JAX | DL_PASS | -0.82 | +0.29 | -0.27 | +0.55 |
| JAX | QB | +0.67 | +1.14 | +0.90 | +0.23 |
| IND | RB | +0.66 | +0.52 | +0.59 | -0.07 |
| IND | DL_PASS | -0.47 | +0.75 | +0.14 | +0.61 |
| IND | OL_PASS | -0.35 | -0.18 | -0.27 | +0.08 |
| JAX | OL_PASS | +0.29 | +0.34 | +0.31 | +0.03 |
| JAX | OL_RUN | -0.28 | +0.25 | -0.01 | +0.26 |
| IND | OL_RUN | +0.19 | +0.14 | +0.17 | -0.02 |
| JAX | COACH | +0.16 | -0.34 | -0.09 | -0.25 |
| JAX | RB | +0.04 | +0.63 | +0.33 | +0.29 |
| IND | COACH | -0.03 | -0.43 | -0.23 | -0.20 |

## LV @ NYJ
Sim margin +7.5 (home-away) / total 41.2  |  Vegas +1.5 / 46.5  |  noise floor +/-0.04 margin, 0.38 total; interaction residual -0.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LV | QB | -5.18 | -1.29 | -3.24 | +1.95 |
| LV | DL_RUN | -3.24 | +2.67 | -0.29 | +2.96 |
| LV | OL_RUN | -2.48 | -0.90 | -1.69 | +0.79 |
| NYJ | QB | -1.30 | -0.78 | -1.04 | +0.26 |
| NYJ | OL_PASS | -1.22 | -0.15 | -0.68 | +0.53 |
| LV | PASS_CATCHERS | -1.00 | -0.51 | -0.75 | +0.24 |
| LV | OL_PASS | +0.85 | +0.34 | +0.60 | -0.26 |
| LV | DL_PASS | -0.79 | +1.12 | +0.16 | +0.95 |
| LV | RB | +0.66 | +1.02 | +0.84 | +0.18 |
| NYJ | DL_RUN | -0.53 | +0.52 | -0.00 | +0.53 |
| NYJ | PASS_CATCHERS | -0.40 | -0.52 | -0.46 | -0.06 |
| NYJ | DL_PASS | +0.36 | -0.19 | +0.08 | -0.28 |
| NYJ | COACH | -0.29 | -0.04 | -0.16 | +0.12 |
| NYJ | OL_RUN | +0.07 | +0.78 | +0.43 | +0.36 |
| LV | COACH | +0.03 | -0.11 | -0.04 | -0.07 |
| NYJ | RB | +0.01 | +0.57 | +0.29 | +0.28 |

## CLE @ PIT
Sim margin +1.1 (home-away) / total 39.4  |  Vegas +3.5 / 38.5  |  noise floor +/-0.19 margin, 0.53 total; interaction residual +6.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PIT | QB | -2.96 | -0.78 | -1.87 | +1.09 |
| CLE | DL_PASS | +1.87 | -1.05 | +0.41 | -1.46 |
| PIT | DL_RUN | +1.58 | -0.87 | +0.36 | -1.22 |
| CLE | QB | -1.52 | -0.41 | -0.97 | +0.56 |
| PIT | OL_PASS | -1.42 | -1.01 | -1.21 | +0.20 |
| PIT | PASS_CATCHERS | -1.25 | -0.29 | -0.77 | +0.48 |
| PIT | DL_PASS | -1.16 | +0.30 | -0.43 | +0.73 |
| CLE | OL_PASS | -1.10 | -0.45 | -0.78 | +0.32 |
| CLE | RB | +1.08 | +0.51 | +0.79 | -0.29 |
| CLE | PASS_CATCHERS | -0.52 | +0.13 | -0.20 | +0.33 |
| PIT | OL_RUN | +0.48 | +0.43 | +0.46 | -0.03 |
| CLE | COACH | +0.46 | -0.40 | +0.03 | -0.43 |
| CLE | DL_RUN | +0.36 | -0.35 | +0.00 | -0.35 |
| PIT | RB | -0.34 | +1.29 | +0.48 | +0.82 |
| PIT | COACH | -0.31 | -0.31 | -0.31 | +0.00 |
| CLE | OL_RUN | +0.29 | +0.17 | +0.23 | -0.06 |

## ATL @ TB
Sim margin -0.1 (home-away) / total 40.2  |  Vegas +1.5 / 43.5  |  noise floor +/-0.37 margin, 0.48 total; interaction residual -5.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ATL | PASS_CATCHERS | -2.01 | -0.32 | -1.16 | +0.84 |
| TB | PASS_CATCHERS | -1.29 | +0.13 | -0.58 | +0.71 |
| ATL | QB | -1.26 | -0.68 | -0.97 | +0.29 |
| TB | DL_RUN | +1.09 | -0.56 | +0.27 | -0.83 |
| ATL | COACH | -1.03 | -0.15 | -0.59 | +0.44 |
| TB | OL_PASS | -0.72 | +0.13 | -0.29 | +0.43 |
| TB | QB | +0.69 | +0.26 | +0.48 | -0.21 |
| ATL | OL_RUN | +0.58 | +0.80 | +0.69 | +0.11 |
| TB | OL_RUN | +0.44 | +0.50 | +0.47 | +0.03 |
| TB | RB | +0.37 | +0.31 | +0.34 | -0.03 |
| TB | COACH | -0.23 | -0.52 | -0.38 | -0.15 |
| ATL | DL_RUN | +0.21 | +0.48 | +0.34 | +0.13 |
| ATL | RB | -0.16 | +0.51 | +0.18 | +0.34 |
| ATL | OL_PASS | +0.05 | +0.26 | +0.16 | +0.10 |
| TB | DL_PASS | +0.04 | +0.61 | +0.33 | +0.29 |
| ATL | DL_PASS | -0.01 | +0.09 | +0.04 | +0.05 |

## LAC @ LA
Sim margin +13.2 (home-away) / total 42.0  |  Vegas +6.5 / 45.5  |  noise floor +/-0.45 margin, 0.27 total; interaction residual -4.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LAC | QB | -4.18 | -1.26 | -2.72 | +1.46 |
| LAC | PASS_CATCHERS | -2.78 | -1.50 | -2.14 | +0.64 |
| LA | PASS_CATCHERS | +1.72 | +1.18 | +1.45 | -0.27 |
| LA | QB | +1.72 | +0.38 | +1.05 | -0.67 |
| LA | OL_PASS | +1.67 | +1.00 | +1.34 | -0.34 |
| LAC | OL_RUN | -1.57 | -0.64 | -1.11 | +0.46 |
| LA | OL_RUN | +1.39 | +0.37 | +0.88 | -0.51 |
| LAC | DL_RUN | -1.13 | +0.61 | -0.26 | +0.87 |
| LA | DL_PASS | -1.13 | +0.21 | -0.46 | +0.67 |
| LAC | OL_PASS | -1.08 | +0.05 | -0.51 | +0.57 |
| LA | RB | +0.65 | +0.51 | +0.58 | -0.07 |
| LA | DL_RUN | +0.53 | +0.01 | +0.27 | -0.26 |
| LAC | DL_PASS | -0.35 | -0.29 | -0.32 | +0.03 |
| LAC | RB | -0.30 | -0.19 | -0.25 | +0.05 |
| LA | COACH | +0.30 | -0.23 | +0.04 | -0.26 |
| LAC | COACH | -0.10 | -0.39 | -0.24 | -0.15 |

## KC @ DEN
Sim margin -9.6 (home-away) / total 40.3  |  Vegas -1.5 / 40.5  |  noise floor +/-0.47 margin, 0.16 total; interaction residual +4.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| KC | QB | +4.56 | -0.16 | +2.20 | -2.36 |
| DEN | QB | -4.34 | -2.09 | -3.21 | +1.13 |
| DEN | PASS_CATCHERS | -1.80 | -0.71 | -1.25 | +0.54 |
| KC | DL_PASS | +1.17 | -0.06 | +0.55 | -0.62 |
| KC | OL_PASS | +1.14 | -0.13 | +0.51 | -0.64 |
| DEN | RB | +1.08 | +0.13 | +0.60 | -0.48 |
| DEN | OL_RUN | -1.04 | -0.41 | -0.72 | +0.32 |
| DEN | DL_PASS | +1.02 | -0.95 | +0.03 | -0.99 |
| KC | OL_RUN | +1.00 | -0.41 | +0.29 | -0.70 |
| KC | DL_RUN | +0.94 | -0.76 | +0.09 | -0.85 |
| DEN | DL_RUN | +0.93 | -1.31 | -0.19 | -1.12 |
| KC | COACH | +0.37 | +0.35 | +0.36 | -0.01 |
| KC | PASS_CATCHERS | -0.35 | +0.31 | -0.02 | +0.33 |
| DEN | COACH | -0.26 | -0.19 | -0.23 | +0.04 |
| KC | RB | +0.15 | -0.32 | -0.09 | -0.23 |
| DEN | OL_PASS | -0.10 | -0.22 | -0.16 | -0.06 |

## NE @ MIA
Sim margin -7.0 (home-away) / total 50.0  |  Vegas -7.0 / 43.5  |  noise floor +/-0.45 margin, 0.14 total; interaction residual -1.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | OL_RUN | +1.77 | +1.39 | +1.58 | -0.19 |
| MIA | QB | -1.41 | -1.13 | -1.27 | +0.14 |
| NE | OL_PASS | +1.24 | +0.51 | +0.88 | -0.37 |
| NE | QB | +1.19 | +1.75 | +1.47 | +0.28 |
| NE | PASS_CATCHERS | +1.10 | +1.63 | +1.37 | +0.26 |
| MIA | DL_RUN | -1.10 | +0.91 | -0.09 | +1.01 |
| MIA | DL_PASS | -0.96 | +0.28 | -0.34 | +0.62 |
| NE | RB | +0.85 | +0.82 | +0.84 | -0.02 |
| MIA | RB | -0.74 | +0.11 | -0.31 | +0.42 |
| MIA | OL_PASS | -0.54 | -0.35 | -0.44 | +0.09 |
| MIA | COACH | +0.43 | -0.75 | -0.16 | -0.59 |
| MIA | PASS_CATCHERS | +0.34 | +1.61 | +0.98 | +0.63 |
| NE | OL_RUN | +0.31 | +0.50 | +0.40 | +0.10 |
| NE | DL_PASS | -0.19 | -0.13 | -0.16 | +0.03 |
| NE | DL_RUN | -0.18 | -0.17 | -0.18 | +0.01 |
| NE | COACH | -0.09 | -0.60 | -0.35 | -0.26 |

## PHI @ WAS
Sim margin +6.8 (home-away) / total 46.6  |  Vegas +6.0 / 40.5  |  noise floor +/-0.18 margin, 0.91 total; interaction residual +1.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PHI | OL_RUN | -2.02 | -1.62 | -1.82 | +0.20 |
| WAS | DL_PASS | -1.77 | +1.36 | -0.20 | +1.57 |
| PHI | DL_PASS | -1.75 | +1.11 | -0.32 | +1.43 |
| PHI | PASS_CATCHERS | -1.56 | -0.36 | -0.96 | +0.60 |
| WAS | QB | +1.53 | +1.91 | +1.72 | +0.19 |
| WAS | OL_RUN | +1.43 | +0.87 | +1.15 | -0.28 |
| WAS | OL_PASS | -1.02 | -1.05 | -1.03 | -0.01 |
| WAS | PASS_CATCHERS | -0.48 | +0.47 | -0.01 | +0.48 |
| WAS | DL_RUN | -0.46 | +0.17 | -0.15 | +0.32 |
| PHI | OL_PASS | -0.43 | +0.03 | -0.20 | +0.23 |
| WAS | COACH | -0.34 | -0.26 | -0.30 | +0.04 |
| PHI | RB | -0.27 | +0.34 | +0.03 | +0.31 |
| WAS | RB | +0.21 | -0.00 | +0.10 | -0.11 |
| PHI | QB | +0.15 | -0.06 | +0.05 | -0.10 |
| PHI | DL_RUN | +0.10 | +0.56 | +0.33 | +0.23 |
| PHI | COACH | -0.03 | -0.27 | -0.15 | -0.12 |

## CHI @ SEA
Sim margin -6.2 (home-away) / total 41.6  |  Vegas +3.0 / 46.5  |  noise floor +/-0.33 margin, 0.84 total; interaction residual +0.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CHI | QB | +3.08 | -0.02 | +1.53 | -1.55 |
| CHI | DL_PASS | +1.69 | -1.07 | +0.31 | -1.38 |
| CHI | PASS_CATCHERS | +1.57 | +0.78 | +1.17 | -0.39 |
| SEA | OL_PASS | -0.90 | -0.76 | -0.83 | +0.07 |
| SEA | PASS_CATCHERS | -0.71 | -1.27 | -0.99 | -0.28 |
| SEA | DL_RUN | +0.62 | -1.05 | -0.21 | -0.84 |
| CHI | RB | +0.62 | -0.03 | +0.29 | -0.33 |
| CHI | DL_RUN | +0.46 | -0.71 | -0.12 | -0.59 |
| SEA | DL_PASS | +0.44 | -0.59 | -0.07 | -0.52 |
| SEA | COACH | +0.43 | -0.52 | -0.05 | -0.47 |
| CHI | OL_RUN | -0.41 | -0.70 | -0.56 | -0.14 |
| SEA | QB | -0.26 | -1.68 | -0.97 | -0.71 |
| CHI | COACH | -0.25 | -0.60 | -0.42 | -0.18 |
| SEA | RB | -0.18 | -0.18 | -0.18 | -0.00 |
| CHI | OL_PASS | -0.08 | -0.30 | -0.19 | -0.11 |
| SEA | OL_RUN | +0.00 | -1.07 | -0.53 | -0.53 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.50 | 1.05 |
| PASS_CATCHERS | 1.24 | 0.84 |
| DL_PASS | 0.87 | 0.53 |
| OL_RUN | 0.79 | 0.58 |
| OL_PASS | 0.77 | 0.43 |
| DL_RUN | 0.74 | 0.61 |
| RB | 0.43 | 0.50 |
| COACH | 0.35 | 0.37 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.01 | -0.18 |
| DL_PASS | -0.01 | +0.06 |
| DL_RUN | +0.03 | +0.08 |
| OL_PASS | -0.08 | +0.05 |
| OL_RUN | +0.04 | +0.04 |
| PASS_CATCHERS | -0.60 | -0.08 |
| QB | -0.10 | +0.00 |
| RB | +0.24 | +0.41 |
