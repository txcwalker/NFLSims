# Sim attribution -- Week 6 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.17 (home field), total 44.1.

## SEA @ DEN
Sim margin -2.7 (home-away) / total 36.5  |  Vegas -2.5 / 40.5  |  noise floor +/-0.21 margin, 0.29 total; interaction residual -4.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SEA | QB | -4.35 | -1.54 | -2.95 | +1.41 |
| DEN | PASS_CATCHERS | -2.98 | -1.32 | -2.15 | +0.83 |
| DEN | QB | -2.48 | -2.38 | -2.43 | +0.05 |
| SEA | DL_PASS | +1.49 | -0.82 | +0.34 | -1.15 |
| DEN | OL_PASS | +1.22 | +0.34 | +0.78 | -0.44 |
| DEN | DL_RUN | +1.18 | -0.59 | +0.29 | -0.89 |
| SEA | OL_RUN | -1.09 | -0.44 | -0.76 | +0.33 |
| SEA | DL_RUN | +0.96 | -0.70 | +0.13 | -0.83 |
| SEA | RB | +0.83 | +1.36 | +1.09 | +0.27 |
| SEA | PASS_CATCHERS | -0.73 | -0.01 | -0.37 | +0.36 |
| DEN | RB | +0.64 | -0.48 | +0.08 | -0.56 |
| DEN | COACH | +0.59 | -0.28 | +0.15 | -0.44 |
| SEA | OL_PASS | -0.46 | -0.09 | -0.28 | +0.19 |
| DEN | OL_RUN | +0.32 | -0.49 | -0.08 | -0.40 |
| SEA | COACH | -0.25 | -0.82 | -0.53 | -0.28 |
| DEN | DL_PASS | +0.05 | +0.07 | +0.06 | +0.01 |

## HOU @ JAX
Sim margin -10.7 (home-away) / total 45.4  |  Vegas +3.0 / 42.5  |  noise floor +/-0.07 margin, 0.45 total; interaction residual +4.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +4.51 | +1.94 | +3.22 | -1.29 |
| HOU | PASS_CATCHERS | +2.85 | +1.14 | +2.00 | -0.85 |
| HOU | DL_PASS | +2.13 | -1.91 | +0.11 | -2.02 |
| JAX | DL_PASS | -1.65 | +0.42 | -0.61 | +1.04 |
| JAX | PASS_CATCHERS | -1.43 | -1.73 | -1.58 | -0.15 |
| JAX | OL_PASS | -1.34 | -0.78 | -1.06 | +0.28 |
| JAX | DL_RUN | +0.94 | -1.56 | -0.31 | -1.25 |
| HOU | RB | +0.79 | -0.37 | +0.21 | -0.58 |
| JAX | RB | -0.64 | -0.04 | -0.34 | +0.30 |
| HOU | OL_PASS | -0.62 | -1.58 | -1.10 | -0.48 |
| HOU | DL_RUN | +0.59 | -0.94 | -0.18 | -0.76 |
| JAX | OL_RUN | -0.59 | -0.94 | -0.76 | -0.18 |
| JAX | QB | +0.58 | +0.85 | +0.71 | +0.14 |
| HOU | COACH | +0.54 | -0.34 | +0.10 | -0.44 |
| HOU | OL_RUN | -0.39 | -0.70 | -0.54 | -0.16 |
| JAX | COACH | -0.26 | -0.52 | -0.39 | -0.13 |

## CHI @ ATL
Sim margin +2.2 (home-away) / total 39.5  |  Vegas -3.0 / 49.5  |  noise floor +/-0.19 margin, 0.08 total; interaction residual -4.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CHI | PASS_CATCHERS | -3.52 | -2.40 | -2.96 | +0.56 |
| ATL | PASS_CATCHERS | -2.73 | -1.65 | -2.19 | +0.54 |
| ATL | OL_RUN | +1.74 | +1.30 | +1.52 | -0.22 |
| CHI | QB | -1.25 | -0.59 | -0.92 | +0.33 |
| CHI | DL_RUN | -1.11 | +0.42 | -0.35 | +0.76 |
| CHI | DL_PASS | +0.99 | -0.54 | +0.23 | -0.77 |
| ATL | DL_PASS | +0.98 | +0.17 | +0.57 | -0.41 |
| ATL | OL_PASS | +0.96 | +0.14 | +0.55 | -0.41 |
| ATL | COACH | +0.46 | -0.96 | -0.25 | -0.71 |
| CHI | OL_PASS | -0.45 | +0.19 | -0.13 | +0.32 |
| CHI | COACH | -0.34 | -0.23 | -0.28 | +0.06 |
| ATL | QB | +0.25 | -0.48 | -0.12 | -0.37 |
| CHI | OL_RUN | +0.22 | +0.31 | +0.27 | +0.05 |
| CHI | RB | +0.19 | -0.17 | +0.01 | -0.18 |
| ATL | DL_RUN | +0.18 | +0.14 | +0.16 | -0.02 |
| ATL | RB | +0.16 | +0.08 | +0.12 | -0.04 |

## BAL @ CLE
Sim margin -16.2 (home-away) / total 43.4  |  Vegas -4.5 / 41.5  |  noise floor +/-0.23 margin, 0.53 total; interaction residual -2.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CLE | QB | -4.73 | -0.94 | -2.83 | +1.90 |
| BAL | QB | +3.57 | -0.28 | +1.65 | -1.92 |
| BAL | PASS_CATCHERS | +3.17 | +2.18 | +2.67 | -0.49 |
| CLE | PASS_CATCHERS | -1.32 | -0.44 | -0.88 | +0.44 |
| CLE | OL_PASS | -0.98 | -0.07 | -0.53 | +0.46 |
| CLE | DL_RUN | -0.90 | +0.18 | -0.36 | +0.54 |
| CLE | OL_RUN | -0.88 | -0.22 | -0.55 | +0.33 |
| CLE | DL_PASS | +0.80 | -0.30 | +0.25 | -0.55 |
| BAL | DL_RUN | +0.75 | -0.42 | +0.17 | -0.59 |
| BAL | OL_RUN | -0.75 | -0.95 | -0.85 | -0.10 |
| BAL | DL_PASS | -0.67 | +0.20 | -0.24 | +0.43 |
| BAL | COACH | -0.38 | -0.71 | -0.54 | -0.16 |
| CLE | RB | +0.38 | -0.34 | +0.02 | -0.36 |
| CLE | COACH | -0.26 | -0.69 | -0.47 | -0.21 |
| BAL | OL_PASS | -0.21 | -0.57 | -0.39 | -0.18 |
| BAL | RB | -0.21 | -0.33 | -0.27 | -0.06 |

## TEN @ IND
Sim margin -6.5 (home-away) / total 39.7  |  Vegas +7.0 / 44.5  |  noise floor +/-0.46 margin, 0.54 total; interaction residual +1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -4.25 | -1.02 | -2.63 | +1.61 |
| IND | PASS_CATCHERS | -3.15 | -2.51 | -2.83 | +0.32 |
| TEN | PASS_CATCHERS | -2.57 | -1.29 | -1.93 | +0.64 |
| IND | DL_RUN | -1.07 | +0.78 | -0.15 | +0.93 |
| IND | OL_RUN | -0.76 | +0.32 | -0.22 | +0.54 |
| TEN | DL_RUN | +0.45 | -0.48 | -0.01 | -0.46 |
| TEN | OL_RUN | +0.43 | +0.40 | +0.41 | -0.02 |
| IND | DL_PASS | -0.37 | +0.64 | +0.13 | +0.50 |
| TEN | DL_PASS | +0.34 | +0.04 | +0.19 | -0.15 |
| IND | COACH | +0.21 | -0.14 | +0.03 | -0.17 |
| IND | OL_PASS | +0.17 | +0.01 | +0.09 | -0.08 |
| TEN | QB | +0.13 | +0.81 | +0.47 | +0.34 |
| TEN | OL_PASS | +0.11 | +0.72 | +0.42 | +0.30 |
| TEN | COACH | +0.05 | -0.40 | -0.17 | -0.23 |
| TEN | RB | -0.04 | +0.67 | +0.31 | +0.36 |
| IND | RB | -0.03 | +0.40 | +0.18 | +0.21 |

## NYJ @ NE
Sim margin +2.6 (home-away) / total 44.4  |  Vegas +7.5 / 43.5  |  noise floor +/-0.44 margin, 0.50 total; interaction residual +7.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NE | PASS_CATCHERS | -2.32 | -0.26 | -1.29 | +1.03 |
| NE | DL_RUN | -1.48 | +0.77 | -0.36 | +1.13 |
| NE | RB | -1.35 | -0.18 | -0.76 | +0.58 |
| NYJ | OL_PASS | -1.09 | -0.57 | -0.83 | +0.26 |
| NYJ | RB | +1.07 | +0.31 | +0.69 | -0.38 |
| NE | QB | +1.02 | +1.32 | +1.17 | +0.15 |
| NYJ | DL_PASS | -1.00 | +0.17 | -0.42 | +0.58 |
| NE | DL_PASS | -0.79 | +0.23 | -0.28 | +0.51 |
| NE | OL_RUN | -0.55 | -0.42 | -0.49 | +0.07 |
| NYJ | PASS_CATCHERS | +0.47 | +0.21 | +0.34 | -0.13 |
| NYJ | OL_RUN | -0.43 | -1.09 | -0.76 | -0.33 |
| NE | COACH | -0.40 | -0.76 | -0.58 | -0.18 |
| NYJ | QB | -0.26 | -0.39 | -0.32 | -0.07 |
| NYJ | COACH | +0.22 | -1.55 | -0.67 | -0.88 |
| NYJ | DL_RUN | +0.22 | +0.01 | +0.11 | -0.10 |
| NE | OL_PASS | +0.18 | -0.36 | -0.09 | -0.27 |

## NO @ NYG
Sim margin -14.0 (home-away) / total 43.1  |  Vegas -1.5 / 45.5  |  noise floor +/-0.09 margin, 0.55 total; interaction residual +5.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NYG | QB | -5.84 | -0.84 | -3.34 | +2.50 |
| NYG | PASS_CATCHERS | -4.35 | -1.04 | -2.69 | +1.66 |
| NYG | DL_RUN | -2.39 | +0.64 | -0.87 | +1.52 |
| NYG | DL_PASS | -1.58 | +0.46 | -0.56 | +1.02 |
| NYG | OL_PASS | -1.35 | -0.76 | -1.06 | +0.29 |
| NO | DL_RUN | -1.04 | -0.03 | -0.54 | +0.50 |
| NYG | OL_RUN | -1.01 | +0.43 | -0.29 | +0.72 |
| NO | RB | +0.84 | +0.37 | +0.60 | -0.23 |
| NO | PASS_CATCHERS | +0.81 | -0.01 | +0.40 | -0.41 |
| NO | OL_RUN | +0.70 | -0.02 | +0.34 | -0.36 |
| NYG | RB | -0.67 | +0.05 | -0.31 | +0.36 |
| NO | QB | +0.62 | +0.40 | +0.51 | -0.11 |
| NO | COACH | +0.49 | -0.02 | +0.24 | -0.26 |
| NO | OL_PASS | +0.25 | -0.50 | -0.12 | -0.38 |
| NYG | COACH | +0.22 | -0.47 | -0.12 | -0.34 |
| NO | DL_PASS | -0.20 | -0.34 | -0.27 | -0.07 |

## CAR @ PHI
Sim margin -7.3 (home-away) / total 43.6  |  Vegas +1.5 / 41.5  |  noise floor +/-0.11 margin, 0.50 total; interaction residual -0.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PHI | DL_PASS | -2.79 | +1.79 | -0.50 | +2.29 |
| PHI | QB | -2.68 | -2.69 | -2.68 | -0.00 |
| PHI | OL_RUN | -1.24 | -0.51 | -0.88 | +0.36 |
| PHI | PASS_CATCHERS | -1.23 | -0.31 | -0.77 | +0.46 |
| CAR | DL_RUN | -1.08 | +0.54 | -0.27 | +0.81 |
| CAR | DL_PASS | -0.88 | +0.24 | -0.32 | +0.56 |
| CAR | OL_RUN | +0.68 | +0.19 | +0.44 | -0.25 |
| PHI | RB | -0.61 | -0.09 | -0.35 | +0.26 |
| CAR | PASS_CATCHERS | -0.56 | -0.97 | -0.76 | -0.21 |
| PHI | OL_PASS | +0.40 | -0.49 | -0.05 | -0.44 |
| CAR | QB | -0.39 | -0.34 | -0.37 | +0.02 |
| CAR | RB | +0.39 | -0.32 | +0.03 | -0.35 |
| CAR | COACH | +0.27 | -0.70 | -0.22 | -0.49 |
| PHI | COACH | -0.18 | -1.00 | -0.59 | -0.41 |
| CAR | OL_PASS | +0.15 | -0.52 | -0.18 | -0.34 |
| PHI | DL_RUN | +0.05 | +0.10 | +0.08 | +0.02 |

## PIT @ TB
Sim margin +3.2 (home-away) / total 41.6  |  Vegas -2.5 / 40.5  |  noise floor +/-0.47 margin, 0.44 total; interaction residual +5.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PIT | QB | -4.31 | -1.73 | -3.02 | +1.29 |
| TB | DL_RUN | +2.60 | -1.50 | +0.55 | -2.05 |
| PIT | PASS_CATCHERS | -2.54 | -1.32 | -1.93 | +0.61 |
| TB | DL_PASS | -2.21 | +0.41 | -0.90 | +1.31 |
| TB | PASS_CATCHERS | -1.91 | -0.79 | -1.35 | +0.56 |
| TB | QB | -1.41 | +0.78 | -0.32 | +1.10 |
| PIT | DL_RUN | +1.21 | -0.63 | +0.29 | -0.92 |
| PIT | RB | +1.17 | +1.74 | +1.45 | +0.29 |
| PIT | OL_RUN | +1.04 | +0.20 | +0.62 | -0.42 |
| TB | COACH | -0.99 | -0.51 | -0.75 | +0.24 |
| TB | OL_PASS | -0.76 | -0.24 | -0.50 | +0.26 |
| PIT | COACH | +0.67 | +0.04 | +0.36 | -0.31 |
| TB | RB | -0.35 | -0.26 | -0.30 | +0.05 |
| PIT | DL_PASS | -0.27 | +0.42 | +0.07 | +0.35 |
| TB | OL_RUN | +0.18 | -0.38 | -0.10 | -0.28 |
| PIT | OL_PASS | +0.07 | -0.45 | -0.19 | -0.26 |

## ARI @ LA
Sim margin +7.6 (home-away) / total 43.2  |  Vegas +12.5 / 52.5  |  noise floor +/-0.36 margin, 0.48 total; interaction residual +4.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ARI | PASS_CATCHERS | -2.50 | -0.97 | -1.74 | +0.77 |
| LA | PASS_CATCHERS | -1.56 | -0.11 | -0.83 | +0.72 |
| LA | DL_RUN | +0.82 | -0.42 | +0.20 | -0.62 |
| LA | OL_RUN | +0.80 | +1.50 | +1.15 | +0.35 |
| LA | OL_PASS | +0.78 | +1.03 | +0.91 | +0.12 |
| ARI | QB | -0.62 | -1.18 | -0.90 | -0.28 |
| ARI | RB | +0.47 | +0.53 | +0.50 | +0.03 |
| ARI | DL_RUN | -0.30 | +0.46 | +0.08 | +0.38 |
| ARI | DL_PASS | -0.19 | +0.54 | +0.17 | +0.36 |
| LA | COACH | -0.18 | +1.06 | +0.44 | +0.62 |
| ARI | OL_PASS | +0.13 | +0.13 | +0.13 | -0.00 |
| ARI | OL_RUN | +0.12 | +0.18 | +0.15 | +0.03 |
| LA | RB | -0.08 | +0.81 | +0.36 | +0.44 |
| LA | QB | +0.02 | +0.30 | +0.16 | +0.14 |
| ARI | COACH | -0.01 | +0.60 | +0.30 | +0.30 |
| LA | DL_PASS | +0.01 | +0.74 | +0.37 | +0.37 |

## LAC @ KC
Sim margin +8.3 (home-away) / total 46.5  |  Vegas +8.5 / 42.5  |  noise floor +/-1.06 margin, 0.47 total; interaction residual +13.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LAC | QB | -3.72 | -2.69 | -3.21 | +0.52 |
| LAC | DL_PASS | +3.11 | -2.12 | +0.50 | -2.62 |
| KC | DL_PASS | -1.78 | +0.39 | -0.69 | +1.09 |
| LAC | RB | +1.69 | -0.23 | +0.73 | -0.96 |
| KC | QB | +1.54 | -0.98 | +0.28 | -1.26 |
| LAC | OL_PASS | -1.05 | -1.02 | -1.04 | +0.02 |
| KC | COACH | -0.90 | +0.37 | -0.26 | +0.63 |
| LAC | DL_RUN | +0.84 | -0.29 | +0.28 | -0.56 |
| LAC | COACH | +0.80 | -0.68 | +0.06 | -0.74 |
| KC | RB | -0.60 | +0.25 | -0.17 | +0.42 |
| LAC | OL_RUN | +0.57 | -0.66 | -0.04 | -0.62 |
| LAC | PASS_CATCHERS | +0.54 | +2.08 | +1.31 | +0.77 |
| KC | OL_RUN | -0.53 | -0.56 | -0.54 | -0.02 |
| KC | DL_RUN | +0.26 | -1.16 | -0.45 | -0.71 |
| KC | OL_PASS | +0.08 | +0.65 | +0.36 | +0.28 |
| KC | PASS_CATCHERS | +0.08 | +1.70 | +0.89 | +0.81 |

## BUF @ LV
Sim margin -9.7 (home-away) / total 45.5  |  Vegas -4.5 / 53.5  |  noise floor +/-0.18 margin, 0.20 total; interaction residual +5.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BUF | QB | +6.18 | +0.71 | +3.44 | -2.74 |
| LV | OL_RUN | -2.62 | -1.11 | -1.87 | +0.76 |
| BUF | PASS_CATCHERS | -2.39 | -0.62 | -1.51 | +0.88 |
| LV | QB | -2.38 | -1.53 | -1.96 | +0.43 |
| BUF | OL_RUN | +1.86 | +1.42 | +1.64 | -0.22 |
| LV | DL_RUN | -1.77 | +1.10 | -0.33 | +1.44 |
| BUF | RB | +1.35 | +0.75 | +1.05 | -0.30 |
| BUF | DL_RUN | +1.07 | -0.15 | +0.46 | -0.61 |
| LV | DL_PASS | +1.04 | -1.28 | -0.12 | -1.16 |
| LV | OL_PASS | -0.89 | -0.59 | -0.74 | +0.15 |
| BUF | DL_PASS | +0.86 | +0.05 | +0.46 | -0.41 |
| LV | RB | +0.74 | +0.65 | +0.70 | -0.05 |
| LV | COACH | -0.43 | -1.01 | -0.72 | -0.29 |
| BUF | OL_PASS | -0.26 | +0.17 | -0.05 | +0.22 |
| BUF | COACH | +0.24 | -0.83 | -0.30 | -0.53 |
| LV | PASS_CATCHERS | -0.13 | -1.13 | -0.63 | -0.50 |

## DAL @ GB
Sim margin +0.8 (home-away) / total 46.4  |  Vegas +1.5 / 52.5  |  noise floor +/-0.24 margin, 0.24 total; interaction residual +5.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DAL | QB | +2.11 | +0.26 | +1.18 | -0.92 |
| DAL | OL_PASS | +1.46 | +0.10 | +0.78 | -0.68 |
| GB | QB | -1.01 | -0.86 | -0.93 | +0.08 |
| DAL | PASS_CATCHERS | -0.87 | -2.18 | -1.53 | -0.66 |
| DAL | DL_RUN | -0.82 | +0.19 | -0.31 | +0.50 |
| GB | COACH | -0.65 | -0.28 | -0.47 | +0.18 |
| GB | OL_RUN | -0.61 | -0.18 | -0.39 | +0.22 |
| DAL | DL_PASS | -0.56 | +0.25 | -0.15 | +0.41 |
| DAL | COACH | +0.52 | +0.38 | +0.45 | -0.07 |
| DAL | OL_RUN | +0.38 | -0.43 | -0.02 | -0.41 |
| GB | DL_PASS | +0.32 | +0.04 | +0.18 | -0.14 |
| GB | PASS_CATCHERS | -0.32 | +0.08 | -0.12 | +0.20 |
| GB | OL_PASS | -0.21 | -0.06 | -0.14 | +0.07 |
| DAL | RB | +0.12 | -0.36 | -0.12 | -0.24 |
| GB | RB | -0.11 | +0.53 | +0.21 | +0.32 |
| GB | DL_RUN | +0.01 | +0.06 | +0.04 | +0.03 |

## WAS @ SF
Sim margin +5.7 (home-away) / total 54.7  |  Vegas +7.5 / 50.5  |  noise floor +/-0.11 margin, 0.18 total; interaction residual -7.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +6.26 | +2.55 | +4.40 | -1.85 |
| SF | PASS_CATCHERS | +1.52 | +0.72 | +1.12 | -0.40 |
| WAS | RB | +1.39 | +3.87 | +2.63 | +1.24 |
| SF | OL_PASS | +1.12 | +1.46 | +1.29 | +0.17 |
| WAS | OL_RUN | -1.00 | +0.02 | -0.49 | +0.51 |
| SF | DL_RUN | +0.98 | +0.45 | +0.71 | -0.27 |
| WAS | COACH | -0.93 | -0.28 | -0.60 | +0.32 |
| SF | OL_RUN | +0.86 | +0.38 | +0.62 | -0.24 |
| WAS | OL_PASS | -0.80 | +0.53 | -0.14 | +0.66 |
| SF | RB | +0.49 | +0.29 | +0.39 | -0.10 |
| SF | COACH | +0.48 | -0.03 | +0.22 | -0.26 |
| WAS | PASS_CATCHERS | -0.42 | +0.54 | +0.06 | +0.48 |
| WAS | DL_PASS | +0.31 | -0.60 | -0.15 | -0.45 |
| WAS | DL_RUN | +0.25 | -0.42 | -0.08 | -0.34 |
| WAS | QB | -0.22 | +1.27 | +0.53 | +0.75 |
| SF | DL_PASS | -0.00 | +0.32 | +0.16 | +0.16 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.38 | 1.13 |
| PASS_CATCHERS | 1.75 | 1.06 |
| DL_PASS | 0.98 | 0.55 |
| DL_RUN | 0.90 | 0.54 |
| OL_RUN | 0.80 | 0.56 |
| OL_PASS | 0.63 | 0.50 |
| RB | 0.62 | 0.57 |
| COACH | 0.43 | 0.56 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | -0.01 | -0.38 |
| DL_PASS | -0.09 | -0.01 |
| DL_RUN | +0.05 | -0.12 |
| OL_PASS | -0.12 | -0.12 |
| OL_RUN | -0.09 | -0.09 |
| PASS_CATCHERS | -1.07 | -0.44 |
| QB | -0.47 | -0.33 |
| RB | +0.29 | +0.34 |
