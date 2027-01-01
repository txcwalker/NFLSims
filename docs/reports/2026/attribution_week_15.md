# Sim attribution -- Week 15 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin +0.05 (home field), total 44.0.

## SF @ LAC
Sim margin -10.6 (home-away) / total 42.1  |  Vegas -13.5 / 46.5  |  noise floor +/-0.17 margin, 0.72 total; interaction residual -8.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +3.67 | +0.75 | +2.21 | -1.46 |
| LAC | QB | +3.15 | +0.74 | +1.95 | -1.21 |
| LAC | OL_PASS | -2.23 | -1.74 | -1.99 | +0.24 |
| SF | DL_PASS | +1.53 | -1.24 | +0.14 | -1.39 |
| SF | OL_PASS | +1.22 | +0.39 | +0.80 | -0.41 |
| LAC | COACH | +0.99 | -1.30 | -0.16 | -1.15 |
| SF | OL_RUN | -0.98 | -0.43 | -0.71 | +0.28 |
| LAC | PASS_CATCHERS | -0.89 | -2.57 | -1.73 | -0.84 |
| SF | PASS_CATCHERS | -0.82 | -0.78 | -0.80 | +0.02 |
| LAC | DL_RUN | +0.66 | -0.99 | -0.17 | -0.82 |
| SF | DL_RUN | -0.48 | -0.65 | -0.56 | -0.09 |
| SF | RB | -0.27 | -0.35 | -0.31 | -0.04 |
| SF | COACH | -0.24 | -0.59 | -0.42 | -0.18 |
| LAC | RB | +0.19 | -0.79 | -0.30 | -0.49 |
| LAC | DL_PASS | -0.15 | -0.23 | -0.19 | -0.04 |
| LAC | OL_RUN | -0.04 | -0.44 | -0.24 | -0.20 |

## SEA @ PHI
Sim margin -13.0 (home-away) / total 39.9  |  Vegas -7.5 / 40.5  |  noise floor +/-0.46 margin, 0.35 total; interaction residual -1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| PHI | QB | -3.84 | -0.72 | -2.28 | +1.56 |
| SEA | QB | +2.29 | +1.42 | +1.85 | -0.43 |
| SEA | DL_PASS | +2.16 | -1.52 | +0.32 | -1.84 |
| PHI | OL_PASS | -1.68 | -0.87 | -1.27 | +0.40 |
| SEA | OL_PASS | -1.58 | -0.75 | -1.16 | +0.41 |
| SEA | DL_RUN | +1.42 | -0.28 | +0.57 | -0.85 |
| PHI | PASS_CATCHERS | -1.22 | -1.06 | -1.14 | +0.08 |
| PHI | OL_RUN | -0.66 | -0.30 | -0.48 | +0.18 |
| SEA | RB | -0.66 | -0.25 | -0.45 | +0.21 |
| PHI | DL_RUN | -0.59 | +0.31 | -0.14 | +0.45 |
| PHI | DL_PASS | +0.35 | -0.27 | +0.04 | -0.31 |
| SEA | PASS_CATCHERS | +0.24 | +0.28 | +0.26 | +0.02 |
| SEA | COACH | -0.20 | -1.36 | -0.78 | -0.58 |
| PHI | COACH | +0.19 | -0.70 | -0.25 | -0.44 |
| SEA | OL_RUN | +0.16 | +1.11 | +0.64 | +0.47 |
| PHI | RB | +0.01 | -0.64 | -0.31 | -0.33 |

## CHI @ BUF
Sim margin +4.6 (home-away) / total 46.4  |  Vegas +1.5 / 52.5  |  noise floor +/-0.10 margin, 0.31 total; interaction residual -4.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CHI | QB | -2.26 | -0.53 | -1.40 | +0.87 |
| BUF | OL_RUN | +2.06 | +1.30 | +1.68 | -0.38 |
| BUF | OL_PASS | +1.67 | +0.72 | +1.20 | -0.48 |
| BUF | QB | +1.58 | -1.70 | -0.06 | -1.64 |
| CHI | DL_RUN | -1.01 | -0.07 | -0.54 | +0.47 |
| BUF | RB | +0.47 | +0.26 | +0.37 | -0.10 |
| CHI | DL_PASS | -0.45 | -0.12 | -0.29 | +0.16 |
| BUF | DL_PASS | -0.27 | +0.23 | -0.02 | +0.25 |
| CHI | OL_PASS | +0.21 | +0.02 | +0.12 | -0.10 |
| BUF | COACH | +0.18 | +0.06 | +0.12 | -0.06 |
| CHI | PASS_CATCHERS | +0.18 | +0.16 | +0.17 | -0.01 |
| CHI | RB | -0.17 | +0.74 | +0.28 | +0.46 |
| BUF | DL_RUN | +0.17 | +0.13 | +0.15 | -0.02 |
| CHI | COACH | +0.17 | -0.01 | +0.08 | -0.09 |
| CHI | OL_RUN | +0.11 | +0.33 | +0.22 | +0.11 |
| BUF | PASS_CATCHERS | +0.05 | +0.06 | +0.05 | +0.00 |

## CIN @ CAR
Sim margin -4.4 (home-away) / total 45.8  |  Vegas -3.5 / 50.5  |  noise floor +/-0.49 margin, 0.13 total; interaction residual -0.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CIN | QB | +4.98 | +0.99 | +2.99 | -2.00 |
| CAR | OL_RUN | +1.44 | +0.93 | +1.18 | -0.26 |
| CAR | QB | -1.23 | -0.14 | -0.69 | +0.55 |
| CAR | DL_RUN | -1.02 | +0.35 | -0.33 | +0.69 |
| CIN | DL_PASS | -0.68 | +0.38 | -0.15 | +0.53 |
| CAR | PASS_CATCHERS | +0.66 | +0.40 | +0.53 | -0.13 |
| CIN | COACH | +0.46 | +1.32 | +0.89 | +0.43 |
| CIN | OL_PASS | -0.43 | +0.29 | -0.07 | +0.36 |
| CAR | RB | +0.31 | +0.57 | +0.44 | +0.13 |
| CAR | COACH | +0.29 | +0.83 | +0.56 | +0.27 |
| CAR | OL_PASS | +0.24 | +0.48 | +0.36 | +0.12 |
| CIN | OL_RUN | -0.17 | +0.07 | -0.05 | +0.12 |
| CIN | DL_RUN | +0.13 | +0.78 | +0.46 | +0.33 |
| CIN | RB | +0.12 | +0.41 | +0.26 | +0.15 |
| CAR | DL_PASS | +0.05 | +0.92 | +0.48 | +0.43 |
| CIN | PASS_CATCHERS | -0.01 | -1.08 | -0.55 | -0.53 |

## MIA @ GB
Sim margin +9.7 (home-away) / total 43.9  |  Vegas +14.5 / 42.5  |  noise floor +/-0.16 margin, 0.00 total; interaction residual -6.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | QB | -4.71 | -0.56 | -2.64 | +2.07 |
| MIA | PASS_CATCHERS | -2.74 | -0.63 | -1.68 | +1.06 |
| GB | OL_RUN | +1.84 | +1.50 | +1.67 | -0.17 |
| GB | PASS_CATCHERS | +1.75 | +1.82 | +1.79 | +0.04 |
| MIA | DL_PASS | -1.54 | +0.83 | -0.36 | +1.19 |
| MIA | RB | -1.48 | +0.29 | -0.59 | +0.89 |
| GB | DL_RUN | -1.18 | +1.12 | -0.03 | +1.15 |
| MIA | OL_PASS | -0.94 | -0.09 | -0.51 | +0.42 |
| GB | COACH | +0.88 | +1.18 | +1.03 | +0.15 |
| GB | RB | +0.67 | +1.02 | +0.85 | +0.18 |
| MIA | OL_RUN | -0.50 | +0.39 | -0.05 | +0.44 |
| MIA | COACH | +0.46 | -0.55 | -0.04 | -0.50 |
| MIA | DL_RUN | -0.32 | +0.40 | +0.04 | +0.36 |
| GB | QB | +0.23 | +0.13 | +0.18 | -0.05 |
| GB | DL_PASS | +0.14 | +0.38 | +0.26 | +0.12 |
| GB | OL_PASS | +0.14 | +0.50 | +0.32 | +0.18 |

## JAX @ HOU
Sim margin +4.4 (home-away) / total 44.3  |  Vegas -1.5 / 47.5  |  noise floor +/-0.16 margin, 1.12 total; interaction residual +3.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +2.10 | +0.59 | +1.34 | -0.76 |
| JAX | OL_PASS | +1.91 | +1.02 | +1.47 | -0.45 |
| JAX | QB | -1.87 | +0.02 | -0.92 | +0.95 |
| HOU | OL_RUN | -1.03 | +0.07 | -0.48 | +0.55 |
| JAX | PASS_CATCHERS | -0.84 | -0.47 | -0.65 | +0.19 |
| JAX | RB | +0.72 | +1.37 | +1.04 | +0.33 |
| HOU | PASS_CATCHERS | +0.69 | +1.39 | +1.04 | +0.35 |
| JAX | DL_RUN | +0.69 | +0.22 | +0.45 | -0.24 |
| HOU | DL_PASS | -0.55 | +0.59 | +0.02 | +0.57 |
| HOU | OL_PASS | +0.44 | +0.79 | +0.62 | +0.18 |
| HOU | DL_RUN | +0.23 | +0.61 | +0.42 | +0.19 |
| HOU | COACH | -0.23 | +0.32 | +0.05 | +0.28 |
| JAX | DL_PASS | -0.16 | +0.33 | +0.08 | +0.25 |
| HOU | RB | -0.10 | +0.57 | +0.23 | +0.34 |
| JAX | COACH | +0.09 | -0.14 | -0.02 | -0.12 |
| JAX | OL_RUN | -0.02 | +0.23 | +0.11 | +0.12 |

## CLE @ NYG
Sim margin -11.8 (home-away) / total 41.9  |  Vegas +3.0 / 40.5  |  noise floor +/-0.28 margin, 0.18 total; interaction residual -7.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NYG | QB | -4.96 | -0.37 | -2.67 | +2.30 |
| CLE | DL_PASS | +1.95 | -1.27 | +0.34 | -1.61 |
| NYG | PASS_CATCHERS | -1.44 | +0.11 | -0.67 | +0.77 |
| CLE | DL_RUN | +1.41 | -0.95 | +0.23 | -1.18 |
| CLE | QB | -1.20 | +0.30 | -0.45 | +0.75 |
| CLE | OL_RUN | -0.91 | -0.34 | -0.63 | +0.28 |
| CLE | OL_PASS | -0.87 | +0.23 | -0.32 | +0.55 |
| NYG | DL_RUN | +0.82 | -0.20 | +0.31 | -0.51 |
| NYG | OL_RUN | +0.74 | -0.12 | +0.31 | -0.43 |
| NYG | COACH | +0.53 | +0.05 | +0.29 | -0.24 |
| NYG | DL_PASS | +0.45 | -0.40 | +0.03 | -0.43 |
| NYG | OL_PASS | -0.16 | -0.73 | -0.44 | -0.29 |
| CLE | COACH | -0.15 | -0.24 | -0.20 | -0.05 |
| NYG | RB | -0.13 | +0.02 | -0.05 | +0.08 |
| CLE | RB | +0.09 | +0.36 | +0.23 | +0.13 |
| CLE | PASS_CATCHERS | -0.02 | +0.23 | +0.11 | +0.13 |

## BAL @ PIT
Sim margin -2.5 (home-away) / total 39.5  |  Vegas +2.5 / 40.5  |  noise floor +/-0.51 margin, 0.27 total; interaction residual +2.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BAL | DL_PASS | +1.98 | -1.68 | +0.15 | -1.83 |
| BAL | OL_PASS | +1.24 | -0.29 | +0.48 | -0.77 |
| PIT | OL_PASS | +1.22 | +0.42 | +0.82 | -0.40 |
| PIT | DL_PASS | -1.17 | +0.04 | -0.56 | +0.61 |
| BAL | DL_RUN | +0.99 | -0.61 | +0.19 | -0.80 |
| PIT | PASS_CATCHERS | -0.77 | -0.51 | -0.64 | +0.13 |
| PIT | DL_RUN | +0.77 | -1.11 | -0.17 | -0.94 |
| BAL | QB | -0.65 | -3.27 | -1.96 | -1.31 |
| PIT | OL_RUN | -0.56 | -0.89 | -0.73 | -0.16 |
| BAL | RB | +0.43 | -0.48 | -0.02 | -0.46 |
| PIT | RB | -0.23 | -0.30 | -0.26 | -0.03 |
| PIT | QB | -0.19 | -0.17 | -0.18 | +0.01 |
| BAL | COACH | +0.15 | -1.07 | -0.46 | -0.61 |
| BAL | OL_RUN | +0.12 | -0.63 | -0.25 | -0.37 |
| PIT | COACH | -0.11 | -0.57 | -0.34 | -0.23 |
| BAL | PASS_CATCHERS | +0.05 | +0.47 | +0.26 | +0.21 |

## NO @ TB
Sim margin +4.9 (home-away) / total 41.8  |  Vegas +6.0 / 42.5  |  noise floor +/-0.27 margin, 0.43 total; interaction residual +1.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| TB | QB | +2.05 | +1.21 | +1.63 | -0.42 |
| NO | DL_RUN | -1.12 | +1.02 | -0.05 | +1.07 |
| NO | PASS_CATCHERS | -0.98 | -0.01 | -0.50 | +0.49 |
| TB | DL_RUN | +0.71 | -0.03 | +0.34 | -0.37 |
| NO | OL_PASS | -0.69 | +0.24 | -0.22 | +0.47 |
| TB | OL_RUN | -0.69 | +0.01 | -0.34 | +0.35 |
| TB | DL_PASS | -0.66 | +0.78 | +0.06 | +0.72 |
| TB | PASS_CATCHERS | -0.45 | -0.91 | -0.68 | -0.23 |
| TB | RB | +0.36 | +0.36 | +0.36 | -0.00 |
| TB | OL_PASS | -0.26 | +0.06 | -0.10 | +0.16 |
| TB | COACH | -0.25 | -0.49 | -0.37 | -0.12 |
| NO | QB | -0.22 | +0.26 | +0.02 | +0.24 |
| NO | OL_RUN | -0.21 | -0.11 | -0.16 | +0.05 |
| NO | COACH | +0.20 | -0.15 | +0.02 | -0.17 |
| NO | DL_PASS | -0.19 | +0.18 | -0.00 | +0.19 |
| NO | RB | +0.12 | +0.46 | +0.29 | +0.17 |

## IND @ TEN
Sim margin +9.0 (home-away) / total 45.5  |  Vegas +2.5 / 46.5  |  noise floor +/-0.44 margin, 0.35 total; interaction residual -8.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | PASS_CATCHERS | -4.53 | -2.02 | -3.28 | +1.26 |
| IND | QB | -4.42 | -0.21 | -2.32 | +2.10 |
| TEN | QB | +2.75 | +2.41 | +2.58 | -0.17 |
| IND | DL_RUN | -1.86 | +1.25 | -0.30 | +1.56 |
| TEN | PASS_CATCHERS | +1.53 | +1.76 | +1.64 | +0.12 |
| IND | OL_RUN | -1.09 | -0.35 | -0.72 | +0.37 |
| TEN | RB | +0.95 | +0.31 | +0.63 | -0.32 |
| TEN | DL_RUN | -0.67 | +0.39 | -0.14 | +0.53 |
| TEN | DL_PASS | -0.65 | -0.00 | -0.33 | +0.33 |
| TEN | OL_PASS | +0.62 | +0.46 | +0.54 | -0.08 |
| IND | OL_PASS | +0.60 | +0.26 | +0.43 | -0.17 |
| IND | COACH | -0.57 | -0.48 | -0.52 | +0.05 |
| TEN | OL_RUN | +0.53 | -0.05 | +0.24 | -0.29 |
| IND | DL_PASS | -0.32 | +0.03 | -0.14 | +0.17 |
| TEN | COACH | +0.27 | -0.84 | -0.28 | -0.55 |
| IND | RB | +0.20 | +0.70 | +0.45 | +0.25 |

## ATL @ WAS
Sim margin +6.6 (home-away) / total 40.1  |  Vegas +5.5 / 42.5  |  noise floor +/-0.76 margin, 0.25 total; interaction residual -2.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ATL | QB | -5.05 | -1.85 | -3.45 | +1.60 |
| ATL | PASS_CATCHERS | -1.82 | -0.69 | -1.25 | +0.56 |
| WAS | OL_RUN | +1.20 | +1.03 | +1.12 | -0.09 |
| WAS | DL_PASS | -1.06 | -0.15 | -0.61 | +0.45 |
| ATL | OL_RUN | -1.02 | -0.55 | -0.79 | +0.23 |
| ATL | DL_RUN | +0.96 | -0.88 | +0.04 | -0.92 |
| WAS | DL_RUN | +0.86 | -0.17 | +0.35 | -0.51 |
| ATL | OL_PASS | +0.70 | +0.29 | +0.49 | -0.21 |
| WAS | QB | -0.55 | -0.83 | -0.69 | -0.14 |
| ATL | RB | -0.55 | -0.25 | -0.40 | +0.15 |
| ATL | COACH | -0.52 | -0.86 | -0.69 | -0.17 |
| ATL | DL_PASS | -0.49 | +0.41 | -0.04 | +0.45 |
| WAS | OL_PASS | -0.47 | -0.36 | -0.41 | +0.06 |
| WAS | PASS_CATCHERS | +0.38 | +0.13 | +0.26 | -0.12 |
| WAS | RB | +0.28 | +0.45 | +0.36 | +0.08 |
| WAS | COACH | +0.21 | -0.37 | -0.08 | -0.29 |

## NYJ @ ARI
Sim margin -4.7 (home-away) / total 41.9  |  Vegas -3.0 / 45.5  |  noise floor +/-0.05 margin, 0.31 total; interaction residual -0.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ARI | OL_PASS | -2.00 | -0.32 | -1.16 | +0.84 |
| ARI | QB | -1.82 | -1.04 | -1.43 | +0.39 |
| ARI | DL_PASS | -1.13 | +0.81 | -0.16 | +0.97 |
| NYJ | DL_PASS | +0.96 | -0.30 | +0.33 | -0.63 |
| NYJ | OL_RUN | -0.57 | -0.64 | -0.60 | -0.03 |
| ARI | OL_RUN | +0.36 | +0.52 | +0.44 | +0.08 |
| NYJ | COACH | -0.35 | -1.18 | -0.76 | -0.41 |
| ARI | COACH | -0.25 | +0.04 | -0.10 | +0.15 |
| NYJ | RB | -0.20 | +0.46 | +0.13 | +0.33 |
| ARI | PASS_CATCHERS | +0.17 | +1.89 | +1.03 | +0.86 |
| NYJ | PASS_CATCHERS | +0.16 | -0.88 | -0.36 | -0.52 |
| NYJ | OL_PASS | +0.13 | +0.36 | +0.24 | +0.12 |
| ARI | RB | +0.09 | -0.32 | -0.12 | -0.21 |
| ARI | DL_RUN | +0.09 | +0.53 | +0.31 | +0.22 |
| NYJ | QB | +0.08 | -0.41 | -0.17 | -0.24 |
| NYJ | DL_RUN | -0.01 | +0.66 | +0.32 | +0.34 |

## DAL @ LA
Sim margin -7.9 (home-away) / total 43.9  |  Vegas +6.5 / 51.5  |  noise floor +/-0.76 margin, 0.01 total; interaction residual -6.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DAL | QB | +3.87 | +1.07 | +2.47 | -1.40 |
| DAL | DL_PASS | +3.86 | -3.16 | +0.35 | -3.51 |
| DAL | DL_RUN | -2.27 | +1.31 | -0.48 | +1.79 |
| LA | OL_RUN | +1.74 | +0.87 | +1.31 | -0.44 |
| DAL | PASS_CATCHERS | -1.37 | -1.09 | -1.23 | +0.14 |
| DAL | COACH | -1.07 | -0.49 | -0.78 | +0.29 |
| DAL | OL_PASS | +0.97 | -0.22 | +0.37 | -0.60 |
| LA | DL_PASS | -0.79 | +0.15 | -0.32 | +0.47 |
| LA | COACH | +0.68 | -0.74 | -0.03 | -0.71 |
| LA | RB | +0.47 | -0.54 | -0.04 | -0.50 |
| LA | OL_PASS | +0.30 | +0.02 | +0.16 | -0.14 |
| LA | PASS_CATCHERS | +0.24 | -1.11 | -0.43 | -0.67 |
| LA | DL_RUN | +0.23 | -0.39 | -0.08 | -0.31 |
| DAL | OL_RUN | +0.06 | -0.07 | -0.00 | -0.06 |
| LA | QB | +0.06 | -1.36 | -0.65 | -0.71 |
| DAL | RB | -0.02 | -0.07 | -0.04 | -0.03 |

## DEN @ LV
Sim margin -6.6 (home-away) / total 40.8  |  Vegas -4.5 / 43.5  |  noise floor +/-0.11 margin, 0.65 total; interaction residual -1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LV | PASS_CATCHERS | -2.57 | -1.78 | -2.18 | +0.40 |
| DEN | QB | -1.60 | -1.37 | -1.49 | +0.11 |
| LV | OL_RUN | -1.55 | -0.49 | -1.02 | +0.53 |
| DEN | RB | +1.50 | +0.93 | +1.22 | -0.29 |
| LV | OL_PASS | -1.45 | -0.51 | -0.98 | +0.47 |
| LV | QB | -1.31 | +0.08 | -0.61 | +0.69 |
| DEN | OL_PASS | -1.28 | -0.56 | -0.92 | +0.36 |
| DEN | PASS_CATCHERS | -1.15 | -0.92 | -1.03 | +0.12 |
| DEN | DL_PASS | +0.88 | +0.39 | +0.63 | -0.24 |
| LV | COACH | -0.44 | -0.51 | -0.48 | -0.04 |
| LV | DL_PASS | +0.40 | -0.22 | +0.09 | -0.31 |
| LV | DL_RUN | -0.38 | -0.18 | -0.28 | +0.10 |
| DEN | OL_RUN | -0.30 | -0.08 | -0.19 | +0.11 |
| DEN | DL_RUN | -0.23 | -0.37 | -0.30 | -0.07 |
| LV | RB | +0.22 | +0.29 | +0.26 | +0.03 |
| DEN | COACH | -0.06 | -0.13 | -0.10 | -0.03 |

## DET @ MIN
Sim margin -5.8 (home-away) / total 45.4  |  Vegas +2.5 / 45.5  |  noise floor +/-0.50 margin, 0.23 total; interaction residual +2.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DET | OL_PASS | +3.09 | +0.77 | +1.93 | -1.16 |
| MIN | DL_RUN | -1.53 | +0.33 | -0.60 | +0.93 |
| DET | PASS_CATCHERS | +1.45 | +0.01 | +0.73 | -0.72 |
| DET | QB | +1.41 | +0.09 | +0.75 | -0.66 |
| DET | RB | +1.18 | +0.19 | +0.68 | -0.49 |
| MIN | OL_RUN | -1.03 | -1.19 | -1.11 | -0.08 |
| MIN | PASS_CATCHERS | +0.98 | -0.97 | +0.01 | -0.97 |
| DET | OL_RUN | +0.66 | -0.67 | -0.01 | -0.67 |
| MIN | DL_PASS | +0.54 | -0.82 | -0.14 | -0.68 |
| DET | DL_PASS | -0.53 | -0.65 | -0.59 | -0.06 |
| MIN | OL_PASS | +0.47 | -0.55 | -0.04 | -0.51 |
| MIN | COACH | -0.26 | -0.22 | -0.24 | +0.02 |
| DET | COACH | +0.17 | -0.13 | +0.02 | -0.15 |
| DET | DL_RUN | +0.07 | -0.94 | -0.43 | -0.51 |
| MIN | RB | +0.02 | -0.87 | -0.42 | -0.44 |
| MIN | QB | -0.00 | -1.50 | -0.75 | -0.75 |

## NE @ KC
Sim margin +6.2 (home-away) / total 44.3  |  Vegas +9.5 / 42.5  |  noise floor +/-0.33 margin, 0.42 total; interaction residual -2.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NE | QB | -3.90 | -1.02 | -2.46 | +1.44 |
| KC | QB | +2.80 | -1.11 | +0.84 | -1.96 |
| NE | OL_PASS | -2.74 | -1.34 | -2.04 | +0.70 |
| KC | OL_PASS | +2.07 | +1.23 | +1.65 | -0.42 |
| KC | DL_PASS | -1.53 | +0.61 | -0.46 | +1.07 |
| KC | RB | +1.33 | +1.11 | +1.22 | -0.11 |
| KC | DL_RUN | -1.13 | +0.69 | -0.22 | +0.91 |
| KC | PASS_CATCHERS | -1.07 | -0.51 | -0.79 | +0.28 |
| NE | DL_PASS | -0.95 | -0.07 | -0.51 | +0.44 |
| NE | PASS_CATCHERS | +0.94 | +1.41 | +1.17 | +0.23 |
| NE | COACH | +0.34 | -0.06 | +0.14 | -0.20 |
| NE | DL_RUN | +0.30 | -0.51 | -0.11 | -0.40 |
| KC | COACH | +0.26 | +0.84 | +0.55 | +0.29 |
| NE | RB | +0.23 | -0.68 | -0.23 | -0.46 |
| NE | OL_RUN | +0.06 | -0.44 | -0.19 | -0.25 |
| KC | OL_RUN | +0.00 | -0.28 | -0.14 | -0.14 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.21 | 0.88 |
| OL_PASS | 1.06 | 0.53 |
| PASS_CATCHERS | 1.00 | 0.88 |
| DL_PASS | 0.89 | 0.60 |
| DL_RUN | 0.76 | 0.58 |
| OL_RUN | 0.70 | 0.51 |
| RB | 0.43 | 0.51 |
| COACH | 0.35 | 0.56 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.06 | -0.27 |
| DL_PASS | +0.06 | -0.16 |
| DL_RUN | -0.10 | +0.06 |
| OL_PASS | +0.01 | +0.01 |
| OL_RUN | -0.01 | +0.01 |
| PASS_CATCHERS | -0.41 | -0.25 |
| QB | -0.27 | -0.25 |
| RB | +0.19 | +0.17 |
