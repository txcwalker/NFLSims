# Sim attribution -- Week 12 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin -0.96 (home field), total 42.6.

## GB @ LA
Sim margin -3.5 (home-away) / total 49.5  |  Vegas +2.5 / 44.5  |  noise floor +/-0.27 margin, 0.15 total; interaction residual -3.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | QB | +5.43 | +4.56 | +5.00 | -0.43 |
| GB | PASS_CATCHERS | +2.84 | +3.26 | +3.05 | +0.21 |
| LA | DL_RUN | +1.67 | -0.68 | +0.50 | -1.18 |
| GB | DL_RUN | -1.09 | +0.39 | -0.35 | +0.74 |
| LA | OL_RUN | +1.07 | +0.66 | +0.87 | -0.20 |
| LA | OL_PASS | +0.99 | +1.10 | +1.04 | +0.05 |
| GB | OL_PASS | -0.73 | -0.70 | -0.72 | +0.02 |
| GB | OL_RUN | -0.72 | -0.37 | -0.54 | +0.18 |
| GB | DL_PASS | -0.56 | +0.26 | -0.15 | +0.41 |
| LA | DL_PASS | +0.49 | -0.06 | +0.21 | -0.28 |
| GB | COACH | -0.41 | +0.40 | -0.01 | +0.41 |
| GB | RB | -0.39 | +0.87 | +0.24 | +0.63 |
| LA | COACH | +0.27 | -0.05 | +0.11 | -0.16 |
| LA | PASS_CATCHERS | +0.25 | +1.45 | +0.85 | +0.60 |
| LA | QB | +0.07 | -1.58 | -0.76 | -0.83 |
| LA | RB | +0.03 | +0.21 | +0.12 | +0.09 |

## CHI @ DET
Sim margin -1.4 (home-away) / total 38.7  |  Vegas -2.5 / 55.5  |  noise floor +/-0.39 margin, 0.33 total; interaction residual +3.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DET | DL_PASS | +4.39 | -2.73 | +0.83 | -3.56 |
| CHI | QB | +3.01 | +1.23 | +2.12 | -0.89 |
| CHI | DL_PASS | +2.06 | -1.59 | +0.24 | -1.83 |
| DET | QB | +1.94 | +0.11 | +1.02 | -0.92 |
| CHI | PASS_CATCHERS | +1.69 | +0.83 | +1.26 | -0.43 |
| CHI | DL_RUN | +1.52 | -0.59 | +0.46 | -1.05 |
| DET | OL_PASS | -1.42 | -0.67 | -1.05 | +0.38 |
| CHI | OL_PASS | +1.34 | +0.84 | +1.09 | -0.25 |
| DET | DL_RUN | +0.67 | -0.56 | +0.05 | -0.61 |
| CHI | RB | +0.53 | -0.21 | +0.16 | -0.37 |
| DET | PASS_CATCHERS | -0.31 | +0.38 | +0.03 | +0.35 |
| DET | COACH | -0.17 | -0.28 | -0.22 | -0.06 |
| DET | RB | -0.15 | +0.34 | +0.10 | +0.24 |
| DET | OL_RUN | -0.13 | -0.02 | -0.07 | +0.06 |
| CHI | COACH | -0.04 | +0.18 | +0.07 | +0.11 |
| CHI | OL_RUN | +0.02 | -0.32 | -0.15 | -0.17 |

## PHI @ DAL
Sim margin +3.6 (home-away) / total 34.9  |  Vegas +8.5 / 47.5  |  noise floor +/-1.28 margin, 0.26 total; interaction residual +12.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DAL | DL_PASS | +3.05 | -1.76 | +0.65 | -2.41 |
| DAL | PASS_CATCHERS | -3.05 | -1.85 | -2.45 | +0.60 |
| PHI | DL_RUN | +3.01 | -0.71 | +1.15 | -1.86 |
| DAL | DL_RUN | -1.98 | +1.10 | -0.44 | +1.54 |
| PHI | PASS_CATCHERS | -1.62 | -1.35 | -1.48 | +0.14 |
| PHI | QB | +1.46 | +0.75 | +1.11 | -0.35 |
| PHI | OL_PASS | -1.30 | -0.73 | -1.01 | +0.28 |
| PHI | OL_RUN | -1.27 | -0.67 | -0.97 | +0.30 |
| PHI | DL_PASS | +1.15 | +0.42 | +0.78 | -0.37 |
| DAL | COACH | -0.94 | +0.23 | -0.35 | +0.58 |
| DAL | QB | -0.86 | -0.20 | -0.53 | +0.33 |
| PHI | COACH | +0.80 | -0.50 | +0.15 | -0.65 |
| DAL | OL_RUN | -0.75 | -0.37 | -0.56 | +0.19 |
| DAL | RB | -0.55 | +0.59 | +0.02 | +0.57 |
| DAL | OL_PASS | -0.54 | -0.34 | -0.44 | +0.10 |
| PHI | RB | +0.19 | -0.18 | +0.01 | -0.19 |

## KC @ BUF
Sim margin +3.1 (home-away) / total 49.3  |  Vegas +3.0 / 47.5  |  noise floor +/-0.09 margin, 0.43 total; interaction residual +6.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BUF | QB | +4.34 | +1.73 | +3.03 | -1.31 |
| KC | QB | +4.31 | +1.60 | +2.95 | -1.35 |
| KC | OL_PASS | +1.35 | +1.13 | +1.24 | -0.11 |
| KC | OL_RUN | +1.20 | +1.06 | +1.13 | -0.07 |
| BUF | DL_PASS | +0.91 | -1.11 | -0.10 | -1.01 |
| BUF | DL_RUN | -0.91 | +0.35 | -0.28 | +0.63 |
| KC | RB | +0.67 | +0.69 | +0.68 | +0.01 |
| BUF | RB | +0.63 | +0.66 | +0.64 | +0.02 |
| KC | PASS_CATCHERS | +0.55 | +0.67 | +0.61 | +0.06 |
| KC | DL_PASS | -0.44 | +0.91 | +0.23 | +0.68 |
| BUF | OL_RUN | +0.40 | +1.27 | +0.84 | +0.44 |
| BUF | COACH | -0.33 | +0.48 | +0.08 | +0.40 |
| BUF | OL_PASS | +0.20 | -0.23 | -0.01 | -0.21 |
| KC | COACH | -0.13 | +0.80 | +0.34 | +0.46 |
| KC | DL_RUN | +0.11 | +0.23 | +0.17 | +0.06 |
| BUF | PASS_CATCHERS | -0.10 | +0.63 | +0.27 | +0.36 |

## DEN @ PIT
Sim margin -3.0 (home-away) / total 39.8  |  Vegas -3.0 / 38.5  |  noise floor +/-0.39 margin, 0.67 total; interaction residual -10.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DEN | PASS_CATCHERS | -2.40 | -0.46 | -1.43 | +0.97 |
| PIT | QB | -1.46 | -1.07 | -1.27 | +0.20 |
| DEN | QB | -1.41 | -0.34 | -0.87 | +0.54 |
| PIT | RB | +1.33 | +1.31 | +1.32 | -0.01 |
| PIT | DL_PASS | +1.07 | -0.04 | +0.52 | -0.56 |
| PIT | COACH | +1.05 | +0.57 | +0.81 | -0.24 |
| PIT | DL_RUN | +1.02 | +0.55 | +0.79 | -0.24 |
| DEN | OL_RUN | -0.97 | +0.42 | -0.28 | +0.70 |
| PIT | PASS_CATCHERS | -0.94 | -0.13 | -0.54 | +0.41 |
| DEN | RB | +0.94 | +1.21 | +1.08 | +0.13 |
| DEN | COACH | -0.70 | -0.11 | -0.40 | +0.29 |
| DEN | DL_RUN | -0.68 | +0.64 | -0.02 | +0.66 |
| PIT | OL_RUN | +0.62 | +0.19 | +0.41 | -0.22 |
| DEN | DL_PASS | +0.39 | -0.29 | +0.05 | -0.34 |
| PIT | OL_PASS | +0.26 | +0.18 | +0.22 | -0.04 |
| DEN | OL_PASS | -0.10 | +0.50 | +0.20 | +0.30 |

## BAL @ HOU
Sim margin +11.4 (home-away) / total 43.5  |  Vegas +6.5 / 47.5  |  noise floor +/-0.39 margin, 0.28 total; interaction residual -5.6

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +4.33 | +2.64 | +3.49 | -0.84 |
| HOU | DL_PASS | +2.70 | -0.80 | +0.95 | -1.75 |
| HOU | OL_PASS | +2.05 | +0.90 | +1.47 | -0.58 |
| BAL | QB | -1.86 | -0.56 | -1.21 | +0.65 |
| HOU | DL_RUN | +1.59 | +0.24 | +0.92 | -0.68 |
| BAL | PASS_CATCHERS | -1.42 | -0.06 | -0.74 | +0.68 |
| HOU | PASS_CATCHERS | +1.26 | +1.57 | +1.41 | +0.16 |
| BAL | OL_PASS | +1.06 | +0.07 | +0.56 | -0.50 |
| BAL | DL_PASS | -1.00 | +1.28 | +0.14 | +1.14 |
| BAL | RB | -0.89 | +0.03 | -0.43 | +0.46 |
| BAL | DL_RUN | -0.66 | +0.34 | -0.16 | +0.50 |
| BAL | COACH | -0.46 | +0.43 | -0.01 | +0.44 |
| HOU | OL_RUN | -0.20 | -0.37 | -0.28 | -0.08 |
| HOU | RB | +0.17 | +0.25 | +0.21 | +0.04 |
| BAL | OL_RUN | -0.16 | +0.38 | +0.11 | +0.27 |
| HOU | COACH | -0.08 | -0.07 | -0.08 | +0.01 |

## NYG @ IND
Sim margin -0.5 (home-away) / total 39.7  |  Vegas -6.5 / 41.5  |  noise floor +/-0.38 margin, 0.73 total; interaction residual -1.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -4.57 | -1.73 | -3.15 | +1.42 |
| NYG | QB | -4.28 | -1.18 | -2.73 | +1.55 |
| NYG | OL_RUN | -1.82 | -1.51 | -1.66 | +0.15 |
| IND | PASS_CATCHERS | -1.57 | -0.36 | -0.97 | +0.61 |
| IND | DL_PASS | +1.41 | -0.94 | +0.24 | -1.17 |
| NYG | DL_PASS | -1.18 | -0.64 | -0.91 | +0.27 |
| NYG | DL_RUN | +0.73 | -0.79 | -0.03 | -0.76 |
| IND | DL_RUN | -0.68 | -0.06 | -0.37 | +0.31 |
| NYG | OL_PASS | -0.47 | -0.80 | -0.64 | -0.17 |
| NYG | RB | +0.33 | -0.21 | +0.06 | -0.27 |
| IND | COACH | +0.28 | -0.54 | -0.13 | -0.41 |
| NYG | PASS_CATCHERS | +0.26 | +0.61 | +0.43 | +0.18 |
| NYG | COACH | -0.18 | -0.73 | -0.46 | -0.28 |
| IND | RB | +0.18 | +0.63 | +0.41 | +0.23 |
| IND | OL_PASS | -0.09 | -0.36 | -0.22 | -0.14 |
| IND | OL_RUN | +0.08 | -0.47 | -0.20 | -0.28 |

## TEN @ JAX
Sim margin +2.8 (home-away) / total 42.4  |  Vegas +14.5 / 47.5  |  noise floor +/-0.35 margin, 0.59 total; interaction residual -4.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| TEN | QB | -3.66 | -1.18 | -2.42 | +1.24 |
| TEN | DL_PASS | -2.37 | +0.01 | -1.18 | +1.19 |
| JAX | OL_PASS | +1.68 | +0.35 | +1.02 | -0.66 |
| JAX | PASS_CATCHERS | -1.05 | -0.15 | -0.60 | +0.45 |
| TEN | OL_PASS | -1.01 | +0.60 | -0.21 | +0.81 |
| JAX | DL_PASS | +0.73 | +0.04 | +0.39 | -0.34 |
| JAX | OL_RUN | -0.63 | -0.50 | -0.57 | +0.07 |
| TEN | RB | -0.51 | -0.05 | -0.28 | +0.23 |
| TEN | PASS_CATCHERS | -0.45 | +0.35 | -0.05 | +0.40 |
| JAX | RB | +0.43 | +0.99 | +0.71 | +0.28 |
| TEN | OL_RUN | +0.42 | +0.56 | +0.49 | +0.07 |
| JAX | DL_RUN | +0.40 | -0.09 | +0.16 | -0.25 |
| JAX | COACH | -0.39 | -0.71 | -0.55 | -0.16 |
| JAX | QB | -0.28 | +0.57 | +0.15 | +0.42 |
| TEN | COACH | -0.08 | -1.07 | -0.57 | -0.50 |
| TEN | DL_RUN | -0.02 | +0.15 | +0.06 | +0.08 |

## NYJ @ MIA
Sim margin -9.1 (home-away) / total 41.8  |  Vegas -3.5 / 40.5  |  noise floor +/-0.31 margin, 0.17 total; interaction residual +2.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | QB | -3.71 | -1.73 | -2.72 | +0.99 |
| NYJ | QB | +2.39 | +1.96 | +2.18 | -0.21 |
| NYJ | DL_PASS | +2.29 | -0.78 | +0.76 | -1.53 |
| NYJ | DL_RUN | -1.64 | +0.71 | -0.47 | +1.17 |
| MIA | OL_PASS | -1.49 | -0.15 | -0.82 | +0.67 |
| NYJ | OL_RUN | +1.15 | +0.59 | +0.87 | -0.28 |
| MIA | DL_RUN | -1.06 | +0.70 | -0.18 | +0.88 |
| MIA | RB | -0.97 | +0.56 | -0.21 | +0.77 |
| MIA | OL_RUN | -0.96 | -0.60 | -0.78 | +0.18 |
| NYJ | RB | +0.85 | +0.61 | +0.73 | -0.12 |
| MIA | PASS_CATCHERS | +0.63 | +1.21 | +0.92 | +0.29 |
| NYJ | PASS_CATCHERS | -0.57 | -0.29 | -0.43 | +0.14 |
| MIA | DL_PASS | +0.47 | -0.38 | +0.05 | -0.42 |
| NYJ | OL_PASS | -0.40 | -0.27 | -0.34 | +0.07 |
| NYJ | COACH | -0.19 | -0.39 | -0.29 | -0.10 |
| MIA | COACH | +0.00 | -0.25 | -0.13 | -0.13 |

## ATL @ MIN
Sim margin +9.1 (home-away) / total 37.1  |  Vegas +7.0 / 42.5  |  noise floor +/-0.04 margin, 0.58 total; interaction residual +0.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIN | DL_PASS | +3.55 | -3.24 | +0.16 | -3.40 |
| ATL | QB | -3.43 | -1.45 | -2.44 | +0.99 |
| ATL | PASS_CATCHERS | -2.88 | -2.33 | -2.60 | +0.27 |
| ATL | DL_RUN | -2.41 | +1.10 | -0.65 | +1.75 |
| ATL | DL_PASS | +2.01 | -1.67 | +0.17 | -1.84 |
| MIN | PASS_CATCHERS | -1.83 | -2.03 | -1.93 | -0.10 |
| MIN | OL_PASS | +0.80 | -1.08 | -0.14 | -0.94 |
| ATL | OL_PASS | +0.68 | -0.79 | -0.05 | -0.74 |
| ATL | RB | -0.49 | -1.17 | -0.83 | -0.34 |
| MIN | DL_RUN | -0.48 | -0.93 | -0.71 | -0.22 |
| MIN | QB | +0.47 | -0.76 | -0.15 | -0.62 |
| MIN | RB | -0.43 | -0.99 | -0.71 | -0.28 |
| MIN | COACH | +0.42 | -0.59 | -0.08 | -0.51 |
| MIN | OL_RUN | +0.38 | -0.17 | +0.10 | -0.28 |
| ATL | OL_RUN | +0.21 | -1.03 | -0.41 | -0.62 |
| ATL | COACH | +0.15 | -1.10 | -0.48 | -0.62 |

## NE @ LAC
Sim margin -8.8 (home-away) / total 40.2  |  Vegas +1.5 / 35.5  |  noise floor +/-0.00 margin, 0.16 total; interaction residual -1.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LAC | QB | -2.10 | -1.15 | -1.62 | +0.47 |
| NE | PASS_CATCHERS | +1.81 | +0.91 | +1.36 | -0.45 |
| LAC | OL_PASS | -1.66 | -0.76 | -1.21 | +0.45 |
| LAC | DL_PASS | -1.56 | +0.92 | -0.32 | +1.24 |
| NE | DL_PASS | +0.90 | -0.15 | +0.37 | -0.53 |
| NE | OL_PASS | -0.88 | -1.44 | -1.16 | -0.28 |
| NE | QB | -0.74 | -1.07 | -0.91 | -0.17 |
| LAC | PASS_CATCHERS | -0.70 | -0.96 | -0.83 | -0.13 |
| LAC | OL_RUN | +0.51 | -0.22 | +0.15 | -0.36 |
| NE | COACH | -0.30 | -0.47 | -0.38 | -0.08 |
| NE | RB | +0.27 | +0.02 | +0.15 | -0.13 |
| LAC | COACH | +0.20 | -0.49 | -0.15 | -0.35 |
| LAC | RB | -0.08 | +0.31 | +0.11 | +0.19 |
| NE | OL_RUN | -0.03 | +0.14 | +0.05 | +0.08 |
| LAC | DL_RUN | +0.03 | +0.31 | +0.17 | +0.14 |
| NE | DL_RUN | +0.02 | +0.04 | +0.03 | +0.01 |

## WAS @ ARI
Sim margin -9.3 (home-away) / total 45.3  |  Vegas -7.5 / 42.5  |  noise floor +/-0.03 margin, 0.51 total; interaction residual +1.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| WAS | QB | +2.91 | +2.76 | +2.83 | -0.07 |
| ARI | OL_PASS | -1.82 | +0.61 | -0.61 | +1.21 |
| ARI | DL_PASS | -0.99 | +0.94 | -0.03 | +0.97 |
| WAS | DL_RUN | +0.76 | -0.28 | +0.24 | -0.52 |
| WAS | PASS_CATCHERS | +0.69 | +0.92 | +0.80 | +0.12 |
| WAS | RB | +0.52 | +0.73 | +0.62 | +0.11 |
| WAS | COACH | +0.52 | +0.02 | +0.27 | -0.25 |
| ARI | PASS_CATCHERS | -0.44 | +0.21 | -0.12 | +0.33 |
| ARI | RB | -0.43 | +0.96 | +0.27 | +0.69 |
| WAS | OL_PASS | +0.38 | +0.29 | +0.34 | -0.05 |
| ARI | QB | -0.38 | -0.21 | -0.30 | +0.08 |
| WAS | OL_RUN | +0.24 | +0.01 | +0.13 | -0.11 |
| ARI | DL_RUN | -0.21 | +1.23 | +0.51 | +0.72 |
| WAS | DL_PASS | -0.12 | +0.57 | +0.23 | +0.34 |
| ARI | OL_RUN | +0.06 | +0.23 | +0.14 | +0.08 |
| ARI | COACH | -0.05 | +0.19 | +0.07 | +0.12 |

## SEA @ SF
Sim margin +12.6 (home-away) / total 42.7  |  Vegas +3.0 / 46.5  |  noise floor +/-0.94 margin, 0.76 total; interaction residual -9.1

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +6.87 | +2.96 | +4.91 | -1.95 |
| SEA | QB | -3.97 | -0.02 | -2.00 | +1.97 |
| SEA | PASS_CATCHERS | -2.67 | +0.17 | -1.25 | +1.42 |
| SF | OL_RUN | +2.33 | +1.88 | +2.11 | -0.22 |
| SF | PASS_CATCHERS | +1.74 | +1.33 | +1.53 | -0.20 |
| SF | DL_RUN | +1.65 | +0.38 | +1.01 | -0.63 |
| SF | RB | +1.20 | +1.11 | +1.16 | -0.05 |
| SEA | OL_RUN | -0.86 | +0.89 | +0.01 | +0.88 |
| SEA | DL_PASS | +0.78 | -0.22 | +0.28 | -0.50 |
| SEA | OL_PASS | -0.76 | +0.78 | +0.01 | +0.77 |
| SF | COACH | +0.67 | +1.22 | +0.94 | +0.28 |
| SEA | RB | -0.65 | +1.16 | +0.26 | +0.91 |
| SF | DL_PASS | -0.58 | +0.94 | +0.18 | +0.76 |
| SEA | COACH | -0.43 | +0.79 | +0.18 | +0.61 |
| SF | OL_PASS | +0.27 | +1.00 | +0.63 | +0.36 |
| SEA | DL_RUN | +0.05 | -0.00 | +0.02 | -0.03 |

## CAR @ TB
Sim margin +0.8 (home-away) / total 36.7  |  Vegas +3.0 / 43.5  |  noise floor +/-0.20 margin, 0.53 total; interaction residual -1.4

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CAR | QB | -4.65 | -1.13 | -2.89 | +1.76 |
| TB | PASS_CATCHERS | -2.63 | -1.25 | -1.94 | +0.69 |
| TB | QB | -1.61 | +0.12 | -0.75 | +0.87 |
| CAR | DL_PASS | -1.57 | +0.63 | -0.47 | +1.10 |
| CAR | PASS_CATCHERS | -1.44 | -1.18 | -1.31 | +0.13 |
| CAR | OL_PASS | -1.19 | +0.62 | -0.28 | +0.91 |
| CAR | DL_RUN | +0.86 | +0.19 | +0.53 | -0.34 |
| TB | OL_PASS | -0.76 | -0.15 | -0.46 | +0.31 |
| TB | DL_RUN | +0.58 | -0.44 | +0.07 | -0.51 |
| TB | COACH | -0.21 | -0.48 | -0.34 | -0.13 |
| CAR | RB | -0.20 | +0.27 | +0.04 | +0.23 |
| TB | OL_RUN | -0.14 | +0.27 | +0.07 | +0.21 |
| TB | DL_PASS | -0.13 | +0.42 | +0.14 | +0.28 |
| TB | RB | -0.11 | -0.06 | -0.08 | +0.03 |
| CAR | COACH | -0.09 | +0.55 | +0.23 | +0.32 |
| CAR | OL_RUN | -0.01 | +0.33 | +0.16 | +0.17 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.73 | 1.30 |
| DL_PASS | 1.39 | 0.85 |
| PASS_CATCHERS | 1.35 | 0.96 |
| DL_RUN | 0.95 | 0.49 |
| OL_PASS | 0.92 | 0.62 |
| OL_RUN | 0.62 | 0.55 |
| RB | 0.50 | 0.59 |
| COACH | 0.34 | 0.49 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | -0.03 | -0.07 |
| DL_PASS | +0.64 | -0.32 |
| DL_RUN | +0.10 | +0.13 |
| OL_PASS | -0.13 | +0.02 |
| OL_RUN | +0.00 | +0.08 |
| PASS_CATCHERS | -0.51 | +0.08 |
| QB | -0.05 | +0.20 |
| RB | +0.09 | +0.38 |
