# Sim attribution -- Week 9 (quick tier, 2500 iterations/variant)

Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a league-average replacement (positive = helps that team). `total` effect = change in combined score when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.

League baseline (all units average): margin +0.01 (home field), total 43.9.

## JAX @ BAL
Sim margin -2.4 (home-away) / total 39.4  |  Vegas -8.5 / 40.5  |  noise floor +/-0.09 margin, 0.34 total; interaction residual -1.9

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BAL | OL_PASS | -1.30 | -0.22 | -0.76 | +0.54 |
| JAX | DL_PASS | -1.19 | +0.85 | -0.17 | +1.02 |
| JAX | DL_RUN | +1.14 | -0.73 | +0.21 | -0.93 |
| BAL | QB | -1.05 | -2.20 | -1.62 | -0.58 |
| BAL | PASS_CATCHERS | +0.74 | +1.09 | +0.91 | +0.17 |
| BAL | OL_RUN | -0.61 | +0.27 | -0.17 | +0.44 |
| JAX | OL_PASS | -0.56 | +0.05 | -0.25 | +0.31 |
| JAX | COACH | -0.51 | +0.28 | -0.11 | +0.40 |
| JAX | PASS_CATCHERS | -0.50 | -0.60 | -0.55 | -0.05 |
| BAL | COACH | -0.39 | -0.15 | -0.27 | +0.12 |
| JAX | QB | +0.34 | +1.11 | +0.72 | +0.39 |
| BAL | DL_RUN | +0.33 | +0.27 | +0.30 | -0.03 |
| BAL | DL_PASS | +0.32 | +0.14 | +0.23 | -0.09 |
| BAL | RB | -0.27 | +0.43 | +0.08 | +0.35 |
| JAX | OL_RUN | -0.25 | -0.14 | -0.20 | +0.06 |
| JAX | RB | +0.07 | +0.48 | +0.27 | +0.21 |

## CIN @ ATL
Sim margin -15.7 (home-away) / total 40.7  |  Vegas -3.0 / 52.5  |  noise floor +/-0.30 margin, 0.72 total; interaction residual -7.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ATL | DL_PASS | +5.05 | -4.51 | +0.27 | -4.78 |
| CIN | QB | +4.50 | +1.15 | +2.82 | -1.67 |
| ATL | QB | -4.07 | -1.77 | -2.92 | +1.15 |
| ATL | PASS_CATCHERS | -2.70 | -0.96 | -1.83 | +0.87 |
| CIN | DL_PASS | +1.80 | -0.38 | +0.71 | -1.09 |
| CIN | PASS_CATCHERS | +1.29 | +0.20 | +0.74 | -0.55 |
| CIN | OL_RUN | +1.12 | +0.70 | +0.91 | -0.21 |
| ATL | OL_PASS | +0.78 | +0.30 | +0.54 | -0.24 |
| ATL | COACH | +0.66 | -0.83 | -0.08 | -0.75 |
| ATL | OL_RUN | -0.57 | -0.55 | -0.56 | +0.01 |
| CIN | OL_PASS | -0.53 | -0.96 | -0.74 | -0.22 |
| CIN | COACH | -0.44 | +0.13 | -0.15 | +0.29 |
| CIN | DL_RUN | -0.31 | -0.13 | -0.22 | +0.09 |
| ATL | DL_RUN | -0.31 | +0.22 | -0.05 | +0.27 |
| CIN | RB | -0.19 | -0.26 | -0.23 | -0.03 |
| ATL | RB | +0.05 | -0.07 | -0.01 | -0.06 |

## DEN @ CAR
Sim margin -4.9 (home-away) / total 35.1  |  Vegas -2.5 / 44.5  |  noise floor +/-0.11 margin, 0.68 total; interaction residual -2.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| DEN | QB | -4.73 | -2.74 | -3.74 | +0.99 |
| CAR | QB | -4.04 | -1.29 | -2.67 | +1.37 |
| DEN | DL_PASS | +1.83 | -1.35 | +0.24 | -1.59 |
| DEN | PASS_CATCHERS | -1.77 | -0.89 | -1.33 | +0.44 |
| CAR | PASS_CATCHERS | -1.47 | -1.49 | -1.48 | -0.01 |
| CAR | OL_PASS | -1.30 | -0.22 | -0.76 | +0.54 |
| DEN | RB | +1.05 | +0.45 | +0.75 | -0.30 |
| DEN | DL_RUN | +1.01 | -1.01 | +0.00 | -1.01 |
| CAR | RB | +0.83 | +0.28 | +0.56 | -0.28 |
| CAR | DL_PASS | -0.73 | -0.07 | -0.40 | +0.33 |
| DEN | OL_RUN | -0.56 | -0.81 | -0.69 | -0.13 |
| CAR | COACH | +0.47 | -0.52 | -0.02 | -0.50 |
| CAR | DL_RUN | +0.43 | -0.44 | -0.00 | -0.43 |
| CAR | OL_RUN | -0.32 | -0.69 | -0.50 | -0.19 |
| DEN | COACH | +0.25 | -0.89 | -0.32 | -0.57 |
| DEN | OL_PASS | +0.04 | -0.33 | -0.15 | -0.19 |

## DAL @ IND
Sim margin -7.2 (home-away) / total 39.9  |  Vegas -4.5 / 51.5  |  noise floor +/-0.37 margin, 0.38 total; interaction residual -1.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| IND | QB | -4.81 | -0.23 | -2.52 | +2.29 |
| DAL | PASS_CATCHERS | -3.61 | -2.09 | -2.85 | +0.76 |
| DAL | OL_PASS | +2.24 | +1.39 | +1.82 | -0.42 |
| IND | PASS_CATCHERS | -2.11 | -0.82 | -1.46 | +0.64 |
| IND | DL_RUN | -1.41 | +1.59 | +0.09 | +1.50 |
| DAL | DL_RUN | -0.61 | +0.63 | +0.01 | +0.62 |
| IND | COACH | +0.59 | +0.19 | +0.39 | -0.20 |
| IND | OL_PASS | -0.54 | +0.43 | -0.06 | +0.48 |
| DAL | RB | -0.34 | +0.58 | +0.12 | +0.46 |
| IND | DL_PASS | -0.31 | +0.79 | +0.24 | +0.55 |
| DAL | COACH | -0.23 | +0.84 | +0.31 | +0.53 |
| DAL | DL_PASS | +0.22 | +0.26 | +0.24 | +0.02 |
| DAL | OL_RUN | +0.14 | +0.92 | +0.53 | +0.39 |
| IND | OL_RUN | +0.14 | +0.71 | +0.43 | +0.28 |
| IND | RB | +0.13 | +1.15 | +0.64 | +0.51 |
| DAL | QB | +0.03 | -0.53 | -0.25 | -0.28 |

## NYJ @ KC
Sim margin -2.8 (home-away) / total 46.6  |  Vegas +9.5 / 47.5  |  noise floor +/-0.54 margin, 0.08 total; interaction residual -6.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| KC | QB | +3.06 | -1.97 | +0.54 | -2.51 |
| KC | DL_PASS | -1.96 | +1.25 | -0.35 | +1.61 |
| KC | OL_PASS | +1.84 | +0.44 | +1.14 | -0.70 |
| NYJ | OL_PASS | -1.49 | -0.54 | -1.02 | +0.48 |
| NYJ | PASS_CATCHERS | +1.16 | +1.42 | +1.29 | +0.13 |
| NYJ | QB | +1.12 | +1.56 | +1.34 | +0.22 |
| NYJ | DL_PASS | +1.00 | -1.29 | -0.15 | -1.15 |
| NYJ | COACH | -0.85 | -0.78 | -0.82 | +0.04 |
| KC | PASS_CATCHERS | +0.85 | +0.82 | +0.83 | -0.01 |
| KC | OL_RUN | +0.53 | -0.52 | +0.00 | -0.52 |
| KC | COACH | +0.43 | +0.15 | +0.29 | -0.14 |
| NYJ | OL_RUN | +0.41 | +0.49 | +0.45 | +0.04 |
| NYJ | RB | +0.25 | +0.79 | +0.52 | +0.27 |
| NYJ | DL_RUN | +0.12 | +0.26 | +0.19 | +0.07 |
| KC | DL_RUN | +0.08 | +0.57 | +0.33 | +0.24 |
| KC | RB | +0.06 | +0.44 | +0.25 | +0.19 |

## DET @ MIA
Sim margin -5.9 (home-away) / total 42.2  |  Vegas -6.5 / 50.5  |  noise floor +/-0.26 margin, 0.80 total; interaction residual -8.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| MIA | OL_RUN | +1.53 | -0.15 | +0.69 | -0.84 |
| MIA | PASS_CATCHERS | +1.42 | +0.67 | +1.05 | -0.37 |
| MIA | DL_RUN | -1.18 | +0.43 | -0.38 | +0.81 |
| MIA | COACH | +1.11 | -1.21 | -0.05 | -1.16 |
| MIA | OL_PASS | -1.08 | -2.11 | -1.59 | -0.52 |
| DET | PASS_CATCHERS | +1.01 | -0.01 | +0.50 | -0.51 |
| MIA | QB | -0.86 | -0.03 | -0.45 | +0.41 |
| DET | COACH | -0.76 | -0.64 | -0.70 | +0.06 |
| DET | OL_RUN | -0.72 | -0.54 | -0.63 | +0.09 |
| DET | OL_PASS | -0.67 | -0.11 | -0.39 | +0.28 |
| DET | DL_PASS | +0.40 | -0.65 | -0.13 | -0.53 |
| MIA | DL_PASS | +0.35 | -0.54 | -0.09 | -0.44 |
| DET | DL_RUN | +0.33 | -0.45 | -0.06 | -0.39 |
| DET | RB | +0.16 | -0.13 | +0.02 | -0.15 |
| DET | QB | +0.06 | -0.92 | -0.43 | -0.49 |
| MIA | RB | +0.04 | -0.53 | -0.25 | -0.29 |

## CLE @ NO
Sim margin +2.7 (home-away) / total 38.4  |  Vegas +3.0 / 42.5  |  noise floor +/-0.70 margin, 0.94 total; interaction residual +0.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CLE | QB | -4.90 | -2.07 | -3.48 | +1.42 |
| NO | QB | -3.83 | -2.08 | -2.95 | +0.88 |
| CLE | OL_PASS | -1.70 | -0.79 | -1.24 | +0.45 |
| NO | DL_PASS | -1.54 | +0.04 | -0.75 | +0.79 |
| NO | OL_PASS | +1.43 | +0.44 | +0.94 | -0.50 |
| CLE | PASS_CATCHERS | -1.21 | -1.00 | -1.11 | +0.10 |
| NO | PASS_CATCHERS | -0.93 | -0.88 | -0.90 | +0.02 |
| NO | DL_RUN | -0.66 | -0.23 | -0.44 | +0.21 |
| NO | COACH | -0.32 | -0.86 | -0.59 | -0.27 |
| CLE | OL_RUN | -0.25 | -0.62 | -0.43 | -0.19 |
| CLE | DL_RUN | +0.21 | -0.64 | -0.22 | -0.43 |
| CLE | RB | -0.17 | -0.05 | -0.11 | +0.06 |
| NO | RB | -0.15 | -0.88 | -0.51 | -0.36 |
| NO | OL_RUN | -0.11 | -0.72 | -0.41 | -0.30 |
| CLE | DL_PASS | -0.05 | -0.82 | -0.43 | -0.38 |
| CLE | COACH | -0.03 | -0.74 | -0.39 | -0.36 |

## NYG @ PHI
Sim margin -1.6 (home-away) / total 38.9  |  Vegas -3.0 / 38.5  |  noise floor +/-0.11 margin, 0.20 total; interaction residual +1.8

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| NYG | QB | -5.37 | -1.77 | -3.57 | +1.80 |
| PHI | PASS_CATCHERS | -2.42 | -1.52 | -1.97 | +0.45 |
| PHI | OL_RUN | -2.36 | -1.57 | -1.97 | +0.40 |
| PHI | DL_PASS | -1.53 | +0.35 | -0.59 | +0.94 |
| NYG | OL_RUN | +0.94 | +0.39 | +0.67 | -0.28 |
| PHI | QB | +0.77 | -0.24 | +0.26 | -0.50 |
| NYG | RB | +0.75 | +0.17 | +0.46 | -0.29 |
| NYG | DL_PASS | -0.66 | +0.01 | -0.32 | +0.34 |
| NYG | PASS_CATCHERS | +0.62 | +0.87 | +0.75 | +0.12 |
| PHI | OL_PASS | -0.59 | -0.31 | -0.45 | +0.14 |
| PHI | DL_RUN | -0.53 | -0.52 | -0.53 | +0.01 |
| NYG | COACH | +0.42 | -1.08 | -0.33 | -0.75 |
| PHI | COACH | +0.28 | -1.15 | -0.44 | -0.72 |
| PHI | RB | -0.24 | -0.06 | -0.15 | +0.09 |
| NYG | OL_PASS | +0.12 | +0.08 | +0.10 | -0.02 |
| NYG | DL_RUN | -0.08 | -0.30 | -0.19 | -0.11 |

## LA @ WAS
Sim margin +1.7 (home-away) / total 45.2  |  Vegas -4.5 / 47.5  |  noise floor +/-0.28 margin, 0.64 total; interaction residual -6.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| LA | DL_PASS | -2.79 | +1.12 | -0.84 | +1.96 |
| WAS | QB | +2.65 | +2.45 | +2.55 | -0.10 |
| LA | PASS_CATCHERS | +1.79 | +0.79 | +1.29 | -0.50 |
| WAS | OL_RUN | +1.26 | +0.66 | +0.96 | -0.30 |
| LA | OL_PASS | +1.18 | +0.72 | +0.95 | -0.23 |
| WAS | DL_RUN | +0.84 | -0.83 | +0.01 | -0.84 |
| WAS | DL_PASS | +0.81 | +0.26 | +0.54 | -0.27 |
| WAS | COACH | +0.70 | -0.24 | +0.23 | -0.47 |
| LA | DL_RUN | +0.65 | -0.11 | +0.27 | -0.38 |
| LA | COACH | -0.57 | -0.03 | -0.30 | +0.27 |
| LA | OL_RUN | +0.52 | +0.32 | +0.42 | -0.10 |
| LA | QB | -0.43 | -1.51 | -0.97 | -0.54 |
| WAS | OL_PASS | +0.37 | -0.17 | +0.10 | -0.27 |
| WAS | RB | +0.32 | +0.37 | +0.34 | +0.03 |
| WAS | PASS_CATCHERS | +0.28 | -0.02 | +0.13 | -0.15 |
| LA | RB | -0.20 | +0.69 | +0.25 | +0.44 |

## HOU @ LAC
Sim margin -16.1 (home-away) / total 42.5  |  Vegas -5.5 / 40.5  |  noise floor +/-0.10 margin, 0.62 total; interaction residual -5.5

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| HOU | QB | +3.58 | +1.21 | +2.40 | -1.18 |
| LAC | OL_RUN | -1.78 | -1.18 | -1.48 | +0.30 |
| LAC | DL_RUN | -1.77 | +1.48 | -0.15 | +1.62 |
| LAC | DL_PASS | -1.47 | +0.32 | -0.58 | +0.90 |
| LAC | OL_PASS | -1.33 | -0.74 | -1.03 | +0.29 |
| HOU | PASS_CATCHERS | +1.19 | +0.74 | +0.96 | -0.23 |
| LAC | QB | -1.08 | -1.44 | -1.26 | -0.18 |
| LAC | PASS_CATCHERS | -1.08 | -1.12 | -1.10 | -0.02 |
| HOU | OL_RUN | -0.76 | -0.85 | -0.81 | -0.05 |
| HOU | OL_PASS | +0.58 | +0.11 | +0.34 | -0.24 |
| HOU | DL_RUN | -0.47 | -0.26 | -0.36 | +0.11 |
| HOU | RB | -0.43 | -0.29 | -0.36 | +0.07 |
| HOU | COACH | -0.33 | -1.07 | -0.70 | -0.37 |
| LAC | COACH | +0.27 | -0.88 | -0.30 | -0.57 |
| HOU | DL_PASS | -0.22 | -1.11 | -0.67 | -0.45 |
| LAC | RB | +0.09 | -0.94 | -0.42 | -0.52 |

## LV @ SF
Sim margin +12.8 (home-away) / total 47.3  |  Vegas +9.5 / 51.5  |  noise floor +/-1.02 margin, 0.12 total; interaction residual +6.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| SF | QB | +5.11 | +0.84 | +2.98 | -2.13 |
| LV | QB | -2.91 | -0.63 | -1.77 | +1.14 |
| LV | DL_RUN | -2.88 | +2.68 | -0.10 | +2.78 |
| LV | OL_PASS | +1.33 | +0.40 | +0.86 | -0.47 |
| SF | DL_PASS | -1.01 | +0.54 | -0.24 | +0.78 |
| SF | COACH | -0.90 | +0.38 | -0.26 | +0.64 |
| LV | COACH | +0.73 | -0.58 | +0.08 | -0.66 |
| LV | PASS_CATCHERS | +0.61 | +0.41 | +0.51 | -0.10 |
| SF | DL_RUN | -0.44 | +0.11 | -0.17 | +0.28 |
| SF | OL_PASS | +0.42 | +1.02 | +0.72 | +0.30 |
| SF | RB | -0.34 | -0.03 | -0.19 | +0.15 |
| LV | OL_RUN | -0.33 | -0.52 | -0.42 | -0.10 |
| LV | DL_PASS | +0.30 | +0.37 | +0.34 | +0.03 |
| LV | RB | +0.27 | -0.02 | +0.13 | -0.14 |
| SF | OL_RUN | -0.20 | -0.14 | -0.17 | +0.03 |
| SF | PASS_CATCHERS | -0.02 | +0.84 | +0.41 | +0.43 |

## GB @ NE
Sim margin -1.2 (home-away) / total 51.1  |  Vegas +3.0 / 44.5  |  noise floor +/-0.19 margin, 0.08 total; interaction residual +8.2

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| GB | QB | +5.16 | +1.73 | +3.45 | -1.71 |
| GB | PASS_CATCHERS | +2.85 | +3.27 | +3.06 | +0.21 |
| NE | PASS_CATCHERS | +2.37 | +1.24 | +1.80 | -0.57 |
| GB | OL_PASS | +1.83 | +0.23 | +1.03 | -0.80 |
| NE | DL_PASS | +1.37 | -1.58 | -0.11 | -1.48 |
| GB | COACH | +0.99 | +0.28 | +0.64 | -0.36 |
| GB | DL_RUN | +0.90 | -1.25 | -0.18 | -1.07 |
| NE | OL_RUN | +0.61 | -0.11 | +0.25 | -0.36 |
| NE | QB | -0.57 | +0.86 | +0.14 | +0.72 |
| GB | RB | +0.52 | -0.20 | +0.16 | -0.36 |
| NE | OL_PASS | -0.33 | -0.07 | -0.20 | +0.13 |
| NE | COACH | -0.32 | -0.88 | -0.60 | -0.28 |
| GB | OL_RUN | -0.25 | -0.43 | -0.34 | -0.09 |
| NE | DL_RUN | -0.25 | -0.10 | -0.17 | +0.07 |
| GB | DL_PASS | +0.20 | -0.17 | +0.02 | -0.18 |
| NE | RB | -0.13 | +0.02 | -0.05 | +0.07 |

## ARI @ SEA
Sim margin -2.8 (home-away) / total 44.1  |  Vegas +8.5 / 39.5  |  noise floor +/-0.42 margin, 0.36 total; interaction residual -5.0

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| ARI | QB | +2.30 | +1.19 | +1.75 | -0.56 |
| SEA | QB | +1.57 | +1.02 | +1.29 | -0.28 |
| SEA | PASS_CATCHERS | -1.48 | -1.48 | -1.48 | +0.00 |
| SEA | DL_RUN | +1.23 | -0.39 | +0.42 | -0.81 |
| ARI | DL_PASS | -1.02 | +0.09 | -0.46 | +0.56 |
| SEA | DL_PASS | +0.68 | -0.22 | +0.23 | -0.45 |
| SEA | COACH | +0.59 | -1.17 | -0.29 | -0.88 |
| ARI | DL_RUN | -0.58 | +0.43 | -0.07 | +0.51 |
| ARI | OL_PASS | -0.57 | -0.36 | -0.46 | +0.10 |
| ARI | RB | +0.53 | -0.38 | +0.08 | -0.46 |
| ARI | COACH | -0.47 | -0.41 | -0.44 | +0.03 |
| SEA | OL_PASS | -0.45 | -0.93 | -0.69 | -0.24 |
| ARI | OL_RUN | -0.39 | -0.65 | -0.52 | -0.13 |
| SEA | RB | -0.34 | -1.53 | -0.93 | -0.59 |
| SEA | OL_RUN | +0.32 | -0.36 | -0.02 | -0.34 |
| ARI | PASS_CATCHERS | +0.04 | +0.43 | +0.24 | +0.20 |

## TB @ CHI
Sim margin +5.4 (home-away) / total 42.3  |  Vegas +6.0 / 47.5  |  noise floor +/-0.28 margin, 0.14 total; interaction residual +1.7

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| CHI | QB | +2.39 | +0.95 | +1.67 | -0.72 |
| CHI | PASS_CATCHERS | +1.89 | +2.15 | +2.02 | +0.13 |
| CHI | OL_RUN | -1.38 | -0.41 | -0.89 | +0.48 |
| TB | OL_PASS | -1.32 | -0.67 | -0.99 | +0.32 |
| TB | PASS_CATCHERS | -1.06 | +0.75 | -0.15 | +0.90 |
| TB | DL_RUN | +0.87 | -0.42 | +0.23 | -0.64 |
| CHI | DL_RUN | +0.74 | -0.26 | +0.24 | -0.50 |
| TB | OL_RUN | +0.72 | +0.81 | +0.76 | +0.04 |
| TB | QB | +0.69 | +1.38 | +1.03 | +0.35 |
| TB | DL_PASS | -0.58 | +0.56 | -0.01 | +0.57 |
| CHI | COACH | -0.53 | +0.90 | +0.18 | +0.71 |
| CHI | OL_PASS | -0.45 | +0.24 | -0.10 | +0.34 |
| CHI | DL_PASS | -0.17 | -0.04 | -0.11 | +0.07 |
| CHI | RB | -0.13 | +0.02 | -0.05 | +0.07 |
| TB | RB | -0.05 | +0.47 | +0.21 | +0.26 |
| TB | COACH | -0.02 | -0.47 | -0.25 | -0.23 |

## BUF @ MIN
Sim margin -9.0 (home-away) / total 43.8  |  Vegas -3.0 / 43.5  |  noise floor +/-0.18 margin, 0.57 total; interaction residual -3.3

| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |
|---|---|---|---|---|---|
| BUF | QB | +3.99 | +2.17 | +3.08 | -0.91 |
| MIN | DL_PASS | +2.76 | -1.52 | +0.62 | -2.14 |
| BUF | PASS_CATCHERS | +1.13 | +0.57 | +0.85 | -0.28 |
| BUF | OL_PASS | +1.08 | +0.16 | +0.62 | -0.46 |
| MIN | QB | -1.01 | -0.93 | -0.97 | +0.04 |
| BUF | RB | +0.94 | -0.06 | +0.44 | -0.50 |
| BUF | DL_RUN | +0.62 | -0.78 | -0.08 | -0.70 |
| BUF | DL_PASS | -0.61 | +0.46 | -0.08 | +0.53 |
| BUF | OL_RUN | +0.56 | +0.03 | +0.30 | -0.27 |
| MIN | DL_RUN | -0.56 | -0.21 | -0.38 | +0.18 |
| BUF | COACH | -0.42 | -0.94 | -0.68 | -0.26 |
| MIN | OL_PASS | -0.42 | -0.79 | -0.60 | -0.18 |
| MIN | PASS_CATCHERS | -0.35 | -1.52 | -0.94 | -0.58 |
| MIN | OL_RUN | +0.29 | -0.15 | +0.07 | -0.22 |
| MIN | COACH | +0.24 | -0.15 | +0.04 | -0.19 |
| MIN | RB | +0.03 | -0.50 | -0.24 | -0.26 |

## Overall: average |effect| per unit across this slate (points)

| Unit | mean abs margin | mean abs total |
|---|---|---|
| QB | 2.57 | 1.33 |
| PASS_CATCHERS | 1.33 | 1.02 |
| DL_PASS | 1.10 | 0.72 |
| OL_PASS | 0.93 | 0.51 |
| DL_RUN | 0.72 | 0.59 |
| OL_RUN | 0.66 | 0.55 |
| COACH | 0.49 | 0.63 |
| RB | 0.30 | 0.41 |

## Replacement bias check: mean effect per unit across all teams (should be ~0)

| Unit | mean margin | mean total |
|---|---|---|
| COACH | +0.02 | -0.42 |
| DL_PASS | +0.04 | -0.23 |
| DL_RUN | -0.08 | -0.01 |
| OL_PASS | -0.05 | -0.11 |
| OL_RUN | -0.06 | -0.19 |
| PASS_CATCHERS | -0.05 | +0.06 |
| QB | -0.08 | -0.16 |
| RB | +0.10 | +0.01 |
