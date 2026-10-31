# Showdown field study - Phase 3a (sim half)

### A - Hindsight-optimal lineup, big-field contests (N>=5000): did anyone play it, and what did the sim think?
_sim_mean_pctile_in_field = share of field entries with a LOWER sim mean score. sim_ev_roi / p_top1 / p_cash are for the optimal lineup scored as a solo entry against that contest's real field. field_median_ev_roi: the typical lineup's sim ROI there._

| week | game | bucket | N | fee | opt_pts | played | copies | n_unsim | sim_mean | sim_mean_pctile_in_field | sim_ev_roi | sim_p_top1 | sim_p_cash | field_median_ev_roi |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 1 | DEN_KC | 4 15/20-max | 88705 | 1.0 | 125.01 | False | 0 | 0 | 70.69 | 17.09 | -59.7 | 0.2 | 19.8 | -15.45 |
| 1 | DEN_KC | 1 Single entry | 23643 | 5.0 | 125.01 | False | 0 | 0 | 70.69 | 16.68 | -57.28 | 0.8 | 20.2 | -15.41 |
| 1 | DEN_KC | 6 150-max | 87909 | 20.0 | 125.01 | True | 44 | 0 | 70.69 | 18.02 | -72.05 | 0.4 | 16.4 | -14.68 |
| 1 | DEN_KC | 6 150-max | 236835 | 0.5 | 125.01 | False | 0 | 0 | 70.69 | 17.47 | -60.4 | 0.2 | 15.8 | -15.55 |
| 1 | DEN_KC | 4 15/20-max | 118278 | 3.0 | 125.01 | False | 0 | 0 | 70.69 | 18.01 | -63.47 | 0.4 | 17.8 | -15.45 |
| 1 | DEN_KC | 3 5-max | 8865 | 1.0 | 125.01 | True | 25 | 0 | 70.69 | 14.81 | -63.2 | 0.2 | 18.6 | -15.4 |
| 1 | NE_SEA | 1 Single entry | 23704 | 5.0 | 106.0 | False | 0 | 1 | 75.46 | 4.31 | -98.4 | 0.0 | 1.0 | -15.63 |
| 1 | NE_SEA | 6 150-max | 236996 | 0.5 | 106.0 | True | 1 | 1 | 75.46 | 5.33 | -98.8 | 0.0 | 0.6 | -15.61 |
| 1 | SF_LA | 6 150-max | 87961 | 20.0 | 107.55 | False | 0 | 0 | 76.34 | 14.33 | -56.75 | 2.2 | 20.0 | -14.73 |
| 2 | BUF_DET | 4 15/20-max | 82875 | 1.0 | 171.91 | True | 14 | 1 | 91.01 | 76.68 | -20.8 | 0.6 | 37.6 | -15.54 |
| 2 | BUF_DET | 1 Single entry | 23691 | 5.0 | 171.91 | True | 7 | 1 | 91.01 | 76.07 | -20.48 | 1.0 | 36.4 | -15.58 |
| 2 | BUF_DET | 6 150-max | 88023 | 20.0 | 171.91 | True | 17 | 1 | 91.01 | 78.49 | -46.7 | 0.8 | 31.4 | -14.79 |
| 2 | BUF_DET | 6 150-max | 237053 | 0.5 | 171.91 | True | 56 | 1 | 91.01 | 78.1 | -20.4 | 0.6 | 30.8 | -15.63 |
| 2 | BUF_DET | 4 15/20-max | 118524 | 3.0 | 171.91 | True | 28 | 1 | 91.01 | 77.28 | -31.27 | 0.6 | 32.8 | -15.63 |
| 2 | IND_KC | 4 15/20-max | 47407 | 1.0 | 159.73 | True | 70 | 0 | 84.53 | 70.36 | -22.5 | 1.6 | 26.8 | -15.62 |
| 2 | IND_KC | 1 Single entry | 14202 | 5.0 | 159.73 | True | 11 | 0 | 84.53 | 68.59 | -14.0 | 1.6 | 21.8 | -15.5 |
| 2 | IND_KC | 6 150-max | 78287 | 15.0 | 159.73 | True | 67 | 0 | 84.53 | 71.96 | -49.6 | 1.6 | 22.8 | -14.84 |
| 2 | IND_KC | 6 150-max | 118134 | 0.5 | 159.73 | True | 146 | 0 | 84.53 | 73.13 | -31.0 | 1.6 | 22.4 | -15.35 |
| 2 | IND_KC | 4 15/20-max | 78972 | 3.0 | 159.73 | True | 73 | 0 | 84.53 | 70.18 | -41.07 | 1.6 | 24.4 | -15.58 |
| 2 | LA_NYG | 4 15/20-max | 82848 | 1.0 | 150.03 | False | 0 | 0 | 73.94 | 64.97 | 214.3 | 2.6 | 38.2 | -15.51 |
| 2 | LA_NYG | 1 Single entry | 23677 | 5.0 | 150.03 | False | 0 | 0 | 73.94 | 69.91 | 628.88 | 4.2 | 38.6 | -15.53 |
| 2 | LA_NYG | 6 150-max | 88084 | 20.0 | 150.03 | False | 0 | 0 | 73.94 | 68.19 | 966.25 | 2.8 | 35.8 | -14.85 |
| 2 | LA_NYG | 6 150-max | 236901 | 0.5 | 150.03 | False | 0 | 0 | 73.94 | 63.97 | 405.0 | 2.6 | 33.6 | -15.58 |
| 2 | LA_NYG | 4 15/20-max | 118482 | 3.0 | 150.03 | False | 0 | 0 | 73.94 | 67.44 | 227.87 | 2.8 | 36.8 | -15.6 |
| 4 | ATL_NO | 4 15/20-max | 82863 | 1.0 | 145.45 | False | 0 | 0 | 73.93 | 5.62 | -81.7 | 0.2 | 9.2 | -15.52 |
| 4 | ATL_NO | 1 Single entry | 18927 | 5.0 | 145.45 | False | 0 | 0 | 73.93 | 5.07 | -80.6 | 0.2 | 9.6 | -15.46 |
| 4 | ATL_NO | 6 150-max | 88059 | 20.0 | 145.45 | False | 0 | 0 | 73.93 | 6.2 | -99.6 | 0.2 | 0.2 | -94.32 |
| 4 | ATL_NO | 6 150-max | 237105 | 0.5 | 145.45 | False | 0 | 0 | 73.93 | 6.09 | -84.8 | 0.2 | 6.2 | -15.65 |
| 4 | ATL_NO | 4 15/20-max | 118406 | 3.0 | 145.45 | False | 0 | 0 | 73.93 | 5.71 | -87.13 | 0.2 | 6.6 | -15.54 |
| 4 | DET_CAR | 4 15/20-max | 47315 | 1.0 | 179.56 | False | 0 | 0 | 86.61 | 63.41 | 419.9 | 2.0 | 36.2 | -15.46 |
| 4 | DET_CAR | 1 Single entry | 14200 | 5.0 | 179.56 | False | 0 | 0 | 86.61 | 69.4 | 327.8 | 2.8 | 30.8 | -15.49 |
| 4 | DET_CAR | 6 150-max | 78318 | 15.0 | 179.56 | True | 4 | 0 | 86.61 | 66.48 | 3305.0 | 2.0 | 31.2 | -14.88 |
| 4 | DET_CAR | 6 150-max | 118574 | 0.5 | 179.56 | True | 9 | 0 | 86.61 | 61.38 | 987.4 | 1.8 | 27.0 | -15.66 |
| 4 | DET_CAR | 4 15/20-max | 78892 | 3.0 | 179.56 | False | 0 | 0 | 86.61 | 65.55 | 660.4 | 2.0 | 34.2 | -15.5 |
| 4 | IND_WAS | 4 15/20-max | 23616 | 1.0 | 93.21 | False | 0 | 1 | 62.26 | 0.15 | -99.4 | 0.0 | 0.4 | -15.31 |
| 4 | IND_WAS | 1 Single entry | 5914 | 5.0 | 93.21 | False | 0 | 1 | 62.26 | 0.24 | -99.2 | 0.0 | 0.4 | -15.45 |
| 4 | IND_WAS | 6 150-max | 47304 | 0.5 | 93.21 | False | 0 | 1 | 62.26 | 0.16 | -99.2 | 0.0 | 0.4 | -15.44 |
| 4 | IND_WAS | 4 15/20-max | 19705 | 3.0 | 93.21 | False | 0 | 1 | 62.26 | 0.1 | -99.33 | 0.0 | 0.4 | -15.42 |
| 5 | TB_DAL | 4 15/20-max | 82920 | 1.0 | 136.99 | False | 0 | 0 | 75.79 | 15.92 | -75.4 | 0.0 | 14.4 | -15.58 |
| 5 | TB_DAL | 1 Single entry | 18939 | 5.0 | 136.99 | False | 0 | 0 | 75.79 | 17.24 | -68.68 | 0.4 | 15.4 | -15.52 |
| 5 | TB_DAL | 6 150-max | 88070 | 20.0 | 136.99 | False | 0 | 0 | 75.79 | 15.46 | -82.45 | 0.0 | 11.0 | -14.84 |
| 5 | TB_DAL | 6 150-max | 237050 | 0.5 | 136.99 | False | 0 | 0 | 75.79 | 14.56 | -78.2 | 0.0 | 10.0 | -15.63 |
| 5 | TB_DAL | 4 15/20-max | 118508 | 3.0 | 136.99 | False | 0 | 0 | 75.79 | 16.03 | -76.8 | 0.0 | 12.8 | -15.62 |
| 6 | SEA_DEN | 4 15/20-max | 82883 | 1.0 | 106.62 | True | 14 | 0 | 65.69 | 23.78 | -63.2 | 0.0 | 21.0 | -15.54 |
| 6 | SEA_DEN | 6 150-max | 84179 | 20.0 | 106.62 | True | 13 | 0 | 65.69 | 25.7 | -72.8 | 0.0 | 17.2 | -10.9 |
| 6 | SEA_DEN | 6 150-max | 237054 | 0.5 | 106.62 | True | 51 | 0 | 65.69 | 28.54 | -63.4 | 0.0 | 15.6 | -15.63 |
| 6 | SEA_DEN | 4 15/20-max | 118364 | 3.0 | 106.62 | True | 15 | 0 | 65.69 | 23.45 | -68.27 | 0.0 | 17.2 | -15.51 |
| 8 | CAR_GB | 4 15/20-max | 71052 | 1.0 | 125.47 | True | 28 | 0 | 107.09 | 99.9 | 1061.2 | 11.4 | 81.4 | -15.55 |
| 8 | CAR_GB | 6 150-max | 237226 | 0.5 | 125.47 | True | 105 | 0 | 107.09 | 99.9 | 4333.0 | 11.6 | 75.4 | -15.69 |

### A - Summary: unplayed (False) vs played (True) optimal lineups in big fields

| opt_played | contests | sim_ev_roi_mean | sim_ev_roi_median | p_top1_mean | sim_mean_pctile | field_median_ev_roi |
|---|---|---|---|---|---|---|
| False | 28 | 80.07 | -72.04 | 0.96 | 26.05 | -18.25 |
| True | 21 | 423.19 | -31.27 | 1.86 | 57.53 | -15.2 |

### A - Optimal vs the actual winner in the sim's eyes (all contests with a known optimal)

| bucket | contests | opt_sim_ev_roi | winner_sim_ev_roi | opt_p_top1 | winner_p_top1 | opt_sim_mean_pctile |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 16 | -61.44 | -26.53 | 0.4 | 0.95 | 20.57 |
| 1 Single entry | 22 | -55.87 | -13.09 | 0.6 | 1.23 | 16.39 |
| 2 3-max | 2 | -99.2 | -41.64 | 0.0 | 0.68 | 0.0 |
| 3 5-max | 13 | -65.15 | -35.32 | 0.2 | 1.0 | 14.81 |
| 4 15/20-max | 19 | -59.7 | -56.14 | 0.4 | 0.6 | 23.78 |
| 6 150-max | 20 | -58.58 | -56.08 | 0.5 | 0.6 | 27.12 |

### E - Dupe tax by duplication level (all big-and-small contests with payout table, lineups fully in the sim)
_tax = % of the lineup's would-be-unique EV lost to splitting prizes among its copies. sim_roi_* are the sim's own (overconfident) ROIs - read the tax, not the levels._

| dbin | entries | tax_pct | sim_roi_as_played | sim_roi_if_unique |
|---|---|---|---|---|
| 1 (solo) | 402567.0 | 0.0 | 9.87 | 9.87 |
| 2 | 260168.0 | 18.01 | 7.66 | 31.3 |
| 3-5 | 566126.0 | 35.21 | 1.79 | 57.1 |
| 6-10 | 655786.0 | 52.37 | -2.89 | 103.89 |
| 11-25 | 1181929.0 | 65.53 | -9.89 | 161.46 |
| 26-50 | 1023575.0 | 74.72 | -14.51 | 238.14 |
| 51-100 | 973812.0 | 81.41 | -14.15 | 361.89 |
| 100+ | 1257783.0 | 88.25 | -16.55 | 610.36 |

### E - Dupe tax by contest bucket and duplication level

| ('bucket', '') | ('tax_pct', '1 (solo)') | ('tax_pct', '2') | ('tax_pct', '3-5') | ('tax_pct', '6-10') | ('tax_pct', '11-25') | ('tax_pct', '26-50') | ('tax_pct', '51-100') | ('tax_pct', '100+') |
|---|---|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 0.0 | 14.58 | 30.7 | 45.32 | 58.67 | 47.03 |  |  |
| 1 Single entry | 0.0 | 13.85 | 26.81 | 40.53 | 50.06 | 58.11 | 59.6 | 73.3 |
| 2 3-max | 0.0 | 6.76 | 16.32 | 25.79 | 31.94 |  |  |  |
| 3 5-max | 0.0 | 7.72 | 16.08 | 24.94 | 38.86 | 48.78 | 58.59 | 27.74 |
| 4 15/20-max | 0.0 | 11.14 | 24.23 | 37.51 | 50.89 | 62.41 | 70.37 | 81.1 |
| 6 150-max | 0.0 | 22.86 | 41.97 | 59.68 | 71.8 | 79.08 | 84.6 | 90.13 |

### E - Dupe tax by ceiling tier (sim P(top 1%) quartile within contest) x duplication level
_Higher-ceiling lineups lose more when duplicated, because their EV is concentrated in the steep top of the payout table._

| ('ceil_tier', '') | ('tax_pct', '1 (solo)') | ('tax_pct', '2') | ('tax_pct', '3-5') | ('tax_pct', '6-10') | ('tax_pct', '11-25') | ('tax_pct', '26-50') | ('tax_pct', '51-100') | ('tax_pct', '100+') |
|---|---|---|---|---|---|---|---|---|
| Q1 low ceiling | 0.0 | 4.39 | 8.5 | 14.89 | 25.38 | 40.66 | 48.55 | 23.13 |
| Q2 | 0.0 | 9.75 | 20.28 | 31.46 | 36.45 | 46.94 | 51.65 | 44.22 |
| Q3 | 0.0 | 14.01 | 28.1 | 42.01 | 53.66 | 63.35 | 67.31 | 80.01 |
| Q4 high ceiling | 0.0 | 21.04 | 39.79 | 57.24 | 70.0 | 78.24 | 84.25 | 90.2 |

### E - Sim ROI as played (after tax) by ceiling tier x duplication

| ('ceil_tier', '') | ('sim_roi_as_played', '1 (solo)') | ('sim_roi_as_played', '2') | ('sim_roi_as_played', '3-5') | ('sim_roi_as_played', '6-10') | ('sim_roi_as_played', '11-25') | ('sim_roi_as_played', '26-50') | ('sim_roi_as_played', '51-100') | ('sim_roi_as_played', '100+') |
|---|---|---|---|---|---|---|---|---|
| Q1 low ceiling | -82.33 | -79.94 | -79.04 | -78.59 | -77.43 | -76.32 | -74.9 | -76.08 |
| Q2 | -56.97 | -58.04 | -59.36 | -60.92 | -62.53 | -63.11 | -62.22 | -60.42 |
| Q3 | -7.6 | -18.28 | -25.05 | -32.24 | -38.7 | -42.6 | -44.81 | -42.79 |
| Q4 high ceiling | 321.12 | 200.61 | 133.89 | 92.45 | 57.6 | 36.9 | 27.63 | 18.99 |

### E - Rule of thumb: how many copies can a lineup have before it loses more than X% of its value?

| ceil_tier | max dupes bin with tax<=15% | max dupes bin with tax<=30% | max dupes bin with tax<=50% |
|---|---|---|---|
| Q1 low ceiling | 6-10 | 100+ | 100+ |
| Q2 | 2 | 3-5 | 100+ |
| Q3 | 2 | 3-5 | 6-10 |
| Q4 high ceiling | 1 (solo) | 2 | 3-5 |
