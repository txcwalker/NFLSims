# Showdown field study - Phase 3a tables

### P1-2/5 - Distinct lineups inside the top 0.1%
_A top-0.1% cut of k entries holds fewer than k distinct lineups when lineups are duplicated. Last two columns: where the k-th DISTINCT lineup finishes (place, and as % of field) - i.e. how far down you must go to see k different lineups._

| bucket | contests | median_N | cut01 | distinct_in_top01_mean | distinct_in_top01_median | place_of_cut01_th_distinct_median | pct_field_median_01 |
|---|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 30 | 969.5 | 1.5 | 1.37 | 1.0 | 1.0 | 0.2 |
| 1 Single entry | 40 | 3128.0 | 4.0 | 3.52 | 3.0 | 13.5 | 0.33 |
| 2 3-max | 2 | 591.0 | 1.0 | 1.0 | 1.0 | 1.0 | 0.23 |
| 3 5-max | 21 | 1173.0 | 2.0 | 1.76 | 2.0 | 2.0 | 0.17 |
| 4 15/20-max | 33 | 82859.0 | 83.0 | 6.48 | 5.0 | 1172.0 | 1.46 |
| 6 150-max | 41 | 88086.0 | 89.0 | 8.22 | 6.0 | 1413.0 | 1.38 |

### P1-2/5 - Distinct lineups inside the top 1%

| bucket | cut1 | distinct_in_top1_mean | distinct_in_top1_median | place_of_cut1_th_distinct_median | pct_field_median_1 |
|---|---|---|---|---|---|
| 0 High stakes ($100+) | 10.5 | 5.73 | 5.0 | 24.5 | 2.02 |
| 1 Single entry | 32.0 | 24.82 | 17.0 | 132.0 | 3.1 |
| 2 3-max | 6.0 | 2.5 | 2.5 | 11.5 | 1.75 |
| 3 5-max | 12.0 | 7.38 | 8.0 | 19.0 | 2.21 |
| 4 15/20-max | 829.0 | 61.48 | 62.0 | 9022.0 | 10.12 |
| 6 150-max | 881.0 | 84.46 | 82.0 | 10096.0 | 10.52 |

### P1-3 - Solo share of top-1% lineups by game environment (15/20, 50/60, 150-max contests)
_env = actual game total minus the Vegas total. mean_solo_share = % of the top-1% lineups that were unique._

| env | contests | mean_solo_share_of_top1 |
|---|---|---|
| UNDER (>7 below) | 29 | 22.22 |
| near line | 15 | 24.65 |
| OVER (>7 above) | 25 | 26.94 |

### P1-3 - Did the captain's team beat its Vegas-implied score? (top-1% lineups)
_implied = (total +/- spread)/2. Solo lineups should lean on captains whose team blew past its implied score if uniqueness comes from ceiling outcomes._

| team_env | duped_top1 | solo_top1 | solo_share_% |
|---|---|---|---|
| cpt team >7 below implied | 698 | 277 | 28.41 |
| within 7 | 1956 | 747 | 27.64 |
| cpt team >7 above implied | 1146 | 435 | 27.51 |

### P1-3 - Winning lineups: game environment

| bucket | contests | solo_winner_pct | winner_game_total_vs_line | winner_cpt_vs_implied |
|---|---|---|---|---|
| 4 15/20-max | 31 | 12.5 | 1.12 | 2.72 |
| 6 150-max | 38 | 17.07 | -1.01 | 2.13 |

### P1-3 - Every contest won by a unique lineup (big-field buckets): the lineup and the sim's prior on it
_p_top1 = the sim's pre-lock chance this lineup lands in the top 1% (n_unsim>0 lineups are understated)._

| index | week | game | bucket | fee | N | points | cpt | act_total | total_line | cpt_pos | n_cpt_team | p_top1 | sim_ev_pay |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 0 | 1 | NE_SEA | 6 150-max | 0.5 | 236996 | 106.0 | Jaxon Smith-Njigba | 23.0 | 44.5 | WR | 2 | 0.0 | 0.01 |
| 1 | 1 | SF_LA | 6 150-max | 20.0 | 87961 | 104.45 | Brock Purdy | 34.0 | 47.5 | QB | 5 | 0.02 | 13.33 |
| 2 | 1 | SF_LA | 6 150-max | 0.5 | 177958 | 105.8 | Demarcus Robinson | 34.0 | 47.5 | WR | 5 | 0.01 |  |
| 3 | 3 | LA_DEN | 4 15/20-max | 1.0 | 47310 | 142.79 | Matthew Stafford | 56.0 | 43.5 | QB | 4 | 0.01 | 0.77 |
| 4 | 3 | LA_DEN | 6 150-max | 15.0 | 78257 | 147.89 | Davante Adams | 56.0 | 43.5 | WR | 5 | 0.01 | 10.46 |
| 5 | 3 | LA_DEN | 4 15/20-max | 3.0 | 78934 | 148.99 | Matthew Stafford | 56.0 | 43.5 | QB | 5 | 0.0 | 1.17 |
| 6 | 4 | ATL_NO | 4 15/20-max | 1.0 | 82863 | 144.0 | Alvin Kamara | 69.0 | 47.5 | RB | 3 | 0.0 | 0.29 |
| 7 | 4 | ATL_NO | 6 150-max | 0.5 | 237105 | 143.99 | Brian Robinson Jr. | 69.0 | 47.5 | RB | 3 | 0.0 | 0.22 |
| 8 | 4 | DET_CAR | 4 15/20-max | 3.0 | 78892 | 176.36 | Tetairoa McMillan | 58.0 | 52.5 | WR | 3 | 0.04 | 11.96 |
| 9 | 5 | TB_DAL | 6 150-max | 20.0 | 88070 | 136.59 | Bucky Irving | 40.0 | 49.5 | RB | 3 | 0.0 | 3.37 |
| 10 | 6 | GB_DAL | 6 150-max | 5.0 | 23721 | 117.34 | Matthew Golden | 36.0 | 53.5 | WR | 2 | 0.0 |  |

### P1-3 - Construction: solo top-1% vs duped top-1% vs the field (lineup-weighted, big fields)

| grp | pct_cpt_QB | pct_cpt_RB | pct_cpt_WR | pct_cpt_TE | pct_cpt_DST | pct_cpt_K | pct_split_3_3 | pct_split_5_1 | pct_has_K | pct_cpt_on_fav | mean_p_top1 |
|---|---|---|---|---|---|---|---|---|---|---|---|
| field (all entries) | 21.89 | 26.72 | 33.74 | 8.98 | 4.13 | 3.23 | 36.41 | 15.5 | 39.4 | 53.88 | 0.69 |
| top1% SOLO | 22.07 | 25.36 | 40.16 | 3.91 | 0.62 | 1.44 | 33.65 | 22.41 | 32.76 | 42.22 | 0.63 |
| top1% duped | 17.16 | 27.66 | 44.76 | 4.61 | 0.74 | 1.16 | 33.45 | 21.03 | 34.05 | 49.97 | 0.95 |

### P1-6 - Captain BASE salary histogram (contest-weighted by entries; 0.3% of lineups unmatched)
_top1_vs_field > 1: over-represented among top-1% finishes. Slates with a salary pool only; roi pooled over contests with a payout table._

| bin | roi_pct | field_share_% | top1_share_% | top01_share_% | top1_vs_field |
|---|---|---|---|---|---|
| <4k | -64.49 | 5.59 | 3.07 | 7.75 | 0.55 |
| 4-5k | -73.77 | 5.36 | 1.98 | 0.13 | 0.37 |
| 5-6k | -73.28 | 2.72 | 0.65 | 0.0 | 0.24 |
| 6-7k | 2.87 | 6.12 | 7.32 | 12.03 | 1.2 |
| 7-8k | -89.12 | 7.85 | 2.15 | 0.0 | 0.27 |
| 8-9k | 89.74 | 14.63 | 27.55 | 25.28 | 1.88 |
| 9-10k | -47.44 | 28.75 | 14.0 | 8.18 | 0.49 |
| 10-11k | -5.86 | 13.15 | 22.05 | 18.03 | 1.68 |
| 11-12k | -2.55 | 15.82 | 21.23 | 28.59 | 1.34 |

### P1-6 - Captain position

| cpt_pos | roi_pct | field_share_% | top1_share_% | top01_share_% | top1_vs_field |
|---|---|---|---|---|---|
| DST | -70.74 | 3.04 | 1.51 | 7.63 | 0.5 |
| K | -66.23 | 1.84 | 1.57 | 0.13 | 0.85 |
| QB | -18.6 | 21.83 | 11.02 | 19.23 | 0.5 |
| RB | -20.64 | 29.15 | 34.33 | 32.8 | 1.18 |
| TE | -29.88 | 9.45 | 6.93 | 5.24 | 0.73 |
| WR | -7.67 | 34.68 | 44.63 | 34.97 | 1.29 |

![captain salary histogram](captain_salary_hist.png)

### P2-3 - Realized results by the sim's P(cash) bucket - ALL lineups
_sim_* are the sim's pre-lock probabilities; real_* what happened. If the sim were calibrated each sim/real pair would match._

| pc | lineups | pct_entries | sim_p_cash_mean | real_cash_rate | sim_top1 | real_top1 | sim_top01 | real_top01 | real_roi |
|---|---|---|---|---|---|---|---|---|---|
| <2% | 62725.0 | 2.42 | 0.94 | 16.65 | 0.24 | 1.78 | 0.02 | 0.28 | -27.2 |
| 2-5% | 89708.0 | 3.89 | 3.6 | 18.7 | 0.21 | 0.89 | 0.03 | 0.09 | -62.35 |
| 5-10% | 185685.0 | 10.69 | 7.74 | 20.51 | 0.15 | 0.77 | 0.01 | 0.08 | -13.82 |
| 10-20% | 366145.0 | 30.92 | 15.16 | 21.84 | 0.41 | 1.01 | 0.04 | 0.12 | -8.13 |
| 20-35% | 300479.0 | 35.62 | 26.71 | 23.14 | 1.11 | 0.99 | 0.13 | 0.15 | -21.28 |
| 35%+ | 97405.0 | 16.46 | 44.28 | 25.57 | 2.94 | 1.4 | 0.41 | 0.19 | -13.94 |

### P2-3 - Realized results by the sim's P(cash) bucket - only lineups with every player in the sim (n_unsim==0)
_sim_* are the sim's pre-lock probabilities; real_* what happened. If the sim were calibrated each sim/real pair would match._

| pc | lineups | pct_entries | sim_p_cash_mean | real_cash_rate | sim_top1 | real_top1 | sim_top01 | real_top01 | real_roi |
|---|---|---|---|---|---|---|---|---|---|
| <2% | 31116.0 | 1.43 | 1.08 | 2.57 | 0.4 | 0.62 | 0.04 | 0.05 | -92.85 |
| 2-5% | 62014.0 | 3.01 | 3.62 | 9.21 | 0.3 | 0.39 | 0.04 | 0.06 | -76.26 |
| 5-10% | 146306.0 | 9.63 | 7.78 | 17.4 | 0.18 | 0.59 | 0.02 | 0.08 | -10.69 |
| 10-20% | 308997.0 | 30.89 | 15.23 | 21.38 | 0.45 | 1.05 | 0.05 | 0.14 | -9.33 |
| 20-35% | 259787.0 | 37.2 | 26.75 | 23.05 | 1.18 | 0.95 | 0.14 | 0.14 | -24.86 |
| 35%+ | 84736.0 | 17.84 | 44.43 | 25.68 | 3.04 | 1.35 | 0.43 | 0.1 | -15.73 |

### P2-3 - Who are the dead lineups? (entry-weighted, n_unsim==0)

| dead | lineups | pct_cpt_QB | pct_cpt_DST_or_K | pct_cpt_RB | pct_cpt_WR_TE | pct_5_1_or_1_5 | pct_3_3 | pct_has_K | pct_cpt_on_fav | pct_solo | pct_26plus | sim_mean_pts |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| dead (<5%) | 91943.0 | 14.44 | 9.12 | 22.01 | 54.42 | 16.06 | 37.88 | 35.98 | 51.04 | 22.64 | 28.39 | 71.19 |
| live (20%+) | 345818.0 | 26.17 | 4.45 | 29.76 | 39.62 | 21.41 | 31.7 | 44.77 | 59.22 | 3.43 | 59.36 | 84.33 |
| weak (5-20%) | 455195.0 | 18.57 | 6.6 | 26.69 | 48.14 | 15.95 | 36.33 | 40.16 | 56.81 | 8.61 | 43.25 | 75.56 |

### P2-3 - Where the money goes (n_unsim==0)

| dead | roi_% | share_of_total_loss_% |
|---|---|---|
| dead (<5%) | -83.94 | 26.76 |
| live (20%+) | -22.15 | 54.29 |
| weak (5-20%) | -9.64 | 18.95 |

### P2-8 - Per-game inputs (contests of the same game averaged)

| contest | contests | spread | total | fav_margin | field_fav | top1_fav | top01_fav | fav_won |
|---|---|---|---|---|---|---|---|---|
| 01_DAL_NYG | 7 | 3.0 | 47.5 | -8.0 | 0.6 | 0.05 | 0.15 | 0.0 |
| 01_DEN_KC | 8 | 2.5 | 42.5 | 21.0 | 0.49 | 1.0 | 1.0 | 1.0 |
| 01_NE_SEA | 6 | 3.0 | 44.5 | 3.0 | 0.48 | 0.88 | 1.0 | 1.0 |
| 01_SF_LA | 6 | 3.5 | 47.5 | -20.0 | 0.57 | 0.11 | 0.01 | 0.0 |
| 02_BUF_DET | 8 | 5.5 | 54.5 | 10.0 | 0.59 | 0.57 | 0.95 | 1.0 |
| 02_IND_KC | 8 | 6.0 | 46.5 | 3.0 | 0.72 | 0.9 | 1.0 | 1.0 |
| 02_LAR_NYG | 7 | 6.5 | 47.5 | 22.0 | 0.52 | 1.0 | 1.0 | 1.0 |
| 03_LAR_DEN | 7 | 1.5 | 43.5 | 4.0 | 0.33 | 0.36 | 0.41 | 1.0 |
| 03_PHI_CHI | 7 | 3.5 | 42.5 | -20.0 | 0.69 | 0.15 | 0.0 | 0.0 |
| 04_ATL_NO | 9 | 1.5 | 47.5 | -21.0 | 0.53 | 0.31 | 0.65 | 0.0 |
| 04_DET_CAR | 10 | 4.5 | 52.5 | -6.0 | 0.59 | 0.08 | 0.0 | 0.0 |
| 04_IND_WAS | 10 | 4.5 | 46.5 | 17.0 | 0.7 | 1.0 | 1.0 | 1.0 |
| 04_PIT_CLE | 12 | 2.5 | 38.5 | -3.0 | 0.59 | 0.68 | 0.48 | 0.0 |
| 05_BUF_LAR | 9 | 3.5 | 55.5 | -3.0 | 0.59 | 0.94 | 0.97 | 0.0 |
| 05_TB_DAL | 11 | 9.5 | 49.5 | -8.0 | 0.77 | 0.55 | 0.25 | 0.0 |
| 06_GB_DAL | 10 | 1.5 | 53.5 | -10.0 | 0.41 | 0.01 | 0.0 | 0.0 |
| 06_SEA_DEN | 10 | 2.5 | 40.5 | -3.0 | 0.72 | 0.99 | 1.0 | 0.0 |
| 07_SEA_KC | 11 | 3.0 | 43.5 | 17.0 | 0.48 | 1.0 | 1.0 | 1.0 |

### P2-8 - Captain on the favourite: field vs top-1% finishers, by Vegas spread
_Each GAME counted once (its contests averaged) - the effective sample is the number of games, not contests. fav_won_pct: how often the favourite actually won. If the field were well calibrated to spread, its fav-captain share would track how often the favourite scores more._

| spread_bin | games | field_cpt_on_fav | top1_cpt_on_fav | top01_cpt_on_fav | fav_won_pct | avg_fav_margin | top1_minus_field |
|---|---|---|---|---|---|---|---|
| <=3 | 9 | 51.43 | 58.7 | 63.27 | 44.44 | 0.0 | 7.26 |
| 3-6 | 7 | 63.65 | 53.67 | 56.19 | 42.86 | -2.71 | -9.98 |
| >6 | 2 | 64.44 | 77.62 | 62.3 | 50.0 | 7.0 | 13.18 |

### P2-8 - Correlations across contests

| index | corr |
|---|---|
| spread vs field fav-captain share | 0.61 |
| spread vs top-1% fav-captain share | 0.21 |
| fav margin (actual) vs top-1% fav-captain share | 0.74 |
| fav margin (actual) vs field fav-captain share | -0.19 |

### P2-8 - Hindsight: top-1% captain choice when the favourite won vs lost
_Mechanical: the winning side's captains dominate top finishes. The informative part is how big the field's miss is when the favourite loses._

| fav_result | games | field_cpt_on_fav | top1_cpt_on_fav |
|---|---|---|---|
| favourite lost | 10 | 60.59 | 38.89 |
| favourite won | 8 | 53.93 | 83.79 |
