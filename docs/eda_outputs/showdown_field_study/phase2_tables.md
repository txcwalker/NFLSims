# Showdown field study - Phase 2 tables

### Coverage

| index | lineups_with_unsim_player_% | lineups_with_kicker_% |
|---|---|---|
| 0 | 18.55 | 39.36 |

### Q4 - Our sim's ROI view of the lineups that actually finished top 0.1% / 1%
_ev_roi = sim expected payout / fee - 1, scored against the REAL field with its real duplication (2000 sim iterations). ev_pctile_in_field: where those finishers sit in the sim's EV ranking of the field (50 = average, 99 = sim's top 1%). Pre-lock sim, so this is what we would have seen, not hindsight._

| bucket | field_ev_roi | field_pct_ev_pos | top01_ev_roi | top01_ev_median | top01_pct_ev_pos | top01_ev_pctile_in_field | top1_ev_roi | top1_ev_median | top1_pct_ev_pos | top1_ev_pctile_in_field | top1_in_sim_top1pct_ev |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | -0.14 | 28.41 | 0.29 | 0.22 | 28.12 | 55.94 | 0.03 | -0.09 | 27.12 | 56.48 | 1.9 |
| 1 Single entry | -0.18 | 25.01 | 0.25 | 0.2 | 36.64 | 60.91 | -0.04 | -0.22 | 31.79 | 53.96 | 0.96 |
| 2 3-max | -0.15 | 29.55 | -0.42 | -0.42 | 0.0 | 50.27 | -0.62 | -0.68 | 0.0 | 32.19 | 0.0 |
| 3 5-max | -0.15 | 29.8 | -0.15 | -0.22 | 25.79 | 46.27 | -0.09 | -0.14 | 32.89 | 51.93 | 0.54 |
| 4 15/20-max | -0.16 | 24.73 | -0.12 | -0.18 | 23.48 | 55.43 | -0.09 | -0.2 | 26.76 | 53.82 | 0.69 |
| 6 150-max | -0.18 | 20.28 | -0.16 | -0.34 | 23.92 | 53.4 | -0.12 | -0.34 | 24.93 | 53.54 | 0.52 |

### Q4 - Calibration: sim P(top 1%) vs how often those lineups really finished top 1%
_Weighted by entries. If the sim were calibrated the two columns match. Real outcomes are one draw per slate, so bins with few slates are noisy; the gap in the top bins is the key number._

| pbin | entries | sim_P(top1%)_% | actual_top1%_rate_% |
|---|---|---|---|
| <0.2% | 2026082.0 | 0.08 | 0.8 |
| 0.2-0.5% | 1467256.0 | 0.37 | 0.91 |
| 0.5-1% | 1465583.0 | 0.75 | 1.08 |
| 1-2% | 1369682.0 | 1.45 | 1.4 |
| 2-5% | 923503.0 | 2.99 | 1.12 |
| 5-10% | 140479.0 | 6.51 | 1.93 |
| 10%+ | 17636.0 | 12.8 | 3.4 |

### Q7 - Dead lineups and who pays the rake
_dead_pX = lineups with sim P(cash) < X%. share_of_rake = their share of the field's total expected loss (fee - sim expected payout). ceilfail = even with every player at his sim 90th percentile, the lineup scores below the median cash line. A share_of_rake far above pct_entries means those lineups subsidise everyone else._

| bucket | rake_pct_sim | dead_p20_pct_entries | dead_p20_share_of_rake | dead_p20_avg_roi | dead_p10_pct_entries | dead_p10_share_of_rake | dead_p5_pct_entries | dead_p5_share_of_rake | ceilfail_pct_entries | ceilfail_share_of_rake | pct_entries_ev_positive | dead_p20_pct_entries_excl_unsim |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 13.86 | 54.45 | 297.0 | -59.58 | 20.13 | 134.48 | 6.16 | 40.73 | 0.0 | 0.05 | 28.41 | 51.62 |
| 1 Single entry | 18.1 | 49.9 | 202.9 | -65.88 | 18.68 | 87.99 | 7.2 | 30.96 | 0.06 | 0.37 | 25.01 | 47.07 |
| 2 3-max | 15.25 | 50.79 | 221.09 | -66.42 | 20.44 | 111.7 | 6.1 | 36.93 | 0.0 | 0.0 | 29.55 | 48.44 |
| 3 5-max | 14.91 | 48.09 | 187.72 | -58.14 | 14.95 | 80.88 | 3.97 | 24.55 | 0.04 | 0.29 | 29.8 | 44.55 |
| 4 15/20-max | 15.53 | 39.1 | 174.26 | -68.78 | 11.72 | 65.44 | 3.49 | 21.28 | 0.07 | 0.44 | 24.73 | 35.23 |
| 6 150-max | 17.54 | 52.29 | 212.98 | -64.87 | 20.07 | 97.2 | 8.34 | 35.54 | 0.1 | 0.59 | 20.28 | 48.83 |

### Q8 - Construction by group (mean of contests; fav = Vegas favourite)
_n_fav / cpt_on_fav use lineups with fully-known teams (no unsimulated backups). split_X_Y = how many players come from the favourite (3-3 even, 4-2 / 2-4 either way round, 5-1 / 1-5)._

| group | cpt_on_fav_pct | avg_fav_players | cpt_dst_pct | cpt_qb_pct | cpt_k_pct | cpt_rb_pct | cpt_wr_pct | cpt_te_pct | split_3_3_pct | split_4_2_pct | split_5_1_pct | has_k_pct |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| all entries | 58.62 | 3.24 | 2.73 | 20.14 | 1.71 | 31.1 | 34.75 | 9.57 | 34.37 | 46.47 | 19.16 | 43.94 |
| duped 10+ | 64.97 | 3.39 | 1.98 | 18.59 | 0.86 | 35.37 | 34.18 | 9.02 | 31.87 | 43.77 | 24.37 | 46.07 |
| duped 2-9 | 56.98 | 3.19 | 2.81 | 20.3 | 2.09 | 30.57 | 35.32 | 8.91 | 34.96 | 46.34 | 18.7 | 44.15 |
| solo | 54.85 | 3.15 | 4.19 | 20.68 | 3.35 | 27.37 | 34.54 | 9.88 | 35.84 | 48.84 | 15.32 | 43.39 |
| top 1% finishers | 64.93 | 3.48 | 1.14 | 12.39 | 1.45 | 29.79 | 46.66 | 8.57 | 36.31 | 36.93 | 26.76 | 35.88 |

### Q8 - Heavily duped (10+) lineups vs the game's spread

| spread_bin | cpt_on_fav_pct | avg_fav_players | cpt_dst_pct | split_3_3_pct | split_5_1_pct | contests |
|---|---|---|---|---|---|---|
| <=3 | 56.66 | 3.27 | 2.13 | 32.52 | 24.87 | 76 |
| 3-6 | 71.31 | 3.43 | 1.79 | 31.08 | 23.14 | 66 |
| >6 | 76.78 | 3.73 | 2.04 | 32.03 | 26.74 | 18 |

### Q8 - Heavily duped (10+) lineups vs the game's total

| total_bin | cpt_on_fav_pct | avg_fav_players | cpt_dst_pct | cpt_k_pct | split_3_3_pct | contests |
|---|---|---|---|---|---|---|
| <=45 | 61.9 | 3.38 | 2.96 | 0.99 | 30.27 | 59 |
| 45-50 | 73.17 | 3.59 | 1.72 | 0.91 | 27.66 | 66 |
| >50 | 54.67 | 3.04 | 0.81 | 0.52 | 42.49 | 35 |

Correlation across 167 contests: spread vs share of captains on the favourite = 0.59; spread vs avg players on favourite = 0.57; total vs QB-captain share = 0.26

### Q10 - Where the money goes, by how duplicated the lineup was (all contests pooled)
_realized = real payouts; sim_ROI = our sim's expected payout for the same lineups. Only ~19 slates of real outcomes, so treat realized ROI as noisy._

| dbin | share_of_entries_% | share_of_prize_$_% | realized_ROI_% | sim_ROI_% |
|---|---|---|---|---|
| 2-5 | 13.43 | 24.86 | -7.81 | -1.37 |
| 26+ | 50.55 | 32.57 | -17.17 | -36.51 |
| 6-25 | 29.04 | 28.5 | -23.53 | -17.5 |
| solo | 6.98 | 14.06 | -19.03 | 1.83 |

### Q10 - Same, by contest bucket

| bucket | dbin | entries | realized_ROI_% | sim_ROI_% | share_of_prize_$_% |
|---|---|---|---|---|---|
| 0 High stakes ($100+) | 2-5 | 13067 | -9.93 | -5.04 | 42.48 |
| 0 High stakes ($100+) | 26+ | 122 | -100.0 | -73.45 | 0.0 |
| 0 High stakes ($100+) | 6-25 | 7071 | -9.4 | -25.97 | 22.63 |
| 0 High stakes ($100+) | solo | 11181 | -12.32 | -7.95 | 34.88 |
| 1 Single entry | 2-5 | 77244 | -17.29 | -10.49 | 28.75 |
| 1 Single entry | 26+ | 72320 | -39.8 | -39.17 | 14.95 |
| 1 Single entry | 6-25 | 97483 | -6.79 | -26.12 | 35.0 |
| 1 Single entry | solo | 51884 | -20.93 | -3.34 | 21.31 |
| 2 3-max | 2-5 | 459 | -26.45 | -4.8 | 33.06 |
| 2 3-max | 6-25 | 171 | 97.73 | -24.67 | 27.19 |
| 2 3-max | solo | 552 | -32.85 | -20.86 | 39.75 |
| 3 5-max | 2-5 | 11837 | -9.97 | -10.21 | 37.51 |
| 3 5-max | 26+ | 2053 | -33.02 | -25.99 | 2.96 |
| 3 5-max | 6-25 | 8415 | -12.41 | -17.0 | 23.14 |
| 3 5-max | solo | 11297 | -19.08 | -16.86 | 36.38 |
| 4 15/20-max | 2-5 | 356240 | -24.53 | -3.02 | 11.58 |
| 4 15/20-max | 26+ | 1298450 | -3.63 | -23.73 | 58.67 |
| 4 15/20-max | 6-25 | 777593 | -25.26 | -8.43 | 25.82 |
| 4 15/20-max | solo | 178586 | -48.66 | -7.85 | 3.92 |
| 6 150-max | 2-5 | 536124 | -1.63 | 3.85 | 20.16 |
| 6 150-max | 26+ | 2373019 | -19.72 | -39.74 | 41.82 |
| 6 150-max | 6-25 | 1261065 | -27.81 | -16.58 | 31.11 |
| 6 150-max | solo | 263988 | -24.88 | 23.6 | 6.92 |

### Q10 - Does a higher sim-EV lineup actually earn more? (quartiles of sim ROI within each contest)

| evq | sim_ROI_% | realized_ROI_% |
|---|---|---|
| Q1 low | -85.5 | -28.92 |
| Q2 | -69.64 | 3.86 |
| Q3 | -47.64 | -23.99 |
| Q4 high | 79.88 | -20.87 |

### Q11 - Our contests (mcalker897)
_paid/fees in dollars; sim_ROI = what our pre-lock sim expected for the same lineups; best_pctile = best entry's finishing percentile (lower is better)._

| contest | week | game | bucket | n | fees | paid | real_ROI_% | sim_ROI_% | best_pctile | avg_dupes |
|---|---|---|---|---|---|---|---|---|---|---|
| 01_DAL_NYG_huddle_5_1max | 1 | DAL_NYG | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | 303.45 | 92.16 | 1.0 |
| 01_DEN_KC_singleback_1_5max | 1 | DEN_KC | 3 5-max | 5 | 5.0 | 5.0 | 0.0 | 73.71 | 3.5 | 15.0 |
| 01_NE_SEA_huddle_5_1max | 1 | NE_SEA | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | -37.96 | 45.49 | 2.0 |
| 02_BUF_DET_huddle_5_1max | 2 | BUF_DET | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | 115.3 | 81.75 | 1.0 |
| 03_LAR_DEN_huddle_5_1max | 3 | LA_DEN | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | -55.26 | 87.18 | 7.0 |
| 03_PHI_CHI_firstdown_1_20max | 3 | PHI_CHI | 4 15/20-max | 20 | 20.0 | 24.5 | 22.5 | 196.15 | 0.35 | 30.2 |
| 03_PHI_CHI_huddle_5_1max | 3 | PHI_CHI | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | -38.47 | 31.5 | 1.0 |
| 04_ATL_NO_huddle_5_1max | 4 | ATL_NO | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | 30.77 | 95.09 | 1.0 |
| 04_DET_CAR_bubblescreen_15_1max | 4 | DET_CAR | 1 Single entry | 1 | 15.0 | 0.0 | -100.0 | 24.58 | 52.15 | 2.0 |
| 04_DET_CAR_huddle_5_1max | 4 | DET_CAR | 1 Single entry | 1 | 5.0 | 13.02 | 160.49 | -26.84 | 6.39 | 81.0 |
| 04_IND_WAS_coverfour_4_3max | 4 | IND_WAS | 2 3-max | 3 | 12.0 | 0.0 | -100.0 | 203.04 | 79.95 | 2.33 |
| 04_IND_WAS_firstdown_1_20max | 4 | IND_WAS | 4 15/20-max | 20 | 20.0 | 1.5 | -92.5 | 124.45 | 25.94 | 10.2 |
| 04_PIT_CLE_firstdown_1_20max | 4 | PIT_CLE | 4 15/20-max | 20 | 20.0 | 7.0 | -65.0 | 41.74 | 7.51 | 18.75 |
| 05_BUF_LAR_firstdown_1_20max | 5 | BUF_LA | 4 15/20-max | 20 | 20.0 | 7.0 | -65.0 | 92.79 | 1.85 | 24.6 |
| 05_BUF_LAR_huddle_5_1max | 5 | BUF_LA | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | -26.79 | 92.09 | 1.0 |
| 05_TB_DAL_coverfour_4_5max | 5 | TB_DAL | 3 5-max | 5 | 20.0 | 8.0 | -60.0 | 67.61 | 8.07 | 4.4 |
| 05_TB_DAL_firstdown_1_20max | 5 | TB_DAL | 4 15/20-max | 20 | 20.0 | 16.0 | -20.0 | 80.11 | 1.22 | 19.65 |
| 05_TB_DAL_huddle_5_1max | 5 | TB_DAL | 1 Single entry | 1 | 5.0 | 0.0 | -100.0 | 964.28 | 46.71 | 2.0 |
| 06_SEA_DEN_firstdown_1_20max | 6 | SEA_DEN | 4 15/20-max | 20 | 20.0 | 40.0 | 100.0 | 27.46 | 7.98 | 21.0 |
| 08_CAR_GB_firstdown_1_20max | 8 | CAR_GB | 4 15/20-max | 20 | 20.0 | 15.68 | -21.61 | 88.96 | 0.92 | 35.8 |

### Q11 - Our results by bucket

| bucket | fees | paid | sim_paid | real_ROI_% | sim_ROI_% |
|---|---|---|---|---|---|
| 1 Single entry | 60.0 | 13.02 | 125.11 | -78.29 | 108.52 |
| 2 3-max | 12.0 | 0.0 | 36.36 | -100.0 | 203.04 |
| 3 5-max | 25.0 | 13.0 | 42.21 | -48.0 | 68.83 |
| 4 15/20-max | 140.0 | 111.68 | 270.33 | -20.23 | 93.09 |

### Q11 - Luck vs process
_real_net_percentile_in_sim: where our real P&L falls among 20k resampled outcomes of OUR OWN lineups under OUR sim (<10 = unlucky vs the sim's own view; extreme values can also mean the sim is mis-calibrated). field_avg_net uses a flat 17% rake._

| index | contests | total_fees | total_paid | real_net | sim_expected_net | sim_net_sd | real_net_percentile_in_sim | field_avg_net_at_our_fees |
|---|---|---|---|---|---|---|---|---|
| 0 | 20 | 237.0 | 137.7 | -99.3 | 233.73 | 824.22 | 2.83 | -40.29 |

### Q11 - Our lineups: sim's P(top 1%) vs reality

| index | entries | sim_expected_top1%_finishes | actual_top1%_finishes | sim_mean_P(top1%)_% | field_avg_P(top1%)_% |
|---|---|---|---|---|---|
| 0 | 166 | 3.83 | 2 | 2.31 | 1.0 |
