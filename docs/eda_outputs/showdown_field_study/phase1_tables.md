# Showdown field study - Phase 1 tables

### Contests in each bucket

| bucket | contests | median_field |
|---|---|---|
| 0 High stakes ($100+) | 30 | 969.5 |
| 1 Single entry | 40 | 3128.0 |
| 2 3-max | 2 | 591.0 |
| 3 5-max | 21 | 1173.0 |
| 4 15/20-max | 33 | 82859.0 |
| 6 150-max | 41 | 88086.0 |

### Q1 - Is the hindsight-optimal lineup played?
_Optimal = exact CPT+5 FLEX under the $50k cap, using scores of players that appeared in any contest of the slate. Played = best observed score >= optimal score. Slates without salaries excluded here._

| bucket | contests | pct_opt_played | median_opt_entries_when_played | mean_gap_to_opt |
|---|---|---|---|---|
| 0 High stakes ($100+) | 17 | 23.53 | 1.5 | 4.18 |
| 1 Single entry | 25 | 28.0 | 2.0 | 2.93 |
| 2 3-max | 2 | 0.0 |  | 9.48 |
| 3 5-max | 14 | 14.29 | 14.0 | 3.3 |
| 4 15/20-max | 20 | 40.0 | 28.0 | 1.09 |
| 6 150-max | 26 | 50.0 | 33.0 | 1.0 |

### Q1 per slate

| week | game | opt | best_seen_max | contests | contests_played | max_entries_on_opt |
|---|---|---|---|---|---|---|
| 1 | DEN_KC | 125.01 | 125.01 | 8 | 2 | 44.0 |
| 1 | NE_SEA | 106.0 | 106.0 | 6 | 1 | 1.0 |
| 1 | SF_LA | 107.55 | 105.8 | 6 | 0 | 0.0 |
| 2 | BUF_DET | 173.01 | 174.51 | 8 | 8 | 56.0 |
| 2 | IND_KC | 159.73 | 159.73 | 8 | 7 | 146.0 |
| 2 | LA_NYG | 150.03 | 149.33 | 7 | 0 | 0.0 |
| 4 | ATL_NO | 145.45 | 144.0 | 9 | 0 | 0.0 |
| 4 | DET_CAR | 179.56 | 179.56 | 10 | 2 | 9.0 |
| 4 | IND_WAS | 93.21 | 89.97 | 10 | 0 | 0.0 |
| 5 | TB_DAL | 136.99 | 136.59 | 11 | 0 | 0.0 |
| 6 | SEA_DEN | 106.62 | 106.62 | 10 | 6 | 51.0 |
| 8 | CAR_GB | 125.47 | 125.47 | 11 | 8 | 105.0 |

### Sanity - pooled field ROI (prize pool paid / entry fees)
_Overlay/rake check; the field as a whole should sit near -rake or better when guarantees overlay._

| bucket | contests | pct_entries_cash | field_ROI_% |
|---|---|---|---|
| 0 High stakes ($100+) | 28 | 20.44 | -10.94 |
| 1 Single entry | 34 | 22.06 | -19.41 |
| 2 3-max | 2 | 23.73 | -15.18 |
| 3 5-max | 19 | 22.18 | -14.88 |
| 4 15/20-max | 32 | 25.56 | -15.55 |
| 6 150-max | 32 | 20.97 | -19.92 |

### Q2 - Duplication of top0.1% finishers

| bucket | top0.1% entries(med) | top0.1% %entries duped | top0.1% %uniq lineups duped | top0.1% median dupes | top0.1% mean dupes | top0.1% max dupes |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 2.0 | 48.69 | 42.5 | 3.6 | 3.45 | 3.6 |
| 1 Single entry | 13.5 | 72.56 | 61.53 | 9.74 | 9.19 | 10.35 |
| 2 3-max | 1.0 | 0.0 | 0.0 | 1.0 | 1.0 | 1.0 |
| 3 5-max | 3.0 | 49.13 | 41.67 | 3.67 | 3.55 | 3.71 |
| 4 15/20-max | 121.0 | 98.38 | 85.88 | 78.12 | 71.81 | 84.79 |
| 6 150-max | 124.0 | 98.6 | 87.75 | 68.79 | 67.02 | 83.29 |

### Q2 - top0.1% finishers: % of entries by dupe-count bucket

| bucket | 1_solo | 2 | 3-5 | 6-10 | 11-25 | 26+ |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 51.31 | 15.56 | 17.08 | 2.92 | 13.14 | 0.0 |
| 1 Single entry | 27.44 | 9.52 | 21.18 | 21.31 | 13.04 | 7.5 |
| 2 3-max | 100.0 | 0.0 | 0.0 | 0.0 | 0.0 | 0.0 |
| 3 5-max | 50.87 | 17.78 | 21.83 | 0.0 | 9.52 | 0.0 |
| 4 15/20-max | 1.62 | 1.27 | 3.53 | 6.68 | 20.26 | 66.65 |
| 6 150-max | 1.4 | 2.04 | 5.44 | 7.46 | 20.86 | 62.8 |

### Q2 - Duplication of top1% finishers

| bucket | top1% entries(med) | top1% %entries duped | top1% %uniq lineups duped | top1% median dupes | top1% mean dupes | top1% max dupes |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 15.0 | 65.41 | 44.12 | 5.4 | 4.84 | 6.57 |
| 1 Single entry | 41.0 | 80.14 | 52.81 | 15.96 | 15.42 | 26.78 |
| 2 3-max | 6.0 | 72.22 | 41.67 | 4.5 | 3.67 | 4.5 |
| 3 5-max | 14.0 | 72.4 | 50.32 | 8.55 | 6.69 | 9.67 |
| 4 15/20-max | 837.0 | 97.75 | 75.28 | 62.55 | 88.87 | 189.24 |
| 6 150-max | 961.0 | 97.45 | 76.64 | 54.77 | 78.04 | 192.51 |

### Q2 - top1% finishers: % of entries by dupe-count bucket

| bucket | 1_solo | 2 | 3-5 | 6-10 | 11-25 | 26+ |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 34.59 | 12.91 | 21.83 | 12.61 | 18.06 | 0.0 |
| 1 Single entry | 19.86 | 10.11 | 18.94 | 17.2 | 17.4 | 16.49 |
| 2 3-max | 27.78 | 33.33 | 0.0 | 38.89 | 0.0 | 0.0 |
| 3 5-max | 27.6 | 15.35 | 30.43 | 6.64 | 15.66 | 4.33 |
| 4 15/20-max | 2.25 | 1.86 | 5.83 | 7.35 | 17.11 | 65.61 |
| 6 150-max | 2.55 | 2.64 | 6.31 | 8.65 | 17.11 | 62.73 |

### Q3 - Who wins: duplication of the rank-1 lineup
_pct_solo_win = share of contests whose winning lineup was owned by exactly 1 entry._

| bucket | contests | pct_solo_win | pct_dupes_le2 | pct_dupes_le5 | median_winner_dupes | mean_rank1_tied_entries |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 30 | 63.33 | 80.0 | 90.0 | 1.0 | 2.67 |
| 1 Single entry | 40 | 42.5 | 60.0 | 70.0 | 2.0 | 7.7 |
| 2 3-max | 2 | 100.0 | 100.0 | 100.0 | 1.0 | 1.0 |
| 3 5-max | 21 | 76.19 | 76.19 | 90.48 | 1.0 | 3.24 |
| 4 15/20-max | 33 | 12.12 | 21.21 | 33.33 | 14.0 | 38.52 |
| 6 150-max | 41 | 17.07 | 21.95 | 31.71 | 17.0 | 44.95 |

### Q5 - Share of the FIELD (entries) sitting in duplicated lineups

| bucket | %field in lineups dupe>=2 | %field in lineups dupe>=5 | %field in lineups dupe>=10 | %field in lineups dupe>=25 |
|---|---|---|---|---|
| 0 High stakes ($100+) | 59.15 | 24.75 | 7.57 | 0.42 |
| 1 Single entry | 73.69 | 47.7 | 31.95 | 15.71 |
| 2 3-max | 50.94 | 19.37 | 4.74 | 0.0 |
| 3 5-max | 60.31 | 29.69 | 15.24 | 3.36 |
| 4 15/20-max | 92.78 | 81.3 | 69.1 | 48.62 |
| 6 150-max | 92.4 | 79.93 | 66.89 | 45.8 |

### Q5 - Field entries by dupe-count bucket (%)

| bucket | dupe 1_solo | dupe 2 | dupe 3-5 | dupe 6-10 | dupe 11-25 | dupe 26+ |
|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 40.85 | 17.06 | 23.0 | 13.06 | 5.77 | 0.27 |
| 1 Single entry | 26.31 | 12.23 | 18.14 | 13.33 | 14.77 | 15.22 |
| 2 3-max | 49.06 | 15.93 | 22.43 | 7.84 | 4.74 | 0.0 |
| 3 5-max | 39.69 | 15.99 | 19.6 | 11.31 | 10.08 | 3.33 |
| 4 15/20-max | 7.22 | 4.54 | 9.85 | 11.2 | 19.42 | 47.77 |
| 6 150-max | 7.6 | 4.93 | 10.65 | 12.03 | 19.93 | 44.87 |

### Q6 - Concentration: how much of the field do the most popular lineups hold

| bucket | top1_pct_field | top10_pct_field | top100_pct_field | max_dupes_single_lineup | median_dupes_in_top10 | pct_unique_lineups_duped | lineups_for_half_field |
|---|---|---|---|---|---|---|---|
| 0 High stakes ($100+) | 2.14 | 12.68 | 49.04 | 17.23 | 9.67 | 30.22 | 113.5 |
| 1 Single entry | 2.18 | 10.58 | 34.85 | 171.5 | 64.76 | 37.45 | 250.0 |
| 2 3-max | 2.72 | 15.66 | 55.46 | 13.0 | 7.0 | 24.22 | 87.5 |
| 3 5-max | 2.61 | 14.39 | 48.13 | 34.71 | 16.0 | 28.85 | 113.0 |
| 4 15/20-max | 0.93 | 4.96 | 20.62 | 766.55 | 349.64 | 53.91 | 665.0 |
| 6 150-max | 0.67 | 3.49 | 15.29 | 680.78 | 326.96 | 54.88 | 989.0 |

### Q9 - Captain salary zone: field share, top-1% share, pooled ROI
_Pooled over all contests with a salary pool + payout table (own or borrowed). top1_rate_vs_field >1 means over-represented among top-1% finishes._

| bin | entries | top1 | share_of_field_% | share_of_top1%_% | top1_rate_vs_field | ROI_% |
|---|---|---|---|---|---|---|
| <4k | 74179 | 8 | 1.56 | 0.02 | 0.01 | -69.93 |
| 4-6k | 192109 | 1430 | 4.03 | 2.85 | 0.71 | -62.29 |
| 6-8k | 278590 | 1019 | 5.85 | 2.03 | 0.35 | -75.61 |
| 8-10k | 286925 | 1863 | 6.02 | 3.71 | 0.62 | -13.11 |
| 10-12k | 498159 | 3053 | 10.46 | 6.08 | 0.58 | -69.51 |
| 12-14k | 640987 | 13178 | 13.45 | 26.23 | 1.95 | 77.33 |
| 14k+ | 2793066 | 29688 | 58.63 | 59.09 | 1.01 | -22.1 |

### Q9 - Average / median captain salary (field vs top-1%)

| b2 | cpt_salary_mean | cpt_salary_median | top1_cpt_salary_mean |
|---|---|---|---|
| 0 High stakes ($100+) | 13817.23 | 14497.06 | 14141.54 |
| 1 Single entry | 13373.44 | 14016.0 | 14129.52 |
| 2 3-max | 14201.89 | 13950.0 | 17400.0 |
| 3 5-max | 13896.44 | 14914.29 | 14535.97 |
| 4 15/20-max | 13384.62 | 14175.0 | 14164.29 |
| 6 150-max | 13325.63 | 14134.62 | 14207.41 |

### Q9 - ROI by captain-salary bin within each bucket

| bucket | bin | entries | top1 | ROI_% |
|---|---|---|---|---|
| 0 High stakes ($100+) | 10-12k | 1513 | 21 | -65.5 |
| 0 High stakes ($100+) | 12-14k | 3054 | 74 | 76.1 |
| 0 High stakes ($100+) | 14k+ | 11592 | 138 | -19.02 |
| 0 High stakes ($100+) | 4-6k | 606 | 1 | -61.9 |
| 0 High stakes ($100+) | 6-8k | 1044 | 1 | -79.62 |
| 0 High stakes ($100+) | 8-10k | 978 | 20 | 14.52 |
| 0 High stakes ($100+) | <4k | 258 | 0 | -87.83 |
| 1 Single entry | 10-12k | 26065 | 136 | -49.87 |
| 1 Single entry | 12-14k | 24882 | 510 | 44.51 |
| 1 Single entry | 14k+ | 108423 | 1214 | -11.87 |
| 1 Single entry | 4-6k | 6804 | 58 | -42.35 |
| 1 Single entry | 6-8k | 13233 | 81 | -58.94 |
| 1 Single entry | 8-10k | 13752 | 86 | -33.07 |
| 1 Single entry | <4k | 3669 | 0 | -53.08 |
| 2 3-max | 10-12k | 79 | 0 | -90.16 |
| 2 3-max | 12-14k | 445 | 0 | -82.37 |
| 2 3-max | 14k+ | 580 | 12 | 52.58 |
| 2 3-max | 4-6k | 42 | 0 | -94.29 |
| 2 3-max | 6-8k | 13 | 0 | -29.31 |
| 2 3-max | <4k | 23 | 0 | -85.48 |
| 3 5-max | 10-12k | 2515 | 15 | -39.12 |
| 3 5-max | 12-14k | 3472 | 54 | 30.23 |
| 3 5-max | 14k+ | 18290 | 309 | -15.59 |
| 3 5-max | 4-6k | 832 | 3 | 19.75 |
| 3 5-max | 6-8k | 1246 | 2 | -66.1 |
| 3 5-max | 8-10k | 1583 | 2 | -57.11 |
| 3 5-max | <4k | 322 | 0 | -76.65 |
| 4 15/20-max | 10-12k | 162992 | 1040 | -51.63 |
| 4 15/20-max | 12-14k | 190966 | 4246 | 72.83 |
| 4 15/20-max | 14k+ | 936671 | 9461 | -18.31 |
| 4 15/20-max | 4-6k | 66951 | 572 | -17.99 |
| 4 15/20-max | 6-8k | 98498 | 389 | -71.28 |
| 4 15/20-max | 8-10k | 93966 | 605 | -16.99 |
| 4 15/20-max | <4k | 25819 | 0 | -61.76 |
| 6 150-max | 10-12k | 304995 | 1841 | -77.13 |
| 6 150-max | 12-14k | 418168 | 8294 | 83.22 |
| 6 150-max | 14k+ | 1717510 | 18554 | -25.08 |
| 6 150-max | 4-6k | 116874 | 796 | -72.4 |
| 6 150-max | 6-8k | 164556 | 546 | -76.81 |
| 6 150-max | 8-10k | 176646 | 1150 | -18.85 |
| 6 150-max | <4k | 44088 | 8 | -68.29 |

### Data coverage: payout source

| index | contests |
|---|---|
| borrowed | 32 |
| none | 20 |
| own | 115 |
