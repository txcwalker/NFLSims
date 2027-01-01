# Phase 7: who travels with whom, and how sharp is the field?

Two games have ETR projections AND real standings: week 13 DAL@SEA and week 14 MIN@NE (18 contests each).
Everything below is read-only analysis. Nothing is wired into the optimizer.

## A. What predicts the lineups people build? (held-out entries, oracle ownership)

Each contest's entries are split 50/50: the model is fit on one half and scored on the other. All three models
reproduce every player's CPT/FLEX ownership exactly; they differ in what else they know.
* **M0** ownership only (players picked independently, subject to the cap and both-teams rule)
* **M1** + structure: salary left over, team split, QB/pass-catcher/RB/DST/kicker pairings
* **M2** + projected points
`bits` = average bits needed to describe a held-out lineup (lower = better; picking a legal lineup
at random costs ~17.8 bits). `mae` = average miss in P(player in flex | captain), in probability.
`corr` = correlation of real vs model partner frequencies; `sp` = Spearman of predicted vs actual copies.

| group | contests | bits_m0 | bits_m1 | bits_m2 | mae_m0 | mae_m1 | corr_m0 | corr_m1 | sp_m0 | sp_m1 | sp_m2 |
|---|---|---|---|---|---|---|---|---|---|---|---|
| 1) <1.5K | 10 | 11.177 | 10.734 | 10.681 | 0.046 | 0.033 | 0.907 | 0.964 | 0.397 | 0.463 | 0.466 |
| 2) 1.5-10K | 9 | 11.776 | 11.517 | 11.504 | 0.034 | 0.023 | 0.929 | 0.972 | 0.497 | 0.542 | 0.543 |
| 3) 10-100K | 8 | 12.739 | 12.501 | 12.500 | 0.028 | 0.016 | 0.954 | 0.986 | 0.629 | 0.687 | 0.687 |
| 4) 100K+ | 2 | 13.235 | 13.027 | 13.027 | 0.026 | 0.014 | 0.957 | 0.988 | 0.720 | 0.770 | 0.770 |

Per contest: [contests.csv](contests.csv).

## B. Production test: ETR ownership only, structure learned on the OTHER game

The field is rebuilt from ETR's pre-lock CPT/FLEX ownership. The structure parameters come from the same contest
type in the other game (week 13 -> week 14 and back; contest types without a twin use the other game's
average). Nothing in this model has seen the contest it is scored on.
`indep` = ETR ownership only, no structure. `struct` = ETR ownership + learned structure.
`copies_actual_over_pred` = actual other-copies / predicted copies (1.0 = calibrated).

| group | contests | mae_indep | mae_struct | corr_indep | corr_struct | sp_indep | sp_struct | copies_actual_over_pred |
|---|---|---|---|---|---|---|---|---|
| 1) <1.5K | 10 | 0.063 | 0.052 | 0.883 | 0.936 | 0.404 | 0.446 | 4.511 |
| 2) 1.5-10K | 9 | 0.054 | 0.045 | 0.907 | 0.945 | 0.455 | 0.501 | 3.436 |
| 3) 10-100K | 8 | 0.042 | 0.033 | 0.941 | 0.969 | 0.593 | 0.660 | 2.092 |
| 4) 100K+ | 2 | 0.035 | 0.027 | 0.947 | 0.978 | 0.698 | 0.751 | 1.421 |

### B2. Does sharpening the production model fix the copy-count level?

The field model was sharpened by raising every lineup probability to a power gamma (best gamma per contest,
by likelihood, then averaged). Ratio = actual other-copies / predicted copies, entry-weighted.

| group | gamma | ratio_before | ratio_after |
|---|---|---|---|
| 1) <1.5K | 1.311 | 4.258 | 2.071 |
| 2) 1.5-10K | 1.257 | 3.764 | 2.062 |
| 3) 10-100K | 1.138 | 2.092 | 1.482 |
| 4) 100K+ | 1.050 | 1.421 | 1.265 |

## C. Sharpness: how much of the field sits in the top-N projected lineups?

Lineups are ranked by ETR projected points (captain x1.5) among all legal lineups with under $10K unused.
`real` = share of the field's entries in the top N. `no_proj` = share that ownership + structure alone would put
there (M1, fit on the same contest). A ratio above 1 means the field leans toward projection beyond what its
ownership and salary habits already imply.

| group | top | real | no_proj | with_proj | real_over_no_proj |
|---|---|---|---|---|---|
| 1) <1.5K | 10 | 0.077 | 0.061 | 0.063 | 1.271 |
| 1) <1.5K | 100 | 0.190 | 0.190 | 0.192 | 0.999 |
| 1) <1.5K | 1000 | 0.483 | 0.476 | 0.481 | 1.015 |
| 1) <1.5K | 10000 | 0.861 | 0.857 | 0.862 | 1.006 |
| 2) 1.5-10K | 10 | 0.063 | 0.032 | 0.033 | 1.938 |
| 2) 1.5-10K | 100 | 0.162 | 0.132 | 0.132 | 1.235 |
| 2) 1.5-10K | 1000 | 0.414 | 0.400 | 0.402 | 1.034 |
| 2) 1.5-10K | 10000 | 0.805 | 0.823 | 0.825 | 0.978 |
| 3) 10-100K | 10 | 0.034 | 0.022 | 0.022 | 1.509 |
| 3) 10-100K | 100 | 0.109 | 0.092 | 0.092 | 1.188 |
| 3) 10-100K | 1000 | 0.327 | 0.311 | 0.311 | 1.053 |
| 3) 10-100K | 10000 | 0.728 | 0.739 | 0.739 | 0.986 |
| 4) 100K+ | 10 | 0.017 | 0.017 | 0.017 | 1.038 |
| 4) 100K+ | 100 | 0.075 | 0.073 | 0.073 | 1.036 |
| 4) 100K+ | 1000 | 0.281 | 0.268 | 0.268 | 1.047 |
| 4) 100K+ | 10000 | 0.696 | 0.696 | 0.696 | 1.001 |

## D. 13_DAL_SEA: how many highly projected lineups exist?

Best legal lineup: 110.2 projected points. Lineups within 1 / 2 / 3 / 5 / 8 points of it: 4 / 16 / 46 / 292 / 1,415. The top 1,000 use 24 different captains.

## D. 14_MIN_NE: how many highly projected lineups exist?

Best legal lineup: 92.1 projected points. Lineups within 1 / 2 / 3 / 5 / 8 points of it: 2 / 6 / 16 / 108 / 715. The top 1,000 use 16 different captains.

## E. Partner tables: real field vs the production model

`real` is read from the standings; `model` is built from ETR ownership + structure learned on the other game.

### 14_MIN_NE firstdown_1_20max: captain only Justin Jefferson

| player | pos | team | real | model |
|---|---|---|---|---|
| Kirk Cousins | QB | MIN | 78.9% | 73.1% |
| Vikings | DST | MIN | 53.8% | 45.3% |
| Rhamondre Stevenson | RB | NE | 52.1% | 41.8% |
| Will Reichard | K | MIN | 40.6% | 36.4% |
| T.J. Hockenson | TE | MIN | 32.7% | 34.4% |
| Tommy DeVito | QB | NE | 26.6% | 27.1% |
| Andy Borregales | K | NE | 22.7% | 25.5% |
| Eli Raridon | TE | NE | 20.6% | 16.0% |
| (share of field holding this core) |  |  | 30.2% | 31.0% |

### 14_MIN_NE firstdown_1_20max: captain + Kirk Cousins Justin Jefferson

| player | pos | team | real | model |
|---|---|---|---|---|
| Kirk Cousins | QB | MIN | 100.0% | 100.0% |
| Vikings | DST | MIN | 55.1% | 44.7% |
| Rhamondre Stevenson | RB | NE | 46.0% | 34.7% |
| Will Reichard | K | MIN | 40.9% | 34.9% |
| T.J. Hockenson | TE | MIN | 30.4% | 30.7% |
| Andy Borregales | K | NE | 22.7% | 25.3% |
| Tommy DeVito | QB | NE | 22.5% | 22.1% |
| Eli Raridon | TE | NE | 20.6% | 16.0% |
| (share of field holding this core) |  |  | 23.8% | 22.7% |

### 14_MIN_NE spy_100_1max: captain only Justin Jefferson

| player | pos | team | real | model |
|---|---|---|---|---|
| Kirk Cousins | QB | MIN | 87.9% | 77.7% |
| Vikings | DST | MIN | 68.9% | 48.5% |
| Rhamondre Stevenson | RB | NE | 55.5% | 40.2% |
| Will Reichard | K | MIN | 44.5% | 37.1% |
| T.J. Hockenson | TE | MIN | 26.5% | 34.9% |
| Eli Raridon | TE | NE | 23.4% | 16.0% |
| Andy Borregales | K | NE | 22.6% | 25.1% |
| Tommy DeVito | QB | NE | 22.1% | 25.7% |
| (share of field holding this core) |  |  | 35.1% | 31.0% |

### 14_MIN_NE spy_100_1max: captain + Kirk Cousins Justin Jefferson

| player | pos | team | real | model |
|---|---|---|---|---|
| Kirk Cousins | QB | MIN | 100.0% | 100.0% |
| Vikings | DST | MIN | 71.3% | 47.9% |
| Rhamondre Stevenson | RB | NE | 52.3% | 34.3% |
| Will Reichard | K | MIN | 45.0% | 35.8% |
| T.J. Hockenson | TE | MIN | 25.7% | 31.7% |
| Andy Borregales | K | NE | 23.4% | 25.0% |
| Eli Raridon | TE | NE | 23.1% | 16.1% |
| Mack Hollins | WR | NE | 18.7% | 16.3% |
| (share of field holding this core) |  |  | 30.9% | 24.1% |

### 13_DAL_SEA firstdown_1_20max: captain only Jaxon Smith-Njigba

| player | pos | team | real | model |
|---|---|---|---|---|
| Sam Darnold | QB | SEA | 68.3% | 66.8% |
| Zach Charbonnet | RB | SEA | 60.0% | 53.3% |
| CeeDee Lamb | WR | DAL | 44.8% | 44.4% |
| George Pickens | WR | DAL | 28.0% | 28.9% |
| Dak Prescott | QB | DAL | 27.4% | 22.4% |
| Brandon Aubrey | K | DAL | 26.3% | 21.5% |
| Javonte Williams | RB | DAL | 25.7% | 25.7% |
| AJ Barner | TE | SEA | 23.9% | 30.5% |
| (share of field holding this core) |  |  | 32.7% | 28.6% |

### 13_DAL_SEA spy_100_1max: captain only Jaxon Smith-Njigba

| player | pos | team | real | model |
|---|---|---|---|---|
| Sam Darnold | QB | SEA | 73.1% | 74.8% |
| Zach Charbonnet | RB | SEA | 68.0% | 53.5% |
| CeeDee Lamb | WR | DAL | 49.9% | 43.4% |
| Emanuel Wilson | RB | SEA | 30.3% | 15.9% |
| George Pickens | WR | DAL | 29.3% | 28.9% |
| Dak Prescott | QB | DAL | 26.9% | 19.0% |
| AJ Barner | TE | SEA | 25.4% | 29.9% |
| Brandon Aubrey | K | DAL | 21.8% | 19.5% |
| (share of field holding this core) |  |  | 37.2% | 28.8% |
