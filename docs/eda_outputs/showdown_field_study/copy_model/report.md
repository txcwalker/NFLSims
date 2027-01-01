# Showdown copy-count model (phase 6)

2,234,303 distinct lineups, 14,090,070 entries, 33 games, 317 contests. Target = number of OTHER entries holding the identical lineup; entry-weighted Poisson. Validation: 5-fold with WHOLE GAMES held out. Ownership is the realised %Drafted.

## 1. Does it predict dupes? (held-out games)
deviance = entry-weighted Poisson deviance (lower is better); explained = 1 - deviance/deviance of one constant for everyone.
share = average share of a prize an entry keeps = E[1/(1+others)]; the number the optimizer's payout step needs.
```
                deviance  explained_vs_constant  mean_pred  mean_actual  share_pred  share_actual
model                                                                                            
A contest only   110.732                  0.055     64.032       64.026       0.020         0.159
B + ownership     50.060                  0.573     64.574       64.026       0.073         0.159
C + structure     45.992                  0.607     64.307       64.026       0.078         0.159
D boosted         44.659                  0.619     61.724       64.026       0.061         0.159
```

Knowing each contest's TRUE overall dupe level (an oracle) would lower model C's deviance from 45.9922 to 39.8594. Per-contest log(actual/predicted) has sd 0.390 (a contest's overall dupe level is off by about 48% typically).

Median within-contest Spearman between predicted and actual copies (does it rank lineups by dupe risk inside one contest?):
```
A contest only      NaN
B + ownership     0.424
C + structure     0.445
D boosted         0.457
```

## 2. Calibration of model C by predicted-copies decile (what matters: pred_share vs actual_share)
```
     entries  pred_others  actual_others  pred_share  actual_share
bin                                                               
1    1409005        2.626          3.862       0.433         0.550
2    1409006        8.220          9.285       0.127         0.313
3    1408996       14.400         15.015       0.071         0.219
4    1409018       21.711         21.856       0.047         0.160
5    1408980       30.677         30.673       0.033         0.117
6    1409033       42.167         42.094       0.024         0.087
7    1408884       57.830         57.617       0.017         0.062
8    1409122       80.761         81.720       0.013         0.042
9    1409015      120.657        121.915       0.008         0.026
10   1409011      264.018        256.221       0.004         0.011
```

Same for the boosted model D:
```
     entries  pred_others  actual_others  pred_share  actual_share
bin                                                               
1    1409003        4.163          3.363       0.269         0.558
2    1409005        8.955          8.804       0.114         0.314
3    1409002       14.080         14.374       0.072         0.219
4    1409017       20.264         21.786       0.050         0.159
5    1408992       28.084         30.028       0.036         0.116
6    1408969       38.462         41.690       0.026         0.085
7    1409060       53.060         58.076       0.019         0.060
8    1408863       75.825         82.591       0.013         0.040
9    1409150      116.752        121.230       0.009         0.024
10   1409009      257.594        258.315       0.004         0.011
```

Dispersion: Pearson chi2/n = 1802939.17 (1 = Poisson). Method-of-moments NB alpha = 0.599. On a 150K entry sample the share factor is actual 0.2006 vs Poisson 0.0944 vs NB 0.1402.

## 3. By field size and entry cap (C)
```
                entries  actual   pred  share_actual  share_pred
sz     capb                                                     
<1.5K  1      23299.000   3.804  5.805         0.569       0.489
       2-5    38739.000   3.528  4.627         0.569       0.529
       6-29     500.000   2.164  3.025         0.580       0.502
       30+    12005.000   2.774  3.554         0.553       0.542
1.5-5K 1      85575.000   7.270  8.664         0.490       0.411
       2-5    19578.000   7.706  7.040         0.443       0.391
       30+    29270.000   3.304  2.937         0.508       0.574
5-25K  1     442457.000  26.844 25.996         0.292       0.190
       2-5    14797.000   7.537  5.254         0.440       0.352
       6-29   56328.000  18.548 20.530         0.266       0.177
       30+    74576.000   9.587  7.299         0.349       0.306
>25K   6-29 4273894.000  70.086 70.358         0.155       0.074
       30+  9019052.000  65.164 65.504         0.143       0.062
```

## 4. Does salary leftover add anything? (salary subset only, same rows)
```
                    deviance
model                       
C on salary subset    47.212
C + salary            27.293
```

## 5. Projection error: train on clean ownership, score with noisy ownership
ownership_error_sd = lognormal error per player per contest (0.25 = typical projection miss of ~25%).
contest_bias_sd = sd across contests of log(actual/predicted total copies).
```
                    deviance  share_pred  share_actual  contest_bias_sd
ownership_error_sd                                                     
0.00                  45.992       0.078         0.159            0.390
0.25                  80.722       0.104         0.159            0.729
0.50                 151.556       0.191         0.159            1.184
```

## 6. Largest coefficients of model C (effect of one sd, then per unit)
```
                    coef_per_sd  multiplier_per_unit
feature                                             
n_opp_team               -1.644                0.184
n_same_team              -1.609                0.191
sum_log_own               1.287                2.197
sumlog_x_logn            -0.969                0.920
sum_log_flex_own          0.928                1.733
log_cpt_own               0.455                1.470
sumlog_x_smallcap        -0.428                0.861
log_n                     0.337                1.346
team_known                0.283              385.070
min_log_flex             -0.275                0.800
is_cap1                  -0.241                0.417
cpt_pc_flex_qb            0.239                1.705
cpt_qb_flex_pc            0.230                1.778
pos_known                 0.206                3.854
dst_vs_cpt_offence       -0.167                0.592
n_flex_gt35               0.147                1.183
is_cap6_29                0.135                1.342
n_flex_lt2                0.123                1.380
n_flex_lt5                0.117                1.259
is_cap2_5                -0.111                0.420
log_fee                   0.099                1.068
n_WR                      0.089                1.100
cpt_is_QB                -0.081                0.823
cpt_dst_flex_rb           0.076                1.553
cpt_is_WR                -0.074                0.855
```
