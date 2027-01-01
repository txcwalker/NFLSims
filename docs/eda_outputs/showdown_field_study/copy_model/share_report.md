# Showdown dupe-adjusted share model (phase 6c)

share = 1 / (entries holding the lineup, yours included); what an entry keeps of a prize on average. Entry-weighted, 5-fold with whole games held out. `noisy` = ownership multiplied by lognormal error sd 0.25 in BOTH training and scoring (measured ETR ownership miss on weeks 13-14: sd 0.22-0.29 on players above 1%).

## 1. Accuracy of the share prediction
rmse lower is better, r2 vs predicting the mean; contest_bias_sd = how far off a whole contest's average share is (log scale).
```
                                          rmse    r2  mean_pred  mean_actual  contest_bias_sd
scope             model                                                                      
all rows          poisson(6b)            0.237 0.228      0.078        0.159            0.416
salary-known rows poisson(6b)            0.235 0.223      0.074        0.156            0.417
all rows          count->isotonic        0.214 0.370      0.159        0.159            0.200
salary-known rows count->isotonic        0.212 0.372      0.155        0.156            0.190
all rows          boost no salary        0.212 0.382      0.171        0.159            0.225
salary-known rows boost no salary        0.209 0.388      0.167        0.156            0.225
all rows          boost + salary         0.176 0.571      0.167        0.159            0.153
salary-known rows boost + salary         0.145 0.704      0.164        0.156            0.075
all rows          noisy: boost no salary 0.226 0.296      0.181        0.159            0.258
salary-known rows noisy: boost no salary 0.224 0.297      0.181        0.156            0.268
all rows          noisy: boost + salary  0.191 0.499      0.173        0.159            0.199
salary-known rows noisy: boost + salary  0.160 0.642      0.169        0.156            0.156
```

## 2. Calibration by predicted-share decile (salary-known rows)
```
boost + salary
     pred_share  actual_share
bin                          
1         0.006         0.005
2         0.012         0.011
3         0.020         0.018
4         0.032         0.028
5         0.049         0.043
6         0.075         0.067
7         0.120         0.109
8         0.204         0.189
9         0.377         0.356
10        0.743         0.731

noisy: boost + salary
     pred_share  actual_share
bin                          
1         0.008         0.007
2         0.016         0.014
3         0.025         0.022
4         0.038         0.033
5         0.056         0.049
6         0.084         0.075
7         0.130         0.116
8         0.213         0.192
9         0.382         0.344
10        0.735         0.704

count->isotonic
     pred_share  actual_share
bin                          
1         0.012         0.012
2         0.026         0.025
3         0.041         0.041
4         0.061         0.060
5         0.085         0.085
6         0.114         0.114
7         0.155         0.158
8         0.211         0.214
9         0.304         0.305
10        0.542         0.543

```
## 3. By field size and cap (salary-known rows): actual vs clean vs noisy-ownership prediction
```
                entries  actual  clean  noisy
sz     capb                                  
<1.5K  1      11833.000   0.561  0.565  0.563
       2-5    23894.000   0.564  0.567  0.576
       6-29     500.000   0.580  0.506  0.565
       30+     8280.000   0.551  0.564  0.583
1.5-5K 1      50449.000   0.488  0.495  0.500
       2-5    18780.000   0.442  0.459  0.452
       30+    16903.000   0.507  0.489  0.497
5-25K  1     266930.000   0.288  0.301  0.301
       2-5    14794.000   0.440  0.458  0.376
       6-29   56131.000   0.265  0.269  0.295
       30+    24833.000   0.418  0.419  0.404
>25K   6-29 2414565.000   0.151  0.158  0.164
       30+  5509972.000   0.140  0.148  0.153
```

## 4. Salary leftover: average share by leftover (salary-known rows)
```
             entries  actual  pred
left                              
<100     1896748.000   0.064 0.069
100-500  2428279.000   0.086 0.091
0.5-1.5K 2540313.000   0.149 0.156
1.5-3K   1030089.000   0.299 0.311
3-6K      414773.000   0.518 0.549
>6K       107662.000   0.749 0.776
```

## 5. What drives the share model (total gain, top 15)
```
                    total_gain
sum_log_own        6927761.500
left               3139688.500
log_n              2092361.250
sumlog_x_logn       592786.062
sum_log_flex_own    490117.531
bringback           435305.625
n_flex_gt35         289350.812
log_cpt_own         272270.531
n_same_team         238785.969
left_lt500          216203.859
max_log_flex        198563.328
flex_salary_sum     196360.281
dst_vs_cpt_offence  193184.734
n_opp_team          154973.000
n_DST               142759.078
```
