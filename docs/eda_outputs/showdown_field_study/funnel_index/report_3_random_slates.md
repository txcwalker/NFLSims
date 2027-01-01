# Funnel index on 3 random slates: wk10 WAS_NYG, wk11 IND_HOU, wk14 MIN_NE

Residual = log1p(other entries within the similarity) minus same for equally popular lineups. >0 = crowded.
exp(residual) is roughly the 'x times more neighbours than a typical equally popular lineup' multiple.

## f_exact by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  b 3.7-6K    22  0.174   0.192
     c 6.1-9K    92 -0.055  -0.083
     d >9K       92  0.030   0.003
FLEX a <=3600    82  0.156   0.141
     b 3.7-6K   247 -0.073  -0.086
     c 6.1-9K   192 -0.045  -0.043
     d >9K      107  0.086   0.075
```

## f_within2 by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  b 3.7-6K    22 -0.142  -0.226
     c 6.1-9K    92 -0.167  -0.215
     d >9K       92  0.191   0.260
FLEX a <=3600    82  0.272   0.266
     b 3.7-6K   247  0.027   0.003
     c 6.1-9K   192  0.000  -0.020
     d >9K      107 -0.044  -0.055
```

## f_any4 by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  b 3.7-6K    22  0.274   0.270
     c 6.1-9K    92 -0.028  -0.040
     d >9K       92 -0.053  -0.104
FLEX a <=3600    82  0.018   0.014
     b 3.7-6K   247 -0.067  -0.064
     c 6.1-9K   192 -0.091  -0.098
     d >9K      107  0.073   0.107
```

## f_within2 by position
```
          size   mean
slot pos             
CPT          9 -0.318
     DST    15 -0.091
     QB     46  0.152
     RB     64 -0.114
     TE     25 -0.111
     WR     56  0.063
FLEX        29  0.025
     DST    65  0.067
     K      72 -0.037
     QB     72 -0.049
     RB    127  0.035
     TE     85  0.051
     WR    207  0.084
```

## Week 10 WAS_NYG: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own    salary pos  within2_per1k  f_within2  f_any4
player                                                                                 
Theo Johnson      FLEX         6  3.637  2600.000  TE         21.214      0.438   0.012
Jayden Daniels     CPT        12 26.399 10000.000  QB         57.398      0.326  -0.123
Darnell Mooney    FLEX         8  5.607  4000.000  WR         24.965      0.321  -0.050
Van Jefferson     FLEX         8  7.559  3200.000  WR         29.527      0.249   0.004
Malik Nabers       CPT        11 14.067 11000.000  WR         35.788      0.155  -0.034
Devin Singletary  FLEX         7  5.347  8000.000  RB         14.292      0.147  -0.366
Isaiah Likely      CPT        11 13.460  8200.000  TE         36.123      0.086  -0.012
Malachi Fields    FLEX        10 13.088  5000.000  WR         28.195      0.077  -0.117
...
                slot  contests    own    salary pos  within2_per1k  f_within2  f_any4
player                                                                               
Cam Skattebo    FLEX        12 31.236  9000.000  RB         31.563     -0.063   0.030
Jayden Daniels  FLEX        12 55.078 10000.000  QB         29.548     -0.089   0.171
Chig Okonkwo     CPT         6  3.285  5800.000  TE         12.444     -0.252   0.399
Rachaad White    CPT         7  4.790  7600.000  RB         13.598     -0.341   0.040
Stefon Diggs     CPT         4  3.462  9200.000  WR          7.207     -0.479  -0.067
```

Packages with Theo Johnson in wk10_WAS_NYG_fleaflicker_5_150max (2737 entries hold him; share of those that ALSO hold the 3-player package):
```
  11.3%  C:Malik Nabers + J.J. McCarthy + Jayden Daniels
   9.9%  J.J. McCarthy + Jayden Daniels + Malik Nabers
   9.5%  Isaiah Likely + Jayden Daniels + Malik Nabers
```

Packages with Jayden Daniels in wk10_WAS_NYG_fleaflicker_5_150max (55531 entries hold him; share of those that ALSO hold the 3-player package):
```
   4.1%  Isaiah Likely + Malik Nabers + Treylon Burks
   4.0%  J.J. McCarthy + Malik Nabers + Treylon Burks
   3.8%  Chig Okonkwo + Malik Nabers + Treylon Burks
```

## Week 11 IND_HOU: players by funnel (f_within2), averaged over contests
```
                 slot  contests    own    salary  pos  within2_per1k  f_within2  f_any4
player                                                                                 
Foster Moreau    FLEX         6  4.813  1600.000   TE         33.879      0.371   0.034
C.J. Stroud       CPT        11 31.661 10000.000   QB         83.706      0.326  -0.103
Emari Demercado  FLEX         7  4.656  7400.000   RB         22.309      0.313  -0.217
Ashton Dulin     FLEX         7  5.959       NaN              31.876      0.292  -0.044
Colts            FLEX         5  4.926  3400.000  DST         21.086      0.284  -0.140
Nico Collins      CPT        11 18.354 10200.000   WR         56.811      0.281   0.081
Kayshon Boutte   FLEX         8  8.744  5000.000   WR         33.917      0.226  -0.202
Deion Burks      FLEX        11  8.597  2800.000   WR         41.966      0.219  -0.039
...
                   slot  contests    own    salary  pos  within2_per1k  f_within2  f_any4
player                                                                                   
Tyler Warren       FLEX        11 22.954       NaN              34.501     -0.109  -0.176
Jonathan Taylor     CPT         9  7.600 10600.000   RB         14.676     -0.183  -0.210
Tank Dell           CPT         7  5.327       NaN              20.093     -0.267   0.074
Texans              CPT         6  4.455  5800.000  DST         20.806     -0.279   0.179
Xavier Hutchinson   CPT         7  4.351  6200.000   WR         17.851     -0.319   0.149
```

Packages with Foster Moreau in wk11_IND_HOU_playaction_3_20max (4124 entries hold him; share of those that ALSO hold the 3-player package):
```
  22.4%  C:C.J. Stroud + Jonathan Taylor + Nico Collins
  18.9%  C.J. Stroud + Jonathan Taylor + Nico Collins
  14.0%  C.J. Stroud + C:Nico Collins + Jonathan Taylor
```

Packages with C.J. Stroud in wk11_IND_HOU_playaction_3_20max (69802 entries hold him; share of those that ALSO hold the 3-player package):
```
   5.2%  David Montgomery + Ka'imi Fairbairn + Nico Collins
   5.1%  David Montgomery + Nico Collins + Xavier Hutchinson
   4.8%  David Montgomery + Nico Collins + Spencer Shrader
```

## Week 14 MIN_NE: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own    salary  pos  within2_per1k  f_within2  f_any4
player                                                                                     
Cody White           FLEX         7  5.140  1200.000   WR         48.767      0.476   0.165
Corey Kiner          FLEX         7  5.741  2400.000   RB         44.939      0.470   0.052
Justin Jefferson      CPT        13 32.670 11000.000   WR         94.777      0.415  -0.131
Tai Felton           FLEX         8  7.562  3000.000   WR         44.445      0.278   0.028
Patriots             FLEX        12 15.558  3800.000  DST         51.988      0.194  -0.069
Kirk Cousins          CPT         8  9.518  9600.000   QB         25.234      0.170   0.320
Rhamondre Stevenson   CPT        13 15.772  9400.000   RB         40.891      0.160  -0.111
Romeo Doubs          FLEX         8  9.869  5800.000   WR         30.389      0.123  -0.174
...
                slot  contests   own   salary pos  within2_per1k  f_within2  f_any4
player                                                                             
Jordan Addison   CPT         9 8.313 6600.000  WR         36.372     -0.239  -0.193
T.J. Hockenson   CPT         7 6.511 7000.000  TE         26.623     -0.281   0.044
Tommy DeVito     CPT         6 4.098 9000.000  QB          7.922     -0.349  -0.067
Aaron Jones Sr.  CPT         7 4.856 8400.000  RB         13.666     -0.483  -0.060
Jordan Mason     CPT         6 4.067 7400.000  RB         14.794     -0.531  -0.045
```

Packages with Cody White in wk14_MIN_NE_playaction_3_20max (3584 entries hold him; share of those that ALSO hold the 3-player package):
```
  36.4%  C:Justin Jefferson + Kirk Cousins + Rhamondre Stevenson
  23.5%  C:Justin Jefferson + Kirk Cousins + Tommy DeVito
  19.1%  C:Justin Jefferson + Kirk Cousins + Vikings
```

Packages with Kirk Cousins in wk14_MIN_NE_playaction_3_20max (58134 entries hold him; share of those that ALSO hold the 3-player package):
```
   8.1%  C:Justin Jefferson + Rhamondre Stevenson + Vikings
   7.4%  Justin Jefferson + Rhamondre Stevenson + Vikings
   7.4%  Justin Jefferson + Rhamondre Stevenson + Will Reichard
```

## Do crowded lineups finish differently than equally popular, less crowded ones?
Within each popularity bin, entries are split at the median funnel residual; high = more crowded.
ratio_top1 = top-1% rate of the crowded half / the less crowded half (1 = no difference).
```
           contests  median_ratio_top1  share_contests_high_better  mean_rank_pct_high  mean_rank_pct_low
metric                                                                                                   
f_any4           36              0.926                       0.472               0.466              0.529
f_within2        36              1.390                       0.694               0.474              0.522
```

Per contest:
```
                                                 top1pct_rate_high  top1pct_rate_low  ratio_top1
contest                               metric                                                    
wk10_WAS_NYG_bubblescreen_15_1max_10K f_any4                 0.022             0.002       9.501
                                      f_within2              0.003             0.018       0.162
wk10_WAS_NYG_bubblescreen_15_1max_35K f_any4                 0.028             0.003      10.150
                                      f_within2              0.016             0.014       1.142
wk10_WAS_NYG_coverfour_4_5max         f_any4                 0.013             0.009       1.357
                                      f_within2              0.012             0.010       1.157
wk10_WAS_NYG_firstdown_1_20max        f_any4                 0.018             0.008       2.323
                                      f_within2              0.012             0.014       0.897
wk10_WAS_NYG_fleaflicker_5_150max     f_any4                 0.019             0.003       6.670
                                      f_within2              0.012             0.010       1.171
wk10_WAS_NYG_hardcount_20_5max        f_any4                 0.029             0.003       8.890
                                      f_within2              0.013             0.017       0.757
wk10_WAS_NYG_huddle_5_1max            f_any4                 0.012             0.013       0.926
                                      f_within2              0.009             0.015       0.633
wk10_WAS_NYG_millionaire_20_150max    f_any4                 0.013             0.009       1.368
                                      f_within2              0.008             0.014       0.581
wk10_WAS_NYG_minimax_.5_150max        f_any4                 0.018             0.002       7.551
                                      f_within2              0.010             0.010       1.055
wk10_WAS_NYG_safety_2_20max           f_any4                 0.019             0.013       1.425
                                      f_within2              0.002             0.029       0.085
wk10_WAS_NYG_spy_100_1max             f_any4                 0.006             0.015       0.380
                                      f_within2              0.002             0.019       0.104
wk10_WAS_NYG_wildcat_333_5max         f_any4                 0.014             0.011       1.304
                                      f_within2              0.023             0.004       6.261
wk11_IND_HOU_bubblescreen_15_1max_20K f_any4                 0.011             0.051       0.215
                                      f_within2              0.015             0.049       0.297
wk11_IND_HOU_bubblescreen_15_1max_35K f_any4                 0.048             0.001      33.118
                                      f_within2              0.014             0.032       0.443
wk11_IND_HOU_fieldgeneral_444_37max   f_any4                 0.019             0.003       6.008
                                      f_within2              0.020             0.002      12.245
wk11_IND_HOU_firstdown_1_20max        f_any4                 0.030             0.004       7.082
                                      f_within2              0.035             0.000     209.890
wk11_IND_HOU_fleaflicker_5_150max     f_any4                 0.028             0.003      10.854
                                      f_within2              0.030             0.000      67.421
wk11_IND_HOU_hardcount_20_5max        f_any4                 0.027             0.000         NaN
                                      f_within2              0.022             0.003       6.925
wk11_IND_HOU_huddle_5_1max            f_any4                 0.012             0.033       0.360
                                      f_within2              0.013             0.033       0.401
wk11_IND_HOU_millionaire_20_150max    f_any4                 0.031             0.002      17.805
                                      f_within2              0.031             0.002      13.693
wk11_IND_HOU_minimax_.5_150max        f_any4                 0.018             0.002       8.385
                                      f_within2              0.017             0.003       6.324
wk11_IND_HOU_playaction_3_20max       f_any4                 0.031             0.002      13.467
                                      f_within2              0.017             0.015       1.168
wk11_IND_HOU_spy_100_1max_100K        f_any4                 0.022             0.040       0.543
                                      f_within2              0.022             0.040       0.545
wk14_MIN_NE_bubblescreen_15_1max_10K  f_any4                 0.006             0.024       0.231
                                      f_within2              0.026             0.007       3.862
wk14_MIN_NE_bubblescreen_15_1max_20K  f_any4                 0.006             0.014       0.387
                                      f_within2              0.020             0.002       8.485
wk14_MIN_NE_coverfour_4_5max          f_any4                 0.003             0.020       0.142
                                      f_within2              0.024             0.002      15.354
wk14_MIN_NE_fieldgeneral_444_30max    f_any4                 0.000             0.020       0.000
                                      f_within2              0.013             0.009       1.367
wk14_MIN_NE_firstdown_1_20max         f_any4                 0.001             0.021       0.069
                                      f_within2              0.019             0.004       4.494
wk14_MIN_NE_fleaflicker_5_150max      f_any4                 0.002             0.021       0.082
                                      f_within2              0.015             0.008       1.770
wk14_MIN_NE_hardcount_20_5max         f_any4                 0.000             0.023       0.000
                                      f_within2              0.018             0.008       2.155
wk14_MIN_NE_huddle_5_1max             f_any4                 0.002             0.017       0.134
                                      f_within2              0.020             0.001      14.609
wk14_MIN_NE_millionaire_20_150max     f_any4                 0.003             0.020       0.132
                                      f_within2              0.013             0.010       1.342
wk14_MIN_NE_minimax_.5_150max         f_any4                 0.002             0.020       0.099
                                      f_within2              0.013             0.009       1.413
wk14_MIN_NE_playaction_3_20max        f_any4                 0.003             0.019       0.159
                                      f_within2              0.020             0.003       7.667
wk14_MIN_NE_spy_100_1max              f_any4                 0.004             0.016       0.247
                                      f_within2              0.019             0.005       3.874
wk14_MIN_NE_wildcat_333_5max          f_any4                 0.008             0.012       0.700
                                      f_within2              0.016             0.006       2.645
```