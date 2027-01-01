# Showdown dupe measurement, week 14 MIN_NE

Read-only. Lineup identity = CPT + sorted FLEX. Copies K count every entry holding the lineup, own copies included.

## 1. Field structure and duplication
```
                 contest  cap  entries  paying  unique_share  entries_per_user  heavy_user_entry_share  top1_lineup_share  top10_lineup_share  mean_copies_seen
bubblescreen_15_1max_10K    1      780     179         0.628             1.000                   0.000              0.037               0.171             4.485
            spy_100_1max    1     1109     245         0.549             1.000                   0.000              0.035               0.170             5.855
bubblescreen_15_1max_20K    1     1564     343         0.549             1.000                   0.000              0.027               0.138             5.982
           huddle_5_1max    1     9460    1995         0.326             1.000                   0.000              0.029               0.135            29.659
     powersweep_150_5max    5      296      63         0.679             2.902                   0.730              0.024               0.189             2.304
        wildcat_333_5max    5      583     115         0.592             2.332                   0.633              0.024               0.180             3.642
       hardcount_20_5max    5      877     215         0.548             2.953                   0.731              0.029               0.185             5.404
        coverfour_4_5max    5     3553     880         0.461             3.296                   0.790              0.018               0.109             8.612
       firstdown_1_20max   20    59136   15950         0.179             4.083                   0.538              0.012               0.069            64.849
      playaction_3_20max   20    78969   19175         0.157             3.750                   0.474              0.011               0.070            86.420
  fieldgeneral_444_30max   30     1001     220         0.509             3.393                   0.358              0.021               0.108             3.895
   millionaire_20_150max  150    58680   12400         0.202             3.511                   0.311              0.010               0.063            50.492
    fleaflicker_5_150max  150    71181   16080         0.186             4.715                   0.403              0.008               0.048            45.199
       minimax_.5_150max  150   189267   39800         0.126            17.984                   0.665              0.004               0.028            72.186
```

Share of entries by copies held (K = all entries, own included; H = distinct people):
```
                 contest  share_K1  share_K2  share_K3plus  share_K6plus  share_K11plus  mean_holders  share_H3plus  share_H6plus
bubblescreen_15_1max_10K     0.492     0.164         0.344         0.219          0.117         4.485         0.344         0.219
            spy_100_1max     0.400     0.155         0.445         0.276          0.190         5.855         0.445         0.276
bubblescreen_15_1max_20K     0.405     0.132         0.464         0.267          0.138         5.982         0.464         0.267
           huddle_5_1max     0.196     0.106         0.698         0.520          0.410        29.659         0.698         0.520
     powersweep_150_5max     0.514     0.196         0.291         0.128          0.000         2.196         0.270         0.088
        wildcat_333_5max     0.437     0.151         0.412         0.214          0.122         3.566         0.412         0.214
       hardcount_20_5max     0.417     0.114         0.469         0.290          0.185         5.165         0.469         0.290
        coverfour_4_5max     0.311     0.137         0.552         0.360          0.215         8.299         0.551         0.358
       firstdown_1_20max     0.087     0.056         0.857         0.746          0.626        61.556         0.854         0.742
      playaction_3_20max     0.075     0.046         0.880         0.784          0.671        84.315         0.878         0.781
  fieldgeneral_444_30max     0.336     0.120         0.544         0.221          0.056         3.890         0.544         0.221
   millionaire_20_150max     0.095     0.064         0.841         0.706          0.559        49.869         0.840         0.705
    fleaflicker_5_150max     0.088     0.053         0.859         0.733          0.601        44.281         0.857         0.731
       minimax_.5_150max     0.059     0.036         0.905         0.835          0.749        67.065         0.903         0.832
```

## 2. Copies held by the lineups that finished near the top
```
                 contest      finish  entries  mean_K  median_K  share_K3plus  share_K6plus  max_K  distinct_lineups  mean_H  share_H3plus
bubblescreen_15_1max_10K   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
bubblescreen_15_1max_10K       top 5        5    1.00      1.00          0.00          0.00      1                 5    1.00          0.00
bubblescreen_15_1max_10K      top 1%       12    2.67      1.00          0.42          0.00      5                 8    2.67          0.42
bubblescreen_15_1max_10K      top 5%       39    1.97      1.00          0.23          0.00      5                29    1.97          0.23
bubblescreen_15_1max_10K paid places      180    7.57      2.00          0.49          0.34     29                89    7.57          0.49
bubblescreen_15_1max_20K   1st place        4    4.00      4.00          1.00          0.00      4                 1    4.00          1.00
bubblescreen_15_1max_20K       top 5        6    3.33      4.00          0.67          0.00      4                 2    3.33          0.67
bubblescreen_15_1max_20K      top 1%       16    2.75      3.00          0.50          0.00      4                 8    2.75          0.50
bubblescreen_15_1max_20K      top 5%       80    2.40      2.00          0.35          0.09      7                51    2.40          0.35
bubblescreen_15_1max_20K paid places      345    8.89      4.00          0.60          0.43     42               150    8.89          0.60
        coverfour_4_5max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
        coverfour_4_5max       top 5       16    8.25     11.00          0.88          0.69     11                 4    8.25          0.88
        coverfour_4_5max      top 1%       42    6.24      5.00          0.83          0.45     11                12    6.12          0.83
        coverfour_4_5max      top 5%      180    3.54      3.00          0.55          0.18     11                94    3.52          0.55
        coverfour_4_5max paid places      880   12.26      5.00          0.68          0.47     63               309   11.59          0.68
  fieldgeneral_444_30max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
  fieldgeneral_444_30max       top 5        6    2.33      2.50          0.50          0.00      3                 3    2.33          0.50
  fieldgeneral_444_30max      top 1%       11    2.09      2.00          0.27          0.00      3                 6    2.09          0.27
  fieldgeneral_444_30max      top 5%       51    3.43      3.00          0.55          0.25      7                25    3.43          0.55
  fieldgeneral_444_30max paid places      220    5.30      3.00          0.65          0.34     21                93    5.30          0.65
       firstdown_1_20max   1st place        2    2.00      2.00          0.00          0.00      2                 1    1.00          0.00
       firstdown_1_20max       top 5       10    1.80      2.00          0.00          0.00      2                 6    1.60          0.00
       firstdown_1_20max      top 1%      689   62.25     59.00          0.93          0.88    148                67   60.09          0.93
       firstdown_1_20max      top 5%     2975   37.91     22.00          0.90          0.78    148               442   37.01          0.89
       firstdown_1_20max paid places    15953   92.58     35.00          0.92          0.83    713              1890   86.13          0.92
    fleaflicker_5_150max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
    fleaflicker_5_150max       top 5        5    1.00      1.00          0.00          0.00      1                 5    1.00          0.00
    fleaflicker_5_150max      top 1%      832   50.80     34.00          0.93          0.86    137                90   47.51          0.93
    fleaflicker_5_150max      top 5%     3574   29.87     17.00          0.90          0.78    137               540   28.90          0.90
    fleaflicker_5_150max paid places    16108   63.79     26.00          0.92          0.83    553              2021   62.33          0.91
       hardcount_20_5max   1st place        4    4.00      4.00          1.00          0.00      4                 1    4.00          1.00
       hardcount_20_5max       top 5        5    3.40      4.00          0.80          0.00      4                 2    3.40          0.80
       hardcount_20_5max      top 1%       11    2.27      2.00          0.36          0.00      4                 7    2.27          0.36
       hardcount_20_5max      top 5%       44    1.64      1.00          0.16          0.00      4                34    1.64          0.16
       hardcount_20_5max paid places      216    6.92      4.00          0.57          0.42     23                95    6.49          0.57
           huddle_5_1max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
           huddle_5_1max       top 5       12    7.00      9.00          0.75          0.75      9                 4    7.00          0.75
           huddle_5_1max      top 1%       96   13.27      9.00          0.91          0.70     26                18   13.27          0.91
           huddle_5_1max      top 5%      494   10.82      6.00          0.73          0.51     33               156   10.82          0.73
           huddle_5_1max paid places     1999   56.09     15.00          0.83          0.67    274               428   56.09          0.83
   millionaire_20_150max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
   millionaire_20_150max       top 5        5    1.00      1.00          0.00          0.00      1                 5    1.00          0.00
   millionaire_20_150max      top 1%      668   47.02     32.00          0.92          0.81    132                81   46.95          0.92
   millionaire_20_150max      top 5%     2968   30.52     15.00          0.88          0.74    132               499   30.28          0.88
   millionaire_20_150max paid places    12542   73.29     22.00          0.90          0.80    606              1752   72.17          0.90
       minimax_.5_150max   1st place        2    1.00      1.00          0.00          0.00      1                 2    1.00          0.00
       minimax_.5_150max       top 5        7    1.29      1.00          0.00          0.00      2                 6    1.29          0.00
       minimax_.5_150max      top 1%     2117   98.73     79.00          0.96          0.92    264               135   95.51          0.96
       minimax_.5_150max      top 5%     9493   64.20     41.00          0.95          0.90    264               819   62.59          0.95
       minimax_.5_150max paid places    39947  103.34     55.00          0.95          0.90    833              3092   93.91          0.95
      playaction_3_20max   1st place        2    2.00      2.00          0.00          0.00      2                 1    2.00          0.00
      playaction_3_20max       top 5        9    2.56      2.00          0.44          0.00      4                 5    2.56          0.44
      playaction_3_20max      top 1%      897   87.48     66.00          0.95          0.90    197                67   87.48          0.95
      playaction_3_20max      top 5%     3953   49.95     26.00          0.91          0.81    197               523   49.73          0.91
      playaction_3_20max paid places    19271  125.73     46.00          0.93          0.87    908              1940  121.67          0.93
     powersweep_150_5max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
     powersweep_150_5max       top 5        5    1.40      1.00          0.00          0.00      2                 4    1.40          0.00
     powersweep_150_5max      top 1%        3    1.00      1.00          0.00          0.00      1                 3    1.00          0.00
     powersweep_150_5max      top 5%       16    1.25      1.00          0.00          0.00      2                14    1.25          0.00
     powersweep_150_5max paid places       64    2.62      2.00          0.31          0.19      6                39    2.53          0.31
            spy_100_1max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
            spy_100_1max       top 5        6    2.33      2.50          0.50          0.00      3                 3    2.33          0.50
            spy_100_1max      top 1%       12    1.83      2.00          0.25          0.00      3                 8    1.83          0.25
            spy_100_1max      top 5%       58    2.24      2.00          0.33          0.10      6                38    2.24          0.33
            spy_100_1max paid places      247   10.57      4.00          0.62          0.44     39               102   10.57          0.62
        wildcat_333_5max   1st place        1    1.00      1.00          0.00          0.00      1                 1    1.00          0.00
        wildcat_333_5max       top 5        5    2.20      3.00          0.60          0.00      3                 3    2.20          0.60
        wildcat_333_5max      top 1%        6    2.00      2.00          0.50          0.00      3                 4    2.00          0.50
        wildcat_333_5max      top 5%       36    1.83      1.00          0.28          0.00      4                26    1.83          0.28
        wildcat_333_5max paid places      116    4.28      2.00          0.45          0.26     13                61    4.28          0.45
```

## 3. What the real winners lost to splitting
```
                 contest  winner_copies  winner_split_share  split_loss_paid
bubblescreen_15_1max_10K              1               1.000            0.017
            spy_100_1max              1               1.000            0.137
bubblescreen_15_1max_20K              4               0.450            0.361
           huddle_5_1max              1               1.000            0.159
     powersweep_150_5max              1               1.000            0.024
        wildcat_333_5max              1               1.000            0.125
       hardcount_20_5max              4               0.625            0.145
        coverfour_4_5max              1               1.000            0.286
       firstdown_1_20max              2               0.750            0.111
      playaction_3_20max              2               0.750            0.142
  fieldgeneral_444_30max              1               1.000            0.221
   millionaire_20_150max              1               1.000            0.136
    fleaflicker_5_150max              1               1.000            0.076
       minimax_.5_150max              1               0.700            0.126
```

winner_split_share = share of the 1st-place prize each copy of the winning lineup actually got (1.0 = unshared). split_loss_paid = share of 'rank value' lost to ties across all paid places.

## 4a. CPT ownership by contest group (entry-weighted %, top 14 by 150-max)
```
group                1-max  150-max  20/30-max  5-max  spread
player                                                       
Justin Jefferson      33.9     29.7       29.8   32.3     4.2
Rhamondre Stevenson   12.8     15.3       14.3   17.7     4.9
Kirk Cousins          10.2      9.4       10.0    8.0     2.2
Jordan Addison         9.3      7.2        7.2    9.0     2.2
T.J. Hockenson         6.0      6.6        6.5    6.9     0.9
Vikings                9.2      5.9        8.2    6.2     3.3
Aaron Jones Sr.        4.7      4.6        5.1    4.5     0.6
Tommy DeVito           2.7      4.4        4.1    3.2     1.6
Jordan Mason           3.1      3.9        3.5    5.3     2.2
Mack Hollins           1.3      2.5        1.9    1.3     1.2
DeMario Douglas        0.7      2.0        1.4    1.0     1.2
Eli Raridon            1.6      1.4        1.5    0.9     0.7
Romeo Doubs            0.7      1.4        1.2    0.8     0.7
Patriots               0.6      1.4        1.3    0.5     0.8
```

## 4b. FLEX ownership by contest group (entry-weighted %, top 14 by 150-max)
```
group                1-max  150-max  20/30-max  5-max  spread
player                                                       
Kirk Cousins          67.5     61.4       63.2   66.5     6.0
Justin Jefferson      54.1     50.3       53.9   51.9     3.7
Rhamondre Stevenson   54.6     46.5       50.3   50.5     8.1
Tommy DeVito          24.7     38.0       32.2   39.2    14.5
Vikings               43.4     34.7       36.8   43.3     8.7
T.J. Hockenson        31.8     30.9       32.7   28.1     4.6
Will Reichard         33.1     30.3       31.1   37.8     7.5
Aaron Jones Sr.       23.4     23.5       24.5   18.6     5.9
Jordan Addison        18.6     21.3       19.9   19.6     2.7
Jordan Mason          16.6     19.9       17.5   16.9     3.3
Mack Hollins          18.7     19.4       19.5   17.4     2.0
Andy Borregales       17.1     18.6       18.1   19.8     2.7
Hunter Henry          17.2     16.4       17.4   14.0     3.4
Patriots               9.6     16.3       14.3   17.7     8.0
```

## 5. Our paper lineups against the real fields
```
                 contest     paper_set  paper_unique  in_field  mean_copies_in_field  max_copies_in_field
bubblescreen_15_1max_10K Field General            30        11                  1.17                   10
bubblescreen_15_1max_10K   Millionaire           150        35                  0.43                   10
bubblescreen_15_1max_10K           Spy             1         1                  1.00                    1
bubblescreen_15_1max_20K Field General            30        12                  2.67                   27
bubblescreen_15_1max_20K   Millionaire           150        49                  1.01                   27
bubblescreen_15_1max_20K           Spy             1         1                  6.00                    6
        coverfour_4_5max Field General            30        22                  5.23                   48
        coverfour_4_5max   Millionaire           150        69                  2.02                   48
        coverfour_4_5max           Spy             1         1                  3.00                    3
  fieldgeneral_444_30max Field General            30        16                  2.03                   11
  fieldgeneral_444_30max   Millionaire           150        42                  0.71                   11
  fieldgeneral_444_30max           Spy             1         1                  6.00                    6
       firstdown_1_20max Field General            30        29                 61.63                  519
       firstdown_1_20max   Millionaire           150       133                 26.91                  519
       firstdown_1_20max           Spy             1         1                111.00                  111
    fleaflicker_5_150max Field General            30        29                 55.30                  418
    fleaflicker_5_150max   Millionaire           150       136                 26.49                  418
    fleaflicker_5_150max           Spy             1         1                 96.00                   96
       hardcount_20_5max Field General            30        12                  1.83                   25
       hardcount_20_5max   Millionaire           150        31                  0.57                   25
       hardcount_20_5max           Spy             1         1                  4.00                    4
           huddle_5_1max Field General            30        21                 13.97                  137
           huddle_5_1max   Millionaire           150        95                  5.34                  137
           huddle_5_1max           Spy             1         1                 10.00                   10
   millionaire_20_150max Field General            30        30                 54.60                  470
   millionaire_20_150max   Millionaire           150       138                 23.05                  470
   millionaire_20_150max           Spy             1         1                 69.00                   69
       minimax_.5_150max Field General            30        30                113.80                  529
       minimax_.5_150max   Millionaire           150       146                 64.19                  529
       minimax_.5_150max           Spy             1         1                368.00                  368
      playaction_3_20max Field General            30        29                 81.13                  700
      playaction_3_20max   Millionaire           150       136                 36.18                  700
      playaction_3_20max           Spy             1         1                103.00                  103
     powersweep_150_5max Field General            30         7                  0.60                    5
     powersweep_150_5max   Millionaire           150        16                  0.21                    5
     powersweep_150_5max           Spy             1         1                  3.00                    3
            spy_100_1max Field General            30        14                  2.10                   18
            spy_100_1max   Millionaire           150        41                  0.71                   18
            spy_100_1max           Spy             1         1                  2.00                    2
        wildcat_333_5max Field General            30        12                  1.07                   11
        wildcat_333_5max   Millionaire           150        31                  0.40                   11
        wildcat_333_5max           Spy             1         1                  2.00                    2
```