# Showdown dupe measurement: 14 contests across 1 games

Read-only. Lineup identity = CPT + sorted FLEX. Equal weight per contest. K = entries holding a lineup.
winner_K1/K2/K3plus = share of contests whose 1st-place lineup was held by exactly 1 / 2 / 3+ entries.
winner_prize_kept = mean share of the 1st-place prize each copy of the winner kept after splitting.

## By field size (entries)
```
            contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
size                                                                                                                                                                  
a <500             1         296.000         0.679         0.291         0.128          0.000      1.000      0.000          0.000              1.000            0.024
b 500-1.5K         5         877.000         0.565         0.443         0.244          0.134      0.800      0.000          0.200              0.925            0.137
c 1.5-5K           2        2558.500         0.505         0.508         0.313          0.177      0.500      0.000          0.500              0.725            0.323
d 5-25K            1        9460.000         0.326         0.698         0.520          0.410      1.000      0.000          0.000              1.000            0.159
e 25-100K          4       65158.500         0.181         0.859         0.742          0.614      0.500      0.500          0.000              0.875            0.124
f >100K            1      189267.000         0.126         0.905         0.835          0.749      1.000      0.000          0.000              0.700            0.126
```

### Copies held by lineups at each finish level, by field size (entries)
```
                        contests  mean_K  median_K  share_K3plus  share_K6plus
size       finish                                                             
a <500     1st place           1   1.000     1.000         0.000         0.000
           top 5               1   1.400     1.000         0.000         0.000
           top 1%              1   1.000     1.000         0.000         0.000
           top 5%              1   1.250     1.000         0.000         0.000
           paid places         1   2.625     2.000         0.312         0.188
b 500-1.5K 1st place           5   1.600     1.000         0.200         0.000
           top 5               5   2.253     2.500         0.480         0.000
           top 1%              5   2.173     2.000         0.361         0.000
           top 5%              5   2.223     1.000         0.309         0.072
           paid places         5   6.926     3.000         0.556         0.359
c 1.5-5K   1st place           2   2.500     2.500         0.500         0.000
           top 5               2   5.792     7.500         0.771         0.344
           top 1%              2   4.494     4.000         0.667         0.226
           top 5%              2   2.972     2.500         0.450         0.135
           paid places         2  10.577     4.500         0.641         0.448
d 5-25K    1st place           1   1.000     1.000         0.000         0.000
           top 5               1   7.000     9.000         0.750         0.750
           top 1%              1  13.271     9.000         0.906         0.698
           top 5%              1  10.818     6.000         0.733         0.508
           paid places         1  56.089    15.000         0.826         0.669
e 25-100K  1st place           4   1.500     1.500         0.000         0.000
           top 5               4   1.589     1.500         0.111         0.000
           top 1%              4  61.889    46.500         0.930         0.862
           top 5%              4  37.064    19.500         0.894         0.780
           paid places         4  88.846    30.500         0.915         0.832
f >100K    1st place           1   1.000     1.000         0.000         0.000
           top 5               1   1.286     1.000         0.000         0.000
           top 1%              1  98.732    79.000         0.959         0.923
           top 5%              1  64.196    41.000         0.947         0.899
           paid places         1 103.343    55.000         0.951         0.904
```

## By max entries per user
```
             contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
cap_group                                                                                                                                                              
a 1-max             4        1336.500         0.513         0.487         0.320          0.214      0.750      0.000          0.250              0.863            0.148
b 5-max             4         730.000         0.570         0.431         0.248          0.130      0.750      0.000          0.250              0.906            0.135
c 20/30-max         3       59136.000         0.282         0.760         0.584          0.451      0.333      0.667          0.000              0.833            0.142
d 150-max           3       71181.000         0.172         0.868         0.758          0.636      1.000      0.000          0.000              0.900            0.126
```

### Copies held by lineups at each finish level, by max entries per user
```
                         contests  mean_K  median_K  share_K3plus  share_K6plus
cap_group   finish                                                             
a 1-max     1st place           4   1.750     1.000         0.250         0.000
            top 5               4   3.417     3.250         0.479         0.188
            top 1%              4   5.130     2.500         0.518         0.174
            top 5%              4   4.358     2.000         0.410         0.175
            paid places         4  20.779     4.000         0.634         0.469
b 5-max     1st place           4   1.750     1.000         0.250         0.000
            top 5               4   3.812     3.500         0.569         0.172
            top 1%              4   2.878     2.000         0.424         0.113
            top 5%              4   2.066     1.000         0.247         0.046
            paid places         4   6.520     3.000         0.505         0.333
c 20/30-max 1st place           3   1.667     2.000         0.000         0.000
            top 5               3   2.230     2.000         0.315         0.000
            top 1%              3  50.609    59.000         0.716         0.592
            top 5%              3  30.431    22.000         0.783         0.617
            paid places         3  74.535    35.000         0.831         0.681
d 150-max   1st place           3   1.000     1.000         0.000         0.000
            top 5               3   1.095     1.000         0.000         0.000
            top 1%              3  65.517    34.000         0.935         0.865
            top 5%              3  41.530    17.000         0.907         0.808
            paid places         3  80.141    26.000         0.922         0.844
```

## By entry fee
```
           contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
fee_band                                                                                                                                                             
a <=$1            2      124201.500         0.153         0.881         0.790          0.688      0.500      0.500          0.000              0.725            0.119
b $2-5            4       40320.500         0.283         0.747         0.599          0.474      0.750      0.250          0.000              0.938            0.150
c $6-20           4        1220.500         0.482         0.529         0.370          0.250      0.500      0.000          0.500              0.769            0.140
d $21-150         2         702.500         0.614         0.368         0.202          0.095      1.000      0.000          0.000              1.000            0.081
e >$150           2         792.000         0.551         0.478         0.218          0.089      1.000      0.000          0.000              1.000            0.173
```

### Copies held by lineups at each finish level, by entry fee
```
                       contests  mean_K  median_K  share_K3plus  share_K6plus
fee_band  finish                                                             
a <=$1    1st place           2   1.500     1.500         0.000         0.000
          top 5               2   1.543     1.500         0.000         0.000
          top 1%              2  80.493    69.000         0.943         0.901
          top 5%              2  51.054    31.500         0.921         0.842
          paid places         2  97.960    45.000         0.934         0.869
b $2-5    1st place           4   1.250     1.000         0.000         0.000
          top 5               4   4.701     5.500         0.517         0.359
          top 1%              4  39.447    21.500         0.904         0.727
          top 5%              4  23.546    11.500         0.772         0.571
          paid places         4  64.467    20.500         0.839         0.709
c $6-20   1st place           4   2.500     2.500         0.500         0.000
          top 5               4   2.183     2.500         0.367         0.000
          top 1%              4  13.678     2.500         0.549         0.203
          top 5%              4   9.133     1.500         0.404         0.208
          paid places         4  24.166     4.000         0.640         0.495
d $21-150 1st place           2   1.000     1.000         0.000         0.000
          top 5               2   1.867     1.750         0.250         0.000
          top 1%              2   1.417     1.500         0.125         0.000
          top 5%              2   1.746     1.500         0.164         0.052
          paid places         2   6.598     3.000         0.468         0.314
e >$150   1st place           2   1.000     1.000         0.000         0.000
          top 5               2   2.267     2.750         0.550         0.000
          top 1%              2   2.045     2.000         0.386         0.000
          top 5%              2   2.632     2.000         0.413         0.127
          paid places         2   4.788     2.500         0.547         0.300
```

## Ownership concentration (avg over games; entry-weighted % per contest group)
```
                  games  top1_own  top3_sum
slot group                                 
CPT  a 1-max          1    33.891    56.894
     b 5-max          1    32.283    58.954
     c 20/30-max      1    29.760    54.003
     d 150-max        1    29.710    54.421
FLEX a 1-max          1    67.451   176.082
     b 5-max          1    66.518   168.891
     c 20/30-max      1    63.169   167.391
     d 150-max        1    61.407   158.193
```

## Smaller-field ownership minus 150-max ownership (points), by player tier
```
                                games  mean_gap_pts  sd
slot small_group tier                                  
CPT  a 1-max     chalk (top 3)      1         0.825 NaN
                 mid (5-15%)        1         1.610 NaN
     b 5-max     chalk (top 3)      1         1.184 NaN
                 mid (5-15%)        1         0.799 NaN
     c 20/30-max chalk (top 3)      1        -0.139 NaN
                 mid (5-15%)        1         0.744 NaN
FLEX a 1-max     chalk (top 3)      1         5.963 NaN
                 mid (5-15%)        1        -0.880 NaN
     b 5-max     chalk (top 3)      1         3.566 NaN
                 mid (5-15%)        1        -1.520 NaN
     c 20/30-max chalk (top 3)      1         3.066 NaN
                 mid (5-15%)        1        -0.584 NaN
```

## Our paper lineups: copies already in the real field (includes our own entry if we entered it)
```
                           games  lineups  share_held_by_field  mean_copies
paper_set     cap_group                                                    
Field General a 1-max      1.000  120.000                0.483        4.975
              b 5-max      1.000  120.000                0.442        2.183
              c 20/30-max  1.000   90.000                0.822       48.267
              d 150-max    1.000   90.000                0.989       74.567
Millionaire   a 1-max      1.000  600.000                0.367        1.872
              b 5-max      1.000  600.000                0.245        0.800
              c 20/30-max  1.000  450.000                0.691       21.267
              d 150-max    1.000  450.000                0.933       37.909
Spy           a 1-max      1.000    4.000                1.000        4.750
              b 5-max      1.000    4.000                1.000        3.000
              c 20/30-max  1.000    3.000                1.000       73.333
              d 150-max    1.000    3.000                1.000      177.667
```

## Per-contest detail
```
                             contest  cap  entries  field_size     fee  paying  unique_lineups  unique_share  users  entries_per_user  heavy_user_entry_share  top1_lineup_share  top10_lineup_share  mean_copies_seen  share_K1  share_K2  share_K3plus  share_K6plus  share_K11plus  mean_holders  share_H3plus  share_H6plus  split_loss_paid  winner_copies  winner_split_share  week   game               family   cap_group
wk14_MIN_NE_bubblescreen_15_1max_10K    1      780         784  15.000     179             490         0.628    780             1.000                   0.000              0.037               0.171             4.485     0.492     0.164         0.344         0.219          0.117         4.485         0.344         0.219            0.017              1               1.000    14 MIN_NE   bubblescreen151max     a 1-max
wk14_MIN_NE_bubblescreen_15_1max_20K    1     1564        1568  15.000     343             858         0.549   1564             1.000                   0.000              0.027               0.138             5.982     0.405     0.132         0.464         0.267          0.138         5.982         0.464         0.267            0.361              4               0.450    14 MIN_NE   bubblescreen151max     a 1-max
        wk14_MIN_NE_coverfour_4_5max    5     3553        3567   4.000     880            1639         0.461   1078             3.296                   0.790              0.018               0.109             8.612     0.311     0.137         0.552         0.360          0.215         8.299         0.551         0.358            0.286              1               1.000    14 MIN_NE       coverfour45max     b 5-max
  wk14_MIN_NE_fieldgeneral_444_30max   30     1001        1001 444.000     220             510         0.509    295             3.393                   0.358              0.021               0.108             3.895     0.336     0.120         0.544         0.221          0.056         3.890         0.544         0.221            0.221              1               1.000    14 MIN_NE fieldgeneral44430max c 20/30-max
       wk14_MIN_NE_firstdown_1_20max   20    59136       59453   1.000   15950           10589         0.179  14485             4.083                   0.538              0.012               0.069            64.849     0.087     0.056         0.857         0.746          0.626        61.556         0.854         0.742            0.111              2               0.750    14 MIN_NE      firstdown120max c 20/30-max
    wk14_MIN_NE_fleaflicker_5_150max  150    71181       71343   5.000   16080           13261         0.186  15096             4.715                   0.403              0.008               0.048            45.199     0.088     0.053         0.859         0.733          0.601        44.281         0.857         0.731            0.076              1               1.000    14 MIN_NE   fleaflicker5150max   d 150-max
       wk14_MIN_NE_hardcount_20_5max    5      877         882  20.000     215             481         0.548    297             2.953                   0.731              0.029               0.185             5.404     0.417     0.114         0.469         0.290          0.185         5.165         0.469         0.290            0.145              4               0.625    14 MIN_NE      hardcount205max     b 5-max
           wk14_MIN_NE_huddle_5_1max    1     9460        9512   5.000    1995            3083         0.326   9460             1.000                   0.000              0.029               0.135            29.659     0.196     0.106         0.698         0.520          0.410        29.659         0.698         0.520            0.159              1               1.000    14 MIN_NE          huddle51max     a 1-max
   wk14_MIN_NE_millionaire_20_150max  150    58680       58823  20.000   12400           11845         0.202  16712             3.511                   0.311              0.010               0.063            50.492     0.095     0.064         0.841         0.706          0.559        49.869         0.840         0.705            0.136              1               1.000    14 MIN_NE  millionaire20150max   d 150-max
       wk14_MIN_NE_minimax_.5_150max  150   189267      190249   0.500   39800           23916         0.126  10524            17.984                   0.665              0.004               0.028            72.186     0.059     0.036         0.905         0.835          0.749        67.065         0.903         0.832            0.126              1               0.700    14 MIN_NE      minimax.5150max   d 150-max
      wk14_MIN_NE_playaction_3_20max   20    78969       79270   3.000   19175           12364         0.157  21060             3.750                   0.474              0.011               0.070            86.420     0.075     0.046         0.880         0.784          0.671        84.315         0.878         0.781            0.142              2               0.750    14 MIN_NE     playaction320max c 20/30-max
     wk14_MIN_NE_powersweep_150_5max    5      296         296 150.000      63             201         0.679    102             2.902                   0.730              0.024               0.189             2.304     0.514     0.196         0.291         0.128          0.000         2.196         0.270         0.088            0.024              1               1.000    14 MIN_NE    powersweep1505max     b 5-max
            wk14_MIN_NE_spy_100_1max    1     1109        1111 100.000     245             609         0.549   1109             1.000                   0.000              0.035               0.170             5.855     0.400     0.155         0.445         0.276          0.190         5.855         0.445         0.276            0.137              1               1.000    14 MIN_NE           spy1001max     a 1-max
        wk14_MIN_NE_wildcat_333_5max    5      583         583 333.000     115             345         0.592    250             2.332                   0.633              0.024               0.180             3.642     0.437     0.151         0.412         0.214          0.122         3.566         0.412         0.214            0.125              1               1.000    14 MIN_NE       wildcat3335max     b 5-max
```