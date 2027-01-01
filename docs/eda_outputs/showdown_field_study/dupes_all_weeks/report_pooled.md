# Showdown dupe measurement: 333 contests across 33 games

Read-only. Lineup identity = CPT + sorted FLEX. Equal weight per contest. K = entries holding a lineup.
winner_K1/K2/K3plus = share of contests whose 1st-place lineup was held by exactly 1 / 2 / 3+ entries.
winner_prize_kept = mean share of the 1st-place prize each copy of the winner kept after splitting.

## By field size (entries)
```
            contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
size                                                                                                                                                                  
a <500            31         348.000         0.658         0.326         0.119          0.021      0.742      0.097          0.161              0.903            0.057
b 500-1.5K        69        1108.000         0.564         0.437         0.231          0.110      0.710      0.116          0.174              0.877            0.087
c 1.5-5K          56        2347.000         0.493         0.519         0.307          0.167      0.607      0.268          0.125              0.838            0.163
d 5-25K           44       11834.500         0.322         0.710         0.532          0.383      0.409      0.136          0.455              0.632            0.234
e 25-100K         94       71210.500         0.177         0.863         0.748          0.622      0.234      0.128          0.638              0.471            0.437
f >100K           39      189124.000         0.126         0.908         0.832          0.741      0.154      0.051          0.795              0.292            0.674
```

### Copies held by lineups at each finish level, by field size (entries)
```
                        contests  mean_K  median_K  share_K3plus  share_K6plus
size       finish                                                             
a <500     1st place          31   1.742     1.000         0.161         0.032
           top 5              31   2.415     2.000         0.255         0.094
           top 1%             31   2.226     2.000         0.241         0.056
           top 5%             31   3.496     2.000         0.426         0.236
           paid places        31   2.904     2.000         0.361         0.157
b 500-1.5K 1st place          70   2.738     1.000         0.186         0.071
           top 5              70   4.008     2.500         0.407         0.150
           top 1%             70   4.933     2.750         0.517         0.219
           top 5%             70   5.569     3.000         0.525         0.279
           paid places        70   5.726     3.000         0.526         0.303
c 1.5-5K   1st place          56   1.911     1.000         0.125         0.054
           top 5              56   3.970     4.000         0.478         0.253
           top 1%             56   7.505     5.000         0.606         0.403
           top 5%             56  10.753     4.000         0.622         0.412
           paid places        56   8.928     4.000         0.595         0.377
d 5-25K    1st place          44   8.727     2.000         0.455         0.364
           top 5              44  11.714     6.000         0.657         0.531
           top 1%             44  23.341     9.000         0.809         0.651
           top 5%             44  33.837    13.000         0.809         0.660
           paid places        44  30.041    10.000         0.779         0.615
e 25-100K  1st place          95  19.426     5.000         0.626         0.459
           top 5              95  33.390    11.000         0.829         0.647
           top 1%             95  87.431    38.000         0.939         0.866
           top 5%             95  81.686    33.000         0.920         0.838
           paid places        95  70.046    26.000         0.904         0.811
f >100K    1st place          39  45.987    18.000         0.795         0.718
           top 5              39  51.165    23.000         0.926         0.805
           top 1%             39 117.509    65.000         0.973         0.935
           top 5%             39 108.827    55.000         0.960         0.913
           paid places        39  95.388    54.000         0.946         0.889
```

## By max entries per user
```
             contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
cap_group                                                                                                                                                              
a 1-max            94        2733.000         0.453         0.561         0.377          0.249      0.606      0.149          0.245              0.791            0.132
b 5-max            68         587.000         0.585         0.411         0.206          0.091      0.691      0.118          0.191              0.883            0.101
c 20/30-max        61       78898.000         0.178         0.859         0.750          0.634      0.262      0.098          0.639              0.498            0.326
d 150-max          83       84179.000         0.181         0.857         0.744          0.621      0.205      0.120          0.675              0.391            0.608
```

### Copies held by lineups at each finish level, by max entries per user
```
                         contests  mean_K  median_K  share_K3plus  share_K6plus
cap_group   finish                                                             
a 1-max     1st place          94   4.394     1.000         0.245         0.160
            top 5              94   5.925     3.000         0.492         0.278
            top 1%             94  12.426     5.500         0.614         0.415
            top 5%             94  19.204     4.750         0.637         0.458
            paid places        94  17.375     4.000         0.633         0.451
b 5-max     1st place          68   2.201     1.000         0.191         0.044
            top 5              68   3.615     2.000         0.350         0.152
            top 1%             68   4.518     2.000         0.440         0.187
            top 5%             68   5.898     3.000         0.511         0.292
            paid places        68   5.102     2.000         0.476         0.257
c 20/30-max 1st place          61  23.420     5.000         0.633         0.475
            top 5              61  37.185    11.000         0.835         0.692
            top 1%             61  96.607    49.000         0.940         0.878
            top 5%             61  95.170    47.000         0.929         0.854
            paid places        61  78.635    30.000         0.908         0.819
d 150-max   1st place          85  27.287     9.000         0.669         0.561
            top 5              85  36.139    12.000         0.851         0.675
            top 1%             85  85.240    35.000         0.930         0.849
            top 5%             85  75.909    33.000         0.911         0.828
            paid places        85  68.035    28.000         0.896         0.803
```

## By entry fee
```
           contests  median_entries  unique_share  share_K3plus  share_K6plus  share_K11plus  winner_K1  winner_K2  winner_K3plus  winner_prize_kept  split_loss_paid
fee_band                                                                                                                                                             
a <=$1           64       82906.000         0.171         0.864         0.763          0.654      0.219      0.078          0.703              0.415            0.474
b $2-5           85       23721.000         0.247         0.788         0.648          0.518      0.365      0.129          0.506              0.581            0.308
c $6-20         106        2347.500         0.432         0.582         0.408          0.282      0.528      0.142          0.330              0.723            0.140
d $21-150        37         829.000         0.588         0.408         0.211          0.095      0.703      0.135          0.162              0.874            0.064
e >$150          41        1158.000         0.564         0.441         0.196          0.061      0.610      0.244          0.146              0.827            0.158
```

### Copies held by lineups at each finish level, by entry fee
```
                       contests  mean_K  median_K  share_K3plus  share_K6plus
fee_band  finish                                                             
a <=$1    1st place          64  34.523    10.000         0.703         0.578
          top 5              64  42.723    14.000         0.832         0.716
          top 1%             64  98.680    59.000         0.953         0.900
          top 5%             64  88.929    50.500         0.937         0.872
          paid places        64  74.258    36.500         0.915         0.834
b $2-5    1st place          85  14.289     3.000         0.501         0.388
          top 5              85  23.038     7.000         0.755         0.612
          top 1%             85  61.871    19.000         0.876         0.770
          top 5%             85  64.926    21.000         0.864         0.751
          paid places        85  55.977    18.000         0.842         0.720
c $6-20   1st place         108   7.246     1.000         0.332         0.200
          top 5             108  12.103     4.000         0.550         0.306
          top 1%            108  25.649     6.000         0.652         0.438
          top 5%            108  27.691     5.500         0.666         0.495
          paid places       108  25.552     4.000         0.657         0.485
d $21-150 1st place          37   2.027     1.000         0.162         0.054
          top 5              37   2.937     2.000         0.349         0.133
          top 1%             37   6.244     2.000         0.388         0.166
          top 5%             37   5.829     2.500         0.465         0.254
          paid places        37   6.822     2.000         0.469         0.256
e >$150   1st place          41   2.293     1.000         0.146         0.073
          top 5              41   3.716     2.500         0.420         0.195
          top 1%             41   4.262     3.000         0.492         0.258
          top 5%             41   4.323     3.000         0.551         0.283
          paid places        41   4.016     3.000         0.487         0.235
```

## Ownership concentration (avg over games; entry-weighted % per contest group)
```
                  games  top1_own  top3_sum
slot group                                 
CPT  a 1-max         33    28.392    57.689
     b 5-max         32    28.407    60.833
     c 20/30-max     31    24.670    53.302
     d 150-max       33    23.489    52.322
FLEX a 1-max         33    59.834   159.603
     b 5-max         32    63.144   163.937
     c 20/30-max     31    57.657   152.562
     d 150-max       33    57.489   150.180
```

## Smaller-field ownership minus 150-max ownership (points), by player tier
```
                                games  mean_gap_pts    sd
slot small_group tier                                    
CPT  a 1-max     chalk (top 3)     33         1.288 1.513
                 mid (5-15%)       33        -0.541 1.185
     b 5-max     chalk (top 3)     32         2.595 1.009
                 mid (5-15%)       32        -0.199 1.059
     c 20/30-max chalk (top 3)     31         0.177 0.520
                 mid (5-15%)       31        -0.257 0.437
FLEX a 1-max     chalk (top 3)     33         1.716 3.164
                 mid (5-15%)       33        -1.336 0.862
     b 5-max     chalk (top 3)     32         3.492 2.306
                 mid (5-15%)       32        -1.943 1.083
     c 20/30-max chalk (top 3)     31         0.616 1.345
                 mid (5-15%)       31        -0.677 0.479
```

## Our paper lineups: copies already in the real field (includes our own entry if we entered it)
```
                             games  lineups  share_held_by_field  mean_copies
paper_set       cap_group                                                    
Field General   a 1-max      1.000  120.000                0.483        4.975
                b 5-max      1.000  120.000                0.442        2.183
                c 20/30-max  1.000   90.000                0.822       48.267
                d 150-max    1.000   90.000                0.989       74.567
First Down      a 1-max      1.000   40.000                0.175        5.675
                b 5-max      1.000   20.000                0.150        1.500
                c 20/30-max  1.000   40.000                0.675       37.425
                d 150-max    1.000   40.000                0.625       45.200
Millionaire     a 1-max      1.000  600.000                0.367        1.872
                b 5-max      1.000  600.000                0.245        0.800
                c 20/30-max  1.000  450.000                0.691       21.267
                d 150-max    1.000  450.000                0.933       37.909
Spy             a 1-max      1.000    4.000                1.000        4.750
                b 5-max      1.000    4.000                1.000        3.000
                c 20/30-max  1.000    3.000                1.000       73.333
                d 150-max    1.000    3.000                1.000      177.667
bubblescreen    a 1-max      1.000    3.000                1.000        8.000
                b 5-max      1.000    2.000                1.000        1.000
                c 20/30-max  1.000    2.000                1.000       40.500
                d 150-max    1.000    2.000                1.000       60.500
coverfour       a 1-max      2.000   19.000                0.579        2.053
                b 5-max      1.000   20.000                0.450        1.400
                c 20/30-max  2.000   16.000                0.875       28.812
                d 150-max    2.000   16.000                0.875       44.500
firstdown       a 1-max      5.000  280.000                0.271        2.407
                b 5-max      4.000  180.000                0.133        0.622
                c 20/30-max  5.000  200.000                0.890       24.205
                d 150-max    5.000  200.000                0.775       31.060
huddle          a 1-max     10.000   21.000                0.667        7.571
                b 5-max     10.000   16.000                0.188        0.312
                c 20/30-max  8.000   15.000                0.733       28.000
                d 150-max   10.000   21.000                0.905       33.333
minimillionaire a 1-max      1.000    2.000                0.000        0.000
                b 5-max      1.000    2.000                0.000        0.000
                c 20/30-max  1.000    2.000                0.500        1.500
                d 150-max    1.000    3.000                1.000        4.000
singleback      a 1-max      1.000   10.000                0.400       13.500
                b 5-max      1.000   10.000                0.700        9.500
                c 20/30-max  1.000   10.000                1.000       82.700
                d 150-max    1.000   10.000                0.900       76.700
```
