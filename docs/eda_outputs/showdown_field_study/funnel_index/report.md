# Funnel index on 33 random slates: wk1 DAL_NYG, wk1 DEN_KC, wk1 NE_SEA, wk1 SF_LA, wk2 BUF_DET, wk2 IND_KC, wk2 LAR_NYG, wk3 LAR_DEN, wk3 PHI_CHI, wk4 ATL_NO, wk4 DET_CAR, wk4 IND_WAS, wk4 PIT_CLE, wk5 BUF_LAR, wk5 TB_DAL, wk6 GB_DAL, wk6 SEA_DEN, wk7 SEA_KC, wk8 CAR_GB, wk9 BUF_MIN, wk9 JAX_BAL, wk10 CIN_PIT, wk10 LAC_BAL, wk10 WAS_NYG, wk11 CIN_WAS, wk11 IND_HOU, wk11 MIN_SF, wk12 CAR_TB, wk12 GB_LA, wk12 LV_CLE, wk13 DAL_SEA, wk13 HOU_PIT, wk14 MIN_NE

Residual = log1p(other entries within the similarity) minus same for equally popular lineups. >0 = crowded.
exp(residual) is roughly the 'x times more neighbours than a typical equally popular lineup' multiple.

## f_exact by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  a <=3600    20  0.296   0.216
     b 3.7-6K   129  0.149   0.144
     c 6.1-9K   508 -0.048  -0.044
     d >9K      660  0.006  -0.002
FLEX a <=3600   896  0.079   0.046
     b 3.7-6K  1177 -0.105  -0.110
     c 6.1-9K   862 -0.045  -0.050
     d >9K      747  0.074   0.068
```

## f_within2 by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  a <=3600    20 -0.167  -0.128
     b 3.7-6K   129 -0.117  -0.102
     c 6.1-9K   508 -0.127  -0.116
     d >9K      660  0.110   0.164
FLEX a <=3600   896  0.166   0.149
     b 3.7-6K  1177  0.018  -0.003
     c 6.1-9K   862 -0.022  -0.034
     d >9K      747 -0.042  -0.042
```

## f_any4 by salary band (players with >=3% ownership in that slot)
```
               size   mean  median
slot sal_band                     
CPT  a <=3600    20  0.298   0.264
     b 3.7-6K   129  0.193   0.218
     c 6.1-9K   508 -0.020  -0.018
     d >9K      660 -0.053  -0.082
FLEX a <=3600   896 -0.010  -0.004
     b 3.7-6K  1177 -0.080  -0.087
     c 6.1-9K   862 -0.078  -0.091
     d >9K      747  0.051   0.062
```

## Share of a player's entries that have at least one exact duplicate, by salary band (field_exact_ge1 = same contest, whole field)
```
               exact_ge1  field_exact_ge1
slot sal_band                            
CPT  a <=3600      0.911            0.841
     b 3.7-6K      0.878            0.859
     c 6.1-9K      0.832            0.837
     d >9K         0.806            0.807
FLEX a <=3600      0.823            0.830
     b 3.7-6K      0.786            0.791
     c 6.1-9K      0.748            0.784
     d >9K         0.788            0.787
```

## f_within2 by position
```
          size   mean
slot pos             
CPT        710  0.003
     DST    67 -0.083
     K       1 -0.250
     QB    282  0.069
     RB    383  0.001
     TE    136 -0.131
     WR    448 -0.014
FLEX      2197  0.033
     DST   360  0.091
     K     387 -0.026
     QB    392 -0.039
     RB    705  0.028
     TE    596  0.044
     WR   1242  0.053
```

## Week 1 DAL_NYG: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Devin Singletary  FLEX         4  4.030     NaN          0.842            0.893         17.218      0.345   0.039
Jaxson Dart        CPT         7 17.243     NaN          0.786            0.743         29.547      0.261  -0.044
Javonte Williams   CPT         7 19.383     NaN          0.809            0.743         40.444      0.213  -0.138
Giants            FLEX         6  8.695     NaN          0.750            0.794         18.189      0.196  -0.103
KaVontae Turpin   FLEX         5  6.552     NaN          0.761            0.832         17.132      0.186  -0.035
Dak Prescott       CPT         6 11.055     NaN          0.760            0.794         17.553      0.174   0.092
...
               slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Isaiah Likely   CPT         5 5.248     NaN          0.858            0.832         17.358     -0.088   0.130
Malik Nabers    CPT         5 5.294     NaN          0.770            0.832         10.879     -0.246  -0.175
Brandon Aubrey  CPT         3 3.520     NaN          0.896            0.885         12.048     -0.285   0.260
```

Packages with Dak Prescott in wk01_DAL_NYG_millionaire_15_150max (59825 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.0%  field  4.4%  lift   0.7x  George Pickens + Javonte Williams + Jaxson Dart
  share  2.9%  field  2.9%  lift   1.0x  CeeDee Lamb + Jaxson Dart + Theo Johnson
  share  2.9%  field  4.3%  lift   0.7x  CeeDee Lamb + Javonte Williams + Jaxson Dart
```

## Week 1 DEN_KC: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                               
Bo Nix               CPT         8 17.976  9800.000  QB      0.836            0.794         33.435      0.372  -0.027
Emmett Johnson      FLEX         7  4.469  2600.000  RB      0.741            0.830         18.938      0.286   0.045
Noah Gray           FLEX         7  5.121  2000.000  TE      0.808            0.830         20.547      0.277   0.064
Troy Franklin       FLEX         7  4.664  2800.000  WR      0.721            0.830         16.604      0.237  -0.017
Kenneth Walker III   CPT         8 15.148 10600.000  RB      0.798            0.794         27.600      0.205  -0.154
Patrick Mahomes      CPT         8 11.885  9600.000  QB      0.810            0.794         24.031      0.193   0.023
...
                 slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                          
Courtland Sutton  CPT         7 4.874 8000.000  WR      0.788            0.830         11.934     -0.239  -0.042
Xavier Worthy     CPT         4 3.282 6600.000  WR      0.893            0.916          9.834     -0.393  -0.013
RJ Harvey         CPT         4 3.445 7400.000  RB      0.839            0.890          7.905     -0.532  -0.099
```

Packages with Emmett Johnson in wk01_DEN_KC_firstdown_1_20max (3855 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 12.7%  field 10.2%  lift   1.2x  Bo Nix + Kenneth Walker III + Patrick Mahomes
  share 11.2%  field  7.3%  lift   1.5x  Bo Nix + Jaylen Waddle + Patrick Mahomes
  share 11.1%  field  7.6%  lift   1.5x  Bo Nix + Patrick Mahomes + Rashee Rice
```

Packages with Bo Nix in wk01_DEN_KC_firstdown_1_20max (65766 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.6%  field  3.9%  lift   0.9x  Jaylen Waddle + Patrick Mahomes + Rashee Rice
  share  3.4%  field  4.1%  lift   0.8x  Harrison Butker + Kenneth Walker III + Patrick Mahomes
  share  3.4%  field  3.0%  lift   1.1x  Jaylen Waddle + Pat Bryant + Patrick Mahomes
```

## Week 1 NE_SEA: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                 
Drake Maye            CPT         6 15.583 10000.000   QB      0.774            0.774         34.503      0.280   0.016
Jaxon Smith-Njigba    CPT         6 17.577 10600.000   WR      0.802            0.774         39.551      0.278  -0.100
Rhamondre Stevenson   CPT         6 17.190  8400.000   RB      0.838            0.774         48.336      0.260  -0.026
Elijah Arroyo        FLEX         6  7.392  1600.000   TE      0.840            0.774         38.594      0.239   0.100
Mack Hollins         FLEX         3  5.107  3600.000   WR      0.850            0.915         22.007      0.220  -0.093
Patriots             FLEX         6 11.855  3400.000  DST      0.770            0.774         35.341      0.188  -0.007
...
               slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                        
Sam Darnold     CPT         3 5.580 9400.000  QB      0.861            0.915         11.613     -0.286   0.022
Romeo Doubs     CPT         3 3.683 6600.000  WR      0.892            0.915         13.817     -0.348   0.050
Rashid Shaheed  CPT         4 4.250 6400.000  WR      0.829            0.849         16.157     -0.407  -0.164
```

Packages with Elijah Arroyo in wk01_NE_SEA_huddle_5_1max (1141 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 22.9%  field  4.0%  lift   5.7x  C:Drake Maye + Jaxon Smith-Njigba + Rhamondre Stevenson
  share 21.0%  field  6.7%  lift   3.2x  Hunter Henry + Jaxon Smith-Njigba + Rhamondre Stevenson
  share 19.9%  field  7.2%  lift   2.8x  Jaxon Smith-Njigba + Rhamondre Stevenson + Sam Darnold
```

Packages with Drake Maye in wk01_NE_SEA_huddle_5_1max (17926 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  6.0%  field  6.7%  lift   0.9x  Hunter Henry + Jaxon Smith-Njigba + Rhamondre Stevenson
  share  5.1%  field  5.8%  lift   0.9x  Hunter Henry + Jaxon Smith-Njigba + Sam Darnold
  share  4.8%  field  7.2%  lift   0.7x  A.J. Brown + Jaxon Smith-Njigba + Rhamondre Stevenson
```

## Week 1 SF_LA: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                 
Xavier Smith         FLEX         4  4.160   200.000   WR      0.879            0.799         37.398      0.446   0.265
Puka Nacua            CPT         6 21.023 11200.000   WR      0.798            0.724         53.282      0.376  -0.049
Christian McCaffrey   CPT         6 21.958 10600.000   RB      0.777            0.724         41.841      0.323  -0.080
49ers                FLEX         5  8.434  3400.000  DST      0.725            0.762         25.942      0.285  -0.085
Demarcus Robinson    FLEX         3  4.887  3800.000   WR      0.766            0.874         15.122      0.271  -0.047
Jake Tonges          FLEX         4  6.290  4400.000   TE      0.678            0.799         18.774      0.210  -0.083
...
              slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Brock Purdy    CPT         5 6.724 9400.000  QB      0.677            0.762         10.229     -0.143   0.074
Davante Adams  CPT         5 6.300 9200.000  WR      0.726            0.762         13.403     -0.264  -0.313
Mike Evans     CPT         3 4.583 8200.000  WR      0.828            0.874          9.663     -0.314  -0.160
```

Packages with Xavier Smith in wk01_SF_LA_millionaire_20_150max (2919 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 24.6%  field  7.2%  lift   3.4x  C:Puka Nacua + Christian McCaffrey + Matthew Stafford
  share 21.8%  field  6.2%  lift   3.5x  Brock Purdy + Christian McCaffrey + Matthew Stafford
  share 19.7%  field  3.5%  lift   5.6x  Brock Purdy + C:Puka Nacua + Matthew Stafford
```

Packages with Matthew Stafford in wk01_SF_LA_millionaire_20_150max (53266 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.4%  field  6.9%  lift   0.6x  Brock Purdy + Christian McCaffrey + Puka Nacua
  share  4.4%  field  3.5%  lift   1.2x  C:Puka Nacua + Christian McCaffrey + Terrance Ferguson
  share  4.3%  field  4.7%  lift   0.9x  Christian McCaffrey + Colby Parkinson + Puka Nacua
```

## Week 2 BUF_DET: players by funnel (f_within2), averaged over contests
```
               slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                          
Josh Allen      CPT         8 22.197 11400.000  QB      0.839            0.811         38.162      0.357  -0.017
Sione Vaki     FLEX         7  5.266  3000.000  RB      0.750            0.848         19.033      0.266  -0.033
Ray Davis      FLEX         6  5.773  2400.000  RB      0.824            0.879         19.819      0.255   0.009
Brock Wright   FLEX         6  5.727  1800.000  TE      0.828            0.879         17.586      0.235   0.021
Jackson Hawes  FLEX         8  6.874   600.000  TE      0.835            0.811         26.420      0.229   0.095
Jahmyr Gibbs    CPT         8 15.598 12000.000  RB      0.800            0.811         24.722      0.185  -0.066
...
                   slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
Jared Goff         FLEX         8 26.303  9600.000  QB      0.764            0.811         15.602     -0.104  -0.216
Amon-Ra St. Brown   CPT         8  7.704 10400.000  WR      0.774            0.811         13.230     -0.183  -0.217
Jameson Williams    CPT         7  6.133  7400.000  WR      0.847            0.848         15.009     -0.203  -0.135
```

Packages with Sione Vaki in wk02_BUF_DET_millionaire_20_150max (5486 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  9.3%  field  4.9%  lift   1.9x  C:Josh Allen + DJ Moore + Dalton Kincaid
  share  8.4%  field  5.5%  lift   1.5x  C:Josh Allen + Dalton Kincaid + Jahmyr Gibbs
  share  7.8%  field  5.1%  lift   1.5x  C:Josh Allen + DJ Moore + Jahmyr Gibbs
```

Packages with Josh Allen in wk02_BUF_DET_millionaire_20_150max (70802 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.6%  field  4.7%  lift   1.0x  DJ Moore + Jahmyr Gibbs + Sam LaPorta
  share  4.5%  field  4.7%  lift   1.0x  Dalton Kincaid + Jahmyr Gibbs + Sam LaPorta
  share  4.4%  field  3.9%  lift   1.1x  Jahmyr Gibbs + Joshua Palmer + Sam LaPorta
```

## Week 2 IND_KC: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                
Kenneth Walker III   CPT         8 33.040 10600.000   RB      0.887            0.818         79.536      0.294  -0.120
Patrick Mahomes      CPT         7 14.897 10000.000   QB      0.864            0.851         32.484      0.223   0.090
Noah Gray           FLEX         6  8.417  3000.000   TE      0.858            0.880         33.680      0.205  -0.044
Colts               FLEX         7  9.961  3200.000  DST      0.816            0.851         25.249      0.130  -0.192
Tyquan Thornton     FLEX         7 11.624  3800.000   WR      0.834            0.851         34.302      0.079  -0.100
Chiefs              FLEX         8 28.985  4200.000  DST      0.891            0.818         65.646      0.035   0.052
...
             slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                      
Tyler Warren  CPT         7 5.260 7200.000  TE      0.806            0.851         13.954     -0.185   0.077
Rashee Rice   CPT         6 6.408 9400.000  WR      0.834            0.880         13.997     -0.279  -0.235
Daniel Jones  CPT         4 3.545 9200.000  QB      0.855            0.935          6.627     -0.559  -0.118
```

Packages with Noah Gray in wk02_IND_KC_playaction_3_20max (6904 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 19.2%  field  8.8%  lift   2.2x  C:Kenneth Walker III + Jonathan Taylor + Patrick Mahomes
  share 11.9%  field 10.6%  lift   1.1x  Jonathan Taylor + Kenneth Walker III + Patrick Mahomes
  share 10.7%  field  4.2%  lift   2.5x  C:Patrick Mahomes + Jonathan Taylor + Kenneth Walker III
```

Packages with Patrick Mahomes in wk02_IND_KC_playaction_3_20max (57570 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  6.0%  field  7.3%  lift   0.8x  C:Kenneth Walker III + Chiefs + Jonathan Taylor
  share  5.7%  field  5.7%  lift   1.0x  C:Kenneth Walker III + Chiefs + Harrison Butker
  share  5.1%  field  5.2%  lift   1.0x  Jonathan Taylor + Kenneth Walker III + Travis Kelce
```

## Week 2 LAR_NYG: players by funnel (f_within2), averaged over contests
```
                slot  contests    own   salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Tutu Atwell     FLEX         5  3.692  800.000   WR      0.876            0.927         32.368      0.379   0.133
Jaxson Dart      CPT         7 20.719 9800.000   QB      0.873            0.858         53.225      0.350  -0.071
Davante Adams    CPT         7 17.543 8800.000   WR      0.901            0.858         57.606      0.264  -0.097
Giants          FLEX         5  5.444 3200.000  DST      0.840            0.927         25.409      0.262  -0.123
Tyler Higbee    FLEX         5  5.120 2800.000   TE      0.847            0.927         26.508      0.250  -0.079
Darnell Mooney  FLEX         6  7.908 3800.000   WR      0.830            0.891         32.585      0.192  -0.111
...
                   slot  contests    own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Cam Skattebo       FLEX         7 29.680 9400.000  RB      0.809            0.858         30.313     -0.068  -0.151
Cam Skattebo        CPT         5  5.472 9400.000  RB      0.876            0.927         12.232     -0.400  -0.115
Terrance Ferguson   CPT         3  3.777 1800.000  TE      0.961            0.841         36.404     -0.429   0.137
```

Packages with Tutu Atwell in wk02_LAR_NYG_millionaire_20_150max (3923 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 22.5%  field 10.8%  lift   2.1x  Davante Adams + Jaxson Dart + Kyren Williams
  share 17.7%  field 10.3%  lift   1.7x  Jaxson Dart + Kyren Williams + Malik Nabers
  share 17.5%  field 12.1%  lift   1.4x  Davante Adams + Jaxson Dart + Matthew Stafford
```

Packages with Jaxson Dart in wk02_LAR_NYG_millionaire_20_150max (73013 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  7.5%  field  8.0%  lift   0.9x  Davante Adams + Malik Nabers + Matthew Stafford
  share  6.6%  field  7.1%  lift   0.9x  Davante Adams + Kyren Williams + Malik Nabers
  share  6.1%  field  7.1%  lift   0.9x  Kyren Williams + Malik Nabers + Matthew Stafford
```

## Week 3 LAR_DEN: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Nate Adkins         FLEX         4  3.657     NaN          0.892            0.893         49.009      0.472   0.256
Troy Franklin       FLEX         5  3.720     NaN          0.814            0.897         35.054      0.446   0.155
Adam Trautman       FLEX         5  3.688     NaN          0.882            0.866         43.920      0.387   0.272
Konata Mumpfield    FLEX         5  4.446     NaN          0.844            0.897         35.090      0.359   0.122
Jordan Whittington  FLEX         6  4.842     NaN          0.737            0.862         35.223      0.304   0.011
Davante Adams        CPT         7 20.430     NaN          0.870            0.825         64.932      0.288  -0.071
...
             slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                      
Blake Corum  FLEX         6 19.520     NaN          0.825            0.862         34.877     -0.083  -0.233
Evan Engram  FLEX         7 22.810     NaN          0.886            0.825         62.999     -0.088  -0.049
Wil Lutz     FLEX         7 22.109     NaN          0.816            0.825         52.815     -0.118  -0.156
```

Packages with Matthew Stafford in wk03_LAR_DEN_playaction_3_20max (53475 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  7.9%  field  6.1%  lift   1.3x  Bo Nix + C:Terrance Ferguson + Davante Adams
  share  7.3%  field  5.6%  lift   1.3x  C:Terrance Ferguson + Davante Adams + Kyren Williams
  share  7.2%  field  7.2%  lift   1.0x  C:Kyren Williams + Davante Adams + Terrance Ferguson
```

## Week 3 PHI_CHI: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Darius Cooper     FLEX         5  3.582     NaN          0.856            0.913         27.756      0.512   0.154
Jalen Hurts        CPT         7 25.323     NaN          0.897            0.842         73.846      0.367  -0.064
Johnny Mundt      FLEX         6  5.882     NaN          0.848            0.879         35.026      0.328   0.063
Tank Bigsby       FLEX         6  5.568     NaN          0.739            0.879         28.777      0.314  -0.011
Cole Kmet         FLEX         6  7.732     NaN          0.832            0.879         35.130      0.217  -0.014
Dontayvion Wicks   CPT         7  8.466     NaN          0.905            0.842         47.973      0.188   0.304
...
                  slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Case Keenum       FLEX         7 22.926     NaN          0.769            0.842         22.656     -0.152  -0.214
Kyle Monangai      CPT         5  3.268     NaN          0.895            0.913         12.566     -0.408   0.296
Colston Loveland   CPT         4  3.340     NaN          0.853            0.913          9.762     -0.571  -0.125
```

Packages with Jalen Hurts in wk03_PHI_CHI_millionaire_20_150max (75511 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  6.6%  field  5.8%  lift   1.1x  DeVonta Smith + Dontayvion Wicks + Kalif Raymond
  share  6.4%  field  6.3%  lift   1.0x  D'Andre Swift + DeVonta Smith + Dontayvion Wicks
  share  6.1%  field  5.8%  lift   1.1x  DeVonta Smith + Dontayvion Wicks + Kyle Monangai
```

## Week 4 ATL_NO: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
CJ Donaldson      FLEX         7  4.060  1400.000   RB      0.833            0.877         30.168      0.524   0.160
Zachariah Branch  FLEX         8  4.194  2400.000   WR      0.738            0.852         26.078      0.431   0.035
Tyler Shough       CPT         9 18.846  9600.000   QB      0.878            0.829         55.617      0.334   0.099
Chris Olave        CPT         9 16.302 10800.000   WR      0.857            0.829         46.334      0.263   0.075
Bijan Robinson     CPT         9 25.642 11800.000   RB      0.855            0.829         41.489      0.213  -0.174
Saints            FLEX         8  8.790  4200.000  DST      0.780            0.852         25.271      0.194  -0.042
...
                  slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Alvin Kamara       CPT         6 4.193 7000.000  RB      0.878            0.900         11.096     -0.452   0.008
Michael Penix Jr.  CPT         5 3.550 9000.000  QB      0.819            0.906          7.108     -0.481   0.022
Devaughn Vele      CPT         6 3.530 7800.000  WR      0.849            0.900          9.063     -0.536   0.002
```

Packages with CJ Donaldson in wk04_ATL_NO_millionaire_20_150max_1500K (3758 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 22.0%  field  8.0%  lift   2.7x  C:Bijan Robinson + Chris Olave + Tyler Shough
  share 15.8%  field  3.2%  lift   4.8x  C:Bijan Robinson + Drake London + Tyler Shough
  share 13.9%  field  2.6%  lift   5.3x  C:Bijan Robinson + Chris Olave + Drake London
```

Packages with Tyler Shough in wk04_ATL_NO_millionaire_20_150max_1500K (67050 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  8.9%  field  7.6%  lift   1.2x  Bijan Robinson + Bryce Lance + Chris Olave
  share  7.1%  field  6.4%  lift   1.1x  Bijan Robinson + Brian Robinson Jr. + Chris Olave
  share  6.7%  field  6.2%  lift   1.1x  Bijan Robinson + Chris Olave + Juwan Johnson
```

## Week 4 DET_CAR: players by funnel (f_within2), averaged over contests
```
                slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                            
Sione Vaki      FLEX         3  3.680  3000.000   RB      0.843            0.945         21.679      0.378  -0.107
Jahmyr Gibbs     CPT         9 35.581 12000.000   RB      0.880            0.828         80.939      0.334  -0.191
David Moore     FLEX         5  4.334  1200.000   WR      0.901            0.928         27.283      0.290  -0.025
Brock Wright    FLEX         5  4.800  1600.000   TE      0.895            0.928         25.455      0.267  -0.042
Mitchell Evans  FLEX         5  5.886  2000.000   TE      0.897            0.928         26.041      0.233  -0.073
Lions           FLEX         7 10.954  4000.000  DST      0.845            0.875         44.002      0.213  -0.217
...
                 slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                          
Chuba Hubbard     CPT         7 7.160 9400.000  RB      0.831            0.875         16.116     -0.330  -0.109
Jameson Williams  CPT         7 5.604 7000.000  WR      0.852            0.875         22.287     -0.375  -0.090
Sam LaPorta       CPT         5 4.096 6600.000  TE      0.907            0.928         14.505     -0.447   0.133
```

Packages with Sione Vaki in wk04_DET_CAR_playaction_3_20max (2503 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  8.1%  field  7.3%  lift   1.1x  Amon-Ra St. Brown + C:Jahmyr Gibbs + Darren Waller
  share  8.0%  field  9.8%  lift   0.8x  Bryce Young + C:Jahmyr Gibbs + Darren Waller
  share  7.0%  field  3.6%  lift   1.9x  Amon-Ra St. Brown + Bryce Young + Jared Goff
```

Packages with Bryce Young in wk04_DET_CAR_playaction_3_20max (45855 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  7.8%  field  8.0%  lift   1.0x  Brycen Tremayne + C:Jahmyr Gibbs + Darren Waller
  share  7.0%  field  7.0%  lift   1.0x  Brycen Tremayne + Darren Waller + Jahmyr Gibbs
  share  6.0%  field  4.5%  lift   1.3x  Brycen Tremayne + Jahmyr Gibbs + Tetairoa McMillan
```

## Week 4 IND_WAS: players by funnel (f_within2), averaged over contests
```
                 slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Jonathan Taylor   CPT         8 30.506 11600.000   RB      0.816            0.771         61.482      0.333  -0.145
Kaytron Allen    FLEX         5  5.216  1400.000   RB      0.866            0.880         34.131      0.268  -0.043
Ashton Dulin     FLEX         5  5.600   800.000   WR      0.894            0.880         35.743      0.225  -0.063
Dyami Brown      FLEX         5  5.830  3000.000   WR      0.816            0.880         29.412      0.184  -0.145
Colts            FLEX         7 12.191  4000.000  DST      0.783            0.795         40.596      0.183  -0.185
Josh Downs        CPT         8 17.390  8800.000   WR      0.828            0.771         46.424      0.181  -0.031
...
                       slot  contests   own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                 
Jacory Croskey-Merritt  CPT         5 7.398  6800.000  RB      0.887            0.880         26.458     -0.119   0.076
Daniel Jones            CPT         5 7.184 10400.000  QB      0.787            0.880         17.259     -0.204   0.002
Antonio Williams        CPT         3 3.643  3800.000  WR      0.922            0.868         23.929     -0.328   0.354
```

Packages with Kaytron Allen in wk04_IND_WAS_minimax_.5_150max (3202 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 11.6%  field  6.2%  lift   1.9x  C:Josh Downs + Daniel Jones + Jonathan Taylor
  share 10.6%  field  5.7%  lift   1.9x  C:Jonathan Taylor + Daniel Jones + Josh Downs
  share  9.1%  field  4.6%  lift   2.0x  C:Jonathan Taylor + Josh Downs + Tyler Warren
```

Packages with Marcus Mariota in wk04_IND_WAS_minimax_.5_150max (29089 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.2%  field  3.2%  lift   1.0x  Antonio Williams + Jacory Croskey-Merritt + Jonathan Taylor
  share  3.1%  field  5.3%  lift   0.6x  C:Jonathan Taylor + Jacory Croskey-Merritt + Josh Downs
  share  3.1%  field  3.0%  lift   1.0x  C:Jonathan Taylor + Josh Downs + Treylon Burks
```

## Week 4 PIT_CLE: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Raheim Sanders      FLEX         6  5.977     NaN          0.755            0.875         31.912      0.390  -0.062
Jerry Jeudy         FLEX         7  5.516     NaN          0.762            0.852         33.748      0.389  -0.011
Deshaun Watson       CPT         9 12.969     NaN          0.810            0.804         37.230      0.304   0.082
Jaylen Warren        CPT        10 35.098     NaN          0.872            0.781        103.818      0.267  -0.117
Darnell Washington  FLEX         9 10.442     NaN          0.768            0.804         52.069      0.130  -0.047
Browns              FLEX         9 15.090     NaN          0.770            0.804         39.634      0.124  -0.089
...
              slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                      
Aaron Rodgers  CPT         6 6.043     NaN          0.782            0.875         12.950     -0.185   0.085
Steelers       CPT         5 4.056     NaN          0.901            0.916         20.154     -0.195   0.086
Denzel Boston  CPT         6 5.098     NaN          0.843            0.875         17.588     -0.206   0.006
```

Packages with Deshaun Watson in wk04_PIT_CLE_playaction_3_20max (69547 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.8%  field  7.7%  lift   0.8x  Aaron Rodgers + Harold Fannin Jr. + Jaylen Warren
  share  5.4%  field  5.8%  lift   0.9x  Aaron Rodgers + Harold Fannin Jr. + Roman Wilson
  share  5.2%  field  5.3%  lift   1.0x  Chris Boswell + Harold Fannin Jr. + Jaylen Warren
```

## Week 5 BUF_LAR: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Davis Allen       FLEX         6  4.103     NaN          0.859            0.885         20.726      0.375   0.158
Tutu Atwell       FLEX         4  4.370     NaN          0.900            0.915         18.767      0.341   0.099
Greg Dortch       FLEX         6  5.440     NaN          0.875            0.885         23.018      0.329   0.170
Puka Nacua         CPT         8 17.470     NaN          0.861            0.827         37.785      0.301  -0.051
Matthew Stafford   CPT         8 13.430     NaN          0.867            0.827         34.276      0.262   0.107
Josh Allen         CPT         8 17.129     NaN          0.828            0.827         29.829      0.239  -0.020
...
               slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Davante Adams   CPT         7 6.527     NaN          0.809            0.858         14.426     -0.242  -0.206
Khalil Shakir   CPT         4 3.682     NaN          0.920            0.941          9.164     -0.407   0.106
James Cook III  CPT         7 5.974     NaN          0.734            0.858          8.169     -0.445  -0.378
```

Packages with Josh Allen in wk05_BUF_LAR_millionaire_20_150max (65652 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.6%  field  4.2%  lift   1.1x  Matthew Stafford + Puka Nacua + Skyler Bell
  share  4.2%  field  4.0%  lift   1.0x  Kyren Williams + Puka Nacua + Skyler Bell
  share  3.7%  field  4.2%  lift   0.9x  Dalton Kincaid + Matthew Stafford + Puka Nacua
```

## Week 5 TB_DAL: players by funnel (f_within2), averaged over contests
```
                 slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Dak Prescott      CPT         9 16.868 10400.000   QB      0.864            0.815         42.003      0.348   0.126
Sean Tucker      FLEX         7  5.206  2400.000   RB      0.759            0.856         20.010      0.294  -0.010
CeeDee Lamb       CPT         9 17.510 11800.000   WR      0.843            0.815         40.616      0.271  -0.073
Tyler Goodson    FLEX         8  6.473  2000.000   RB      0.788            0.839         23.363      0.267  -0.058
KaVontae Turpin  FLEX         8  7.411  1200.000   WR      0.811            0.839         23.922      0.214  -0.016
Buccaneers       FLEX         6  5.652  3000.000  DST      0.764            0.867         17.523      0.182  -0.186
...
                  slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Javonte Williams  FLEX         9 34.823 10800.000  RB      0.793            0.815         23.490     -0.081   0.056
Jake Ferguson      CPT         6  4.650  6400.000  TE      0.875            0.880         14.016     -0.328   0.042
Bucky Irving       CPT         7  4.964  8400.000  RB      0.774            0.856          9.794     -0.428  -0.133
```

Packages with Sean Tucker in wk05_TB_DAL_millionaire_20_150max (5222 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  9.9%  field  4.7%  lift   2.1x  C:CeeDee Lamb + Dak Prescott + Javonte Williams
  share  8.3%  field  6.8%  lift   1.2x  CeeDee Lamb + Dak Prescott + Javonte Williams
  share  7.2%  field  6.2%  lift   1.2x  CeeDee Lamb + Dak Prescott + Jalon Daniels
```

Packages with Dak Prescott in wk05_TB_DAL_millionaire_20_150max (68102 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.0%  field  4.5%  lift   0.9x  Brandon Aubrey + Cade Otton + CeeDee Lamb
  share  3.6%  field  3.6%  lift   1.0x  CeeDee Lamb + Jalon Daniels + Ryan Flournoy
  share  3.4%  field  3.1%  lift   1.1x  Cade Otton + Jalon Daniels + Ryan Flournoy
```

## Week 6 GB_DAL: players by funnel (f_within2), averaged over contests
```
                   slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                            
Tyler Goodson      FLEX         3  3.867     NaN          0.854            0.899         21.613      0.351   0.032
Kaleb Johnson      FLEX         4  3.577     NaN          0.775            0.904         17.991      0.340  -0.079
Jordan Love         CPT         8 14.719     NaN          0.819            0.782         34.730      0.315   0.163
Christian Watson    CPT         8 17.094     NaN          0.835            0.782         39.157      0.293  -0.041
Jonnu Smith        FLEX         5  4.838     NaN          0.845            0.893         21.317      0.271  -0.014
Brevyn Spann-Ford  FLEX         4  4.152     NaN          0.912            0.909         22.037      0.270   0.063
...
               slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
George Pickens  CPT         6 7.595     NaN          0.830            0.857         16.724     -0.123  -0.147
Dak Prescott    CPT         5 5.868     NaN          0.797            0.893          9.338     -0.243  -0.004
MarShawn Lloyd  CPT         5 4.494     NaN          0.857            0.893          9.872     -0.481  -0.108
```

Packages with Jordan Love in wk06_GB_DAL_playaction_3_20max (57626 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.6%  field  3.8%  lift   1.0x  Christian Watson + Javonte Williams + Matthew Golden
  share  3.4%  field  3.4%  lift   1.0x  Christian Watson + Matthew Golden + Tucker Kraft
  share  3.1%  field  3.0%  lift   1.0x  Dak Prescott + Pierre Strong Jr. + Ryan Flournoy
```

## Week 6 SEA_DEN: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                               
Tyler Badie         FLEX         3  3.423  1400.000  RB      0.898            0.931         27.646      0.553   0.015
Marvin Mims Jr.     FLEX         5  4.440  2800.000  WR      0.855            0.915         34.211      0.487  -0.076
Tory Horton         FLEX         3  3.280  2400.000  WR      0.869            0.937         23.944      0.467  -0.105
Jaxon Smith-Njigba   CPT         9 41.687 11600.000  WR      0.861            0.795         83.179      0.313  -0.117
George Holani       FLEX         7  8.501  4400.000  RB      0.757            0.846         34.390      0.242  -0.220
Troy Franklin       FLEX         9 11.041  3000.000  WR      0.823            0.795         58.824      0.175  -0.027
...
              slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Jaylen Waddle  CPT         7 5.646 9000.000  WR      0.799            0.846         13.535     -0.234  -0.184
RJ Harvey      CPT         5 3.944 6400.000  RB      0.892            0.915         14.314     -0.273   0.253
J.K. Dobbins   CPT         4 3.845 8400.000  RB      0.886            0.934          7.461     -0.518  -0.205
```

Packages with Tyler Badie in wk06_SEA_DEN_millionaire_20_150max (2716 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 21.7%  field  8.5%  lift   2.5x  C:Jaxon Smith-Njigba + Emanuel Wilson + Sam Darnold
  share 19.9%  field  9.3%  lift   2.1x  Bo Nix + C:Jaxon Smith-Njigba + Sam Darnold
  share 15.2%  field  7.4%  lift   2.1x  C:Jaxon Smith-Njigba + RJ Harvey + Sam Darnold
```

Packages with Sam Darnold in wk06_SEA_DEN_millionaire_20_150max (48061 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.3%  field  4.0%  lift   1.3x  Bo Nix + C:Jaxon Smith-Njigba + Rashid Shaheed
  share  5.2%  field  4.3%  lift   1.2x  AJ Barner + C:Jaxon Smith-Njigba + Jason Myers
  share  5.2%  field  3.9%  lift   1.3x  AJ Barner + C:Jaxon Smith-Njigba + Evan Engram
```

## Week 7 SEA_KC: players by funnel (f_within2), averaged over contests
```
                    slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Eric Saubert        FLEX         4  3.540     NaN          0.839            0.900         19.076      0.422  -0.059
Velus Jones Jr.     FLEX         8  5.553     NaN          0.825            0.834         29.340      0.402  -0.002
Jaxon Smith-Njigba   CPT         9 27.358     NaN          0.838            0.793         44.952      0.300  -0.105
Cyrus Allen         FLEX         7  6.123     NaN          0.803            0.861         23.064      0.295  -0.094
Kenneth Walker III   CPT         9 26.904     NaN          0.830            0.793         44.749      0.249  -0.163
Tory Horton         FLEX         8  7.436     NaN          0.794            0.834         23.174      0.228  -0.111
...
                slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                        
Patrick Mahomes  CPT         7 6.913     NaN          0.778            0.861         10.643     -0.233  -0.061
Travis Kelce     CPT         7 5.717     NaN          0.834            0.861         12.267     -0.321  -0.048
Sam Darnold      CPT         5 4.300     NaN          0.841            0.917          7.944     -0.347   0.077
```

Packages with Jaxon Smith-Njigba in wk07_SEA_KC_playaction_3_20max (59830 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.1%  field  3.9%  lift   1.0x  Harrison Butker + Jason Myers + Kenneth Walker III
  share  3.8%  field  4.3%  lift   0.9x  C:Kenneth Walker III + Harrison Butker + Jason Myers
  share  3.4%  field  3.6%  lift   1.0x  Emanuel Wilson + Sam Darnold + Xavier Worthy
```

## Week 8 CAR_GB: players by funnel (f_within2), averaged over contests
```
                slot  contests    own   salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Mark Redman     FLEX         7  4.126  200.000   TE      0.893            0.841         26.053      0.277   0.144
Josh Jacobs      CPT         8 24.434 8800.000   RB      0.870            0.814         50.765      0.273  -0.080
Panthers        FLEX         6  6.842 3600.000  DST      0.803            0.868         19.865      0.235  -0.148
Mitchell Evans  FLEX         6  5.453 1600.000   TE      0.886            0.873         23.189      0.175  -0.031
Bo Melton       FLEX         6  5.773 1000.000   WR      0.902            0.873         22.124      0.166   0.031
MarShawn Lloyd  FLEX         7  8.626 3800.000   RB      0.751            0.841         23.783      0.112  -0.175
...
               slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                        
Tucker Kraft    CPT         6 5.490 7400.000  TE      0.849            0.873         15.073     -0.147   0.074
Matthew Golden  CPT         6 5.965 8400.000  WR      0.847            0.873         13.890     -0.208  -0.101
Bryce Young     CPT         6 5.760 9600.000  QB      0.788            0.873         10.617     -0.224   0.087
```

Packages with Mark Redman in wk08_CAR_GB_millionaire_20_150max (2646 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 15.8%  field  5.8%  lift   2.7x  Bryce Young + Jalen Coker + Jordan Love
  share 11.6%  field  5.3%  lift   2.2x  Chuba Hubbard + Jalen Coker + Jordan Love
  share 11.2%  field  5.3%  lift   2.1x  Bryce Young + Chuba Hubbard + Jordan Love
```

Packages with Jordan Love in wk08_CAR_GB_millionaire_20_150max (49281 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.6%  field  4.6%  lift   0.8x  C:Josh Jacobs + Chuba Hubbard + Tucker Kraft
  share  3.5%  field  3.6%  lift   1.0x  C:Josh Jacobs + Chuba Hubbard + Savion Williams
  share  3.4%  field  4.9%  lift   0.7x  C:Josh Jacobs + Chuba Hubbard + Jalen Coker
```

## Week 9 BUF_MIN: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Ben Yurosek       FLEX         3  3.403     NaN          0.900            0.937         24.366      0.443   0.052
Myles Price       FLEX         4  3.490     NaN          0.895            0.934         26.008      0.441   0.117
Justin Jefferson   CPT        11 23.445     NaN          0.872            0.798         66.475      0.355  -0.081
Josh Allen         CPT        11 25.237     NaN          0.806            0.798         50.017      0.318  -0.146
Dawson Knox       FLEX         9  9.413     NaN          0.843            0.837         38.081      0.205   0.013
Keon Coleman      FLEX         9 10.737     NaN          0.752            0.837         32.808      0.134  -0.201
...
               slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Carson Wentz    CPT         7 5.354     NaN          0.860            0.881         16.845     -0.177   0.273
DJ Moore        CPT         7 4.580     NaN          0.834            0.881         13.962     -0.355   0.066
Jordan Addison  CPT         8 4.338     NaN          0.828            0.860         16.555     -0.437  -0.089
```

Packages with Josh Allen in wk09_BUF_MIN_playaction_3_20max (84227 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.3%  field  6.0%  lift   0.9x  Carson Wentz + Justin Jefferson + T.J. Hockenson
  share  5.2%  field  5.4%  lift   1.0x  Justin Jefferson + T.J. Hockenson + Tyler Bass
  share  5.1%  field  5.4%  lift   0.9x  James Cook III + T.J. Hockenson + Tyler Bass
```

## Week 9 JAX_BAL: players by funnel (f_within2), averaged over contests
```
                   slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
Josh Cameron       FLEX         4  3.795  2800.000  WR      0.805            0.916         21.133      0.460   0.051
Trevor Lawrence     CPT        10 25.445 10600.000  QB      0.856            0.798         63.524      0.381  -0.061
Travis Hunter      FLEX         8  4.971  2400.000  WR      0.732            0.849         22.931      0.334  -0.029
Josh Cuevas        FLEX         8  6.015  1200.000  TE      0.835            0.849         32.686      0.265   0.036
Parker Washington   CPT        10 15.805  9400.000  WR      0.863            0.798         50.171      0.242   0.046
Nate Boerkircher   FLEX         8  5.606  1600.000  TE      0.814            0.849         25.980      0.228  -0.002
...
                slot  contests   own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                          
Zay Flowers      CPT         9 6.043 10400.000  WR      0.699            0.821         11.865     -0.224  -0.207
Jakobi Meyers    CPT         6 3.485  7000.000  WR      0.839            0.882         11.402     -0.479   0.116
Brenton Strange  CPT         6 3.648  7400.000  TE      0.834            0.882         10.521     -0.479   0.204
```

Packages with Josh Cameron in wk09_JAX_BAL_playaction_3_20max (2901 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 10.0%  field  5.8%  lift   1.7x  C:Trevor Lawrence + Derrick Henry + Parker Washington
  share  7.9%  field  3.3%  lift   2.4x  C:Trevor Lawrence + Parker Washington + Zay Flowers
  share  6.8%  field  5.4%  lift   1.2x  Bhayshul Tuten + C:Trevor Lawrence + Parker Washington
```

Packages with Trevor Lawrence in wk09_JAX_BAL_playaction_3_20max (86412 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.7%  field  5.8%  lift   1.0x  Chris Rodriguez Jr. + Derrick Henry + Parker Washington
  share  5.5%  field  5.0%  lift   1.1x  Jaguars + Justice Hill + Parker Washington
  share  5.3%  field  5.1%  lift   1.0x  Bhayshul Tuten + Justice Hill + Parker Washington
```

## Week 10 CIN_PIT: players by funnel (f_within2), averaged over contests
```
               slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                        
Ben Skowronek  FLEX         5  4.094     NaN          0.848            0.905         19.716      0.390   0.073
Drew Sample    FLEX         5  5.704     NaN          0.897            0.905         24.167      0.376   0.092
Joe Burrow      CPT         6 18.432     NaN          0.893            0.855         42.854      0.363   0.080
Ja'Marr Chase   CPT         7 19.889     NaN          0.851            0.810         45.925      0.342  -0.021
Jack Endries   FLEX         6  8.123     NaN          0.914            0.855         34.180      0.301   0.124
Samaje Perine  FLEX         5  6.308     NaN          0.819            0.905         21.998      0.275  -0.071
...
               slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Chase Brown     CPT         5 6.692     NaN          0.878            0.905         14.224     -0.309  -0.170
Germie Bernard  CPT         5 4.658     NaN          0.883            0.905         13.587     -0.369  -0.052
Aaron Rodgers   CPT         4 3.630     NaN          0.864            0.928          7.180     -0.510   0.085
```

Packages with Joe Burrow in wk10_CIN_PIT_playaction_3_20max (63572 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.3%  field  5.2%  lift   1.0x  Darnell Washington + Ja'Marr Chase + Mike Gesicki
  share  5.2%  field  5.7%  lift   0.9x  Darnell Washington + Ja'Marr Chase + Tee Higgins
  share  4.7%  field  5.2%  lift   0.9x  Aaron Rodgers + Darnell Washington + Ja'Marr Chase
```

## Week 10 LAC_BAL: players by funnel (f_within2), averaged over contests
```
                 slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                          
Kimani Vidal     FLEX         6  6.783     NaN          0.725            0.869         42.607      0.353  -0.208
Charlie Kolar    FLEX         6  6.927     NaN          0.829            0.869         53.406      0.306   0.031
Zay Flowers       CPT        10 25.259     NaN          0.822            0.777         79.809      0.255  -0.023
Ja'Kobi Lane     FLEX         8  7.684     NaN          0.726            0.814         54.363      0.254  -0.115
Derrick Henry     CPT        10 35.628     NaN          0.837            0.777        113.731      0.216  -0.153
Keaton Mitchell  FLEX        10 11.237     NaN          0.722            0.777         60.398      0.151  -0.108
...
                 slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                         
Tre' Harris       CPT         4 4.407     NaN          0.909            0.921         19.516     -0.225   0.068
Ravens            CPT         5 4.142     NaN          0.906            0.902         32.398     -0.337   0.407
Quentin Johnston  CPT         5 3.408     NaN          0.837            0.902         13.657     -0.381  -0.019
```

Packages with Jacoby Brissett in wk10_LAC_BAL_playaction_3_20max (56077 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 11.1%  field 12.4%  lift   0.9x  Derrick Henry + Justin Herbert + Zay Flowers
  share 10.5%  field 11.4%  lift   0.9x  C:Derrick Henry + Ravens + Zay Flowers
  share  7.9%  field  6.7%  lift   1.2x  C:Zay Flowers + Derrick Henry + Ravens
```

## Week 10 WAS_NYG: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Theo Johnson      FLEX         6  3.637  2600.000  TE      0.747            0.859         21.214      0.438   0.012
Jayden Daniels     CPT        12 26.399 10000.000  QB      0.801            0.730         57.398      0.326  -0.123
Darnell Mooney    FLEX         8  5.607  4000.000  WR      0.692            0.821         24.965      0.321  -0.050
Van Jefferson     FLEX         8  7.559  3200.000  WR      0.769            0.821         29.527      0.249   0.004
Malik Nabers       CPT        11 14.067 11000.000  WR      0.744            0.747         35.788      0.155  -0.034
Devin Singletary  FLEX         7  5.347  8000.000  RB      0.543            0.844         14.292      0.147  -0.366
...
              slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Chig Okonkwo   CPT         6 3.285 5800.000  TE      0.827            0.859         12.444     -0.252   0.399
Rachaad White  CPT         7 4.790 7600.000  RB      0.782            0.844         13.598     -0.341   0.040
Stefon Diggs   CPT         4 3.462 9200.000  WR      0.840            0.916          7.207     -0.479  -0.067
```

Packages with Theo Johnson in wk10_WAS_NYG_fleaflicker_5_150max (2737 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 11.3%  field  4.4%  lift   2.5x  C:Malik Nabers + J.J. McCarthy + Jayden Daniels
  share  9.9%  field  6.5%  lift   1.5x  J.J. McCarthy + Jayden Daniels + Malik Nabers
  share  9.5%  field  6.1%  lift   1.5x  Isaiah Likely + Jayden Daniels + Malik Nabers
```

Packages with Jayden Daniels in wk10_WAS_NYG_fleaflicker_5_150max (55531 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  4.1%  field  4.3%  lift   0.9x  Isaiah Likely + Malik Nabers + Treylon Burks
  share  4.0%  field  4.3%  lift   0.9x  J.J. McCarthy + Malik Nabers + Treylon Burks
  share  3.8%  field  3.5%  lift   1.1x  Chig Okonkwo + Malik Nabers + Treylon Burks
```

## Week 11 CIN_WAS: players by funnel (f_within2), averaged over contests
```
               slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                        
Van Jefferson  FLEX         7  5.897     NaN          0.827            0.874         32.795      0.302   0.052
Chig Okonkwo    CPT        11  9.395     NaN          0.905            0.795         68.944      0.300   0.325
Joe Burrow      CPT        12 23.100     NaN          0.797            0.780         50.213      0.284  -0.047
Ja'Marr Chase   CPT        12 20.856     NaN          0.804            0.780         54.987      0.279  -0.066
Austin Ekeler  FLEX         7  5.304     NaN          0.709            0.874         21.836      0.243  -0.103
Commanders     FLEX         5  5.638     NaN          0.854            0.925         20.593      0.201  -0.091
...
              slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Stefon Diggs  FLEX        11 18.205     NaN          0.717            0.795         26.973     -0.119  -0.214
Chase Brown    CPT        10  8.238     NaN          0.766            0.811         17.962     -0.356  -0.250
Stefon Diggs   CPT         7  4.281     NaN          0.796            0.874         12.245     -0.505  -0.089
```

Packages with Joe Burrow in wk11_CIN_WAS_playaction_3_20max (69542 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  6.2%  field  6.6%  lift   0.9x  Chig Okonkwo + Ja'Marr Chase + Jayden Daniels
  share  5.2%  field  5.2%  lift   1.0x  C:Ja'Marr Chase + Chig Okonkwo + Jayden Daniels
  share  5.1%  field  4.8%  lift   1.1x  Drew Sample + Ja'Marr Chase + Jayden Daniels
```

## Week 11 IND_HOU: players by funnel (f_within2), averaged over contests
```
                 slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                             
Foster Moreau    FLEX         6  4.813  1600.000   TE      0.890            0.907         33.879      0.371   0.034
C.J. Stroud       CPT        11 31.661 10000.000   QB      0.861            0.784         83.706      0.326  -0.103
Emari Demercado  FLEX         7  4.656  7400.000   RB      0.645            0.876         22.309      0.313  -0.217
Ashton Dulin     FLEX         7  5.959       NaN           0.795            0.876         31.876      0.292  -0.044
Colts            FLEX         5  4.926  3400.000  DST      0.849            0.924         21.086      0.284  -0.140
Nico Collins      CPT        11 18.354 10200.000   WR      0.826            0.784         56.811      0.281   0.081
...
                  slot  contests   own   salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                            
Tank Dell          CPT         7 5.327      NaN           0.868            0.876         20.093     -0.267   0.074
Texans             CPT         6 4.455 5800.000  DST      0.909            0.907         20.806     -0.279   0.179
Xavier Hutchinson  CPT         7 4.351 6200.000   WR      0.849            0.876         17.851     -0.319   0.149
```

Packages with Foster Moreau in wk11_IND_HOU_playaction_3_20max (4124 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 22.4%  field  6.2%  lift   3.6x  C:C.J. Stroud + Jonathan Taylor + Nico Collins
  share 18.9%  field 10.0%  lift   1.9x  C.J. Stroud + Jonathan Taylor + Nico Collins
  share 14.0%  field  4.8%  lift   2.9x  C.J. Stroud + C:Nico Collins + Jonathan Taylor
```

Packages with C.J. Stroud in wk11_IND_HOU_playaction_3_20max (69802 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.2%  field  5.4%  lift   1.0x  David Montgomery + Ka'imi Fairbairn + Nico Collins
  share  5.1%  field  5.0%  lift   1.0x  David Montgomery + Nico Collins + Xavier Hutchinson
  share  4.8%  field  4.8%  lift   1.0x  David Montgomery + Nico Collins + Spencer Shrader
```

## Week 11 MIN_SF: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
Justin Jefferson      CPT        11 29.860     NaN          0.836            0.734         79.033      0.376  -0.138
Gavin Bartholomew    FLEX         6  3.988     NaN          0.790            0.866         16.149      0.301  -0.015
Kyle Juszczyk        FLEX         7  6.520     NaN          0.814            0.831         23.969      0.260   0.008
Christian McCaffrey   CPT        10 16.451     NaN          0.731            0.752         26.579      0.186  -0.144
Tai Felton           FLEX         9  8.322     NaN          0.776            0.776         34.978      0.180  -0.040
Jordan Watkins       FLEX         7  6.833     NaN          0.750            0.831         21.283      0.158  -0.112
...
                 slot  contests   own  salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                         
George Kittle     CPT         7 6.014     NaN          0.799            0.831         13.682     -0.221  -0.119
Mike Evans        CPT         6 5.133     NaN          0.831            0.866         11.729     -0.284  -0.144
Deebo Samuel Sr.  CPT         5 3.502     NaN          0.776            0.851          7.231     -0.489  -0.134
```

Packages with Brock Purdy in wk11_MIN_SF_playaction_3_20max (45743 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.1%  field  9.0%  lift   0.6x  C:Justin Jefferson + Kirk Cousins + T.J. Hockenson
  share  3.4%  field  4.8%  lift   0.7x  Christian McCaffrey + T.J. Hockenson + Will Reichard
  share  3.2%  field  4.8%  lift   0.7x  Christian McCaffrey + Eddy Pineiro + T.J. Hockenson
```

## Week 12 CAR_TB: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
John Metchie III  FLEX         6  4.165  3400.000   WR      0.805            0.908         24.015      0.390  -0.132
Mitchell Evans    FLEX         6  6.805  2400.000   TE      0.895            0.908         32.785      0.284  -0.024
Panthers          FLEX         9 10.671  4000.000  DST      0.764            0.805         29.349      0.230  -0.166
Bucky Irving       CPT        11 40.657 10000.000   RB      0.849            0.769         89.864      0.227  -0.081
Chuba Hubbard      CPT         9 13.551 10400.000   RB      0.782            0.805         27.870      0.149  -0.084
Tez Johnson       FLEX        10  9.601  2200.000   WR      0.799            0.789         42.122      0.148   0.015
...
              slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                         
Bucky Irving  FLEX        11 41.936 10000.000  RB      0.735            0.769         20.786     -0.092   0.244
Emeka Egbuka   CPT         6  5.548  7400.000  WR      0.893            0.908         17.383     -0.182  -0.022
Jalen Coker    CPT         5  3.830  8400.000  WR      0.868            0.926          9.433     -0.418  -0.206
```

Packages with John Metchie III in wk12_CAR_TB_playaction_3_20max (3420 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 12.3%  field  7.7%  lift   1.6x  Bryce Young + Bucky Irving + Chuba Hubbard
  share  8.8%  field  7.4%  lift   1.2x  Baker Mayfield + C:Bucky Irving + Chuba Hubbard
  share  8.2%  field  6.8%  lift   1.2x  Bryce Young + C:Bucky Irving + Chuba Hubbard
```

Packages with Bryce Young in wk12_CAR_TB_playaction_3_20max (44782 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  5.1%  field  4.5%  lift   1.1x  C:Bucky Irving + Tetairoa McMillan + Tommy Tremble
  share  5.0%  field  4.9%  lift   1.0x  Baker Mayfield + C:Bucky Irving + Tommy Tremble
  share  4.9%  field 10.0%  lift   0.5x  C:Bucky Irving + Chase McLaughlin + Chuba Hubbard
```

## Week 12 GB_LA: players by funnel (f_within2), averaged over contests
```
                slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Chris Brooks    FLEX         3  4.343  2600.000  RB      0.885            0.908         25.262      0.407   0.055
Matthew Golden   CPT         9 18.764  9800.000  WR      0.825            0.774         53.756      0.336  -0.021
Xavier Smith    FLEX         6  5.063  2200.000  WR      0.794            0.842         27.567      0.266   0.044
Jordan Love      CPT         7 11.484 10600.000  QB      0.775            0.811         27.403      0.239   0.187
Davis Allen     FLEX         6  7.155  2400.000  TE      0.839            0.842         31.945      0.191   0.039
MarShawn Lloyd  FLEX         5  4.384  6600.000  RB      0.630            0.877         14.512      0.172  -0.291
...
                 slot  contests   own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
Konata Mumpfield  CPT         6 4.768  5200.000  WR      0.861            0.842         21.061     -0.200   0.051
Matthew Stafford  CPT         4 5.625 10200.000  QB      0.832            0.907         10.467     -0.289  -0.061
Tucker Kraft      CPT         4 3.345  7000.000  TE      0.864            0.907         10.198     -0.475   0.058
```

Packages with Chris Brooks in wk12_GB_LA_fleaflicker_5_150max (2627 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 12.9%  field  7.0%  lift   1.8x  Blake Corum + Jordan Love + Kyren Williams
  share 12.4%  field  6.7%  lift   1.9x  C:Matthew Golden + Jordan Love + Kyren Williams
  share 11.2%  field  4.9%  lift   2.3x  C:Christian Watson + Jordan Love + Kyren Williams
```

Packages with Jordan Love in wk12_GB_LA_fleaflicker_5_150max (44547 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  3.9%  field  5.0%  lift   0.8x  Blake Corum + Christian Watson + Matthew Golden
  share  3.8%  field  3.5%  lift   1.1x  CJ Daniels + Christian Watson + Matthew Golden
  share  3.1%  field  3.6%  lift   0.9x  Blake Corum + C:Matthew Golden + Kyren Williams
```

## Week 12 LV_CLE: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                 
Mike Washington Jr.  FLEX         7  5.499  4000.000   RB      0.675            0.836         37.682      0.342  -0.060
Jalen Nailor         FLEX         7  5.967  3200.000   WR      0.759            0.836         35.957      0.298  -0.010
Deshaun Watson        CPT        10 17.192 10400.000   QB      0.782            0.766         55.513      0.292   0.023
Ashton Jeanty         CPT        10 16.999  9000.000   RB      0.765            0.766         48.160      0.225  -0.087
Quinshon Judkins      CPT        10 19.860  8600.000   RB      0.823            0.766         83.275      0.184  -0.126
Raiders              FLEX         9 15.872  3400.000  DST      0.759            0.783         46.521      0.156  -0.066
...
                 slot  contests   own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                            
Jack Bech         CPT         7 4.437  5200.000   WR      0.873            0.836         29.484     -0.227   0.054
Browns            CPT         5 3.998  4400.000  DST      0.880            0.892         26.390     -0.242   0.246
Fernando Mendoza  CPT         7 5.370 10000.000   QB      0.672            0.836         14.892     -0.328  -0.115
```

Packages with Mike Washington Jr. in wk12_LV_CLE_playaction_3_20max (3767 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 10.7%  field  8.3%  lift   1.3x  Ashton Jeanty + C:Quinshon Judkins + Deshaun Watson
  share 10.0%  field 11.7%  lift   0.8x  Ashton Jeanty + Deshaun Watson + Harold Fannin Jr.
  share  9.7%  field  9.8%  lift   1.0x  Ashton Jeanty + Deshaun Watson + Fernando Mendoza
```

Packages with Deshaun Watson in wk12_LV_CLE_playaction_3_20max (55390 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  7.3%  field  8.4%  lift   0.9x  Ashton Jeanty + Harold Fannin Jr. + Quinshon Judkins
  share  6.4%  field  5.7%  lift   1.1x  Ashton Jeanty + Browns + Quinshon Judkins
  share  6.4%  field  6.4%  lift   1.0x  Ashton Jeanty + Browns + Harold Fannin Jr.
```

## Week 13 DAL_SEA: players by funnel (f_within2), averaged over contests
```
                          slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                      
Marquez Valdes-Scantling  FLEX         9  3.603   200.000   WR      0.841            0.861         34.913      0.529   0.059
Camden Brown              FLEX        11  4.555   200.000   WR      0.845            0.826         44.696      0.471   0.090
Jaxon Smith-Njigba         CPT        14 33.986 11600.000   WR      0.832            0.777         61.585      0.273  -0.086
Kendre Miller             FLEX        12  8.072  1400.000   RB      0.845            0.809         43.556      0.229   0.063
Cowboys                   FLEX        12  8.011  3600.000  DST      0.742            0.809         22.322      0.226  -0.189
CeeDee Lamb                CPT        12 10.925 10800.000   WR      0.762            0.809         20.004      0.139  -0.087
...
                 slot  contests   own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                           
George Pickens    CPT        10 6.475  8800.000  WR      0.801            0.844         15.482     -0.135  -0.119
Dak Prescott      CPT        10 4.578 10400.000  QB      0.691            0.844          7.728     -0.281  -0.080
Javonte Williams  CPT         9 5.128  9000.000  RB      0.760            0.861          9.772     -0.375  -0.146
```

Packages with Marquez Valdes-Scantling in wk13_DAL_SEA_playaction_3_20max (2820 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 22.1%  field 12.7%  lift   1.7x  C:Jaxon Smith-Njigba + Sam Darnold + Zach Charbonnet
  share 20.2%  field  7.9%  lift   2.5x  C:Jaxon Smith-Njigba + CeeDee Lamb + Sam Darnold
  share 17.2%  field  4.5%  lift   3.8x  C:Jaxon Smith-Njigba + Dak Prescott + Sam Darnold
```

Packages with Sam Darnold in wk13_DAL_SEA_playaction_3_20max (41939 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  7.3%  field  7.3%  lift   1.0x  C:Jaxon Smith-Njigba + CeeDee Lamb + Zach Charbonnet
  share  5.4%  field  4.3%  lift   1.3x  AJ Barner + C:Jaxon Smith-Njigba + Zach Charbonnet
  share  5.0%  field  5.0%  lift   1.0x  C:Jaxon Smith-Njigba + George Pickens + Zach Charbonnet
```

## Week 13 HOU_PIT: players by funnel (f_within2), averaged over contests
```
                     slot  contests    own    salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                                
Roman Wilson         FLEX         7  4.000  2800.000  WR      0.686            0.791         25.435      0.487   0.137
Michael Pittman Jr.  FLEX         7  4.787       NaN          0.658            0.826         22.152      0.362  -0.034
Darnell Washington   FLEX         8  5.484  3200.000  TE      0.692            0.798         26.481      0.361   0.022
C.J. Stroud           CPT        11 17.144 10600.000  QB      0.746            0.729         44.037      0.308   0.035
Nico Collins          CPT        11 16.088 10400.000  WR      0.763            0.729         47.849      0.275   0.039
Jaylen Warren         CPT        11 25.958  9200.000  RB      0.818            0.729         69.250      0.269  -0.203
...
              slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                       
Mason Rudolph  CPT         3 3.700 8600.000  QB      0.681            0.827          7.664     -0.293   0.106
DK Metcalf     CPT         7 4.729 8000.000  WR      0.746            0.826         11.544     -0.347  -0.210
Rico Dowdle    CPT         7 3.811 6200.000  RB      0.773            0.826         13.175     -0.395   0.108
```

Packages with Roman Wilson in wk13_HOU_PIT_playaction_3_20max (3268 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 19.5%  field 13.1%  lift   1.5x  C.J. Stroud + Jaylen Warren + Nico Collins
  share 14.0%  field  4.7%  lift   3.0x  C.J. Stroud + Mason Rudolph + Nico Collins
  share 13.3%  field  6.6%  lift   2.0x  C.J. Stroud + C:Nico Collins + Jaylen Warren
```

Packages with C.J. Stroud in wk13_HOU_PIT_playaction_3_20max (55586 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  6.2%  field  5.5%  lift   1.1x  Dalton Schultz + Jaylen Warren + Nico Collins
  share  6.1%  field  6.4%  lift   1.0x  Jaylen Warren + Ka'imi Fairbairn + Nico Collins
  share  5.5%  field  4.7%  lift   1.2x  Jaylen Warren + Nico Collins + Xavier Hutchinson
```

## Week 14 MIN_NE: players by funnel (f_within2), averaged over contests
```
                  slot  contests    own    salary  pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                              
Cody White        FLEX         7  5.140  1200.000   WR      0.881            0.870         48.767      0.476   0.165
Corey Kiner       FLEX         7  5.741  2400.000   RB      0.835            0.870         44.939      0.470   0.052
Justin Jefferson   CPT        13 32.670 11000.000   WR      0.818            0.739         94.777      0.415  -0.131
Tai Felton        FLEX         8  7.562  3000.000   WR      0.786            0.836         44.445      0.278   0.028
Patriots          FLEX        12 15.558  3800.000  DST      0.789            0.758         51.988      0.194  -0.069
Kirk Cousins       CPT         8  9.518  9600.000   QB      0.822            0.836         25.234      0.170   0.320
...
                slot  contests   own   salary pos  exact_ge1  field_exact_ge1  within2_per1k  f_within2  f_any4
player                                                                                                         
Tommy DeVito     CPT         6 4.098 9000.000  QB      0.772            0.881          7.922     -0.349  -0.067
Aaron Jones Sr.  CPT         7 4.856 8400.000  RB      0.808            0.870         13.666     -0.483  -0.060
Jordan Mason     CPT         6 4.067 7400.000  RB      0.840            0.881         14.794     -0.531  -0.045
```

Packages with Cody White in wk14_MIN_NE_playaction_3_20max (3584 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share 36.4%  field 10.9%  lift   3.4x  C:Justin Jefferson + Kirk Cousins + Rhamondre Stevenson
  share 23.5%  field  5.0%  lift   4.7x  C:Justin Jefferson + Kirk Cousins + Tommy DeVito
  share 19.1%  field 13.2%  lift   1.5x  C:Justin Jefferson + Kirk Cousins + Vikings
```

Packages with Kirk Cousins in wk14_MIN_NE_playaction_3_20max (58134 entries hold him). share = of his entries; field = of ALL entries; lift = share/field:
```
  share  8.1%  field  8.2%  lift   1.0x  C:Justin Jefferson + Rhamondre Stevenson + Vikings
  share  7.4%  field  7.8%  lift   1.0x  Justin Jefferson + Rhamondre Stevenson + Vikings
  share  7.4%  field  7.9%  lift   0.9x  Justin Jefferson + Rhamondre Stevenson + Will Reichard
```

## Per-slate summary of the outcome test
```
           slates  share_slates_crowded_better  mean_log_ratio    sd    se
metric                                                                    
f_any4         33                        0.333          -0.340 1.830 0.319
f_within2      33                        0.485           0.234 1.608 0.280
```

## Do crowded lineups finish differently than equally popular, less crowded ones?
Within each popularity bin, entries are split at the median funnel residual; high = more crowded.
ratio_top1 = top-1% rate of the crowded half / the less crowded half (1 = no difference).
```
           contests  median_ratio_top1  share_contests_high_better  mean_rank_pct_high  mean_rank_pct_low
metric                                                                                                   
f_any4          304              0.668                       0.372               0.479              0.517
f_within2       304              1.009                       0.480               0.487              0.510
```

Per slate (the independent unit; contests of one game share one real result):
```
       metric         slate  contests  mean_log_ratio  rank_pct_high  rank_pct_low  crowded_better
0      f_any4  wk01_DAL_NYG         7           3.019          0.463         0.533            True
1      f_any4   wk01_DEN_KC         8          -0.896          0.484         0.515           False
2      f_any4   wk01_NE_SEA         6           1.867          0.428         0.566            True
3      f_any4    wk01_SF_LA         6          -0.756          0.531         0.469           False
4      f_any4  wk02_BUF_DET         8          -0.759          0.507         0.492           False
5      f_any4   wk02_IND_KC         8           3.771          0.411         0.579            True
6      f_any4  wk02_LAR_NYG         7          -1.854          0.478         0.518           False
7      f_any4  wk03_LAR_DEN         7           2.375          0.431         0.555            True
8      f_any4  wk03_PHI_CHI         7          -0.184          0.551         0.451           False
9      f_any4   wk04_ATL_NO         9          -0.412          0.478         0.518           False
10     f_any4  wk04_DET_CAR         9          -3.883          0.507         0.491           False
11     f_any4  wk04_IND_WAS         8          -2.732          0.518         0.481           False
12     f_any4  wk04_PIT_CLE        10          -0.768          0.520         0.482           False
13     f_any4  wk05_BUF_LAR         9          -0.006          0.416         0.575           False
14     f_any4   wk05_TB_DAL         9          -0.729          0.547         0.455           False
15     f_any4   wk06_GB_DAL         9          -2.208          0.417         0.576           False
16     f_any4  wk06_SEA_DEN         9          -0.316          0.497         0.501           False
17     f_any4   wk07_SEA_KC         9          -2.819          0.448         0.547           False
18     f_any4   wk08_CAR_GB         8           2.425          0.437         0.558            True
19     f_any4  wk09_BUF_MIN        11           0.706          0.516         0.484            True
20     f_any4  wk09_JAX_BAL        10          -0.557          0.460         0.536           False
21     f_any4  wk10_CIN_PIT         7          -0.537          0.426         0.566           False
22     f_any4  wk10_LAC_BAL        10          -2.586          0.533         0.467           False
23     f_any4  wk10_WAS_NYG        12           0.976          0.498         0.501            True
24     f_any4  wk11_CIN_WAS        12           0.907          0.493         0.503            True
25     f_any4  wk11_IND_HOU        11           1.788          0.411         0.579            True
26     f_any4   wk11_MIN_SF        11           0.132          0.526         0.474            True
27     f_any4   wk12_CAR_TB        10          -1.499          0.496         0.504           False
28     f_any4    wk12_GB_LA         9          -2.242          0.485         0.513           False
29     f_any4   wk12_LV_CLE        10           1.245          0.461         0.533            True
30     f_any4  wk13_DAL_SEA        14          -1.757          0.421         0.571           False
31     f_any4  wk13_HOU_PIT        11          -0.602          0.519         0.482           False
32     f_any4   wk14_MIN_NE        13          -2.326          0.482         0.513           False
33  f_within2  wk01_DAL_NYG         7           1.639          0.452         0.541            True
34  f_within2   wk01_DEN_KC         8           2.821          0.485         0.514            True
35  f_within2   wk01_NE_SEA         6          -0.351          0.424         0.570           False
36  f_within2    wk01_SF_LA         6          -0.334          0.517         0.482           False
37  f_within2  wk02_BUF_DET         8           0.143          0.494         0.504            True
38  f_within2   wk02_IND_KC         8          -1.038          0.488         0.510           False
39  f_within2  wk02_LAR_NYG         7           0.758          0.502         0.497            True
40  f_within2  wk03_LAR_DEN         7           0.931          0.461         0.534            True
41  f_within2  wk03_PHI_CHI         7          -2.594          0.542         0.459           False
42  f_within2   wk04_ATL_NO         9          -0.768          0.497         0.501           False
43  f_within2  wk04_DET_CAR         9          -2.113          0.534         0.465           False
44  f_within2  wk04_IND_WAS         8           0.798          0.429         0.563            True
45  f_within2  wk04_PIT_CLE        10          -2.368          0.544         0.460           False
46  f_within2  wk05_BUF_LAR         9           2.257          0.422         0.570            True
47  f_within2   wk05_TB_DAL         9          -0.754          0.528         0.471           False
48  f_within2   wk06_GB_DAL         9          -1.674          0.465         0.529           False
49  f_within2  wk06_SEA_DEN         9           1.402          0.454         0.540            True
50  f_within2   wk07_SEA_KC         9           5.037          0.454         0.541            True
51  f_within2   wk08_CAR_GB         8           0.722          0.441         0.554            True
52  f_within2  wk09_BUF_MIN        11           1.166          0.517         0.484            True
53  f_within2  wk09_JAX_BAL        10          -0.251          0.510         0.491           False
54  f_within2  wk10_CIN_PIT         7           2.122          0.401         0.590            True
55  f_within2  wk10_LAC_BAL        10          -1.275          0.529         0.470           False
56  f_within2  wk10_WAS_NYG        12          -0.468          0.495         0.503           False
57  f_within2  wk11_CIN_WAS        12          -0.380          0.512         0.486           False
58  f_within2  wk11_IND_HOU        11           1.369          0.431         0.561            True
59  f_within2   wk11_MIN_SF        11          -0.475          0.528         0.473           False
60  f_within2   wk12_CAR_TB        10           1.516          0.461         0.534            True
61  f_within2    wk12_GB_LA         9           0.559          0.491         0.507            True
62  f_within2   wk12_LV_CLE        10          -0.311          0.489         0.508           False
63  f_within2  wk13_DAL_SEA        14          -1.519          0.517         0.484           False
64  f_within2  wk13_HOU_PIT        11          -0.159          0.484         0.514           False
65  f_within2   wk14_MIN_NE        13           1.312          0.490         0.506            True
```

Per contest:
```
                                                             top1pct_rate_high  top1pct_rate_low  ratio_top1
contest                                           metric                                                    
wk01_DAL_NYG_bubblescreen_15_1max                 f_any4                 0.022             0.004       5.400
                                                  f_within2              0.011             0.014       0.759
wk01_DAL_NYG_hardcount_20_5max                    f_any4                 0.022             0.000         NaN
                                                  f_within2              0.024             0.000         NaN
wk01_DAL_NYG_huddle_5_1max                        f_any4                 0.027             0.002      15.194
                                                  f_within2              0.024             0.004       5.432
wk01_DAL_NYG_millionaire_15_150max                f_any4                 0.022             0.000     105.666
                                                  f_within2              0.013             0.008       1.571
wk01_DAL_NYG_minimax_.5_150max                    f_any4                 0.020             0.001      26.394
                                                  f_within2              0.012             0.008       1.394
wk01_DAL_NYG_playaction_3_20max                   f_any4                 0.021             0.003       8.333
                                                  f_within2              0.020             0.004       5.335
wk01_DAL_NYG_wildcat_333_50max                    f_any4                 0.016             0.005       3.552
                                                  f_within2              0.019             0.002       8.396
wk01_DEN_KC_bubblescreen_15_1max                  f_any4                 0.016             0.006       2.898
                                                  f_within2              0.022             0.001      35.448
wk01_DEN_KC_firstdown_1_20max                     f_any4                 0.011             0.009       1.159
                                                  f_within2              0.020             0.000      42.808
wk01_DEN_KC_hardcount_20_5max                     f_any4                 0.000             0.040       0.000
                                                  f_within2              0.044             0.002      27.838
wk01_DEN_KC_huddle_5_1max                         f_any4                 0.009             0.013       0.715
                                                  f_within2              0.016             0.006       2.515
wk01_DEN_KC_millionaire_20_150max                 f_any4                 0.007             0.013       0.548
                                                  f_within2              0.017             0.003       4.975
wk01_DEN_KC_minimax_.5_150max                     f_any4                 0.006             0.014       0.439
                                                  f_within2              0.020             0.000      48.796
wk01_DEN_KC_playaction_3_20max                    f_any4                 0.008             0.012       0.730
                                                  f_within2              0.019             0.001      28.363
wk01_DEN_KC_singleback_1_5max                     f_any4                 0.010             0.013       0.736
                                                  f_within2              0.021             0.002       8.614
wk01_NE_SEA_bubblescreen_15_1max                  f_any4                 0.021             0.002       9.935
                                                  f_within2              0.009             0.013       0.716
wk01_NE_SEA_hardcount_20_5max                     f_any4                 0.021             0.002      13.118
                                                  f_within2              0.007             0.013       0.588
wk01_NE_SEA_huddle_5_1max                         f_any4                 0.019             0.001      15.557
                                                  f_within2              0.008             0.012       0.636
wk01_NE_SEA_minimax_.5_150max                     f_any4                 0.014             0.007       1.916
                                                  f_within2              0.013             0.008       1.626
wk01_NE_SEA_wednesdaykickoffmillionaire_20_150max f_any4                 0.016             0.004       4.087
                                                  f_within2              0.010             0.010       1.067
wk01_NE_SEA_wildcat_333_60max                     f_any4                 0.018             0.004       4.613
                                                  f_within2              0.004             0.016       0.261
wk01_SF_LA_bubblescreen_15_1max                   f_any4                 0.008             0.013       0.625
                                                  f_within2              0.007             0.014       0.514
wk01_SF_LA_hardcount_20_5max                      f_any4                 0.008             0.012       0.604
                                                  f_within2              0.007             0.013       0.569
wk01_SF_LA_huddle_5_1max                          f_any4                 0.004             0.017       0.220
                                                  f_within2              0.005             0.015       0.350
wk01_SF_LA_millionaire_20_150max                  f_any4                 0.005             0.015       0.324
                                                  f_within2              0.010             0.011       0.923
wk01_SF_LA_minimax_.5_150max                      f_any4                 0.008             0.012       0.664
                                                  f_within2              0.011             0.010       1.111
wk01_SF_LA_wildcat_333_50max                      f_any4                 0.008             0.013       0.600
                                                  f_within2              0.012             0.009       1.283
wk02_BUF_DET_bubblescreen_15_1max                 f_any4                 0.008             0.013       0.600
                                                  f_within2              0.008             0.012       0.714
wk02_BUF_DET_firstdown_1_20max                    f_any4                 0.005             0.015       0.368
                                                  f_within2              0.009             0.011       0.761
wk02_BUF_DET_hardcount_20_5max                    f_any4                 0.008             0.019       0.402
                                                  f_within2              0.027             0.002      17.194
wk02_BUF_DET_huddle_5_1max                        f_any4                 0.006             0.014       0.389
                                                  f_within2              0.012             0.009       1.325
wk02_BUF_DET_millionaire_20_150max                f_any4                 0.006             0.014       0.382
                                                  f_within2              0.008             0.012       0.732
wk02_BUF_DET_minimax_.5_150max                    f_any4                 0.006             0.015       0.447
                                                  f_within2              0.011             0.010       1.030
wk02_BUF_DET_playaction_3_20max                   f_any4                 0.006             0.014       0.394
                                                  f_within2              0.009             0.011       0.782
wk02_BUF_DET_wildcat_333_60max                    f_any4                 0.010             0.011       0.990
                                                  f_within2              0.006             0.014       0.430
wk02_IND_KC_bubblescreen_15_1max                  f_any4                 0.026             0.000         NaN
                                                  f_within2              0.004             0.020       0.188
wk02_IND_KC_firstdown_1_20max                     f_any4                 0.024             0.000     115.624
                                                  f_within2              0.013             0.010       1.227
wk02_IND_KC_hardcount_20_5max                     f_any4                 0.033             0.000         NaN
                                                  f_within2              0.000             0.024       0.000
wk02_IND_KC_huddle_5_1max                         f_any4                 0.017             0.005       3.447
                                                  f_within2              0.007             0.014       0.508
wk02_IND_KC_millionaire_15_150max                 f_any4                 0.025             0.001      16.489
                                                  f_within2              0.007             0.018       0.407
wk02_IND_KC_minimax_.5_150max                     f_any4                 0.019             0.001      18.661
                                                  f_within2              0.013             0.007       1.870
wk02_IND_KC_playaction_3_20max                    f_any4                 0.022             0.000     101.012
                                                  f_within2              0.008             0.014       0.602
wk02_IND_KC_wildcat_333_50max                     f_any4                 0.027             0.002      11.793
                                                  f_within2              0.015             0.014       1.122
wk02_LAR_NYG_bubblescreen_15_1max                 f_any4                 0.002             0.018       0.094
                                                  f_within2              0.018             0.005       3.683
wk02_LAR_NYG_firstdown_1_20max                    f_any4                 0.010             0.012       0.830
                                                  f_within2              0.019             0.003       7.001
wk02_LAR_NYG_hardcount_20_5max                    f_any4                 0.000             0.018       0.000
                                                  f_within2              0.002             0.016       0.124
wk02_LAR_NYG_huddle_5_1max                        f_any4                 0.001             0.018       0.076
                                                  f_within2              0.011             0.009       1.233
wk02_LAR_NYG_millionaire_20_150max                f_any4                 0.005             0.017       0.288
                                                  f_within2              0.018             0.004       4.372
wk02_LAR_NYG_minimax_.5_150max                    f_any4                 0.006             0.015       0.368
                                                  f_within2              0.016             0.006       2.703
wk02_LAR_NYG_playaction_3_20max                   f_any4                 0.008             0.012       0.660
                                                  f_within2              0.016             0.004       4.335
wk03_LAR_DEN_bubblescreen_15_1max                 f_any4                 0.022             0.001      15.328
                                                  f_within2              0.014             0.007       1.998
wk03_LAR_DEN_firstdown_1_20max                    f_any4                 0.018             0.003       6.652
                                                  f_within2              0.019             0.002       9.760
wk03_LAR_DEN_hardcount_20_5max                    f_any4                 0.028             0.000         NaN
                                                  f_within2              0.008             0.011       0.744
wk03_LAR_DEN_huddle_5_1max                        f_any4                 0.020             0.003       7.798
                                                  f_within2              0.014             0.007       2.073
wk03_LAR_DEN_millionaire_15_150max                f_any4                 0.017             0.004       4.482
                                                  f_within2              0.015             0.006       2.497
wk03_LAR_DEN_minimax_.5_150max                    f_any4                 0.016             0.004       3.954
                                                  f_within2              0.016             0.005       3.400
wk03_LAR_DEN_playaction_3_20max                   f_any4                 0.017             0.004       4.164
                                                  f_within2              0.015             0.006       2.657
wk03_PHI_CHI_bubblescreen_15_1max                 f_any4                 0.012             0.009       1.326
                                                  f_within2              0.003             0.016       0.209
wk03_PHI_CHI_firstdown_1_20max                    f_any4                 0.009             0.011       0.787
                                                  f_within2              0.001             0.018       0.067
wk03_PHI_CHI_hardcount_20_5max                    f_any4                 0.011             0.013       0.897
                                                  f_within2              0.000             0.021       0.000
wk03_PHI_CHI_huddle_5_1max                        f_any4                 0.008             0.012       0.702
                                                  f_within2              0.003             0.016       0.211
wk03_PHI_CHI_millionaire_20_150max                f_any4                 0.009             0.012       0.711
                                                  f_within2              0.002             0.018       0.102
wk03_PHI_CHI_minimax_.5_150max                    f_any4                 0.009             0.012       0.771
                                                  f_within2              0.001             0.020       0.074
wk03_PHI_CHI_playaction_3_20max                   f_any4                 0.009             0.011       0.768
                                                  f_within2              0.002             0.018       0.125
wk04_ATL_NO_bubblescreen_15_1max                  f_any4                 0.011             0.010       1.075
                                                  f_within2              0.003             0.016       0.215
wk04_ATL_NO_coverfour_4_5max                      f_any4                 0.002             0.018       0.111
                                                  f_within2              0.006             0.016       0.351
wk04_ATL_NO_firstdown_1_20max                     f_any4                 0.011             0.009       1.184
                                                  f_within2              0.007             0.013       0.554
wk04_ATL_NO_hardcount_20_5max                     f_any4                 0.004             0.015       0.278
                                                  f_within2              0.008             0.012       0.709
wk04_ATL_NO_huddle_5_1max                         f_any4                 0.011             0.009       1.146
                                                  f_within2              0.005             0.014       0.381
wk04_ATL_NO_millionaire_20_150max_100K            f_any4                 0.007             0.013       0.559
                                                  f_within2              0.007             0.013       0.573
wk04_ATL_NO_millionaire_20_150max_1500K           f_any4                 0.010             0.010       1.001
                                                  f_within2              0.005             0.015       0.305
wk04_ATL_NO_minimax_.5_150max                     f_any4                 0.010             0.010       1.060
                                                  f_within2              0.009             0.011       0.836
wk04_ATL_NO_playaction_3_20max                    f_any4                 0.010             0.011       0.920
                                                  f_within2              0.008             0.013       0.602
wk04_DET_CAR_bubblescreen_15_1max                 f_any4                 0.001             0.018       0.055
                                                  f_within2              0.002             0.017       0.119
wk04_DET_CAR_firstdown_1_20max                    f_any4                 0.000             0.019       0.013
                                                  f_within2              0.004             0.016       0.229
wk04_DET_CAR_hardcount_20_5max                    f_any4                 0.009             0.020       0.427
                                                  f_within2              0.005             0.022       0.217
wk04_DET_CAR_huddle_5_1max                        f_any4                 0.001             0.022       0.034
                                                  f_within2              0.003             0.020       0.129
wk04_DET_CAR_millionaire_15_150max                f_any4                 0.000             0.020       0.012
                                                  f_within2              0.004             0.016       0.241
wk04_DET_CAR_minimax_.5_150max                    f_any4                 0.001             0.019       0.038
                                                  f_within2              0.004             0.016       0.219
wk04_DET_CAR_playaction_3_20max                   f_any4                 0.000             0.020       0.007
                                                  f_within2              0.003             0.016       0.204
wk04_DET_CAR_spy_100_1max                         f_any4                 0.000             0.024       0.000
                                                  f_within2              0.003             0.021       0.132
wk04_DET_CAR_wildcat_333_50max                    f_any4                 0.000             0.021       0.000
                                                  f_within2              0.000             0.020       0.000
wk04_IND_WAS_coverfour_4_3max                     f_any4                 0.000             0.020       0.000
                                                  f_within2              0.002             0.017       0.142
wk04_IND_WAS_faircatch_12_1max                    f_any4                 0.002             0.021       0.103
                                                  f_within2              0.002             0.020       0.112
wk04_IND_WAS_firstdown_1_20max                    f_any4                 0.004             0.017       0.256
                                                  f_within2              0.013             0.008       1.576
wk04_IND_WAS_huddle_5_1max                        f_any4                 0.004             0.017       0.219
                                                  f_within2              0.016             0.006       2.534
wk04_IND_WAS_minimax_.5_150max                    f_any4                 0.001             0.019       0.057
                                                  f_within2              0.015             0.005       2.959
wk04_IND_WAS_playaction_3_20max                   f_any4                 0.000             0.020       0.005
                                                  f_within2              0.014             0.006       2.256
wk04_IND_WAS_special_18_150max                    f_any4                 0.000             0.020       0.016
                                                  f_within2              0.018             0.003       5.109
wk04_IND_WAS_wildcat_333_15max                    f_any4                 0.017             0.007       2.367
                                                  f_within2              0.027             0.000         NaN
wk04_PIT_CLE_bubblescreen_15_1max_35K             f_any4                 0.011             0.009       1.171
                                                  f_within2              0.000             0.019       0.000
wk04_PIT_CLE_firstdown_1_20max                    f_any4                 0.009             0.014       0.673
                                                  f_within2              0.005             0.018       0.289
wk04_PIT_CLE_hardcount_20_5max                    f_any4                 0.004             0.020       0.201
                                                  f_within2              0.013             0.013       1.043
wk04_PIT_CLE_huddle_5_1max_80K                    f_any4                 0.011             0.012       0.916
                                                  f_within2              0.003             0.019       0.172
wk04_PIT_CLE_millionaire_20_150max                f_any4                 0.010             0.011       0.881
                                                  f_within2              0.005             0.016       0.295
wk04_PIT_CLE_minimax_.5_150max                    f_any4                 0.009             0.013       0.699
                                                  f_within2              0.008             0.014       0.532
wk04_PIT_CLE_playaction_3_20max                   f_any4                 0.010             0.012       0.832
                                                  f_within2              0.005             0.017       0.284
wk04_PIT_CLE_redzone_50_1max                      f_any4                 0.010             0.010       1.010
                                                  f_within2              0.000             0.018       0.000
wk04_PIT_CLE_spy_100_1max_100K                    f_any4                 0.012             0.010       1.222
                                                  f_within2              0.000             0.020       0.000
wk04_PIT_CLE_wildcat_333_50max                    f_any4                 0.000             0.020       0.000
                                                  f_within2              0.003             0.018       0.147
wk05_BUF_LAR_bubblescreen_15_1max                 f_any4                 0.008             0.012       0.698
                                                  f_within2              0.019             0.002       7.745
wk05_BUF_LAR_firstdown_1_20max                    f_any4                 0.015             0.006       2.592
                                                  f_within2              0.019             0.003       6.739
wk05_BUF_LAR_fourpointstance_444_5max             f_any4                 0.000             0.018       0.000
                                                  f_within2              0.018             0.004       5.050
wk05_BUF_LAR_hardcount_20_5max                    f_any4                 0.019             0.006       3.126
                                                  f_within2              0.025             0.000         NaN
wk05_BUF_LAR_huddle_5_1max                        f_any4                 0.013             0.008       1.553
                                                  f_within2              0.019             0.003       6.793
wk05_BUF_LAR_millionaire_20_150max                f_any4                 0.019             0.005       3.553
                                                  f_within2              0.021             0.004       5.855
wk05_BUF_LAR_minimax_.5_150max                    f_any4                 0.012             0.008       1.512
                                                  f_within2              0.018             0.003       6.448
wk05_BUF_LAR_playaction_3_20max                   f_any4                 0.016             0.005       3.060
                                                  f_within2              0.019             0.003       7.232
wk05_BUF_LAR_wildcat_333_60max                    f_any4                 0.013             0.011       1.202
                                                  f_within2              0.021             0.004       5.372
wk05_TB_DAL_bubblescreen_15_1max                  f_any4                 0.008             0.015       0.521
                                                  f_within2              0.018             0.007       2.732
wk05_TB_DAL_coverfour_4_5max                      f_any4                 0.009             0.023       0.389
                                                  f_within2              0.002             0.028       0.086
wk05_TB_DAL_firstdown_1_20max                     f_any4                 0.004             0.016       0.278
                                                  f_within2              0.006             0.014       0.441
wk05_TB_DAL_hardcount_20_5max                     f_any4                 0.016             0.039       0.394
                                                  f_within2              0.010             0.043       0.228
wk05_TB_DAL_huddle_5_1max                         f_any4                 0.002             0.017       0.146
                                                  f_within2              0.004             0.016       0.270
wk05_TB_DAL_millionaire_20_150max                 f_any4                 0.005             0.015       0.328
                                                  f_within2              0.008             0.012       0.611
wk05_TB_DAL_minimax_.5_150max                     f_any4                 0.007             0.013       0.540
                                                  f_within2              0.006             0.015       0.377
wk05_TB_DAL_playaction_3_20max                    f_any4                 0.004             0.016       0.269
                                                  f_within2              0.006             0.014       0.413
wk05_TB_DAL_wildcat_333_60max                     f_any4                 0.035             0.004       9.135
                                                  f_within2              0.025             0.013       1.868
wk06_GB_DAL_bubblescreen_15_1max                  f_any4                 0.000             0.046       0.000
                                                  f_within2              0.000             0.045       0.000
wk06_GB_DAL_firstdown_1_20max                     f_any4                 0.010             0.011       0.927
                                                  f_within2              0.001             0.019       0.073
wk06_GB_DAL_fleaflicker_5_150max                  f_any4                 0.011             0.009       1.199
                                                  f_within2              0.006             0.014       0.459
wk06_GB_DAL_hardcount_20_5max                     f_any4                 0.000             0.048       0.000
                                                  f_within2              0.062             0.000         NaN
wk06_GB_DAL_huddle_5_1max                         f_any4                 0.000             0.021       0.000
                                                  f_within2              0.000             0.021       0.000
wk06_GB_DAL_millionaire_15_150max                 f_any4                 0.012             0.008       1.529
                                                  f_within2              0.001             0.019       0.069
wk06_GB_DAL_playaction_3_20max                    f_any4                 0.011             0.009       1.181
                                                  f_within2              0.005             0.015       0.320
wk06_GB_DAL_spy_100_1max                          f_any4                 0.000             0.033       0.000
                                                  f_within2              0.000             0.032       0.000
wk06_GB_DAL_wildcat_333_50max                     f_any4                 0.020             0.001      17.719
                                                  f_within2              0.021             0.001      18.549
wk06_SEA_DEN_bubblescreen_15_1max                 f_any4                 0.019             0.011       1.770
                                                  f_within2              0.010             0.018       0.563
wk06_SEA_DEN_firstdown_1_20max                    f_any4                 0.010             0.011       0.885
                                                  f_within2              0.020             0.001      14.456
wk06_SEA_DEN_hardcount_20_5max                    f_any4                 0.004             0.031       0.121
                                                  f_within2              0.017             0.020       0.847
wk06_SEA_DEN_huddle_5_1max                        f_any4                 0.016             0.008       2.090
                                                  f_within2              0.023             0.001      18.586
wk06_SEA_DEN_millionaire_20_150max                f_any4                 0.008             0.012       0.675
                                                  f_within2              0.017             0.003       5.526
wk06_SEA_DEN_minimax_.5_150max                    f_any4                 0.008             0.019       0.405
                                                  f_within2              0.017             0.009       1.867
wk06_SEA_DEN_playaction_3_20max                   f_any4                 0.010             0.011       0.920
                                                  f_within2              0.010             0.011       0.871
wk06_SEA_DEN_spy_100_1max                         f_any4                 0.016             0.013       1.205
                                                  f_within2              0.032             0.000         NaN
wk06_SEA_DEN_wildcat_333_60max                    f_any4                 0.011             0.022       0.483
                                                  f_within2              0.015             0.018       0.823
wk07_SEA_KC_bubblescreen_15_1max                  f_any4                 0.001             0.032       0.029
                                                  f_within2              0.040             0.000         NaN
wk07_SEA_KC_firstdown_1_20max                     f_any4                 0.000             0.022       0.000
                                                  f_within2              0.022             0.000         NaN
wk07_SEA_KC_fleaflicker_5_150max                  f_any4                 0.009             0.012       0.770
                                                  f_within2              0.021             0.000         NaN
wk07_SEA_KC_huddle_5_1max                         f_any4                 0.000             0.020       0.000
                                                  f_within2              0.022             0.000         NaN
wk07_SEA_KC_millionaire_15_150max                 f_any4                 0.002             0.018       0.126
                                                  f_within2              0.020             0.001      40.267
wk07_SEA_KC_minimax_.5_150max                     f_any4                 0.009             0.011       0.849
                                                  f_within2              0.019             0.002      10.520
wk07_SEA_KC_playaction_3_20max                    f_any4                 0.000             0.020       0.000
                                                  f_within2              0.020             0.000         NaN
wk07_SEA_KC_powersweep_150_5max                   f_any4                 0.004             0.043       0.088
                                                  f_within2              0.057             0.000         NaN
wk07_SEA_KC_wildcat_333_50max                     f_any4                 0.006             0.016       0.396
                                                  f_within2              0.024             0.000         NaN
wk08_CAR_GB_bubblescreen_15_1max                  f_any4                 0.017             0.005       3.619
                                                  f_within2              0.017             0.005       3.530
wk08_CAR_GB_firstdown_1_20max                     f_any4                 0.022             0.001      19.537
                                                  f_within2              0.015             0.008       1.742
wk08_CAR_GB_fleaflicker_5_150max                  f_any4                 0.020             0.002       9.536
                                                  f_within2              0.014             0.008       1.687
wk08_CAR_GB_hardcount_20_5max                     f_any4                 0.019             0.005       3.890
                                                  f_within2              0.009             0.013       0.717
wk08_CAR_GB_huddle_5_1max                         f_any4                 0.020             0.001      17.000
                                                  f_within2              0.018             0.003       6.993
wk08_CAR_GB_millionaire_20_150max                 f_any4                 0.020             0.001      32.986
                                                  f_within2              0.015             0.006       2.436
wk08_CAR_GB_minimax_.5_150max                     f_any4                 0.018             0.002       7.548
                                                  f_within2              0.013             0.008       1.657
wk08_CAR_GB_wildcat_333_50max                     f_any4                 0.028             0.001      23.934
                                                  f_within2              0.017             0.011       1.541
wk09_BUF_MIN_bubblescreen_15_1max_25K             f_any4                 0.023             0.006       4.200
                                                  f_within2              0.017             0.010       1.576
wk09_BUF_MIN_bubblescreen_15_1max_35K             f_any4                 0.014             0.007       2.016
                                                  f_within2              0.009             0.012       0.729
wk09_BUF_MIN_firstdown_1_20max                    f_any4                 0.011             0.010       1.119
                                                  f_within2              0.018             0.003       5.745
wk09_BUF_MIN_fleaflicker_5_150max                 f_any4                 0.012             0.009       1.380
                                                  f_within2              0.018             0.003       6.153
wk09_BUF_MIN_hardcount_20_5max                    f_any4                 0.015             0.014       1.026
                                                  f_within2              0.030             0.002      19.104
wk09_BUF_MIN_huddle_5_1max                        f_any4                 0.015             0.007       2.027
                                                  f_within2              0.013             0.009       1.417
wk09_BUF_MIN_millionaire_20_150max                f_any4                 0.018             0.003       5.664
                                                  f_within2              0.014             0.007       1.900
wk09_BUF_MIN_minimax_.5_150max                    f_any4                 0.015             0.007       2.228
                                                  f_within2              0.017             0.005       3.402
wk09_BUF_MIN_playaction_3_20max                   f_any4                 0.018             0.007       2.608
                                                  f_within2              0.018             0.007       2.529
wk09_BUF_MIN_spy_100_1max                         f_any4                 0.015             0.009       1.803
                                                  f_within2              0.016             0.008       1.925
wk09_BUF_MIN_wildcat_333_50max                    f_any4                 0.015             0.010       1.455
                                                  f_within2              0.024             0.002      10.700
wk09_JAX_BAL_bubblescreen_15_1max_20K             f_any4                 0.007             0.027       0.255
                                                  f_within2              0.003             0.030       0.093
wk09_JAX_BAL_bubblescreen_15_1max_35K             f_any4                 0.010             0.019       0.544
                                                  f_within2              0.006             0.022       0.291
wk09_JAX_BAL_firstdown_1_20max_50K                f_any4                 0.011             0.024       0.438
                                                  f_within2              0.012             0.023       0.529
wk09_JAX_BAL_firstdown_1_20max_6K                 f_any4                 0.045             0.001      40.861
                                                  f_within2              0.037             0.010       3.724
wk09_JAX_BAL_fleaflicker_5_150max                 f_any4                 0.003             0.024       0.103
                                                  f_within2              0.019             0.008       2.348
wk09_JAX_BAL_hardcount_20_5max                    f_any4                 0.004             0.042       0.090
                                                  f_within2              0.002             0.041       0.050
wk09_JAX_BAL_huddle_5_1max                        f_any4                 0.001             0.020       0.069
                                                  f_within2              0.023             0.001      22.750
wk09_JAX_BAL_millionaire_20_150max                f_any4                 0.011             0.027       0.403
                                                  f_within2              0.013             0.025       0.513
wk09_JAX_BAL_minimax_.5_150max                    f_any4                 0.020             0.001      13.802
                                                  f_within2              0.014             0.007       2.196
wk09_JAX_BAL_playaction_3_20max                   f_any4                 0.010             0.024       0.433
                                                  f_within2              0.011             0.022       0.508
wk10_CIN_PIT_bubblescreen_15_1max_15K             f_any4                 0.004             0.017       0.237
                                                  f_within2              0.019             0.005       4.186
wk10_CIN_PIT_firstdown_1_20max                    f_any4                 0.008             0.013       0.663
                                                  f_within2              0.017             0.004       4.620
wk10_CIN_PIT_hardcount_20_5max                    f_any4                 0.004             0.015       0.265
                                                  f_within2              0.019             0.003       5.889
wk10_CIN_PIT_huddle_5_1max                        f_any4                 0.006             0.013       0.467
                                                  f_within2              0.019             0.002       9.143
wk10_CIN_PIT_millionaire_20_150max                f_any4                 0.007             0.014       0.477
                                                  f_within2              0.020             0.001      15.392
wk10_CIN_PIT_minimax_.5_150max                    f_any4                 0.016             0.005       3.183
                                                  f_within2              0.021             0.001      25.623
wk10_CIN_PIT_playaction_3_20max                   f_any4                 0.009             0.011       0.788
                                                  f_within2              0.018             0.003       6.882
wk10_LAC_BAL_bubblescreen_15_1max_20K             f_any4                 0.000             0.018       0.000
                                                  f_within2              0.006             0.014       0.428
wk10_LAC_BAL_bubblescreen_15_1max_35K             f_any4                 0.001             0.018       0.045
                                                  f_within2              0.008             0.012       0.640
wk10_LAC_BAL_fieldgeneral_444_37max               f_any4                 0.002             0.018       0.097
                                                  f_within2              0.009             0.012       0.707
wk10_LAC_BAL_fleaflicker_5_150max                 f_any4                 0.003             0.017       0.160
                                                  f_within2              0.004             0.016       0.227
wk10_LAC_BAL_hardcount_20_5max                    f_any4                 0.002             0.019       0.102
                                                  f_within2              0.002             0.019       0.105
wk10_LAC_BAL_huddle_5_1max                        f_any4                 0.002             0.017       0.116
                                                  f_within2              0.005             0.014       0.354
wk10_LAC_BAL_millionaire_20_150max                f_any4                 0.003             0.017       0.155
                                                  f_within2              0.003             0.017       0.158
wk10_LAC_BAL_minimax_.5_150max                    f_any4                 0.002             0.017       0.138
                                                  f_within2              0.003             0.017       0.190
wk10_LAC_BAL_playaction_3_20max                   f_any4                 0.001             0.019       0.055
                                                  f_within2              0.004             0.016       0.251
wk10_LAC_BAL_spy_100_1max                         f_any4                 0.002             0.018       0.106
                                                  f_within2              0.004             0.017       0.234
wk10_WAS_NYG_bubblescreen_15_1max_10K             f_any4                 0.022             0.002       9.501
                                                  f_within2              0.003             0.018       0.162
wk10_WAS_NYG_bubblescreen_15_1max_35K             f_any4                 0.028             0.003      10.150
                                                  f_within2              0.016             0.014       1.142
wk10_WAS_NYG_coverfour_4_5max                     f_any4                 0.013             0.009       1.357
                                                  f_within2              0.012             0.010       1.157
wk10_WAS_NYG_firstdown_1_20max                    f_any4                 0.018             0.008       2.323
                                                  f_within2              0.012             0.014       0.897
wk10_WAS_NYG_fleaflicker_5_150max                 f_any4                 0.019             0.003       6.670
                                                  f_within2              0.012             0.010       1.171
wk10_WAS_NYG_hardcount_20_5max                    f_any4                 0.029             0.003       8.890
                                                  f_within2              0.013             0.017       0.757
wk10_WAS_NYG_huddle_5_1max                        f_any4                 0.012             0.013       0.926
                                                  f_within2              0.009             0.015       0.633
wk10_WAS_NYG_millionaire_20_150max                f_any4                 0.013             0.009       1.368
                                                  f_within2              0.008             0.014       0.581
wk10_WAS_NYG_minimax_.5_150max                    f_any4                 0.018             0.002       7.551
                                                  f_within2              0.010             0.010       1.055
wk10_WAS_NYG_safety_2_20max                       f_any4                 0.019             0.013       1.425
                                                  f_within2              0.002             0.029       0.085
wk10_WAS_NYG_spy_100_1max                         f_any4                 0.006             0.015       0.380
                                                  f_within2              0.002             0.019       0.104
wk10_WAS_NYG_wildcat_333_5max                     f_any4                 0.014             0.011       1.304
                                                  f_within2              0.023             0.004       6.261
wk11_CIN_WAS_bubblescreen_15_1max_20K             f_any4                 0.011             0.011       1.064
                                                  f_within2              0.012             0.010       1.230
wk11_CIN_WAS_bubblescreen_15_1max_35K             f_any4                 0.016             0.005       2.946
                                                  f_within2              0.012             0.009       1.349
wk11_CIN_WAS_fieldgeneral_444_37max               f_any4                 0.024             0.003       7.974
                                                  f_within2              0.018             0.009       2.067
wk11_CIN_WAS_firstdown_1_20max                    f_any4                 0.010             0.011       0.898
                                                  f_within2              0.005             0.015       0.329
wk11_CIN_WAS_fleaflicker_5_150max                 f_any4                 0.011             0.009       1.297
                                                  f_within2              0.004             0.016       0.224
wk11_CIN_WAS_hardcount_20_5max                    f_any4                 0.022             0.004       4.908
                                                  f_within2              0.004             0.018       0.207
wk11_CIN_WAS_huddle_5_1max                        f_any4                 0.006             0.015       0.419
                                                  f_within2              0.015             0.008       1.870
wk11_CIN_WAS_millionaire_20_150max                f_any4                 0.011             0.010       1.133
                                                  f_within2              0.004             0.016       0.274
wk11_CIN_WAS_minimax_.5_150max                    f_any4                 0.010             0.010       1.013
                                                  f_within2              0.003             0.017       0.153
wk11_CIN_WAS_playaction_3_20max                   f_any4                 0.009             0.011       0.825
                                                  f_within2              0.006             0.014       0.414
wk11_CIN_WAS_spy_100_1max                         f_any4                 0.024             0.006       3.789
                                                  f_within2              0.020             0.009       2.226
wk11_CIN_WAS_wildcat_333_5max                     f_any4                 0.025             0.000         NaN
                                                  f_within2              0.016             0.006       2.740
wk11_IND_HOU_bubblescreen_15_1max_20K             f_any4                 0.011             0.051       0.215
                                                  f_within2              0.015             0.049       0.297
wk11_IND_HOU_bubblescreen_15_1max_35K             f_any4                 0.048             0.001      33.118
                                                  f_within2              0.014             0.032       0.443
wk11_IND_HOU_fieldgeneral_444_37max               f_any4                 0.019             0.003       6.008
                                                  f_within2              0.020             0.002      12.245
wk11_IND_HOU_firstdown_1_20max                    f_any4                 0.030             0.004       7.082
                                                  f_within2              0.035             0.000     209.890
wk11_IND_HOU_fleaflicker_5_150max                 f_any4                 0.028             0.003      10.854
                                                  f_within2              0.030             0.000      67.421
wk11_IND_HOU_hardcount_20_5max                    f_any4                 0.027             0.000         NaN
                                                  f_within2              0.022             0.003       6.925
wk11_IND_HOU_huddle_5_1max                        f_any4                 0.012             0.033       0.360
                                                  f_within2              0.013             0.033       0.401
wk11_IND_HOU_millionaire_20_150max                f_any4                 0.031             0.002      17.805
                                                  f_within2              0.031             0.002      13.693
wk11_IND_HOU_minimax_.5_150max                    f_any4                 0.018             0.002       8.385
                                                  f_within2              0.017             0.003       6.324
wk11_IND_HOU_playaction_3_20max                   f_any4                 0.031             0.002      13.467
                                                  f_within2              0.017             0.015       1.168
wk11_IND_HOU_spy_100_1max_100K                    f_any4                 0.022             0.040       0.543
                                                  f_within2              0.022             0.040       0.545
wk11_MIN_SF_bubblescreen_15_1max_15K              f_any4                 0.013             0.011       1.190
                                                  f_within2              0.004             0.019       0.196
wk11_MIN_SF_bubblescreen_15_1max_30K              f_any4                 0.005             0.016       0.299
                                                  f_within2              0.009             0.012       0.695
wk11_MIN_SF_firstdown_1_20max                     f_any4                 0.009             0.011       0.760
                                                  f_within2              0.011             0.009       1.264
wk11_MIN_SF_fleaflicker_5_150max                  f_any4                 0.015             0.005       2.905
                                                  f_within2              0.009             0.011       0.841
wk11_MIN_SF_hardcount_20_5max                     f_any4                 0.020             0.006       3.417
                                                  f_within2              0.004             0.018       0.226
wk11_MIN_SF_huddle_5_1max                         f_any4                 0.008             0.012       0.681
                                                  f_within2              0.011             0.010       1.134
wk11_MIN_SF_millionaire_20_150max                 f_any4                 0.009             0.011       0.888
                                                  f_within2              0.009             0.011       0.823
wk11_MIN_SF_minimax_.5_150max                     f_any4                 0.015             0.006       2.612
                                                  f_within2              0.010             0.010       0.958
wk11_MIN_SF_playaction_3_20max                    f_any4                 0.010             0.010       0.906
                                                  f_within2              0.010             0.010       0.990
wk11_MIN_SF_spy_100_1max                          f_any4                 0.017             0.008       1.976
                                                  f_within2              0.006             0.017       0.346
wk11_MIN_SF_wildcat_333_50max                     f_any4                 0.007             0.013       0.563
                                                  f_within2              0.007             0.013       0.538
wk12_CAR_TB_fieldgeneral_444_33max                f_any4                 0.000             0.028       0.000
                                                  f_within2              0.025             0.007       3.748
wk12_CAR_TB_firstdown_1_20max                     f_any4                 0.006             0.014       0.443
                                                  f_within2              0.019             0.002      11.870
wk12_CAR_TB_fleaflicker_5_150max                  f_any4                 0.007             0.013       0.510
                                                  f_within2              0.018             0.002       9.848
wk12_CAR_TB_hardcount_20_5max                     f_any4                 0.008             0.012       0.632
                                                  f_within2              0.017             0.005       3.470
wk12_CAR_TB_huddle_5_1max                         f_any4                 0.005             0.015       0.312
                                                  f_within2              0.014             0.007       2.104
wk12_CAR_TB_millionaire_20_150max                 f_any4                 0.006             0.015       0.435
                                                  f_within2              0.016             0.006       2.468
wk12_CAR_TB_minimax_.5_150max                     f_any4                 0.006             0.014       0.473
                                                  f_within2              0.017             0.003       5.583
wk12_CAR_TB_playaction_3_20max                    f_any4                 0.005             0.015       0.332
                                                  f_within2              0.019             0.001      15.168
wk12_CAR_TB_spy_100_1max                          f_any4                 0.002             0.018       0.111
                                                  f_within2              0.016             0.007       2.387
wk12_CAR_TB_wildcat_333_5max                      f_any4                 0.004             0.015       0.257
                                                  f_within2              0.015             0.006       2.400
wk12_GB_LA_bubblescreen_15_1max                   f_any4                 0.000             0.019       0.000
                                                  f_within2              0.006             0.014       0.393
wk12_GB_LA_firstdown_1_20max                      f_any4                 0.008             0.015       0.525
                                                  f_within2              0.016             0.008       2.088
wk12_GB_LA_fleaflicker_5_150max                   f_any4                 0.004             0.017       0.210
                                                  f_within2              0.017             0.005       3.677
wk12_GB_LA_hardcount_20_5max                      f_any4                 0.019             0.004       4.787
                                                  f_within2              0.005             0.014       0.376
wk12_GB_LA_huddle_5_1max                          f_any4                 0.002             0.021       0.109
                                                  f_within2              0.016             0.009       1.858
wk12_GB_LA_minimax_.5_150max                      f_any4                 0.012             0.008       1.490
                                                  f_within2              0.011             0.009       1.237
wk12_GB_LA_playaction_3_20max                     f_any4                 0.003             0.018       0.173
                                                  f_within2              0.011             0.011       0.996
wk12_GB_LA_spy_100_1max                           f_any4                 0.000             0.022       0.000
                                                  f_within2              0.005             0.019       0.269
wk12_GB_LA_wildcat_333_40max                      f_any4                 0.000             0.020       0.000
                                                  f_within2              0.022             0.000         NaN
wk12_LV_CLE_bubblescreen_15_1max                  f_any4                 0.009             0.015       0.646
                                                  f_within2              0.018             0.008       2.388
wk12_LV_CLE_firstdown_1_20max                     f_any4                 0.006             0.015       0.387
                                                  f_within2              0.011             0.011       1.009
wk12_LV_CLE_fleaflicker_5_150max                  f_any4                 0.019             0.005       3.644
                                                  f_within2              0.012             0.011       1.117
wk12_LV_CLE_hardcount_20_5max                     f_any4                 0.037             0.000         NaN
                                                  f_within2              0.008             0.021       0.381
wk12_LV_CLE_huddle_5_1max                         f_any4                 0.005             0.015       0.294
                                                  f_within2              0.010             0.011       0.883
wk12_LV_CLE_millionaire_25_150max                 f_any4                 0.023             0.005       4.151
                                                  f_within2              0.017             0.012       1.434
wk12_LV_CLE_millionaire_25_84max                  f_any4                 0.013             0.008       1.767
                                                  f_within2              0.007             0.014       0.476
wk12_LV_CLE_playaction_3_20max                    f_any4                 0.005             0.015       0.377
                                                  f_within2              0.009             0.011       0.873
wk12_LV_CLE_spy_100_1max                          f_any4                 0.020             0.006       3.098
                                                  f_within2              0.014             0.010       1.347
wk12_LV_CLE_wildcat_333_40max                     f_any4                 0.030             0.000         NaN
                                                  f_within2              0.002             0.026       0.062
wk13_DAL_SEA_bubblescreen_15_1max_25K             f_any4                 0.002             0.019       0.114
                                                  f_within2              0.003             0.018       0.184
wk13_DAL_SEA_bubblescreen_15_1max_35K             f_any4                 0.007             0.013       0.580
                                                  f_within2              0.008             0.012       0.625
wk13_DAL_SEA_chainmover_10_150max                 f_any4                 0.007             0.015       0.485
                                                  f_within2              0.004             0.018       0.235
wk13_DAL_SEA_coverfour_4_5max                     f_any4                 0.002             0.022       0.108
                                                  f_within2              0.003             0.021       0.139
wk13_DAL_SEA_fieldgeneral_444_33max               f_any4                 0.000             0.025       0.000
                                                  f_within2              0.014             0.013       1.017
wk13_DAL_SEA_firstdown_1_20max                    f_any4                 0.007             0.013       0.518
                                                  f_within2              0.002             0.018       0.105
wk13_DAL_SEA_fleaflicker_5_150max                 f_any4                 0.006             0.014       0.478
                                                  f_within2              0.008             0.012       0.674
wk13_DAL_SEA_huddle_5_1max                        f_any4                 0.002             0.017       0.104
                                                  f_within2              0.002             0.018       0.122
wk13_DAL_SEA_millionaire_20_150max                f_any4                 0.007             0.013       0.580
                                                  f_within2              0.010             0.010       1.039
wk13_DAL_SEA_minimax_.5_150max                    f_any4                 0.007             0.013       0.498
                                                  f_within2              0.002             0.018       0.121
wk13_DAL_SEA_playaction_3_20max                   f_any4                 0.007             0.017       0.430
                                                  f_within2              0.009             0.015       0.585
wk13_DAL_SEA_singleback_1_5max                    f_any4                 0.008             0.014       0.555
                                                  f_within2              0.002             0.018       0.134
wk13_DAL_SEA_spy_100_1max                         f_any4                 0.006             0.019       0.316
                                                  f_within2              0.010             0.016       0.654
wk13_DAL_SEA_wildcat_333_5max                     f_any4                 0.000             0.037       0.000
                                                  f_within2              0.000             0.037       0.000
wk13_HOU_PIT_bubblescreen_15_1max                 f_any4                 0.000             0.020       0.000
                                                  f_within2              0.008             0.013       0.615
wk13_HOU_PIT_firstdown_1_20max                    f_any4                 0.007             0.013       0.568
                                                  f_within2              0.011             0.009       1.213
wk13_HOU_PIT_fleaflicker_5_150max                 f_any4                 0.013             0.009       1.472
                                                  f_within2              0.011             0.010       1.129
wk13_HOU_PIT_hardcount_20_5max                    f_any4                 0.016             0.006       2.831
                                                  f_within2              0.004             0.015       0.262
wk13_HOU_PIT_huddle_5_1max                        f_any4                 0.006             0.014       0.426
                                                  f_within2              0.011             0.009       1.226
wk13_HOU_PIT_millionaire_25_150max                f_any4                 0.009             0.011       0.841
                                                  f_within2              0.009             0.011       0.886
wk13_HOU_PIT_minimax_.5_150max_50K                f_any4                 0.014             0.007       1.936
                                                  f_within2              0.012             0.008       1.516
wk13_HOU_PIT_minimax_.5_150max_6K                 f_any4                 0.011             0.009       1.203
                                                  f_within2              0.014             0.006       2.191
wk13_HOU_PIT_playaction_3_20max                   f_any4                 0.010             0.010       0.928
                                                  f_within2              0.009             0.011       0.805
wk13_HOU_PIT_spy_100_1max                         f_any4                 0.008             0.013       0.583
                                                  f_within2              0.011             0.011       1.009
wk13_HOU_PIT_wildcat_333_40max                    f_any4                 0.006             0.025       0.253
                                                  f_within2              0.006             0.024       0.269
wk14_MIN_NE_bubblescreen_15_1max_10K              f_any4                 0.006             0.024       0.231
                                                  f_within2              0.026             0.007       3.862
wk14_MIN_NE_bubblescreen_15_1max_20K              f_any4                 0.006             0.014       0.387
                                                  f_within2              0.020             0.002       8.485
wk14_MIN_NE_coverfour_4_5max                      f_any4                 0.003             0.020       0.142
                                                  f_within2              0.024             0.002      15.354
wk14_MIN_NE_fieldgeneral_444_30max                f_any4                 0.000             0.020       0.000
                                                  f_within2              0.013             0.009       1.367
wk14_MIN_NE_firstdown_1_20max                     f_any4                 0.001             0.021       0.069
                                                  f_within2              0.019             0.004       4.494
wk14_MIN_NE_fleaflicker_5_150max                  f_any4                 0.002             0.021       0.082
                                                  f_within2              0.015             0.008       1.770
wk14_MIN_NE_hardcount_20_5max                     f_any4                 0.000             0.023       0.000
                                                  f_within2              0.018             0.008       2.155
wk14_MIN_NE_huddle_5_1max                         f_any4                 0.002             0.017       0.134
                                                  f_within2              0.020             0.001      14.609
wk14_MIN_NE_millionaire_20_150max                 f_any4                 0.003             0.020       0.132
                                                  f_within2              0.013             0.010       1.342
wk14_MIN_NE_minimax_.5_150max                     f_any4                 0.002             0.020       0.099
                                                  f_within2              0.013             0.009       1.413
wk14_MIN_NE_playaction_3_20max                    f_any4                 0.003             0.019       0.159
                                                  f_within2              0.020             0.003       7.667
wk14_MIN_NE_spy_100_1max                          f_any4                 0.004             0.016       0.247
                                                  f_within2              0.019             0.005       3.874
wk14_MIN_NE_wildcat_333_5max                      f_any4                 0.008             0.012       0.700
                                                  f_within2              0.016             0.006       2.645
```