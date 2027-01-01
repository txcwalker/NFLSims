# Phase 4: do the tipping curves match finished slates?

21 Showdown slates, 1079 listed player-slates. Each forecast = engine P(regret <= band | player's REAL score); outcome = whether the best lineup holding him in that slot, on REAL points, really was within that regret of the real optimum.
Projection input: leave-one-week-out salary regression (not ETR). Rows within a slate are strongly clustered; read the bins as indicative.

## Calibration by slot and band (all forecasts)

```
                       n  predicted  realised  brier  brier_base  skill
slot band                                                              
cpt  optimal        1079      0.025     0.019  0.013       0.019  0.311
     near-optimal   1079      0.041     0.042  0.022       0.040  0.441
     top 0.1% line  1079      0.066     0.073  0.032       0.068  0.535
     top 1% line    1079      0.139     0.168  0.058       0.140  0.586
     cash line      1079      0.923     0.977  0.025       0.023 -0.113
flex optimal        1079      0.112     0.111  0.057       0.099  0.422
     near-optimal   1079      0.185     0.171  0.059       0.142  0.587
     top 0.1% line  1079      0.291     0.258  0.086       0.191  0.551
     top 1% line    1079      0.686     0.629  0.166       0.233  0.289
     cash line      1079      1.000     1.000  0.000       0.000    NaN
```

### Same table, identical (position, salary, score) groups counted once (732 player-slates kept)
```
                      n  predicted  realised
slot band                                   
cpt  optimal        732      0.037     0.029
     near-optimal   732      0.060     0.061
     top 0.1% line  732      0.097     0.108
     top 1% line    732      0.204     0.232
     cash line      732      0.937     0.975
flex optimal        732      0.166     0.149
     near-optimal   732      0.258     0.238
     top 0.1% line  732      0.379     0.346
     top 1% line    732      0.750     0.697
     cash line      732      1.000     1.000
```

### CPT / optimal: predicted vs realised by probability bin
```
                   n  predicted  realised
pbin                                     
(-0.001, 0.05]  1004      0.001     0.002
(0.05, 0.15]      22      0.090     0.000
(0.15, 0.35]      24      0.240     0.208
(0.35, 0.65]      18      0.512     0.389
(0.65, 0.85]       8      0.740     0.500
(0.85, 0.95]       2      0.918     1.000
(0.95, 1.0]        1      0.967     1.000
```

### CPT / top 1% line: predicted vs realised by probability bin
```
                  n  predicted  realised
pbin                                    
(-0.001, 0.05]  822      0.003     0.029
(0.05, 0.15]     33      0.096     0.152
(0.15, 0.35]     46      0.242     0.304
(0.35, 0.65]     55      0.498     0.527
(0.65, 0.85]     55      0.752     0.782
(0.85, 0.95]     33      0.909     0.970
(0.95, 1.0]      35      0.985     0.971
```

### CPT / cash line: predicted vs realised by probability bin
```
                n  predicted  realised
pbin                                  
(0.05, 0.15]    1      0.120     1.000
(0.15, 0.35]    3      0.278     0.333
(0.35, 0.65]   20      0.527     0.700
(0.65, 0.85]   51      0.809     0.922
(0.85, 0.95]  560      0.898     0.977
(0.95, 1.0]   444      0.992     1.000
```

### FLEX / optimal: predicted vs realised by probability bin
```
                  n  predicted  realised
pbin                                    
(-0.001, 0.05]  834      0.002     0.020
(0.05, 0.15]     39      0.091     0.000
(0.15, 0.35]     54      0.248     0.222
(0.35, 0.65]     61      0.502     0.459
(0.65, 0.85]     64      0.750     0.641
(0.85, 0.95]     27      0.892     0.815
```

### FLEX / top 1% line: predicted vs realised by probability bin
```
                n  predicted  realised
pbin                                  
(0.05, 0.15]   10      0.125     0.000
(0.15, 0.35]   71      0.278     0.141
(0.35, 0.65]  398      0.507     0.470
(0.65, 0.85]  265      0.718     0.574
(0.85, 0.95]   63      0.899     0.968
(0.95, 1.0]   272      0.994     0.989
```

### FLEX / cash line: predicted vs realised by probability bin
```
                n  predicted  realised
pbin                                  
(0.95, 1.0]  1079        1.0       1.0
```

## By salary tier (band = top 1% line)

CPT
```
        n  predicted  realised
tier                          
<=2K  525      0.015     0.059
2-6K  349      0.154     0.149
6-9K  119      0.356     0.412
9K+    86      0.535     0.570
```
FLEX
```
        n  predicted  realised
tier                          
<=2K  525      0.622     0.560
2-6K  349      0.716     0.639
6-9K  119      0.746     0.723
9K+    86      0.871     0.884
```

## By position (band = top 1% line)

CPT
```
       n  predicted  realised
pos                          
DST   42      0.260     0.262
K     48      0.279     0.250
QB   139      0.170     0.201
RB   231      0.151     0.177
TE   230      0.088     0.126
WR   389      0.121     0.154
```
FLEX
```
       n  predicted  realised
pos                          
DST   42      0.904     0.905
K     48      0.908     0.875
QB   139      0.512     0.417
RB   231      0.704     0.662
TE   230      0.691     0.657
WR   389      0.684     0.609
```

## What the engine said about the REAL optimal lineup's players

- real optimal CPT: n=21, mean engine P(optimal | his score) = 0.49, median 0.51
- real optimal FLEX: n=120, mean engine P(optimal | his score) = 0.57, median 0.67

## 50% tipping points: share of players past the point who really were optimal / top-1%-line pieces

- CPT optimal: engine p>=0.5: n=22, realised 0.50 (predicted 0.69); engine p<0.5: n=1057, realised 0.01 (predicted 0.01)
- CPT top 1% line: engine p>=0.5: n=149, realised 0.84 (predicted 0.81); engine p<0.5: n=930, realised 0.06 (predicted 0.03)
- FLEX optimal: engine p>=0.5: n=120, realised 0.64 (predicted 0.74); engine p<0.5: n=959, realised 0.04 (predicted 0.03)
- FLEX top 1% line: engine p>=0.5: n=838, realised 0.73 (predicted 0.78); engine p<0.5: n=241, realised 0.29 (predicted 0.37)

## Slate-to-slate spread (FLEX, top 1% line): realised share varies 0.29 to 1.00 across slates (predicted 0.55 to 0.78); correlation 0.18
