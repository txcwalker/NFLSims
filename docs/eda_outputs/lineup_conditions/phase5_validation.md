# Phase 5 validation: lineup odds and 'what it needs' rules vs real contests

12 slates (weeks 1-8 have entry-level data), 69,982 real entries sampled (<= 6000 per slate, drawn at random from the contest's entries), 6,000 independent draws per slate. Projection input = salary regression (not ETR). Lineup 'win' = real score >= 0.915 x the slate's real hindsight optimum (top-1% line, Phase 0); 'field top 1%' = really in the top 1% of that contest by points.


## A. Calibration of the lineup-level odds

### P(reach the top-5% line (the rule target))
```
                      n  predicted  y_top5  y_field5
p_top5                                              
(-0.0001, 0.001]    521     0.0004  0.0038    0.0058
(0.001, 0.003]     1111     0.0022  0.0180    0.0153
(0.003, 0.01]     12462     0.0072  0.0334    0.0262
(0.01, 0.03]      46974     0.0190  0.0632    0.0543
(0.03, 0.08]       8914     0.0372  0.0827    0.0578
```
overall: predicted 0.0188; realised y_top5 0.0592, y_field5 0.0487

### P(reach the top-1% line)
```
                      n  predicted   y_win  y_field1
p_win                                               
(-0.0001, 0.001]  11758     0.0006  0.0059    0.0040
(0.001, 0.003]    25106     0.0021  0.0092    0.0072
(0.003, 0.01]     31936     0.0052  0.0185    0.0144
(0.01, 0.03]       1182     0.0121  0.0017    0.0000
```
overall: predicted 0.0034; realised y_win 0.0128, y_field1 0.0098

### P(reach the top-0.1% line)
```
                      n  predicted  y_top01  y_field01
p_top01                                               
(-0.0001, 0.001]  59188     0.0004   0.0019     0.0008
(0.001, 0.003]    10582     0.0016   0.0029     0.0004
(0.003, 0.01]       212     0.0035   0.0000     0.0000
```
overall: predicted 0.0006; realised y_top01 0.0021, y_field01 0.0007

### P(miss the cash line)
```
                 n  predicted  y_bust
p_bust                               
(0.6, 0.8]       5     0.7966  1.0000
(0.8, 0.95]  56919     0.9182  0.7844
(0.95, 1.0]  13058     0.9626  0.8892
```
overall: predicted 0.9265; realised y_bust 0.8040

## Ranking ability (AUC of the engine's probability for the real outcome)
```
p_top5   -> y_top5    AUC 0.614   (n positives 4143)
p_top5   -> y_field5  AUC 0.600   (n positives 3411)
p_win    -> y_win     AUC 0.617   (n positives 894)
p_win    -> y_field1  AUC 0.609   (n positives 688)
p_top01  -> y_top01   AUC 0.609   (n positives 145)
p_top01  -> y_field01 AUC 0.551   (n positives 49)
p_bust   -> y_bust    AUC 0.599   (n positives 56264)
```
Sanity: correlation between my recomputed lineup points and the contest's own points = 1.0000

### Per slate (mean over lineups)
```
                       pred_top5  real_top5  pred_win  real_win  pred_bust  real_bust
week slate                                                                           
1    showdown_DEN_KC      0.0192     0.0470    0.0034    0.0108     0.9238     0.8377
     showdown_NE_SEA      0.0127     0.0120    0.0020    0.0007     0.9438     0.9155
     showdown_SF_LA       0.0179     0.0093    0.0032    0.0003     0.9296     0.9473
2    showdown_BUF_DET     0.0222     0.0913    0.0042    0.0231     0.9163     0.7352
     showdown_IND_KC      0.0239     0.0950    0.0046    0.0224     0.9107     0.6700
     showdown_LAR_NYG     0.0183     0.0640    0.0033    0.0120     0.9275     0.8118
4    showdown_ATL_NO      0.0169     0.0350    0.0030    0.0052     0.9327     0.8460
     showdown_DET_CAR     0.0230     0.0495    0.0043    0.0097     0.9144     0.8217
     showdown_IND_WAS     0.0151     0.0349    0.0024    0.0017     0.9359     0.8337
5    showdown_TB_DAL      0.0187     0.0469    0.0035    0.0109     0.9288     0.8898
6    showdown_SEA_DEN     0.0182     0.0425    0.0033    0.0100     0.9300     0.8003
8    showdown_CAR_GB      0.0201     0.1862    0.0038    0.0479     0.9232     0.5412
```

## B. Do the rules hold on real lineups?

### STRONG-NIGHT (top-5% line) rules (711 lineups with at least one rule of 720; reliable-wins flag share 74%)
by whether ANY of the lineup's rules is satisfied by the real scores (1 = yes):
```
           n  realised  engine_base
any_sat                            
0        376    0.0080       0.0262
1        335    0.1224       0.0386
```
by whether the FIRST (strongest) rule is satisfied:
```
             n  realised  engine_base  engine_rule_precision
first_sat                                                   
0          523    0.0382       0.0300                 0.1627
1          188    0.1277       0.0378                 0.1655
```
split by lineup group (top = highest predicted P(win), random = random entries):
```
                  n  realised
group  any_sat               
random 0        223    0.0090
       1        127    0.0945
top    0        153    0.0065
       1        208    0.1394
```
### BUST rules (717 lineups with at least one rule of 720; reliable-wins flag share 74%)
by whether ANY of the lineup's rules is satisfied by the real scores (1 = yes):
```
           n  realised  engine_base
any_sat                            
0        418    0.7321       0.8840
1        299    0.9599       0.9109
```
by whether the FIRST (strongest) rule is satisfied:
```
             n  realised  engine_base  engine_rule_precision
first_sat                                                   
0          546    0.7747       0.8887                 0.9785
1          171    0.9942       0.9161                 0.9843
```
split by lineup group (top = highest predicted P(win), random = random entries):
```
                  n  realised
group  any_sat               
random 0        185    0.7405
       1        171    0.9825
top    0        233    0.7253
       1        128    0.9297
```