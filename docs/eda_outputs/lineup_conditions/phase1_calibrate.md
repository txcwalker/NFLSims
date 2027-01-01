# Phase 1 calibration: ETR-anchored vs raw-history distributions, weeks 13-14 main slate

307 players with ETR proj >= 4 and a real stat line (QB 46, RB 79, WR 126, TE 56).

Real mean / ETR mean = 1.075; share of actual >= ETR ceiling 13.0%; share <= ETR floor 9.4%.

## raw
- PIT deciles (ideal 0.10 each): 0.06 0.08 0.12 0.07 0.10 0.10 0.11 0.12 0.13 0.11   KS distance 0.077
- P(<= ETR floor): model 16.1% vs observed 9.4%
- P(score >= t): model vs observed  10: 45.0% vs 51.5%;  15: 28.1% vs 30.6%;  20: 16.5% vs 18.9%;  25: 9.2% vs 10.7%;  30: 4.8% vs 4.6%
  - QB (n=46): P(>=20) model 33.5% vs 50.0%;  P(<=floor) model 15.9% vs 6.5%;  PIT mean 0.59
  - RB (n=79): P(>=20) model 20.1% vs 12.7%;  P(<=floor) model 17.7% vs 13.9%;  PIT mean 0.50
  - WR (n=126): P(>=20) model 12.7% vs 17.5%;  P(<=floor) model 15.9% vs 7.9%;  PIT mean 0.58
  - TE (n=56): P(>=20) model 6.2% vs 5.4%;  P(<=floor) model 14.6% vs 8.9%;  PIT mean 0.51
## power100
- PIT deciles (ideal 0.10 each): 0.05 0.06 0.03 0.07 0.06 0.07 0.12 0.18 0.24 0.12   KS distance 0.277
- P(<= ETR floor): model 36.6% vs observed 9.4%
- P(score >= t): model vs observed  10: 39.3% vs 51.5%;  15: 27.7% vs 30.6%;  20: 18.4% vs 18.9%;  25: 11.8% vs 10.7%;  30: 7.6% vs 4.6%
  - QB (n=46): P(>=20) model 32.0% vs 50.0%;  P(<=floor) model 14.6% vs 6.5%;  PIT mean 0.59
  - RB (n=79): P(>=20) model 21.8% vs 12.7%;  P(<=floor) model 34.6% vs 13.9%;  PIT mean 0.57
  - WR (n=126): P(>=20) model 15.2% vs 17.5%;  P(<=floor) model 38.3% vs 7.9%;  PIT mean 0.68
  - TE (n=56): P(>=20) model 9.2% vs 5.4%;  P(<=floor) model 53.5% vs 8.9%;  PIT mean 0.71
## tail50
- PIT deciles (ideal 0.10 each): 0.05 0.07 0.09 0.10 0.09 0.10 0.13 0.13 0.11 0.11   KS distance 0.100
- P(<= ETR floor): model 16.8% vs observed 9.4%
- P(score >= t): model vs observed  10: 44.6% vs 51.5%;  15: 28.6% vs 30.6%;  20: 17.2% vs 18.9%;  25: 9.8% vs 10.7%;  30: 5.2% vs 4.6%
  - QB (n=46): P(>=20) model 33.1% vs 50.0%;  P(<=floor) model 15.7% vs 6.5%;  PIT mean 0.59
  - RB (n=79): P(>=20) model 20.5% vs 12.7%;  P(<=floor) model 18.1% vs 13.9%;  PIT mean 0.50
  - WR (n=126): P(>=20) model 13.7% vs 17.5%;  P(<=floor) model 16.7% vs 7.9%;  PIT mean 0.59
  - TE (n=56): P(>=20) model 7.3% vs 5.4%;  P(<=floor) model 16.0% vs 8.9%;  PIT mean 0.53
## tail100
- PIT deciles (ideal 0.10 each): 0.06 0.06 0.08 0.10 0.10 0.10 0.14 0.14 0.11 0.11   KS distance 0.113
- P(<= ETR floor): model 17.5% vs observed 9.4%
- P(score >= t): model vs observed  10: 44.2% vs 51.5%;  15: 29.0% vs 30.6%;  20: 17.5% vs 18.9%;  25: 10.1% vs 10.7%;  30: 5.6% vs 4.6%
  - QB (n=46): P(>=20) model 32.6% vs 50.0%;  P(<=floor) model 15.4% vs 6.5%;  PIT mean 0.59
  - RB (n=79): P(>=20) model 20.6% vs 12.7%;  P(<=floor) model 18.5% vs 13.9%;  PIT mean 0.50
  - WR (n=126): P(>=20) model 14.3% vs 17.5%;  P(<=floor) model 17.7% vs 7.9%;  PIT mean 0.60
  - TE (n=56): P(>=20) model 8.0% vs 5.4%;  P(<=floor) model 17.5% vs 8.9%;  PIT mean 0.54
## Does ETR's ceiling/proj ratio carry dispersion information? (terciles of ceiling/proj)
```
                  n     cr  sd_ratio  mean_ratio  above_ceil
tercile                                                     
low ceil/proj   103  1.668     0.533       1.047       0.146
mid             102  1.954     0.750       1.154       0.127
high ceil/proj  102  2.273     1.027       1.124       0.118
```