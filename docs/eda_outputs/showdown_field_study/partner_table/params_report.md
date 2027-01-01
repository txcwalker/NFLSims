# Phase 7d: production parameters and the copy-level correction

Parameters are learned on one game and applied to the other (slate-held-out), then fit on both for use.

## Held-out calibration (actual copies / corrected predicted copies; 1.00 = calibrated)

| tier | contests | mean ratio | worst ratio | top-decile ratio | bottom-decile ratio | Spearman |
|---|---|---|---|---|---|---|
| under_1500 | 10 | 1.02 | 1.35 | 0.75 | 0.41 | 0.45 |
| 1500_to_10000 | 9 | 1.01 | 1.55 | 0.79 | 7.66 | 0.50 |
| 10000_to_100000 | 8 | 1.07 | 1.63 | 0.90 | 4.47 | 0.66 |
| 100000_plus | 2 | 1.04 | 1.21 | 0.77 | 3.19 | 0.75 |

## Final parameters (both games)

| tier | contests | gamma | kappa |
|---|---|---|---|
| under_1500 | 10 | 1.34 | 1.93 |
| 1500_to_10000 | 9 | 1.22 | 1.94 |
| 10000_to_100000 | 8 | 1.14 | 1.47 |
| 100000_plus | 2 | 1.08 | 1.20 |

Written to `src/nfl_sim/models/showdown_field_v_0_1_0/params.json`.