"""
build_conversion_gain_table.py -- empirical "how far did a converted 4th-down play go" table.

Inputs : data/interim/_fd_audit_pbp.parquet (real nflfastR 4th-down run/pass attempts, 2021-2025).
Outputs: src/nfl_sim/models/fourth_down_conversion_v_0_1_0/conversion_gains.json
Purpose: the engine used to assume every conversion lands exactly 1 yard past the sticks. Real
         conversions average ~6 yards past them (a long pass, a TD). The engine is a closed-form
         win-probability calculation, not a play simulator, so instead of simulating a play it
         evaluates the WP at N equally-likely landing spots drawn from this table (the quantile
         midpoints of the real extra-yards-beyond-the-marker distribution, per distance bucket).
         Two field groups because the goal line truncates gains: "open" (yardline_100 > 30) and
         "tight" (<= 30). Also stores the mean yards a FAILED attempt still gains (so the opponent
         takes over a bit further downfield than the line of scrimmage).
Rerun : only when seasons are added; commit the JSON.
"""
import json, numpy as np, pandas as pd

N_Q = 20          # landing spots per bucket (equal-probability quantile midpoints)
MIN_TIGHT = 40    # fewer tight-zone conversions than this in a bucket -> use the open table there
BUCKETS = [("1", 1, 1), ("2", 2, 2), ("3", 3, 3), ("4", 4, 4), ("5", 5, 5), ("6-7", 6, 7), ("8-10", 8, 10), ("11+", 11, 99)]
TIGHT_YL = 30

df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
g = df[(df.season >= 2021) & (df.down == 4) & df.play_type.isin(["run", "pass"]) & df.yardline_100.notna() & df.ydstogo.notna()].copy()
g = g[(g.fourth_down_converted.fillna(0) + g.fourth_down_failed.fillna(0)) > 0]
g["gain"] = g.yards_gained.fillna(0)
qs = (np.arange(N_Q) + 0.5) / N_Q
out = {"version": "V.0.1.0", "source": "nflfastR 2021-2025 4th-down run/pass attempts", "n_quantiles": N_Q, "tight_yardline_max": TIGHT_YL, "buckets": {}}
for name, lo, hi in BUCKETS:
    b = g[(g.ydstogo >= lo) & (g.ydstogo <= hi)]
    conv, fail = b[b.fourth_down_converted == 1], b[b.fourth_down_failed == 1]
    # extra yards beyond the marker; clip at 0 (a conversion by defensive penalty has gain < ydstogo)
    ex = (conv.gain - conv.ydstogo).clip(lower=0)
    open_ex = ex[conv.yardline_100 > TIGHT_YL]
    tight_ex = ex[conv.yardline_100 <= TIGHT_YL]
    entry = {"n_conv": int(len(conv)), "n_fail": int(len(fail)), "fail_gain_mean": round(float(fail.gain.clip(lower=0).mean()), 2),
             "open": [round(float(x), 1) for x in np.quantile(open_ex, qs)], "n_open": int(len(open_ex))}
    entry["tight"] = [round(float(x), 1) for x in np.quantile(tight_ex, qs)] if len(tight_ex) >= MIN_TIGHT else None
    entry["n_tight"] = int(len(tight_ex))
    out["buckets"][name] = entry
    print(f"{name:5s} conv={len(conv):4d} fail={len(fail):4d} mean extra open={open_ex.mean():5.2f} tight={tight_ex.mean() if len(tight_ex) else float('nan'):5.2f} fail_gain={entry['fail_gain_mean']}")
path = "src/nfl_sim/models/fourth_down_conversion_v_0_1_0/conversion_gains.json"
json.dump(out, open(path, "w"), indent=1)
print("wrote", path)
