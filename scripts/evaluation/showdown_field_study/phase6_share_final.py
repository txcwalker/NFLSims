"""Phase 6d: final share model (noisy-ownership + salary) -- saved artifact + within-contest ranking check (read-only).

Inputs : copy_table.parquet; functions from phase6_share_model.py / phase6_copy_model.py.
Outputs: docs/eda_outputs/showdown_field_study/copy_model/share_model_noisy_salary.json (xgboost booster, trained on ALL
         games with ownership error sd 0.25 baked in) + share_model_features.json (column order) + share_rank_check.md.
Purpose: (1) the artifact the optimizer's payout step would load later (NOT wired into anything yet); (2) the decision
         check: inside one contest, do lineups the model calls crowded really get lower shares? Out-of-fold, whole
         games held out, salary-known rows. Reports median within-contest Spearman and the actual share of the model's
         least- vs most-crowded quartile of lineups.
"""
import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from scipy import stats

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from phase6_copy_model import load, folds, noisy_ownership_features, OUTDIR, NFOLD, SEED  # noqa: E402
from phase6_share_model import features, fit, pr  # noqa: E402


def main():
    d = load()
    y = d["others"].values.astype(float)
    w = d["w"].values.astype(float)
    s = 1.0 / (y + 1.0)
    fold = folds(d)
    dn = noisy_ownership_features(d, 0.25, np.random.default_rng(SEED))
    X = features(dn, True)
    p = np.zeros(len(d))
    for f in range(NFOLD):
        tr, te = fold != f, fold == f
        p[te] = pr(fit(X[tr], s[tr], w[tr]), X[te])
        print("fold", f + 1, flush=True)
    sk = d["salary_known"].values == 1
    t = pd.DataFrame(dict(c=d["contest"].values, p=p, s=s, w=w, n=d["n_entries"].values))[sk]
    rho, q_lo, q_hi, sz = [], [], [], []
    for c, g in t.groupby("c"):
        if len(g) < 100 or g["s"].nunique() < 3:
            continue
        rho.append(stats.spearmanr(g["p"], g["s"]).statistic)
        lo, hi = g["p"].quantile(0.25), g["p"].quantile(0.75)
        a = g[g["p"] <= lo]; b = g[g["p"] >= hi]
        q_lo.append(np.average(a["s"], weights=a["w"])); q_hi.append(np.average(b["s"], weights=b["w"]))
        sz.append(g["n"].iloc[0])
    r = pd.DataFrame(dict(rho=rho, crowded_q=q_lo, unique_q=q_hi, n=sz))
    r["bucket"] = pd.cut(r["n"], [0, 1500, 5000, 25000, 1e9], labels=["<1.5K", "1.5-5K", "5-25K", ">25K"])
    by = r.groupby("bucket", observed=True).agg(contests=("rho", "size"), median_rho=("rho", "median"),
                                                actual_share_most_crowded_quartile=("crowded_q", "mean"),
                                                actual_share_least_crowded_quartile=("unique_q", "mean"))
    md = ["# Within-contest ranking check of the share model (noisy ownership + salary, out-of-fold)", "",
          f"{len(r)} contests with salary data. median Spearman(predicted share, actual share) = {np.median(rho):.3f}.", "",
          "Average ACTUAL share kept by the quartile of lineups the model calls most crowded vs least crowded, inside each contest:",
          "```", by.to_string(float_format=lambda x: f"{x:.3f}"), "```"]
    (OUTDIR / "share_rank_check.md").write_text("\n".join(md), encoding="utf-8")
    print("\n".join(md))
    b = fit(X, s, w)                                        # final model on everything
    b.save_model(str(OUTDIR / "share_model_noisy_salary.json"))
    json.dump(dict(columns=list(X.columns), objective="reg:logistic", target="1/K, K = entries holding the lineup incl. yours",
                   trained_on="33 games / 317 contests / 14.1M entries of 2026, ownership error sd 0.25 baked in, salary NaN allowed"),
              open(OUTDIR / "share_model_features.json", "w"), indent=1)


if __name__ == "__main__":
    main()
