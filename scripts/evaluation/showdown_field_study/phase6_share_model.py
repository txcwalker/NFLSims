"""Phase 6c: model the DUPE-ADJUSTED PRIZE SHARE directly, with salary, and under realistic ownership error (read-only).

Inputs : data/interim/showdown_field_study/copy_table.parquet (phase6_copy_table.py), copy_model_oof.npz (phase6_copy_model.py).
Outputs: docs/eda_outputs/showdown_field_study/copy_model/share_report.md, share_calibration.csv, share_importance.csv.
Why    : phase 6b predicted the NUMBER of other copies well in the mean but the Poisson formula (1-e^-L)/L for the share
         an entry keeps was far off (predicted 0.078 vs real 0.159): real fields are much more clustered than Poisson
         (negative-binomial alpha ~0.6), so the share must be modelled / calibrated directly. The target here is
         s = 1/K (K = entries holding the lineup, own entry included); the optimizer multiplies a lineup's prize by E[s].
Design : entry-weighted (weight = K), logistic-link gradient boosting, 5-fold with WHOLE GAMES held out. Compared with
         (a) Poisson from the 6b count model, (b) the same count model passed through a calibration curve (isotonic,
         fitted on other folds only), (c) boosting without salary. Salary features (leftover, captain salary, cheap-flex
         count...) are NaN for the ~40% of entries whose game folder has no pre-lock salary file; metrics are shown on
         the salary-known rows for a like-for-like comparison. Ownership error: the model is also trained AND scored on
         ownership multiplied by lognormal error (sd 0.25 = what ETR's ownership actually misses by, measured on weeks
         13-14 against the realised %Drafted) -- the realistic production setting.
Usage  : python scripts/evaluation/showdown_field_study/phase6_share_model.py
"""
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
import xgboost as xgb
from sklearn.isotonic import IsotonicRegression

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from phase6_copy_model import (load, design, folds, noisy_ownership_features, share_poisson, SALARY_FEATS, CACHE,  # noqa: E402
                               OUTDIR, NFOLD, SEED)


def sal_extra(d):
    """Extra salary-derived columns. Input: frame with left/cpt_salary/flex_*; output: DataFrame (NaN where salary unknown)."""
    e = pd.DataFrame(index=d.index)
    e["left"] = d["left"]
    e["left_lt100"] = (d["left"] < 100).astype(float).where(d["left"].notna())
    e["left_lt500"] = (d["left"] < 500).astype(float).where(d["left"].notna())
    e["cpt_salary"] = d["cpt_salary"]
    e["flex_cheap"] = d["flex_cheap"]
    e["flex_min_sal"] = d["flex_min_sal"]
    e["flex_max_sal"] = d["flex_max_sal"]
    e["flex_salary_sum"] = 50000 - d["left"] - d["cpt_salary"]
    return e


def features(d, with_salary):
    """Design matrix (contest + ownership + structure [+ salary]); NaN allowed (boosting handles it)."""
    X, _ = design(d, ["contest", "own", "struct"])
    if with_salary:
        X = pd.concat([X, sal_extra(d)], axis=1)
    return X


def fit(X, s, w, rounds=220):
    p = dict(objective="reg:logistic", tree_method="hist", max_depth=7, eta=0.08, subsample=0.8, colsample_bytree=0.8,
             min_child_weight=300, reg_lambda=5.0, seed=SEED, nthread=8)
    return xgb.train(p, xgb.DMatrix(X.values, label=s, weight=w), rounds)


def pr(b, X):
    return b.predict(xgb.DMatrix(X.values))


def metrics(s, p, w):
    """Entry-weighted RMSE/R2 of the share, plus the mean (a bias check)."""
    err = p - s
    rmse = float(np.sqrt(np.average(err ** 2, weights=w)))
    var = float(np.average((s - np.average(s, weights=w)) ** 2, weights=w))
    return dict(rmse=rmse, r2=1 - rmse ** 2 / var, mean_pred=float(np.average(p, weights=w)), mean_actual=float(np.average(s, weights=w)))


def decile(s, p, w, bins=10):
    o = np.argsort(p)
    b = np.minimum((np.cumsum(w[o]) / w.sum() * bins).astype(int), bins - 1)
    rows = []
    for k in range(bins):
        m = o[b == k]
        rows.append(dict(bin=k + 1, pred_share=np.average(p[m], weights=w[m]), actual_share=np.average(s[m], weights=w[m])))
    return pd.DataFrame(rows)


def contest_bias(d, s, p, w):
    """sd across contests of log(actual mean share / predicted mean share): how far off a whole contest's dupe level is."""
    t = pd.DataFrame(dict(c=d["contest"].values, a=s * w, p=p * w, w=w)).groupby("c").sum()
    return float(np.log(t["a"] / t["p"]).std())


def fm(d, **kw):
    return d.to_string(float_format=lambda x: f"{x:.3f}", **kw)


def main():
    t0 = time.time()
    d = load()
    y = d["others"].values.astype(float)
    w = d["w"].values.astype(float)
    s = 1.0 / (y + 1.0)
    fold = folds(d)
    sk = d["salary_known"].values == 1
    z = np.load(CACHE / "copy_model_oof.npz")
    lam = z["C + structure"]

    # noisy-ownership copy of the frame (sd 0.25 = measured ETR miss), same noise for train and score
    dn = noisy_ownership_features(d, 0.25, np.random.default_rng(SEED))

    X1, X2 = features(d, False), features(d, True)
    N1, N2 = features(dn, False), features(dn, True)
    P = {k: np.zeros(len(d)) for k in ["poisson(6b)", "count->isotonic", "boost no salary", "boost + salary",
                                      "noisy: boost no salary", "noisy: boost + salary"]}
    imp = None
    for f in range(NFOLD):
        tr, te = fold != f, fold == f
        P["poisson(6b)"][te] = share_poisson(lam[te])
        # isotonic calibration of the 6b count prediction, fitted on the other folds' out-of-fold predictions
        iso = IsotonicRegression(out_of_bounds="clip", increasing=False)
        iso.fit(np.log(np.clip(lam[tr], 1e-6, None)), s[tr], sample_weight=w[tr])
        P["count->isotonic"][te] = iso.predict(np.log(np.clip(lam[te], 1e-6, None)))
        for name, X in (("boost no salary", X1), ("boost + salary", X2), ("noisy: boost no salary", N1), ("noisy: boost + salary", N2)):
            b = fit(X[tr], s[tr], w[tr])
            P[name][te] = pr(b, X[te])
            if name == "boost + salary" and imp is None:
                imp = pd.Series(b.get_score(importance_type="total_gain")).sort_values(ascending=False)
                imp.index = [X2.columns[int(i[1:])] for i in imp.index]
        print(f"  fold {f + 1}/{NFOLD} ({time.time() - t0:.0f}s)", flush=True)

    rows = []
    for name, p in P.items():
        for scope, m in (("all rows", np.ones(len(d), bool)), ("salary-known rows", sk)):
            r = metrics(s[m], p[m], w[m])
            r.update(model=name, scope=scope, contest_bias_sd=contest_bias(d[m], s[m], p[m], w[m]))
            rows.append(r)
    comp = pd.DataFrame(rows).set_index(["scope", "model"])

    cal = {n: decile(s[sk], P[n][sk], w[sk]) for n in ("boost + salary", "noisy: boost + salary", "count->isotonic")}
    pd.concat(cal, names=["model"]).to_csv(OUTDIR / "share_calibration.csv")
    imp.to_csv(OUTDIR / "share_importance.csv", header=["total_gain"])

    d["share"], d["p_best"], d["p_noisy"] = s, P["boost + salary"], P["noisy: boost + salary"]
    d["sz"] = pd.cut(d["n_entries"], [0, 1500, 5000, 25000, 1e9], labels=["<1.5K", "1.5-5K", "5-25K", ">25K"])
    d["capb"] = pd.cut(d["cap"], [0, 1, 5, 29, 1e9], labels=["1", "2-5", "6-29", "30+"])
    sub = d[sk]
    seg = sub.groupby(["sz", "capb"], observed=True).apply(lambda g: pd.Series(dict(
        entries=g["w"].sum(), actual=np.average(g["share"], weights=g["w"]), clean=np.average(g["p_best"], weights=g["w"]),
        noisy=np.average(g["p_noisy"], weights=g["w"])))).reset_index()

    # what the share model says about the "free" decisions: effect of salary leftover on the share (clean model)
    bins = pd.cut(sub["left"], [-1, 100, 500, 1500, 3000, 6000, 1e9], labels=["<100", "100-500", "0.5-1.5K", "1.5-3K", "3-6K", ">6K"])
    byleft = sub.groupby(bins, observed=True).apply(lambda g: pd.Series(dict(
        entries=g["w"].sum(), actual=np.average(g["share"], weights=g["w"]), pred=np.average(g["p_best"], weights=g["w"])))).reset_index()

    md = ["# Showdown dupe-adjusted share model (phase 6c)", "",
          "share = 1 / (entries holding the lineup, yours included); what an entry keeps of a prize on average. Entry-weighted, "
          f"{NFOLD}-fold with whole games held out. `noisy` = ownership multiplied by lognormal error sd 0.25 in BOTH training and scoring "
          "(measured ETR ownership miss on weeks 13-14: sd 0.22-0.29 on players above 1%).", "",
          "## 1. Accuracy of the share prediction", "rmse lower is better, r2 vs predicting the mean; contest_bias_sd = how far off a whole contest's average share is (log scale).",
          "```", fm(comp[["rmse", "r2", "mean_pred", "mean_actual", "contest_bias_sd"]]), "```", "",
          "## 2. Calibration by predicted-share decile (salary-known rows)", "```"]
    for n, c in cal.items():
        md += [n, fm(c.set_index("bin")), ""]
    md += ["```", "## 3. By field size and cap (salary-known rows): actual vs clean vs noisy-ownership prediction", "```",
           fm(seg.set_index(["sz", "capb"])), "```", "",
           "## 4. Salary leftover: average share by leftover (salary-known rows)", "```", fm(byleft.set_index("left")), "```", "",
           "## 5. What drives the share model (total gain, top 15)", "```", fm(imp.head(15).to_frame("total_gain")), "```", ""]
    (OUTDIR / "share_report.md").write_text("\n".join(md), encoding="utf-8")
    print("\n".join(md))
    print(f"done {time.time() - t0:.0f}s")


if __name__ == "__main__":
    main()
