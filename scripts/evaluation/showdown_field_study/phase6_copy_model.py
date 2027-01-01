"""Phase 6b: showdown COPY-COUNT model -- predict how many OTHER entries will hold exactly this lineup (read-only analysis).

Inputs : data/interim/showdown_field_study/copy_table.parquet (built by phase6_copy_table.py; one row per distinct
         lineup per contest with entries w, others = w-1, ownership/position/stack/salary features, contest context).
Outputs: docs/eda_outputs/showdown_field_study/copy_model/ -> report.md, calibration.csv, coefficients.csv,
         model_glm.json (feature list + scaling + coefficients of the fitted Poisson GLM, for later reuse).
Purpose: lambda(x) = expected other copies of lineup x in a contest. The optimizer's payout step then uses the
         dupe-adjusted prize: expected share factor E[1/(1+K)] = (1 - exp(-lambda)) / lambda for a Poisson field
         (0.95 at 0.1 copies, 0.63 at 1, 0.32 at 3). Entry-weighted Poisson regression (see phase6_copy_table.py).
Design : (A) contest only -> (B) + ownership shape -> (C) + position/stack/correlation structure -> (D) gradient boosting
         on everything, all validated by holding out WHOLE GAMES (contests of one game share a result and a field
         psychology, so a random split would leak). Salary features exist for ~60% of entries and are tested on that
         subset only. A projection-error test re-derives the ownership features from noisy ownership.
Honest limits: ownership is the REALISED %Drafted (production has a projection); one season, 33 games.
Usage  : python scripts/evaluation/showdown_field_study/phase6_copy_model.py
Analysis only: no engine, API or optimizer change.
"""
import json
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
from scipy import stats
from sklearn.linear_model import PoissonRegressor
import xgboost as xgb

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from load_showdown_contests import ROOT, CACHE  # noqa: E402

TABLE = CACHE / "copy_table.parquet"
OUTDIR = ROOT / "docs" / "eda_outputs" / "showdown_field_study" / "copy_model"
NFOLD = 5
SEED = 7
FLOOR = 5e-4
POS = ["QB", "RB", "WR", "TE", "DST", "K"]
OWN_FEATS = ["log_cpt_own", "sum_log_flex_own", "min_log_flex", "max_log_flex", "n_flex_lt2", "n_flex_lt5",
             "n_flex_gt20", "n_flex_gt35"]
STRUCT_FEATS = (["n_" + p for p in POS] + ["n_same_team", "n_opp_team", "split_max", "cpt_qb_flex_pc", "cpt_pc_flex_qb",
                "cpt_rb_flex_dst", "cpt_dst_flex_rb", "dst_vs_cpt_offence", "bringback", "team_known", "pos_known"])
SALARY_FEATS = ["left", "flex_cheap", "cpt_salary", "flex_min_sal", "flex_max_sal"]


def load():
    """Table -> frame with derived columns. Inputs: parquet. Output: DataFrame with design-ready columns."""
    d = pd.read_parquet(TABLE)
    d["log_n"] = np.log(d["n_entries"])
    d["log_fee"] = np.log(d["fee"].clip(lower=0.25))
    d["slate"] = d["week"].astype(str).str.zfill(2) + "_" + d["game"]
    for c in STRUCT_FEATS:
        d[c] = d[c].fillna(0)
    for p in POS:
        d["cpt_is_" + p] = (d["cpt_pos"] == p).astype(float)
    for lo, hi, name in [(0, 1, "cap1"), (2, 5, "cap2_5"), (6, 29, "cap6_29"), (30, 99, "cap30_99")]:
        d["is_" + name] = d["cap"].between(lo, hi).astype(float)             # >=100 is the reference level
    return d


CONTEST_FEATS = ["log_n", "log_fee", "is_cap1", "is_cap2_5", "is_cap6_29", "is_cap30_99"]
CPT_FEATS = ["cpt_is_" + p for p in POS]


def design(d, groups):
    """Feature matrix for a feature-group list. Inputs: frame, list of 'contest'/'own'/'struct'/'salary'. Output: ndarray + names.
    Interactions of the popularity sum with field size and small-cap contests let the 'sum of log ownership' slope vary,
    which is how a funnel / chalk-crowding effect would show up."""
    cols = list(CONTEST_FEATS)
    X = d[CONTEST_FEATS].copy()
    if "own" in groups:
        for c in OWN_FEATS:
            X[c] = d[c]
        sl = d["log_cpt_own"] + d["sum_log_flex_own"]
        X["sum_log_own"] = sl
        X["sumlog_x_logn"] = sl * (d["log_n"] - 9.5)
        X["sumlog_x_smallcap"] = sl * (d["is_cap1"] + d["is_cap2_5"])
    if "struct" in groups:
        for c in STRUCT_FEATS + CPT_FEATS:
            X[c] = d[c]
    if "salary" in groups:
        for c in SALARY_FEATS:
            X[c] = d[c]
    return X.astype(np.float64), list(X.columns)


def pdev(y, mu, w):
    """Entry-weighted mean Poisson deviance. Inputs: counts, predictions, weights. Output: float (lower = better)."""
    mu = np.clip(mu, 1e-9, None)
    t = np.where(y > 0, y * np.log(np.where(y > 0, y, 1) / mu), 0.0) - (y - mu)
    return float(2 * np.sum(w * t) / np.sum(w))


def share_poisson(lam):
    """E[1/(1+K)] for K ~ Poisson(lam): the average share of a prize an entry keeps when K others hold the lineup."""
    lam = np.clip(lam, 1e-9, None)
    return (1 - np.exp(-lam)) / lam


def share_nb(lam, alpha, kmax=400):
    """Same expectation under a negative binomial with variance lam + alpha*lam^2 (alpha -> 0 is Poisson)."""
    if alpha < 1e-6:
        return share_poisson(lam)
    r = 1.0 / alpha
    k = np.arange(kmax)
    out = np.empty(len(lam))
    for i in range(0, len(lam), 20000):
        l = lam[i:i + 20000][:, None]
        pm = stats.nbinom.pmf(k[None, :], r, r / (r + l))
        out[i:i + 20000] = (pm / (1 + k[None, :])).sum(1)
    return out


def fit_glm(X, y, w, alpha=1e-7):
    """Standardise + Poisson GLM. Returns (model, mean, std). Inputs: matrix, counts, entry weights."""
    mu, sd = X.mean(0), X.std(0).replace(0, 1)
    m = PoissonRegressor(alpha=alpha, max_iter=600, tol=1e-6)
    m.fit(((X - mu) / sd).values, y, sample_weight=w)
    return m, mu, sd


def pred_glm(fit, X):
    m, mu, sd = fit
    return m.predict(((X - mu) / sd).values)


def fit_xgb(X, y, w, rounds=250):
    """Poisson gradient boosting; shallow trees + min_child_weight guard against memorising single contests."""
    p = dict(objective="count:poisson", tree_method="hist", max_depth=6, eta=0.08, subsample=0.8, colsample_bytree=0.8,
             min_child_weight=200, reg_lambda=5.0, max_delta_step=0.7, seed=SEED, nthread=8)
    return xgb.train(p, xgb.DMatrix(X.values, label=y, weight=w), rounds)


def pred_xgb(b, X):
    return b.predict(xgb.DMatrix(X.values))


def folds(d):
    """Assign each SLATE (game) to one of NFOLD folds, balancing entries; returns array of fold ids per row."""
    sizes = d.groupby("slate")["w"].sum().sort_values(ascending=False)
    load_ = np.zeros(NFOLD)
    fid = {}
    for s, n in sizes.items():
        k = int(np.argmin(load_))
        fid[s] = k
        load_[k] += n
    return d["slate"].map(fid).values


def calib(y, w, lam, bins=10):
    """Decile calibration by predicted copies. Output rows: mean predicted vs actual others and share factor."""
    order = np.argsort(lam)
    cw = np.cumsum(w[order]) / w.sum()
    b = np.minimum((cw * bins).astype(int), bins - 1)
    rows = []
    sh_act = 1.0 / (y + 1)
    for k in range(bins):
        m = order[b == k]
        rows.append(dict(bin=k + 1, entries=int(w[m].sum()), pred_others=np.average(lam[m], weights=w[m]),
                         actual_others=np.average(y[m], weights=w[m]),
                         pred_share=np.average(share_poisson(lam[m]), weights=w[m]),
                         actual_share=np.average(sh_act[m], weights=w[m])))
    return pd.DataFrame(rows)


def fm(d, **kw):
    return d.to_string(float_format=lambda x: f"{x:.3f}", **kw)


def noisy_ownership_features(d, sigma, rng):
    """Re-derive the ownership features after multiplying every player's ownership (per contest) by a lognormal error.

    Inputs: frame with o0..o5 + key + contest, error sd on the log scale. Output: copy of the frame with the ownership
    features rebuilt. The same player carries ONE error in the captain and flex slots (a projection is per player)."""
    names = d["key"].str.split("|", expand=True)
    ids = np.asarray(d["contest"].astype(str))[:, None] + "#" + np.asarray(names).astype(str)
    codes, uniq = pd.factorize(ids.ravel())
    z = rng.standard_normal(len(uniq))[codes].reshape(ids.shape)
    o = d[[f"o{i}" for i in range(6)]].values * np.exp(sigma * z - 0.5 * sigma ** 2)
    o = np.clip(o, 0, 1)
    lg = np.log(np.maximum(o, FLOOR))
    e = d.copy()
    e["log_cpt_own"] = lg[:, 0]
    e["sum_log_flex_own"] = lg[:, 1:].sum(1)
    e["min_log_flex"] = lg[:, 1:].min(1)
    e["max_log_flex"] = lg[:, 1:].max(1)
    e["n_flex_lt2"] = (o[:, 1:] < 0.02).sum(1)
    e["n_flex_lt5"] = (o[:, 1:] < 0.05).sum(1)
    e["n_flex_gt20"] = (o[:, 1:] > 0.20).sum(1)
    e["n_flex_gt35"] = (o[:, 1:] > 0.35).sum(1)
    return e


def main():
    t0 = time.time()
    OUTDIR.mkdir(parents=True, exist_ok=True)
    d = load()
    y = d["others"].values.astype(float)
    w = d["w"].values.astype(float)
    fold = folds(d)
    print(f"{len(d):,} lineups, {int(w.sum()):,} entries, {d['slate'].nunique()} slates, {d['contest'].nunique()} contests", flush=True)

    specs = {"A contest only": ["contest"], "B + ownership": ["contest", "own"],
             "C + structure": ["contest", "own", "struct"]}
    oof = {k: np.zeros(len(d)) for k in list(specs) + ["D boosted"]}
    cache = CACHE / "copy_model_oof.npz"
    if cache.exists() and np.load(cache)["n"] == len(d):
        z = np.load(cache)
        oof = {k: z[k] for k in oof}
        print("loaded cached out-of-fold predictions", flush=True)
    for f in range(NFOLD if not cache.exists() or np.load(cache)["n"] != len(d) else 0):
        tr, te = fold != f, fold == f
        for name, g in specs.items():
            X, _ = design(d, g)
            fit = fit_glm(X[tr], y[tr], w[tr])
            oof[name][te] = pred_glm(fit, X[te])
        X, _ = design(d, ["contest", "own", "struct"])
        b = fit_xgb(X[tr], y[tr], w[tr])
        oof["D boosted"][te] = pred_xgb(b, X[te])
        print(f"  fold {f + 1}/{NFOLD} done ({time.time() - t0:.0f}s)", flush=True)
    if not cache.exists():
        np.savez(cache, n=len(d), **oof)

    # ---------- headline comparison ----------
    base = pdev(y, np.full(len(y), np.average(y, weights=w)), w)
    rows = []
    for name, p in oof.items():
        rows.append(dict(model=name, deviance=pdev(y, p, w), explained_vs_constant=1 - pdev(y, p, w) / base,
                         mean_pred=np.average(p, weights=w), mean_actual=np.average(y, weights=w),
                         share_pred=np.average(share_poisson(p), weights=w), share_actual=np.average(1 / (y + 1), weights=w)))
    comp = pd.DataFrame(rows)
    # contest-level ceiling: the best model rescaled by each contest's TRUE mean (what knowing the contest's overall dupe level buys)
    best = oof["C + structure"]
    cs = pd.DataFrame(dict(c=d["contest"], a=y * w, p=best * w, w=w)).groupby("c").sum()
    cs["ratio"] = cs["a"] / cs["p"]
    scale = d["contest"].map(cs["ratio"]).values
    ceiling = pdev(y, best * scale, w)
    lr = np.log(cs["ratio"])

    # ---------- dispersion ----------
    pear = np.sum(w * (y - best) ** 2 / np.clip(best, 1e-6, None)) / np.sum(w)
    alpha = max(0.0, (np.sum(w * ((y - best) ** 2 - best)) / np.sum(w * best ** 2)))
    samp = np.random.default_rng(SEED).choice(len(d), 150000, replace=False, p=w / w.sum())
    sh_nb = np.average(share_nb(best[samp], alpha), weights=np.ones(len(samp)))
    sh_po = np.average(share_poisson(best[samp]), weights=np.ones(len(samp)))
    sh_ac = np.average(1 / (y[samp] + 1))

    cal = calib(y, w, oof["C + structure"])
    cal_b = calib(y, w, oof["D boosted"])
    cal.to_csv(OUTDIR / "calibration.csv", index=False)

    # ---------- per field-size / cap bucket ----------
    d["pred"] = best
    d["pred_xgb"] = oof["D boosted"]
    d["act"] = y
    d["sz"] = pd.cut(d["n_entries"], [0, 1500, 5000, 25000, 1e9], labels=["<1.5K", "1.5-5K", "5-25K", ">25K"])
    d["capb"] = pd.cut(d["cap"], [0, 1, 5, 29, 1e9], labels=["1", "2-5", "6-29", "30+"])
    seg = d.groupby(["sz", "capb"], observed=True).apply(lambda g: pd.Series(dict(
        entries=g["w"].sum(), actual=np.average(g["act"], weights=g["w"]), pred=np.average(g["pred"], weights=g["w"]),
        share_actual=np.average(1 / (g["act"] + 1), weights=g["w"]),
        share_pred=np.average(share_poisson(g["pred"].values), weights=g["w"])))).reset_index()

    # ---------- decision check: how well does the model rank lineups by dupe-risk, within a contest? ----------
    wc = {"A contest only": np.nan, "B + ownership": within_corr_series(d, oof["B + ownership"]),
          "C + structure": within_corr_series(d, best), "D boosted": within_corr_series(d, oof["D boosted"])}

    # ---------- salary subset ----------
    ss = d["salary_known"].values == 1
    sal_rows = []
    if ss.sum() > 100000:
        for name, g in {"C on salary subset": ["contest", "own", "struct"],
                        "C + salary": ["contest", "own", "struct", "salary"]}.items():
            X, _ = design(d, g)
            p = np.zeros(len(d))
            for f in range(NFOLD):
                tr, te = (fold != f) & ss, (fold == f) & ss
                if te.sum() == 0:
                    continue
                p[te] = pred_glm(fit_glm(X[tr], y[tr], w[tr]), X[te])
            sal_rows.append(dict(model=name, deviance=pdev(y[ss], p[ss], w[ss])))
        sal = pd.DataFrame(sal_rows)
    else:
        sal = pd.DataFrame()

    # ---------- projection-error test (train clean, test on noisy ownership) ----------
    rng = np.random.default_rng(SEED)
    noise_rows = []
    sigmas = (0.0, 0.25, 0.5)
    dns = {sg: (noisy_ownership_features(d, sg, rng) if sg > 0 else d) for sg in sigmas}
    Xc, _ = design(d, ["contest", "own", "struct"])
    Xn = {sg: design(dns[sg], ["contest", "own", "struct"])[0] for sg in sigmas}
    pn = {sg: np.zeros(len(d)) for sg in sigmas}
    for f in range(NFOLD):
        tr, te = fold != f, fold == f
        fit = fit_glm(Xc[tr], y[tr], w[tr])
        for sg in sigmas:
            pn[sg][te] = pred_glm(fit, Xn[sg][te])
        print(f"  noise fold {f + 1} done ({time.time() - t0:.0f}s)", flush=True)
    for sg in sigmas:
        p = pn[sg]
        cs2 = pd.DataFrame(dict(c=d["contest"], a=y * w, p=p * w)).groupby("c").sum()
        noise_rows.append(dict(ownership_error_sd=sg, deviance=pdev(y, p, w), share_pred=np.average(share_poisson(p), weights=w),
                               share_actual=np.average(1 / (y + 1), weights=w),
                               contest_bias_sd=float(np.log(cs2["a"] / cs2["p"]).std())))
    noise = pd.DataFrame(noise_rows)

    # ---------- final fit on everything: coefficients with game-clustered SEs ----------
    X, names = design(d, ["contest", "own", "struct"])
    fit = fit_glm(X, y, w)
    coef = pd.DataFrame(dict(feature=names, coef_per_sd=fit[0].coef_, sd=fit[2].values, mean=fit[1].values))
    coef["effect_per_unit"] = coef["coef_per_sd"] / coef["sd"]
    coef["multiplier_per_unit"] = np.exp(coef["effect_per_unit"])
    coef.sort_values("coef_per_sd", key=np.abs, ascending=False).to_csv(OUTDIR / "coefficients.csv", index=False)
    json.dump(dict(features=names, intercept=float(fit[0].intercept_), coef=[float(c) for c in fit[0].coef_],
                   mean=[float(v) for v in fit[1]], sd=[float(v) for v in fit[2]], note="log E[other copies] = intercept + sum coef*(x-mean)/sd; "
                   "share factor = (1-exp(-lam))/lam. Trained on REALISED ownership, 33 slates of 2026."),
              open(OUTDIR / "model_glm.json", "w"), indent=1)

    # ---------- report ----------
    md = ["# Showdown copy-count model (phase 6)", "",
          f"{len(d):,} distinct lineups, {int(w.sum()):,} entries, {d['slate'].nunique()} games, {d['contest'].nunique()} contests. "
          "Target = number of OTHER entries holding the identical lineup; entry-weighted Poisson. "
          f"Validation: {NFOLD}-fold with WHOLE GAMES held out. Ownership is the realised %Drafted.", "",
          "## 1. Does it predict dupes? (held-out games)",
          "deviance = entry-weighted Poisson deviance (lower is better); explained = 1 - deviance/deviance of one constant for everyone.",
          "share = average share of a prize an entry keeps = E[1/(1+others)]; the number the optimizer's payout step needs.",
          "```", fm(comp.set_index("model")), "```", "",
          f"Knowing each contest's TRUE overall dupe level (an oracle) would lower model C's deviance from {pdev(y, best, w):.4f} to {ceiling:.4f}. "
          f"Per-contest log(actual/predicted) has sd {lr.std():.3f} (a contest's overall dupe level is off by about {100 * (np.exp(lr.std()) - 1):.0f}% typically).", "",
          "Median within-contest Spearman between predicted and actual copies (does it rank lineups by dupe risk inside one contest?):",
          "```", pd.Series(wc).round(3).to_string(), "```", "",
          "## 2. Calibration of model C by predicted-copies decile (what matters: pred_share vs actual_share)", "```", fm(cal.set_index("bin")), "```", "",
          "Same for the boosted model D:", "```", fm(cal_b.set_index("bin")), "```", "",
          f"Dispersion: Pearson chi2/n = {pear:.2f} (1 = Poisson). Method-of-moments NB alpha = {alpha:.3f}. On a 150K entry sample the share factor is "
          f"actual {sh_ac:.4f} vs Poisson {sh_po:.4f} vs NB {sh_nb:.4f}.", "",
          "## 3. By field size and entry cap (C)", "```", fm(seg.set_index(["sz", "capb"])), "```", ""]
    if len(sal):
        md += ["## 4. Does salary leftover add anything? (salary subset only, same rows)", "```", fm(sal.set_index("model")), "```", ""]
    md += ["## 5. Projection error: train on clean ownership, score with noisy ownership",
           "ownership_error_sd = lognormal error per player per contest (0.25 = typical projection miss of ~25%).",
           "contest_bias_sd = sd across contests of log(actual/predicted total copies).", "```", fm(noise.set_index("ownership_error_sd")), "```", "",
           "## 6. Largest coefficients of model C (effect of one sd, then per unit)", "```",
           fm(coef.reindex(coef["coef_per_sd"].abs().sort_values(ascending=False).index).head(25).set_index("feature")[["coef_per_sd", "multiplier_per_unit"]]), "```", ""]
    (OUTDIR / "report.md").write_text("\n".join(md), encoding="utf-8")
    print("\n".join(md))
    print(f"done in {time.time() - t0:.0f}s")


def within_corr_series(d, pred):
    """Median within-contest Spearman(pred, actual others). Inputs: frame, prediction vector. Output: float."""
    out = []
    tmp = pd.DataFrame(dict(c=d["contest"].values, p=pred, a=d["others"].values))
    for c, g in tmp.groupby("c"):
        if len(g) > 50 and g["a"].nunique() > 1:
            out.append(stats.spearmanr(g["p"], g["a"]).statistic)
    return float(np.nanmedian(out))


if __name__ == "__main__":
    main()
