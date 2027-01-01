"""Phase 7b: partner tables + a test of "how sharp is the field?" on the two slates that have ETR projections.

Inputs : data/etr/week 13/showdown_DAL_SEA and data/etr/week 14/TNF (MIN@NE) ETR files (projection, salary, ownership),
         the 36 real standings CSVs of those two games (every entry's lineup).
Outputs: docs/eda_outputs/showdown_field_study/partner_table/{report.md, contests.csv, partners_*.csv, coverage.csv}
         and a resumable fit cache data/interim/showdown_field_study/phase7_fits.pkl (gitignored).
Purpose: (1) Fit the field model of phase7_field_model.py to each real contest and check, on HELD-OUT entries, which
         ingredient predicts what people actually build: ownership only / + structure (salary used, team split,
         QB-kicker-DST pairings) / + projection. (2) Production test: build the field from ETR ownership alone, with
         structure parameters learned on the OTHER game's same contest, and see how well it predicts the real partner
         frequencies and copy counts. (3) Sharpness: how much of each field sits in the top-N lineups by projection,
         compared with what ownership + structure alone would put there. (4) Print the partner tables Cam asked for
         (Jefferson captain -> Cousins -> kicker; Smith-Njigba captain).
Usage  : python scripts/evaluation/showdown_field_study/phase7_partner_table.py   (about 30-45 minutes, resumable)
"""
import pickle
import re
import sys
import time
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.stats import spearmanr

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from load_showdown_contests import load_contest, BASE, CACHE, ROOT  # noqa: E402
from phase7_field_model import (FEATURES, load_pool, enumerate_universe, lineup_features, real_counts,  # noqa: E402
                                fit_maxent, probs_from_params, marginal_fit, partner_table)

OUTDIR = ROOT / "docs" / "eda_outputs" / "showdown_field_study" / "partner_table"
FITS = CACHE / "phase7_fits.pkl"
SLATES = {
    "13_DAL_SEA": ("week_13", "showdown_DAL_SEA", ROOT / "data/etr/week 13/showdown_DAL_SEA/DK NFL Showdown Projections.csv"),
    "14_MIN_NE": ("week_14", "showdown_MIN_NE", ROOT / "data/etr/week 14/TNF/DK NFL Showdown Projections.csv"),
}
STRUCT = np.array([f != "proj" for f in FEATURES])
ALL = np.ones(len(FEATURES), bool)
NONE = np.zeros(len(FEATURES), bool)
RIDGE = 0.02
MAXIT = 300
TOPN = (10, 100, 1000, 10000)


def family(stem):
    """Contest family key shared across weeks (letters only; fixes the 'coevrfour' file typo)."""
    f = re.sub(r"[^a-z]", "", stem.lower().replace("max", ""))
    return {"coevrfour": "coverfour"}.get(f, f)


def split_entries(en, seed=7):
    """Random 50/50 split of a contest's entries (fit half A, score half B). Inputs: entries. Output: (A, B)."""
    m = np.random.default_rng(seed).random(len(en)) < 0.5
    return en[m], en[~m]


def cond_matrix(U, counts):
    """R[c, i] = number of entries with captain c holding player i in FLEX. Inputs: universe, counts per lineup.
    Output: (R n x n, cap_counts n). Purpose: real or model partner frequencies for every captain at once."""
    n = U["n"]
    R = np.zeros((n, n))
    for j in range(5):
        R += np.bincount(U["cpt"].astype(np.int64) * n + U["flex"][:, j], weights=counts, minlength=n * n).reshape(n, n)
    return R, np.bincount(U["cpt"], weights=counts, minlength=n)


def partner_scores(U, c_real, p_model, min_share=0.015, min_n=40):
    """Compare real vs model P(player in flex | captain). Inputs: real counts, model probabilities. Output: dict with
    share-weighted MAE (points of probability), correlation, captains used. Captains below min_share/min_n are skipped."""
    Rr, cr = cond_matrix(U, c_real)
    Rm, cm = cond_matrix(U, p_model * c_real.sum())
    keep = (cr / cr.sum() >= min_share) & (cr >= min_n)
    if not keep.any():
        return dict(mae=np.nan, corr=np.nan, n_cpt=0)
    pr = Rr[keep] / cr[keep, None]
    pm = Rm[keep] / np.maximum(cm[keep, None], 1e-12)
    w = (cr[keep] / cr[keep].sum())[:, None] * np.ones_like(pr)
    mask = np.ones_like(pr, bool)
    ci = np.where(keep)[0]
    for r, c in enumerate(ci):
        mask[r, c] = False                                           # a captain is never his own flex
    mae = float((np.abs(pr - pm) * w)[mask].sum() / w[mask].sum())
    return dict(mae=mae, corr=float(np.corrcoef(pr[mask], pm[mask])[0, 1]), n_cpt=int(keep.sum()))


def copy_scores(c_real, p_model, n_real):
    """Predicted vs actual copies. Inputs: real counts per universe row, model probabilities, entries used.
    Output: dict(spearman over distinct lineups, calibration by predicted-copies decile weighted by entries).
    pred = n_real * p(L); actual 'others' = count - 1 (entry-weighted: the lineup an entry is about to enter)."""
    idx = np.where(c_real > 0)[0]
    pred = n_real * p_model[idx]
    others = c_real[idx] - 1
    sp = spearmanr(pred, others).correlation if len(idx) > 5 else np.nan
    w = c_real[idx]
    o = np.argsort(pred)
    cum = np.cumsum(w[o]) / w.sum()
    dec = np.minimum((cum * 10).astype(int), 9)
    cal = [(float(np.average(pred[o][dec == d], weights=w[o][dec == d])),
            float(np.average(others[o][dec == d], weights=w[o][dec == d]))) for d in range(10) if (dec == d).any()]
    return dict(spearman=float(sp), calib=cal,
                ratio_all=float(np.average(others, weights=w) / max(np.average(pred, weights=w), 1e-9)))


def bits(c_test, p):
    """Mean negative log2 likelihood per entry of `c_test` under p."""
    return float(-(c_test * np.log2(np.maximum(p, 1e-12))).sum() / c_test.sum())


def topn_share(rank_by_proj, c_real, p_model):
    """Share of the field (real) and model-predicted share inside the top-N lineups by projection."""
    out = {}
    for N in TOPN:
        s = rank_by_proj < N
        out[N] = (float(c_real[s].sum() / c_real.sum()), float(p_model[s].sum()))
    return out


def run():
    CACHE.mkdir(parents=True, exist_ok=True)
    OUTDIR.mkdir(parents=True, exist_ok=True)
    fits = pickle.load(open(FITS, "rb")) if FITS.exists() else {}
    slates = {}
    for sk, (wk, folder, etr) in SLATES.items():
        pool = load_pool(etr)
        U = enumerate_universe(pool)
        X = lineup_features(U, pool)
        proj_tot = X[:, 0] * 10.0
        rank = np.empty(len(proj_tot), dtype=np.int64)
        rank[np.argsort(-proj_tot, kind="stable")] = np.arange(len(proj_tot))
        slates[sk] = dict(pool=pool, U=U, X=X, proj=proj_tot, rank=rank, wk=wk, folder=folder)
        print(sk, "universe", len(U["key"]), flush=True)
    # ---- part 1: fit every contest (oracle ownership), held-out likelihood, in-sample theta ----
    for sk, S in slates.items():
        for csv in sorted((BASE / "2026" / S["wk"] / S["folder"]).glob("*.csv")):
            if "salaries" in csv.name:
                continue
            ck = (sk, csv.stem.replace(" ", ""))
            if ck in fits:
                continue
            t0 = time.time()
            en, _ = load_contest(csv)
            A, B = split_entries(en)
            cA, _, _ = real_counts(A, S["pool"], S["U"])
            cB, nB, _ = real_counts(B, S["pool"], S["U"])
            cF, nF, dropF = real_counts(en, S["pool"], S["U"])
            rec = dict(n_entries=len(en), n_used=nF, n_dropped=dropF, family=family(csv.stem), counts=cF.astype(np.int32))
            for name, mask in (("m0", NONE), ("m1", STRUCT), ("m2", ALL)):
                f = fit_maxent(S["U"], S["X"], cA, theta_mask=mask, maxiter=MAXIT, ridge=RIDGE)
                p = probs_from_params(S["U"], S["X"], f["a_cpt"], f["a_flex"], f["theta"])
                rec[f"bits_{name}"] = bits(cB, p)
                rec[f"partner_{name}"] = partner_scores(S["U"], cB, p)
                rec[f"copy_{name}"] = copy_scores(cB, p, nB)
            for name, mask in (("m1", STRUCT), ("m2", ALL)):          # full-contest fits: theta for production, coverage
                f = fit_maxent(S["U"], S["X"], cF, theta_mask=mask, maxiter=MAXIT, ridge=RIDGE)
                rec[f"theta_{name}"] = f["theta"]
                p = probs_from_params(S["U"], S["X"], f["a_cpt"], f["a_flex"], f["theta"])
                rec[f"top_{name}"] = topn_share(S["rank"], cF, p)
            rec["top_real"] = {N: v[0] for N, v in topn_share(S["rank"], cF, p).items()}
            fits[ck] = rec
            pickle.dump(fits, open(FITS, "wb"))
            print(f"{ck} n={nF} bits m0/m1/m2 = {rec['bits_m0']:.2f}/{rec['bits_m1']:.2f}/{rec['bits_m2']:.2f} "
                  f"({time.time() - t0:.0f}s)", flush=True)
    # ---- part 2: production test: ETR ownership only, theta from the OTHER game's same family ----
    prod = {}
    for (sk, stem), rec in fits.items():
        S = slates[sk]
        other = [k for k in slates if k != sk][0]
        twin = [r for (s2, st2), r in fits.items() if s2 == other and r["family"] == rec["family"]]
        pooled = [r for (s2, st2), r in fits.items() if s2 == other]
        src = twin[0] if twin else None
        theta = (src["theta_m1"] if src is not None
                 else np.average([r["theta_m1"] for r in pooled], axis=0, weights=[r["n_used"] for r in pooled]))
        pool = S["pool"]
        tgt_c = pool["own_cpt"].values / pool["own_cpt"].sum()
        tgt_f = pool["own_flex"].values / pool["own_flex"].sum() * 5.0
        c = rec["counts"].astype(float)
        row = dict(slate=sk, contest=stem, family=rec["family"], n=rec["n_used"], theta_from="twin" if twin else "pooled")
        for name, th in (("prod0", np.zeros(len(FEATURES))), ("prod1", theta)):
            ac, af = marginal_fit(S["U"], S["X"], th, tgt_c, tgt_f)
            p = probs_from_params(S["U"], S["X"], ac, af, th)
            row[f"bits_{name}"] = bits(c, p)
            row[f"partner_{name}"] = partner_scores(S["U"], c, p)
            row[f"copy_{name}"] = copy_scores(c, p, rec["n_used"])
        prod[(sk, stem)] = row
    pickle.dump(dict(prod=prod), open(CACHE / "phase7_prod.pkl", "wb"))
    return fits, slates, prod


if __name__ == "__main__":
    run()
