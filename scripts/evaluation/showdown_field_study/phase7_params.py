"""Phase 7d: learn the production parameters of the showdown field model and check the copy-level correction.

Inputs : data/interim/showdown_field_study/phase7_fits.pkl (per-contest fits from phase7_partner_table.py),
         the two ETR files (week 13 DAL@SEA, week 14 MIN@NE).
Outputs: src/nfl_sim/models/showdown_field_v_0_1_0/params.json  (tracked; small) and
         docs/eda_outputs/showdown_field_study/partner_table/params_report.md.
Purpose: the page builds the field from ETR ownership alone, so three things must be known in advance, per field-size tier:
         * theta  : structure weights (salary left, team split, pairings), the entry-weighted mean of the per-contest
                    fits with oracle ownership (the fit is convex, so averaging is a fair summary).
         * gamma  : sharpening exponent (p -> p^gamma, renormalised): real fields are more concentrated than
                    ownership + structure imply; chosen per contest by likelihood, then averaged within the tier.
         * kappa  : copy-level multiplier. Even after sharpening, real other-copies exceed the model's expected copies
                    (ETR ownership error, shared lineup sources); expected copies = kappa * entries * p. Uniform across
                    deciles of crowdedness (checked), so one number per tier keeps the ranking intact.
         Honest check: parameters learned on ONE game are applied to the OTHER game (slate-held-out) and the copy
         ratio / decile calibration are reported before the final both-game parameters are written.
Usage  : python scripts/evaluation/showdown_field_study/phase7_params.py
"""
import json
import pickle
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import phase7_partner_table as pt  # noqa: E402
from phase7_field_model import (FEATURES, enumerate_universe, lineup_features, load_pool, marginal_fit,  # noqa: E402
                                probs_from_params)

TIERS = [("under_1500", 0, 1500), ("1500_to_10000", 1500, 10000), ("10000_to_100000", 10000, 100000),
         ("100000_plus", 100000, 10 ** 12)]
GAMMAS = np.arange(1.0, 2.01, 0.05)
PARAMS_PATH = pt.ROOT / "src" / "nfl_sim" / "models" / "showdown_field_v_0_1_0" / "params.json"


def tier_of(n):
    for name, lo, hi in TIERS:
        if lo <= n < hi:
            return name


def sharpen(p, g):
    lp = np.log(np.maximum(p, 1e-300))
    q = np.exp(g * (lp - lp.max()))
    return q / q.sum()


def best_gamma(counts, p):
    """Gamma (grid) minimising held-field bits. Inputs: real counts per universe row, model p. Output: float."""
    return float(min(GAMMAS, key=lambda g: pt.bits(counts, sharpen(p, g))))


def main():
    fits = pickle.load(open(pt.FITS, "rb"))
    slates = {}
    for sk, (wk, folder, etr) in pt.SLATES.items():
        pool = load_pool(etr)
        U = enumerate_universe(pool)
        slates[sk] = (pool, U, lineup_features(U, pool))
    # pooled theta per (slate, tier)
    theta = {}
    for sk in slates:
        for t, lo, hi in TIERS:
            rs = [r for (s, _), r in fits.items() if s == sk and lo <= r["n_used"] < hi]
            if rs:
                theta[(sk, t)] = np.average([r["theta_m1"] for r in rs], axis=0, weights=[r["n_used"] for r in rs])
    # production runs: theta from the OTHER slate's tier, gamma + kappa per contest
    per = {}
    for (sk, stem), rec in fits.items():
        other = [k for k in slates if k != sk][0]
        t = tier_of(rec["n_used"])
        th = theta.get((other, t))
        if th is None:                                      # no contest of this tier in the other game: use all of it
            rs = [r for (s, _), r in fits.items() if s == other]
            th = np.average([r["theta_m1"] for r in rs], axis=0, weights=[r["n_used"] for r in rs])
        pool, U, X = slates[sk]
        tc = pool["own_cpt"].values / pool["own_cpt"].sum()
        tf = pool["own_flex"].values / pool["own_flex"].sum() * 5.0
        ac, af = marginal_fit(U, X, th, tc, tf)
        p = probs_from_params(U, X, ac, af, th)
        c = rec["counts"].astype(float)
        g = best_gamma(c, p)
        q = sharpen(p, g)
        cs = pt.copy_scores(c, q, rec["n_used"])
        per[(sk, stem)] = dict(tier=t, n=rec["n_used"], gamma=g, kappa=cs["ratio_all"], p=p, counts=c)
        print(sk, stem, t, "gamma", round(g, 2), "kappa", round(cs["ratio_all"], 2), flush=True)

    def tier_stats(slate_keys):
        out = {}
        for t, _, _ in TIERS:
            xs = [v for (s, _), v in per.items() if s in slate_keys and v["tier"] == t]
            if xs:
                out[t] = dict(gamma=float(np.mean([v["gamma"] for v in xs])),
                              kappa=float(np.exp(np.mean([np.log(v["kappa"]) for v in xs]))), contests=len(xs))
        return out

    lines = ["# Phase 7d: production parameters and the copy-level correction", "",
             "Parameters are learned on one game and applied to the other (slate-held-out), then fit on both for use.", ""]
    # slate-held-out check: apply the OTHER slate's (gamma, kappa) per tier
    chk = []
    for sk in slates:
        other = [k for k in slates if k != sk][0]
        st = tier_stats({other})
        for (s, stem), v in per.items():
            if s != sk or v["tier"] not in st:
                continue
            q = sharpen(v["p"], st[v["tier"]]["gamma"])
            cs = pt.copy_scores(v["counts"], q, v["n"])
            ratio = cs["ratio_all"] / st[v["tier"]]["kappa"]            # actual / (kappa * predicted)
            dec = [b / (st[v["tier"]]["kappa"] * a) for a, b in cs["calib"] if a > 0]
            chk.append(dict(tier=v["tier"], ratio=ratio, top_dec=dec[-1], bottom_dec=dec[0], sp=cs["spearman"]))
    lines += ["## Held-out calibration (actual copies / corrected predicted copies; 1.00 = calibrated)", "",
              "| tier | contests | mean ratio | worst ratio | top-decile ratio | bottom-decile ratio | Spearman |", "|---|---|---|---|---|---|---|"]
    for t, _, _ in TIERS:
        xs = [c for c in chk if c["tier"] == t]
        if xs:
            r = np.array([c["ratio"] for c in xs])
            lines.append(f"| {t} | {len(xs)} | {np.exp(np.log(r).mean()):.2f} | {r[np.argmax(np.abs(np.log(r)))]:.2f} | "
                         f"{np.exp(np.mean([np.log(c['top_dec']) for c in xs])):.2f} | "
                         f"{np.exp(np.mean([np.log(max(c['bottom_dec'], 1e-3)) for c in xs])):.2f} | "
                         f"{np.mean([c['sp'] for c in xs]):.2f} |")
    final = tier_stats(set(slates))
    out = dict(version="showdown_field_v_0_1_0", features=FEATURES, universe_max_left=10000,
               note=("Learned on week 13 DAL@SEA and week 14 MIN@NE (36 contests). Expected copies of a lineup = "
                     "kappa * field_size * p(lineup) after sharpening by gamma. Ownership in = ETR's CPT/FLEX."),
               tiers={})
    for t, lo, hi in TIERS:
        rs = [r for r in fits.values() if lo <= r["n_used"] < hi]
        if not rs or t not in final:
            continue
        th = np.average([r["theta_m1"] for r in rs], axis=0, weights=[r["n_used"] for r in rs])
        out["tiers"][t] = dict(min_entries=lo, max_entries=hi, theta=[float(x) for x in th], **final[t])
    PARAMS_PATH.parent.mkdir(parents=True, exist_ok=True)
    PARAMS_PATH.write_text(json.dumps(out, indent=1), encoding="utf-8")
    lines += ["", "## Final parameters (both games)", "", "| tier | contests | gamma | kappa |", "|---|---|---|---|"]
    for t, v in final.items():
        lines.append(f"| {t} | {v['contests']} | {v['gamma']:.2f} | {v['kappa']:.2f} |")
    lines += ["", f"Written to `{PARAMS_PATH.relative_to(pt.ROOT).as_posix()}`."]
    (pt.OUTDIR / "params_report.md").write_text("\n".join(lines), encoding="utf-8")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
