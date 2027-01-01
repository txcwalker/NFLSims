"""Phase 7c: turn the phase7_partner_table.py fits into the written report and the partner tables.

Inputs : data/interim/showdown_field_study/phase7_fits.pkl (per-contest fits) + the two ETR files.
Outputs: docs/eda_outputs/showdown_field_study/partner_table/{report.md, contests.csv, partners_<slate>_<contest>.csv}
Purpose: reads the cache only (fast). Sections: A) which ingredient predicts held-out lineups, B) the production test
         (ETR ownership + structure learned on the other game), C) sharpness: top-N by projection, D) how many high
         projection lineups exist, E) partner tables, real vs model.
Usage  : python scripts/evaluation/showdown_field_study/phase7_report.py
"""
import pickle
import sys
from pathlib import Path

import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import phase7_partner_table as pt  # noqa: E402
from phase7_field_model import FEATURES, probs_from_params, marginal_fit, partner_table, real_counts  # noqa: E402
from phase7_field_model import enumerate_universe, lineup_features, load_pool  # noqa: E402

OUT = pt.OUTDIR


def size_group(n):
    return "1) <1.5K" if n < 1500 else "2) 1.5-10K" if n < 10000 else "3) 10-100K" if n < 100000 else "4) 100K+"


def md_table(df, floatfmt="{:.3f}"):
    cols = list(df.columns)
    out = ["| " + " | ".join(map(str, cols)) + " |", "|" + "|".join("---" for _ in cols) + "|"]
    for _, r in df.iterrows():
        out.append("| " + " | ".join(floatfmt.format(v) if isinstance(v, (float, np.floating)) else str(v) for v in r) + " |")
    return "\n".join(out)


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    fits = pickle.load(open(pt.FITS, "rb"))
    prod = pickle.load(open(pt.CACHE / "phase7_prod.pkl", "rb"))["prod"]
    rows = []
    for (sk, stem), r in fits.items():
        pr = prod[(sk, stem)]
        rows.append(dict(slate=sk, contest=stem, family=r["family"], n=r["n_used"], group=size_group(r["n_used"]),
                         bits_m0=r["bits_m0"], bits_m1=r["bits_m1"], bits_m2=r["bits_m2"],
                         pm_mae_m0=r["partner_m0"]["mae"], pm_mae_m1=r["partner_m1"]["mae"], pm_mae_m2=r["partner_m2"]["mae"],
                         pm_corr_m0=r["partner_m0"]["corr"], pm_corr_m1=r["partner_m1"]["corr"],
                         sp_m0=r["copy_m0"]["spearman"], sp_m1=r["copy_m1"]["spearman"], sp_m2=r["copy_m2"]["spearman"],
                         prod_mae0=pr["partner_prod0"]["mae"], prod_mae1=pr["partner_prod1"]["mae"],
                         prod_corr0=pr["partner_prod0"]["corr"], prod_corr1=pr["partner_prod1"]["corr"],
                         prod_sp0=pr["copy_prod0"]["spearman"], prod_sp1=pr["copy_prod1"]["spearman"],
                         prod_ratio1=pr["copy_prod1"]["ratio_all"], prod_bits0=pr["bits_prod0"], prod_bits1=pr["bits_prod1"],
                         theta_src=pr["theta_from"], proj_theta=r["theta_m2"][0]))
    df = pd.DataFrame(rows).sort_values(["slate", "n"], ascending=[True, False])
    df.to_csv(OUT / "contests.csv", index=False)
    lines = ["# Phase 7: who travels with whom, and how sharp is the field?", "",
             "Two games have ETR projections AND real standings: week 13 DAL@SEA and week 14 MIN@NE (18 contests each).",
             "Everything below is read-only analysis. Nothing is wired into the optimizer.", ""]
    # ---- A ----
    g = df.groupby("group").agg(contests=("n", "size"), bits_m0=("bits_m0", "mean"), bits_m1=("bits_m1", "mean"),
                                bits_m2=("bits_m2", "mean"), mae_m0=("pm_mae_m0", "mean"), mae_m1=("pm_mae_m1", "mean"),
                                corr_m0=("pm_corr_m0", "mean"), corr_m1=("pm_corr_m1", "mean"),
                                sp_m0=("sp_m0", "mean"), sp_m1=("sp_m1", "mean"), sp_m2=("sp_m2", "mean")).reset_index()
    lines += ["## A. What predicts the lineups people build? (held-out entries, oracle ownership)", "",
              "Each contest's entries are split 50/50: the model is fit on one half and scored on the other. All three models",
              "reproduce every player's CPT/FLEX ownership exactly; they differ in what else they know.",
              "* **M0** ownership only (players picked independently, subject to the cap and both-teams rule)",
              "* **M1** + structure: salary left over, team split, QB/pass-catcher/RB/DST/kicker pairings",
              "* **M2** + projected points",
              "`bits` = average bits needed to describe a held-out lineup (lower = better; picking a legal lineup",
              "at random costs ~17.8 bits). `mae` = average miss in P(player in flex | captain), in probability.",
              "`corr` = correlation of real vs model partner frequencies; `sp` = Spearman of predicted vs actual copies.", "",
              md_table(g), "",
              "Per contest: [contests.csv](contests.csv).", ""]
    # ---- B ----
    gb = df.groupby("group").agg(contests=("n", "size"), mae_indep=("prod_mae0", "mean"), mae_struct=("prod_mae1", "mean"),
                                 corr_indep=("prod_corr0", "mean"), corr_struct=("prod_corr1", "mean"),
                                 sp_indep=("prod_sp0", "mean"), sp_struct=("prod_sp1", "mean"),
                                 copies_actual_over_pred=("prod_ratio1", "mean")).reset_index()
    lines += ["## B. Production test: ETR ownership only, structure learned on the OTHER game", "",
              "The field is rebuilt from ETR's pre-lock CPT/FLEX ownership. The structure parameters come from the same contest",
              "type in the other game (week 13 -> week 14 and back; contest types without a twin use the other game's",
              "average). Nothing in this model has seen the contest it is scored on.",
              "`indep` = ETR ownership only, no structure. `struct` = ETR ownership + learned structure.",
              "`copies_actual_over_pred` = actual other-copies / predicted copies (1.0 = calibrated).", "",
              md_table(gb), ""]
    # ---- B2: does sharpening fix the copy-count level? ----
    sharpen_rows = []
    sc = {}
    for (sk, stem), rec in fits.items():
        other = [k for k in pt.SLATES if k != sk][0]
        twin = [r for (s2, st2), r in fits.items() if s2 == other and r["family"] == rec["family"]]
        if not twin:
            continue
        if sk not in sc:
            pool_ = load_pool(pt.SLATES[sk][2]); U_ = enumerate_universe(pool_); sc[sk] = (pool_, U_, lineup_features(U_, pool_))
        pool_, U_, X_ = sc[sk]
        tc = pool_["own_cpt"].values / pool_["own_cpt"].sum()
        tf = pool_["own_flex"].values / pool_["own_flex"].sum() * 5.0
        ac, af = marginal_fit(U_, X_, twin[0]["theta_m1"], tc, tf)
        p0 = probs_from_params(U_, X_, ac, af, twin[0]["theta_m1"])
        lp = np.log(np.maximum(p0, 1e-300))
        c = rec["counts"].astype(float)
        best = min(((pt.bits(c, (lambda q: q / q.sum())(np.exp(g * (lp - lp.max())))), g) for g in np.arange(1.0, 3.01, 0.1)))
        q = np.exp(best[1] * (lp - lp.max())); q /= q.sum()
        cs = pt.copy_scores(c, q, rec["n_used"])
        sharpen_rows.append(dict(group=size_group(rec["n_used"]), gamma=best[1], ratio_before=pt.copy_scores(c, p0, rec["n_used"])["ratio_all"],
                                 ratio_after=cs["ratio_all"]))
    sg = pd.DataFrame(sharpen_rows).groupby("group").mean().reset_index()
    lines += ["### B2. Does sharpening the production model fix the copy-count level?", "",
              "The field model was sharpened by raising every lineup probability to a power gamma (best gamma per contest,",
              "by likelihood, then averaged). Ratio = actual other-copies / predicted copies, entry-weighted.", "",
              md_table(sg), ""]
    # ---- C ----
    sharp = []
    for (sk, stem), r in fits.items():
        for N in pt.TOPN:
            sharp.append(dict(slate=sk, contest=stem, n=r["n_used"], group=size_group(r["n_used"]), top=N,
                              real=r["top_real"][N], model_no_proj=r["top_m1"][N][1], model_with_proj=r["top_m2"][N][1]))
    sh = pd.DataFrame(sharp)
    shg = sh.groupby(["group", "top"]).agg(real=("real", "mean"), no_proj=("model_no_proj", "mean"),
                                           with_proj=("model_with_proj", "mean")).reset_index()
    shg["real_over_no_proj"] = shg["real"] / shg["no_proj"].clip(lower=1e-9)
    sh.to_csv(OUT / "coverage.csv", index=False)
    lines += ["## C. Sharpness: how much of the field sits in the top-N projected lineups?", "",
              "Lineups are ranked by ETR projected points (captain x1.5) among all legal lineups with under $10K unused.",
              "`real` = share of the field's entries in the top N. `no_proj` = share that ownership + structure alone would put",
              "there (M1, fit on the same contest). A ratio above 1 means the field leans toward projection beyond what its",
              "ownership and salary habits already imply.", "", md_table(shg), ""]
    # ---- D, E ----
    for sk, (wk, folder, etr) in pt.SLATES.items():
        pool = load_pool(etr)
        U = enumerate_universe(pool)
        X = lineup_features(U, pool)
        proj = X[:, 0] * 10
        best = proj.max()
        cnt = {d: int((proj >= best - d).sum()) for d in (1, 2, 3, 5, 8)}
        top100 = np.argsort(-proj)[:1000]
        lines += [f"## D. {sk}: how many highly projected lineups exist?", "",
                  f"Best legal lineup: {best:.1f} projected points. Lineups within 1 / 2 / 3 / 5 / 8 points of it: "
                  f"{cnt[1]:,} / {cnt[2]:,} / {cnt[3]:,} / {cnt[5]:,} / {cnt[8]:,}. "
                  f"The top 1,000 use {len(set(U['cpt'][top100].tolist()))} different captains.", ""]
    # partner tables (production model vs real) for the two cores Cam named
    cases = [("14_MIN_NE", "firstdown_1_20max", "Justin Jefferson", ["Kirk Cousins"]),
             ("14_MIN_NE", "spy_100_1max", "Justin Jefferson", ["Kirk Cousins"]),
             ("13_DAL_SEA", "firstdown_1_20max", "Jaxon Smith-Njigba", []),
             ("13_DAL_SEA", "spy_100_1max", "Jaxon Smith-Njigba", [])]
    lines += ["## E. Partner tables: real field vs the production model", "",
              "`real` is read from the standings; `model` is built from ETR ownership + structure learned on the other game.", ""]
    cache = {}
    for sk, stem, cpt, core in cases:
        wk, folder, etr = pt.SLATES[sk]
        pool = load_pool(etr)
        if sk not in cache:
            U = enumerate_universe(pool)
            cache[sk] = (U, lineup_features(U, pool))
        U, X = cache[sk]
        rec = fits[(sk, stem)]
        other = [k for k in pt.SLATES if k != sk][0]
        twin = [r for (s2, st2), r in fits.items() if s2 == other and r["family"] == rec["family"]]
        theta = twin[0]["theta_m1"]
        tc = pool["own_cpt"].values / pool["own_cpt"].sum()
        tf = pool["own_flex"].values / pool["own_flex"].sum() * 5.0
        ac, af = marginal_fit(U, X, theta, tc, tf)
        p = probs_from_params(U, X, ac, af, theta)
        c = rec["counts"].astype(float)
        preal = c / c.sum()
        for label, cores in (("captain only", []), (f"captain + {core[0]}" if core else None, core)):
            if label is None:
                continue
            tr, sr = partner_table(U, preal, pool, cpt, cores, top=8)
            tm, sm = partner_table(U, p, pool, cpt, cores, top=100)
            if tr is None:
                continue
            m = tr.merge(tm[["player", "p_flex_given_core"]], on="player", how="left", suffixes=("_real", "_model"))
            m.columns = ["player", "pos", "team", "real", "model"]
            m = pd.concat([m, pd.DataFrame([dict(player="(share of field holding this core)", pos="", team="",
                                                 real=sr, model=sm)])])
            lines += [f"### {sk} {stem}: {label} {cpt}", "", md_table(m, "{:.1%}"), ""]
            m.to_csv(OUT / f"partners_{sk}_{stem}_{'core' if cores else 'cpt'}.csv", index=False)
    (OUT / "report.md").write_text("\n".join(lines), encoding="utf-8")
    print("wrote", OUT / "report.md")


if __name__ == "__main__":
    main()
