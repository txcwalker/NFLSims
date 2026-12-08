"""Phase 3a sim report: tables for (A) the sim's view of the hindsight-optimal lineup and (E) the dupe tax.

Inputs : phase3a_optimal_in_sim.csv, data/interim/showdown_field_study/tax/*.parquet, Phase 2 lineup tables.
Outputs: docs/eda_outputs/showdown_field_study/phase3a_sim_tables.md (also printed).
Purpose: see phase3a_sim.py. Dupe tax = share of a lineup's would-be-solo EV lost to sharing prizes with its copies.
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE))
from phase1_field_analysis import bucket_of, OUT          # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
md = []


def to_md(df):
    """Minimal DataFrame -> GitHub markdown."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(2)) + "\n"); print(md[-1], flush=True)


o = pd.read_csv(OUT / "phase3a_optimal_in_sim.csv")
con = pd.read_parquet(CACHE / "contests.parquet")
win = []
for c in o.contest:
    L = pd.read_parquet(CACHE / "lineups" / f"{c}.parquet")
    w = L.sort_values("rank").iloc[0]
    win.append(dict(contest=c, winner_sim_ev_roi=100 * (w.sim_ev_pay / con.set_index("contest").fee[c] - 1), winner_p_top1=100 * w.p_top1,
                    winner_sim_mean=w.sim_mean))
o = o.merge(pd.DataFrame(win), on="contest")
o["opt_p_top1"] = o.sim_p_top1
big = o[o.N >= 5000].copy()
tbl("A - Hindsight-optimal lineup, big-field contests (N>=5000): did anyone play it, and what did the sim think?",
    big.assign(played=big.opt_played, copies=big.opt_entries)[["week", "game", "bucket", "N", "fee", "opt_pts", "played", "copies", "n_unsim",
                                                                "sim_mean", "sim_mean_pctile_in_field", "sim_ev_roi", "sim_p_top1", "sim_p_cash",
                                                                "field_median_ev_roi"]].sort_values(["week", "game"]).set_index("week"),
    "sim_mean_pctile_in_field = share of field entries with a LOWER sim mean score. sim_ev_roi / p_top1 / p_cash are for the optimal lineup scored "
    "as a solo entry against that contest's real field. field_median_ev_roi: the typical lineup's sim ROI there.")
g = big.groupby("opt_played").agg(contests=("contest", "size"), sim_ev_roi_mean=("sim_ev_roi", "mean"), sim_ev_roi_median=("sim_ev_roi", "median"),
                                  p_top1_mean=("sim_p_top1", "mean"), sim_mean_pctile=("sim_mean_pctile_in_field", "mean"),
                                  field_median_ev_roi=("field_median_ev_roi", "mean"))
tbl("A - Summary: unplayed (False) vs played (True) optimal lineups in big fields", g)
tbl("A - Optimal vs the actual winner in the sim's eyes (all contests with a known optimal)",
    o.groupby("bucket").agg(contests=("contest", "size"), opt_sim_ev_roi=("sim_ev_roi", "median"), winner_sim_ev_roi=("winner_sim_ev_roi", "median"),
                            opt_p_top1=("opt_p_top1", "median"), winner_p_top1=("winner_p_top1", "median"),
                            opt_sim_mean_pctile=("sim_mean_pctile_in_field", "median")))

# ---- E: dupe tax
rows = []
for p in sorted((CACHE / "tax").glob("*.parquet")):
    t = pd.read_parquet(p); t["contest"] = p.stem; rows.append(t)
T = pd.concat(rows, ignore_index=True)
T = T.merge(con[["contest", "fee", "max_per_user", "n_entries"]], on="contest")
T["bucket"] = [bucket_of(f, m) for f, m in zip(T.fee, T.max_per_user)]
T = T[T.n_unsim == 0].copy()
T["dbin"] = pd.cut(T.dupes, [0, 1, 2, 5, 10, 25, 50, 100, 1e9], labels=["1 (solo)", "2", "3-5", "6-10", "11-25", "26-50", "51-100", "100+"])
T["w_real"] = T.dupes * T.ev_real / T.fee; T["w_solo"] = T.dupes * T.ev_solo / T.fee


def tax(g):
    return pd.Series(dict(entries=g.dupes.sum(), tax_pct=100 * (1 - g.w_real.sum() / g.w_solo.sum()) if g.w_solo.sum() > 0 else np.nan,
                          sim_roi_as_played=100 * (g.w_real.sum() / g.dupes.sum() - 1), sim_roi_if_unique=100 * (g.w_solo.sum() / g.dupes.sum() - 1)))


tbl("E - Dupe tax by duplication level (all big-and-small contests with payout table, lineups fully in the sim)",
    T.groupby("dbin", observed=True).apply(tax, include_groups=False),
    "tax = % of the lineup's would-be-unique EV lost to splitting prizes among its copies. sim_roi_* are the sim's own (overconfident) ROIs - read the tax, not the levels.")
tbl("E - Dupe tax by contest bucket and duplication level",
    T.groupby(["bucket", "dbin"], observed=True).apply(tax, include_groups=False)[["tax_pct"]].unstack("dbin"))
# ceiling tiers WITHIN contest: by p_top1 rank
T["ceil_tier"] = T.groupby("contest").p_top1.transform(lambda x: pd.qcut(x.rank(method="first"), 4, labels=["Q1 low ceiling", "Q2", "Q3", "Q4 high ceiling"]))
x = T.groupby(["ceil_tier", "dbin"], observed=True).apply(tax, include_groups=False)
tbl("E - Dupe tax by ceiling tier (sim P(top 1%) quartile within contest) x duplication level", x[["tax_pct"]].unstack("dbin"),
    "Higher-ceiling lineups lose more when duplicated, because their EV is concentrated in the steep top of the payout table.")
tbl("E - Sim ROI as played (after tax) by ceiling tier x duplication", x[["sim_roi_as_played"]].unstack("dbin"))
# acceptable-dupes rule: largest dupe bin whose tax stays under a ceiling
rule = []
for tier, g in x.groupby(level=0):
    r = {"ceil_tier": tier}
    for cap in (15, 30, 50):
        ok = [b for b, v in g.droplevel(0).tax_pct.items() if v <= cap]
        r[f"max dupes bin with tax<={cap}%"] = ok[-1] if ok else "none (even solo exceeds)"
    rule.append(r)
tbl("E - Rule of thumb: how many copies can a lineup have before it loses more than X% of its value?", pd.DataFrame(rule).set_index("ceil_tier"))
(OUT / "phase3a_sim_tables.md").write_text("# Showdown field study - Phase 3a (sim half)\n" + "".join(md), encoding="utf-8")
