"""Phase 0, step F: where do the real top-1% and cash lines sit, as a share of the slate's hindsight-optimal score?

Inputs : data/interim/showdown_field_study/entries.parquet (every real entry's points per contest),
         docs/eda_outputs/showdown_field_study/contest_metrics.csv (hindsight_opt per contest, field size n, fee).
Outputs: printed table + docs/eda_outputs/lineup_conditions/phase0_score_lines.md
Purpose: tiers are defined as "the best lineup built around this player reaches the top-1% line", so we need that
         line as a ratio of the hindsight optimum, by field-size tier. Quantiles are over entries (ties share).
"""
import numpy as np, pandas as pd
from pathlib import Path
ROOT = Path(__file__).resolve().parents[3]
OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
cm = pd.read_csv(ROOT / "docs/eda_outputs/showdown_field_study/contest_metrics.csv")
en = pd.read_parquet(ROOT / "data/interim/showdown_field_study/entries.parquet", columns=["contest", "points"])
cm = cm.dropna(subset=["hindsight_opt"])
rows = []
for _, c in cm.iterrows():
    p = en.loc[en.contest == c.contest, "points"].values
    if len(p) < 200: continue
    q = lambda f: np.quantile(p, 1 - f)
    rows.append(dict(contest=c.contest, n=len(p), opt=c.hindsight_opt, top01=q(.001) / c.hindsight_opt, top1=q(.01) / c.hindsight_opt,
                     top5=q(.05) / c.hindsight_opt, cash20=q(.20) / c.hindsight_opt, median=q(.5) / c.hindsight_opt,
                     pct_cash=c.pct_entries_cash))
r = pd.DataFrame(rows); r["tier"] = pd.cut(r.n, [0, 3000, 20000, 1e9], labels=["<3K", "3-20K", "20K+"])
t = r.groupby("tier", observed=True).agg(contests=("n", "size"), top01=("top01", "mean"), top1=("top1", "mean"),
                                           top5=("top5", "mean"), cash20=("cash20", "mean"), median=("median", "mean"),
                                           pct_cash=("pct_cash", "mean"))
sd = r.groupby("tier", observed=True).top1.std()
txt = ("# Phase 0F: real score lines as a share of the hindsight-optimal score\n\n"
       f"{len(r)} contests with a hindsight optimum (weeks 1-8 slates with salaries).\n\n```\n{t.round(3).to_string()}\n```\n"
       f"\nstd of the top-1% ratio across contests by tier:\n```\n{sd.round(3).to_string()}\n```\n"
       f"\nall contests: top-1% {r.top1.mean():.3f}, cash line (80th pct) {r.cash20.mean():.3f}, median entry {r['median'].mean():.3f}\n")
(OUT / "phase0_score_lines.md").write_text(txt, encoding="utf-8"); print(txt)
