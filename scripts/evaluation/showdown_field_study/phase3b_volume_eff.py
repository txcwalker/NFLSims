"""Phase 3b-4: is the player-level miss volume (opportunities) or efficiency (points per opportunity), and does it persist?

Inputs : data/interim/showdown_field_study/player_eval_w1_7.parquet (sim mean stat lines + real stat lines per graded player-game)
Outputs: docs/eda_outputs/showdown_field_study/phase3b_volume_eff_tables.md (also printed)
Purpose: tests the hypothesis that projection misses are mostly EFFICIENCY (yards/TD/catch rate per opportunity) rather than usage.
Method : opportunities O = QB: pass att + rush att; RB: rush att + targets; WR/TE: targets + rush att. pp = DK points / O.
         miss = A - P = O_a*pp_a - O_p*pp_p splits exactly into
           volume     = (O_a - O_p) * (pp_a + pp_p)/2
           efficiency = (pp_a - pp_p) * (O_a + O_p)/2
         Then (b) persistence: does a player's miss in earlier weeks predict later misses (expanding window, no look-ahead)?
         If it does, a shrunk player-specific correction should reduce MAE/RMSE; if not, the 'efficiency monsters' are not a
         forecastable signal beyond what the sim already blends in.
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE))
from phase1_field_analysis import OUT          # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
md = []


def to_md(df):
    """Minimal DataFrame -> markdown."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(3)) + "\n"); print(md[-1], flush=True)


def opp(d, suffix):
    """Opportunities per row from the *_mean (suffix='_mean') or *_actual stat columns."""
    g = lambda c: d[c + suffix].fillna(0)
    return np.where(d.Pos == "QB", g("pAtt") + g("rAtt"), np.where(d.Pos == "RB", g("rAtt") + g("targets"), g("targets") + g("rAtt")))


def main():
    d = pd.read_parquet(CACHE / "player_eval_w1_7.parquet"); d = d[d.dk_score_actual.notna() & (d.proj_dk >= 5)].copy()
    d["O_p"] = opp(d, "_mean"); d["O_a"] = opp(d, "_actual"); d = d[(d.O_p > 0)].copy()
    d["P"] = d.proj_dk; d["A"] = d.dk_score_actual
    d["pp_p"] = d.P / d.O_p; d["pp_a"] = np.where(d.O_a > 0, d.A / d.O_a.replace(0, np.nan), 0.0)
    d["vol"] = (d.O_a - d.O_p) * (d.pp_a + d.pp_p) / 2; d["eff"] = (d.pp_a - d.pp_p) * (d.O_a + d.O_p) / 2
    d["miss"] = d.A - d.P
    assert np.allclose(d.vol + d.eff, d.miss, atol=1e-6), "decomposition must be exact"

    def row(g):
        v = g.miss.var()
        return pd.Series(dict(n=len(g), mean_opps_proj=g.O_p.mean(), mean_opps_actual=g.O_a.mean(), sd_miss=g.miss.std(), sd_volume=g.vol.std(), sd_efficiency=g.eff.std(),
                              share_var_volume=100 * (g.vol.var() + g.vol.cov(g.eff)) / v, share_var_efficiency=100 * (g.eff.var() + g.vol.cov(g.eff)) / v,
                              corr_vol_eff=g.vol.corr(g.eff), mean_vol=g.vol.mean(), mean_eff=g.eff.mean()))
    tbl("A - Where does the DK-point miss live? (proj >= 5, wk 1-7)", pd.DataFrame({"all": row(d)}).T,
        "share_var_*: variance of the miss attributed to each part (covariance split evenly). sd columns are in DK points.")
    tbl("A - by position", d.groupby("Pos").apply(row, include_groups=False))
    d["bucket"] = pd.cut(d.P, [0, 8, 12, 16, 100], labels=["5-8", "8-12", "12-16", "16+"])
    tbl("A - by projection bucket", d.groupby("bucket", observed=True).apply(row, include_groups=False))

    # named players
    nm = d.groupby(["Player", "Pos"]).agg(games=("week", "size"), proj=("P", "mean"), actual=("A", "mean"), vol=("vol", "mean"), eff=("eff", "mean"),
                                          opps_proj=("O_p", "mean"), opps_act=("O_a", "mean"), ppo_proj=("pp_p", "mean"), ppo_act=("pp_a", "mean")).reset_index()
    nm = nm[nm.games >= 4]; nm["miss"] = nm.actual - nm.proj
    for who, f in (("over-projected", nm.nsmallest(10, "miss")), ("under-projected", nm.nlargest(10, "miss"))):
        tbl(f"B - Biggest repeat misses ({who}): volume vs efficiency, DK pts per game", f.set_index("Player")[["Pos", "games", "proj", "actual", "miss", "vol", "eff", "opps_proj", "opps_act", "ppo_proj", "ppo_act"]])

    # persistence, no look-ahead
    d = d.sort_values(["Player", "Pos", "week"])
    g = d.groupby(["Player", "Pos"])
    d["prior_n"] = g.cumcount()
    for c in ("miss", "vol", "eff"):
        d[f"prior_{c}"] = (g[c].cumsum() - d[c]) / d.prior_n.replace(0, np.nan)
    e = d[d.prior_n >= 1]
    tbl("C - Does a player's earlier miss predict his next miss? (players with >=1 prior game, no look-ahead)", pd.DataFrame({
        "corr(prior mean miss, this miss)": [e.prior_miss.corr(e.miss)], "corr(prior efficiency, this efficiency)": [e.prior_eff.corr(e.eff)],
        "corr(prior volume, this volume)": [e.prior_vol.corr(e.vol)], "n": [len(e)]}).T.rename(columns={0: "value"}),
        "Positive correlations mean misses are persistent (forecastable); ~0 means they are game-to-game noise.")
    rows = []
    for K in (1, 2, 3, 5, 8, 15, 1e9):
        w = e.prior_n / (e.prior_n + K); adj = e.P + w * e.prior_miss
        rows.append(dict(shrink_K=K if K < 1e8 else "no correction", mae=(e.A - adj).abs().mean(), rmse=np.sqrt(((e.A - adj) ** 2).mean()), bias=(e.A - adj).mean()))
    tbl("C - Backtest: projection + shrunk average of the player's earlier misses (K = games of prior weight on the sim)", pd.DataFrame(rows).set_index("shrink_K"),
        "Lower mae/rmse than 'no correction' = form/efficiency information the sim is not using. Small K = trust recent misses more.")
    # same, but efficiency only and volume only
    rows = []
    for lab in ("miss", "eff", "vol"):
        K = 5; w = e.prior_n / (e.prior_n + K); adj = e.P + w * e[f"prior_{lab}"]
        rows.append(dict(correction_uses=lab, mae=(e.A - adj).abs().mean(), rmse=np.sqrt(((e.A - adj) ** 2).mean())))
    tbl("C - Which component carries the signal? (K=5)", pd.DataFrame(rows).set_index("correction_uses"))
    (OUT / "phase3b_volume_eff_tables.md").write_text("# Showdown field study - Phase 3b volume vs efficiency\n" + "".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
