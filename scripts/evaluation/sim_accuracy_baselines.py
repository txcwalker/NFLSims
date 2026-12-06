"""Sim accuracy scorecard, step 1: naive player-projection baselines scored beside the sim.

Inputs : data/interim/showdown_field_study/player_eval_w1_7.parquet (graded QB/RB/WR/TE player-games: sim mean + actual),
         data/eval/2026/player_actuals_week.parquet (every real stat line -> trailing-average history),
         data/dfs_ownership/2026/week_NN/main_slate/salaries_prelock.csv (classic DK salaries; only weeks 1-3 exist).
Outputs: docs/eda_outputs/sim_accuracy_scorecard/baselines.md (also printed).
Purpose: before grading the sim on its own terms, ask whether it beats cheap alternatives -- the player's trailing average
         (last 4 games, season to date) and DK salary as a market proxy -- on exactly the same player-games.
Method : population = QB/RB/WR/TE, sim projection >= 5 DK, real stat line exists. Each comparison is restricted to the rows every
         method in it can project (so no method gets an easier set). Salary baseline = per-position line fit leave-one-week-out.
         Trailing baselines only use games strictly before the week and only games the player has a stat line for.
Usage  : venv\\Scripts\\python.exe scripts/evaluation/sim_accuracy_baselines.py
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT))
from src.evaluation import accuracy_metrics as M          # noqa: E402
from src.evaluation.player_proj_eval import norm_name     # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study" / "player_eval_w1_7.parquet"
ACTUALS = ROOT / "data" / "eval" / "2026" / "player_actuals_week.parquet"
OWN = ROOT / "data" / "dfs_ownership" / "2026"
OUT = ROOT / "docs" / "eda_outputs" / "sim_accuracy_scorecard"
TOPK = {"QB": 12, "RB": 12, "WR": 24, "TE": 12}
md = []


def to_md(df):
    """DataFrame -> markdown table."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return "\n".join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(3)) + "\n")
    print(md[-1], flush=True)


def add_trailing(d, act):
    """Add trail4 / season columns: mean DK of the player's last 4 / all prior games (stat-line games only), by actual_player_id."""
    act = act.sort_values(["player_id", "week"])
    hist = {pid: list(zip(g.week, g.dk_score)) for pid, g in act.groupby("player_id")}
    t4, ss, ng = [], [], []
    for pid, wk in zip(d.actual_player_id, d.week):
        prior = [s for w, s in hist.get(pid, []) if w < wk]
        t4.append(M.trailing_mean(prior, 4)); ss.append(M.trailing_mean(prior)); ng.append(len(prior))
    return d.assign(trail4=t4, season=ss, prior_games=ng)


def load_salaries():
    """Classic main-slate pre-lock salaries (weeks 1-3) -> frame[week, key, salary]; key = norm_name + team."""
    out = []
    for f in sorted(OWN.glob("week_*/main_slate/salaries_prelock.csv")):
        s = pd.read_csv(f); s["week"] = int(f.parent.parent.name[-2:])
        s["key"] = s["name"].map(norm_name) + "|" + s["team"]
        out.append(s[["week", "key", "salary"]].drop_duplicates(["week", "key"]))
    return pd.concat(out, ignore_index=True)


def add_salary_proj(d, sal):
    """Merge salary; sal_proj = per-position line fit on the OTHER salary weeks (leave-one-week-out). Rows w/o salary stay nan."""
    d = d.assign(key=d.Player.map(norm_name) + "|" + d.Team).merge(sal, on=["week", "key"], how="left")
    d["sal_proj"] = np.nan
    for pos in TOPK:
        for wk in sorted(sal.week.unique()):
            tr = d[(d.Pos == pos) & d.salary.notna() & (d.week != wk)]
            te = (d.Pos == pos) & (d.week == wk) & d.salary.notna()
            if len(tr) >= 10 and te.any():
                a, b = M.fit_line(tr.salary, tr.dk_score_actual); d.loc[te, "sal_proj"] = a + b * d.loc[te, "salary"]
    return d


def compare(d, methods, label, by_week=True):
    """Score each method (column name -> label) on rows where all of them exist. Returns summary frame + the common rows."""
    c = d.dropna(subset=list(methods)).copy()
    rows = []
    for col, name in methods.items():
        r = dict(method=name, n=len(c), corr=M.corr(c[col], c.dk_score_actual), mae=M.mae(c[col], c.dk_score_actual), bias=M.bias(c[col], c.dk_score_actual))
        hits = []
        for pos, k in TOPK.items():
            h = [M.topk_hit(g[col], g.dk_score_actual, k) for _, g in c[c.Pos == pos].groupby("week")]
            hits += [x for x in h if not np.isnan(x)]
        r["topk_hit_pct"] = 100 * np.mean(hits) if hits else np.nan
        rows.append(r)
    res = pd.DataFrame(rows).set_index("method")
    tbl(f"{label} (n={len(c)} player-games, weeks {sorted(c.week.unique())})", res,
        "topk_hit_pct = mean over week x position of share of the projected top-k (QB12/RB12/WR24/TE12) that finish top-k; chance is ~k/pool.")
    # paired bootstrap, resampling whole weeks
    base = list(methods)[0]; brows = []
    for col in list(methods)[1:]:
        for fn, nm in ((M.corr, "corr"), (lambda p, a: -M.mae(p, a), "neg_mae")):
            diff, se, p = M.paired_bootstrap(fn, c[base], c[col], c.dk_score_actual, n_boot=500, groups=c.week.values)
            brows.append(dict(sim_minus=methods[col], metric=nm, diff=diff, se=se, share_sim_better=p))
    if brows:
        tbl(f"{label} - sim minus baseline (positive = sim better), week-clustered bootstrap", pd.DataFrame(brows).set_index(["sim_minus", "metric"]),
            "neg_mae diff > 0 means the sim has the lower MAE. share_sim_better is the share of 500 resamples where the sim wins.")
    return res, c


def by_position(c, methods, label):
    """Per-position corr + MAE for each method on the common rows."""
    rows = []
    for pos in TOPK:
        s = c[c.Pos == pos]
        for col, name in methods.items():
            rows.append(dict(pos=pos, method=name, n=len(s), corr=M.corr(s[col], s.dk_score_actual), mae=M.mae(s[col], s.dk_score_actual)))
    tbl(f"{label} - by position", pd.DataFrame(rows).set_index(["pos", "method"]))


def main():
    d = pd.read_parquet(CACHE)
    d = d[d.dk_score_actual.notna() & (d.proj_dk >= 5) & d.Pos.isin(TOPK)].copy()
    d["sim"] = d.dk_score_mean
    d = add_trailing(d, pd.read_parquet(ACTUALS))
    d = add_salary_proj(d, load_salaries())
    md.append(f"# Sim accuracy scorecard - step 1: baselines\nPopulation: QB/RB/WR/TE, sim proj >= 5 DK, real stat line; {len(d)} player-games, weeks {sorted(d.week.unique())}.\n")
    cov = d.groupby("week").agg(n=("sim", "size"), has_trail4=("trail4", lambda x: x.notna().sum()), has_salary=("salary", lambda x: x.notna().sum()))
    tbl("Coverage by week (rows each baseline can project)", cov, "Week 1 has no prior games; salary only exists for weeks 1-3 (classic pre-lock snapshots).")

    m_t = {"sim": "sim", "trail4": "trailing-4 avg", "season": "season-to-date avg"}
    res, c = compare(d, m_t, "A. Sim vs trailing averages, weeks 2-7")
    by_position(c, m_t, "A")
    c3 = c[c.prior_games >= 3]
    compare(c3, m_t, "A2. Same, only players with >= 3 prior games")

    m_s = {"sim": "sim", "sal_proj": "salary line (LOWO)"}
    compare(d, m_s, "B. Sim vs DK salary, weeks 1-3")
    m_all = {"sim": "sim", "trail4": "trailing-4 avg", "sal_proj": "salary line (LOWO)"}
    res3, c_all = compare(d, m_all, "C. All three, weeks 2-3 (only weeks where every method exists)")
    OUT.mkdir(parents=True, exist_ok=True)
    (OUT / "baselines.md").write_text("".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
