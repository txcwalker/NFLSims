"""Phase 0, step B: do independent draws reproduce what real hindsight-optimal showdown lineups look like?

Inputs : data/interim/showdown_field_study/player_eval_w1_7.parquet (per player-game sim mean + REAL actual, weeks 1-7),
         data/dfs_ownership/2026/week_NN/showdown_*/salaries_prelock.csv (DK showdown salaries per slate).
Outputs: printed tables + docs/eda_outputs/lineup_conditions/phase0_independence.md
Purpose: the tipping-point engine draws every player's score independently around his projection. Real optimal
         lineups are stack-heavy (teammates boom together). This script measures how wrong independence is:
  Test 1 (what matters): for each real player, hold him at his REAL score v, draw everyone else independently from
         projection x bootstrapped actual/proj ratios, and record how often he lands in the optimal lineup as CPT /
         FLEX. Compare that model rate with whether he REALLY was in the optimal lineup (computed on real scores).
  Test 2: stack concentration of optimal lineups (share with 4+ players from one team), model vs real.
Pool   : QB/RB/WR/TE only (the sim has no K/DST rows), so "optimal" here is optimal over that pool, both sides.
Caveat : the ratio bootstrap pool includes the test players' own ratios (mild leakage); projection here = the pre-lock
         SIM mean (ETR files exist for only a few slates). This tests dependence, not projection quality.
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase0_independence.py [draws] [max_slates]
"""
import sys, glob, time, re
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api.etr_projections import norm_name, norm_team  # noqa: E402
from src.nfl_sim.optimizer import solve_showdown_iteration  # noqa: E402

OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
POS = ("QB", "RB", "WR", "TE")
BUCKETS = [0, 6, 10, 16, 100]


def build_slates():
    """Returns list of dicts: week, folder, DataFrame(name,team,pos,salary,proj,actual) for each showdown slate wk1-7."""
    ev = pd.read_parquet(ROOT / "data/interim/showdown_field_study/player_eval_w1_7.parquet")
    ev = ev[ev.Pos.isin(POS)].copy()
    ev["key"] = ev.Player.map(norm_name) + "|" + ev.Team.map(norm_team)
    ev["pair"] = ev.game_id.map(lambda g: (int(g.split("_")[1]), frozenset(g.split("_")[2:])))
    slates = []
    for f in sorted(glob.glob(str(ROOT / "data/dfs_ownership/2026/week_0[1-7]/showdown_*/salaries_prelock.csv"))):
        p = Path(f); wk = int(p.parts[-3][-2:]); teams = frozenset(norm_team(t) for t in p.parts[-2].split("_")[1:])
        g = ev[ev.pair == (wk, teams)]
        if g.empty: continue
        s = pd.read_csv(f); s = s[s.pos.isin(POS)].copy()
        s["key"] = s.name.map(norm_name) + "|" + s.team.map(norm_team)
        m = s.merge(g[["key", "dk_score_mean", "dk_score_actual"]], on="key", how="inner")
        m = m[m.salary > 0].rename(columns={"dk_score_mean": "proj", "dk_score_actual": "actual"})
        m["actual"] = m.actual.fillna(0.0)
        if len(m) < 14 or m.team.nunique() != 2: continue
        slates.append(dict(week=wk, folder=p.parts[-2], df=m.reset_index(drop=True)))
    return slates, ev


def ratio_pools(ev):
    """{(pos,bucket): array of actual/proj} from the sim-vs-actual table (proj>=1.5)."""
    e = ev[ev.dk_score_mean >= 1.5].copy()
    e["r"] = e.dk_score_actual.fillna(0) / e.dk_score_mean
    e["b"] = pd.cut(e.dk_score_mean, BUCKETS, labels=False, right=False)
    return {(p, b): g.r.values for (p, b), g in e.groupby(["Pos", "b"])}


def draw_scores(df, pools, rng, n):
    """n x len(df) matrix: proj x bootstrapped ratio, independent per player."""
    out = np.zeros((n, len(df)))
    for j, (pos, pr) in enumerate(zip(df.pos, df.proj)):
        b = int(np.clip(np.digitize(pr, BUCKETS) - 1, 0, 3))
        pool = pools.get((pos, b)); pool = pool if pool is not None else pools[(pos, 1)]
        out[:, j] = pr * rng.choice(pool, size=n)
    return out


def optimal(df, scores):
    """Solver wrapper -> (cpt_index, set(flex indices)) over the slate's own row indices."""
    lu = solve_showdown_iteration(list(range(len(df))), df.salary.values.astype(float), np.asarray(scores, float),
                                  teams=list(df.team))
    return (lu[0], set(lu[1:])) if lu else (None, set())


def main():
    n_draw = int(sys.argv[1]) if len(sys.argv) > 1 else 100
    max_sl = int(sys.argv[2]) if len(sys.argv) > 2 else 999
    rng = np.random.default_rng(7)
    slates, ev = build_slates(); pools = ratio_pools(ev); slates = slates[:max_sl]
    rows, stack_real, stack_model = [], [], []
    t0 = time.time(); nsolve = 0
    for sl in slates:
        df = sl["df"]; real_cpt, real_flex = optimal(df, df.actual.values)
        teams = df.team.values
        cnt = pd.Series(teams[[real_cpt, *real_flex]]).value_counts().max() if real_cpt is not None else np.nan
        stack_real.append(cnt)
        base = draw_scores(df, pools, rng, n_draw)
        for k in range(min(80, n_draw)):                      # Test 2 draws (unconditioned)
            c, fl = optimal(df, base[k]); nsolve += 1
            if c is not None: stack_model.append(pd.Series(teams[[c, *fl]]).value_counts().max())
        for j in range(len(df)):                              # Test 1: hold player j at his real score
            pc = pf = 0
            for k in range(n_draw):
                s = base[k].copy(); s[j] = df.actual.values[j]
                c, fl = optimal(df, s); nsolve += 1
                pc += (c == j); pf += (j in fl)
            rows.append(dict(week=sl["week"], slate=sl["folder"], pos=df.pos[j], salary=df.salary[j], proj=df.proj[j],
                             actual=df.actual[j], p_cpt=pc / n_draw, p_flex=pf / n_draw,
                             real_cpt=int(real_cpt == j), real_flex=int(j in real_flex)))
        print(f"{sl['week']} {sl['folder']}: {len(df)} players, {nsolve} solves, {time.time()-t0:.0f}s", flush=True)
    r = pd.DataFrame(rows); r.to_csv(OUT / "phase0_independence_rows.csv", index=False)
    rep = [f"# Phase 0B: independent draws vs real optimal lineups\n",
           f"{len(slates)} showdown slates (weeks 1-7), {len(r)} player-slates, {n_draw} draws per player, {nsolve} solves, {time.time()-t0:.0f}s.\n",
           "Each row-group: model P(player in optimal | his REAL score, others independent) vs how often he REALLY was.\n"]
    for slot, pc, rc in (("CPT", "p_cpt", "real_cpt"), ("FLEX", "p_flex", "real_flex")):
        rep.append(f"\n## {slot}: total expected (model) {r[pc].sum():.1f} vs real {r[rc].sum()}")
        r["pbin"] = pd.cut(r[pc], [-0.001, 0.005, 0.05, 0.15, 0.35, 0.65, 1.0])
        t = r.groupby("pbin", observed=True).agg(n=(rc, "size"), model=(pc, "mean"), real=(rc, "mean"))
        rep.append("```\n" + t.round(3).to_string() + "\n```")
        r["vbin"] = pd.cut(r.actual, [-1, 10, 15, 20, 25, 30, 40, 100])
        t = r.groupby("vbin", observed=True).agg(n=(rc, "size"), model=(pc, "mean"), real=(rc, "mean"))
        rep.append("by the player's real score:\n```\n" + t.round(3).to_string() + "\n```")
    rep.append(f"\n## Stack concentration of the optimal lineup (max players from one team, of 6)\n"
               f"- real: mean {np.nanmean(stack_real):.2f}; share with 4+ from one team {100*np.mean(np.array(stack_real)>=4):.0f}% (n={len(stack_real)})\n"
               f"- independent model: mean {np.mean(stack_model):.2f}; share with 4+ {100*np.mean(np.array(stack_model)>=4):.0f}% (n={len(stack_model)})")
    (OUT / "phase0_independence.md").write_text("\n".join(rep), encoding="utf-8")
    print("\n".join(rep))


if __name__ == "__main__":
    main()
