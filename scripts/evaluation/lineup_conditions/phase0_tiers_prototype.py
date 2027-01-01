"""Phase 0, steps C-E: prototype the tipping-point sweep on one real ETR showdown slate; time it; test sensitivity.

Inputs : data/etr/week 14/TNF/DK NFL Showdown Projections.csv (Proj, Ceiling, Salary, CPT/Total Own);
         src/nfl_sim/showdown_field_model.py (field lineup probabilities); ratio pools from phase0_independence.
Outputs: printed + docs/eda_outputs/lineup_conditions/phase0_tiers_prototype.md
Purpose: for each real player, sweep his own score v; with everyone else drawn independently around ETR mean, measure
         (a) P(he is in the hindsight-optimal lineup as CPT / FLEX)  [tier OPTIMAL]
         (b) lift in P(lineup reaches the draw's field top 1%) for lineups holding him in that slot  [tier GOOD]
         (c) ratio of P(lineup reaches the draw's field cash line) to the base cash rate  [tier BAD]
         where "field" = every legal lineup weighted by the field model's probability, scored in the SAME draw.
Method : top-1% and cash lines come from a weighted histogram (0.25 pt bins) of all universe lineup scores.
Tricky : the universe only contains pool players with non-negligible ownership (24 here); K/DST have no ratio pool so they
         use a gamma(3) around their ETR mean (placeholder, flagged in the report).
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase0_tiers_prototype.py [draws] [noise]
         noise = 0.2 multiplies each ETR mean by an independent uniform(0.8,1.2) factor (sensitivity run).
"""
import sys, time
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT)); sys.path.insert(0, str(Path(__file__).parent))
from src.api.etr_projections import load_etr_rows, SHOWDOWN_POSITIONS  # noqa: E402
from src.nfl_sim import showdown_field_model as fm  # noqa: E402
from src.nfl_sim.optimizer import solve_showdown_iteration  # noqa: E402
import phase0_independence as pi  # noqa: E402

OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
ETR = ROOT / "data/etr/week 14/TNF/DK NFL Showdown Projections.csv"
BIN = 0.25
TOP_Q, CASH_Q = 0.99, 0.80          # field quantiles: top 1% line, cash line (top 20% pays)


def marginals(pool, pools, rng, n, noise):
    """n x len(pool) independent score draws around (optionally noised) ETR means."""
    mean = pool.proj.values * (rng.uniform(1 - noise, 1 + noise, len(pool)) if noise else 1.0)
    out = np.zeros((n, len(pool)))
    for j, (pos, m) in enumerate(zip(pool.pos, mean)):
        if pos in pi.POS:
            b = int(np.clip(np.digitize(m, pi.BUCKETS) - 1, 0, 3)); pl = pools.get((pos, b), pools[(pos, 1)])
            out[:, j] = m * rng.choice(pl, size=n)
        else:                                            # K / DST placeholder
            out[:, j] = rng.gamma(3.0, max(m, 0.5) / 3.0, size=n)
    return out, mean


def wq(S, w, edges_n, q):
    """Weighted quantile q of S via 0.25-pt histogram; returns the score at which cumulative weight reaches q."""
    idx = np.clip(((S + 10) / BIN).astype(np.int64), 0, edges_n - 1)
    h = np.bincount(idx, weights=w, minlength=edges_n); c = np.cumsum(h)
    k = int(np.searchsorted(c, q * c[-1])); return k * BIN - 10


def main():
    n_draw = int(sys.argv[1]) if len(sys.argv) > 1 else 100
    noise = float(sys.argv[2]) if len(sys.argv) > 2 else 0.0
    rng = np.random.default_rng(11)
    _, ev = pi.build_slates(); pools = pi.ratio_pools(ev)
    rows = load_etr_rows(str(ETR), SHOWDOWN_POSITIONS)
    pl = [dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], projection=r["mean"],
               ownership_pct=r["own_total"] - r["own_cpt"], cpt_ownership_pct=r["own_cpt"]) for r in rows]
    ceil = {r["name"]: r["ceiling"] for r in rows}
    t0 = time.time(); f = fm.build_field(pl, 50000); t_field = time.time() - t0
    pool = f.pool; n = len(pool); U = f.U; cpt = U["cpt"]; flex = U["flex"]; w = f.p / f.p.sum()
    B, mean = marginals(pool, pools, rng, n_draw, noise)
    sal = pool.salary.values.astype(float); teams = list(pool.team)
    nb = int((150 + 10) / BIN)
    S0 = [1.5 * B[m][cpt] + B[m][flex].sum(1) for m in range(n_draw)]   # base lineup scores per draw
    t1 = [wq(S0[m], w, nb, TOP_Q) for m in range(n_draw)]
    hold_c = [np.where(cpt == j)[0] for j in range(n)]
    hold_f = [np.where((flex == j).any(1))[0] for j in range(n)]
    pcpt = np.array([w[h].sum() for h in hold_c]); pfl = np.array([w[h].sum() for h in hold_f])
    out = []; t_sweep = time.time(); passes = 0
    for j in range(n):
        top = max(ceil.get(pool.name[j]) or 0, 1.8 * mean[j])
        grid = np.linspace(0, top * 1.1, 12)
        for v in grid:
            oc = of = 0; l1c = l1f = cc = cf = 0.0
            for m in range(n_draw):
                s = B[m].copy(); s[j] = v; d = v - B[m, j]
                S = S0[m].copy(); S[hold_c[j]] += 1.5 * d; S[hold_f[j]] += d
                lc, lf = solve_showdown_iteration(list(range(n)), sal, s, teams=teams), None
                c_, fl_ = (lc[0], set(lc[1:])) if lc else (None, set())
                oc += (c_ == j); of += (j in fl_)
                T1 = wq(S, w, nb, TOP_Q); TC = wq(S, w, nb, CASH_Q)
                if pcpt[j] > 0:
                    l1c += w[hold_c[j]][S[hold_c[j]] >= T1].sum() / pcpt[j]; cc += w[hold_c[j]][S[hold_c[j]] >= TC].sum() / pcpt[j]
                l1f += w[hold_f[j]][S[hold_f[j]] >= T1].sum() / pfl[j]; cf += w[hold_f[j]][S[hold_f[j]] >= TC].sum() / pfl[j]
                passes += 1
            out.append(dict(player=pool.name[j], pos=pool.pos[j], team=pool.team[j], salary=int(sal[j]), v=v,
                            opt_cpt=oc / n_draw, opt_flex=of / n_draw,
                            top1_lift_cpt=(l1c / n_draw) / (1 - TOP_Q), top1_lift_flex=(l1f / n_draw) / (1 - TOP_Q),
                            cash_ratio_cpt=(cc / n_draw) / (1 - CASH_Q), cash_ratio_flex=(cf / n_draw) / (1 - CASH_Q)))
    t_sweep = time.time() - t_sweep
    r = pd.DataFrame(out); tag = "noise20" if noise else "base"
    r.to_csv(OUT / f"phase0_tiers_{tag}.csv", index=False)

    def cross(g, col, level, above=True):
        """lowest swept v where col crosses level (linear interpolation); NaN if never."""
        x, y = g.v.values, g[col].values
        for i in range(len(x)):
            ok = y[i] >= level if above else y[i] <= level
            if ok:
                if i == 0: return x[0]
                y0, y1 = y[i - 1], y[i]
                return x[i - 1] + (x[i] - x[i - 1]) * (level - y0) / (y1 - y0) if y1 != y0 else x[i]
        return np.nan

    tab = []
    for (name, pos, sal_), g in r.groupby(["player", "pos", "salary"], sort=False):
        ow = next(x for x in rows if x["name"] == name)
        tab.append(dict(player=name, pos=pos, salary=sal_, etr_mean=g.v.max() and mean[list(pool.name).index(name)],
                        etr_ceil=ceil.get(name), own_cpt=ow["own_cpt"], own_flx=(ow["own_total"] or 0) - (ow["own_cpt"] or 0),
                        cpt_opt50=cross(g, "opt_cpt", .5), flex_opt50=cross(g, "opt_flex", .5), flex_opt25=cross(g, "opt_flex", .25),
                        flex_good_lift3=cross(g, "top1_lift_flex", 3.0), cpt_good_lift3=cross(g, "top1_lift_cpt", 3.0),
                        flex_bad_below_half=cross(g, "cash_ratio_flex", .5, above=False) if g.cash_ratio_flex.iloc[0] <= .5 else np.nan))
    T = pd.DataFrame(tab).sort_values("salary", ascending=False); T.to_csv(OUT / f"phase0_tiers_table_{tag}.csv", index=False)
    rep = [f"# Phase 0 C-E: tipping-point prototype, week 14 TNF MIN @ NE ({tag})\n",
           f"- field model build: {t_field:.1f}s; universe {len(cpt):,} lineups; pool {n} players (K/DST use gamma placeholder)",
           f"- sweep: {n} players x 12 scores x {n_draw} draws = {passes:,} passes in {t_sweep:.0f}s ({1000*t_sweep/passes:.1f} ms/pass)",
           f"- noise on ETR means: {noise}\n",
           "Tipping points = lowest swept score where the measure crosses the level (NaN = not reached in the sweep range).",
           "opt50 = P(in hindsight-optimal lineup) >= 50%; good = lineups holding him reach the draw's top 1% >= 3x as often as the field; bad = cash rate for FLEX holders <= half base from the lowest score.\n",
           "```\n" + T.round(1).to_string(index=False) + "\n```"]
    (OUT / f"phase0_tiers_prototype_{tag}.md").write_text("\n".join(rep), encoding="utf-8")
    print("\n".join(rep))


if __name__ == "__main__":
    main()
