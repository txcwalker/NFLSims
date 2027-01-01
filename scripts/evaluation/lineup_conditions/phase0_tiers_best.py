"""Phase 0, steps C-E (v2): tipping points from BEST-LINEUP tiers on a real ETR showdown slate.

Inputs : data/etr/week 14/TNF/DK NFL Showdown Projections.csv; score lines from phase0_score_lines.py
         (top-1% line = 0.915 x hindsight optimum, cash line = 0.77 x, stable across field sizes);
         forced_solver.best_lineup; ratio pools from phase0_independence.
Outputs: docs/eda_outputs/lineup_conditions/phase0_tiers_best_{base,noise}.csv + phase0_tiers_best.md
Purpose: for each real player X and slot (CPT / FLEX) sweep X's own score v, draw everyone else independently around ETR
         means, and compute per draw OPT (unforced optimum) and B = best lineup that holds X in that slot:
           OPTIMAL  B >= OPT       (he is in the optimal lineup in that slot)
           GOOD     B >= 0.915 OPT (best lineup around him still reaches the real top-1% line)
           BAD      B <  0.77 OPT  (even the best lineup around him misses the real cash line)
         then report where each probability crosses 25 / 50 / 75%.
Sensitivity: second run multiplies each ETR mean by an independent uniform(0.8, 1.2) to test "projections barely matter".
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase0_tiers_best.py [draws]
"""
import sys, time
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT)); sys.path.insert(0, str(Path(__file__).parent))
from src.api.etr_projections import load_etr_rows, SHOWDOWN_POSITIONS  # noqa: E402
import phase0_independence as pi  # noqa: E402
from forced_solver import best_lineup  # noqa: E402
import phase0_tiers_prototype as tp  # noqa: E402

OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
R_TOP, R_CASH = 0.915, 0.77
R_TOP01, R_NEAR = 0.96, 0.98          # top-0.1% line and a "near-optimal" line (extra, stricter GOOD definitions)
LEVELS = (0.25, 0.5, 0.75)


def run(pool, pools, n_draw, noise, seed):
    """Returns DataFrame of per (player, v) probabilities for CPT and FLEX tiers, plus seconds."""
    rng = np.random.default_rng(seed)
    B, mean = tp.marginals(pool, pools, rng, n_draw, noise)
    sal = pool.salary.values.astype(float); teams = list(pool.team); n = len(pool)
    opt = np.array([best_lineup(sal, B[m], teams)[0] for m in range(n_draw)])
    t0 = time.time(); out = []
    for j in range(n):
        top = 1.7 * max(pool.ceil[j] or 0, 1.8 * pool.proj[j]); grid = np.concatenate([[0], np.linspace(top / 14, top, 13)])
        for v in grid:
            acc = {k: 0 for k in ("opt_c", "good_c", "bad_c", "opt_f", "good_f", "bad_f", "g96_c", "g96_f", "g98_c", "g98_f")}; ok_c = ok_f = 0
            for m in range(n_draw):
                s = B[m].copy(); s[j] = v
                o = best_lineup(sal, s, teams)[0]
                for kind, tag in (("cpt", "c"), ("flex", "f")):
                    b = best_lineup(sal, s, teams, force=(kind, j))[0]
                    if b is None: continue
                    acc["opt_" + tag] += b >= o - 1e-9; acc["good_" + tag] += b >= R_TOP * o; acc["bad_" + tag] += b < R_CASH * o
                    acc["g96_" + tag] += b >= R_TOP01 * o; acc["g98_" + tag] += b >= R_NEAR * o
                    if tag == "c": ok_c += 1
                    else: ok_f += 1
            row = dict(player=pool.name[j], v=v)
            for k, val in acc.items(): row[k] = val / max(ok_c if k.endswith("_c") else ok_f, 1)
            out.append(row)
    return pd.DataFrame(out), time.time() - t0, mean


def first_cross(x, y, level):
    """lowest x where y >= level (interpolated); NaN if never."""
    for i in range(len(x)):
        if y[i] >= level:
            if i == 0: return x[0]
            return x[i - 1] + (x[i] - x[i - 1]) * (level - y[i - 1]) / (y[i] - y[i - 1]) if y[i] != y[i - 1] else x[i]
    return np.nan


def last_cross(x, y, level):
    """highest x where y >= level (for a falling curve), interpolated; NaN if never."""
    idx = [i for i in range(len(x)) if y[i] >= level]
    if not idx: return np.nan
    i = idx[-1]
    if i == len(x) - 1: return x[i]
    return x[i] + (x[i + 1] - x[i]) * (y[i] - level) / (y[i] - y[i + 1]) if y[i] != y[i + 1] else x[i]


def tips(curves, pool, rows):
    T = []
    for j in range(len(pool)):
        g = curves[curves.player == pool.name[j]]; x = g.v.values; r = rows[j]
        d = dict(player=pool.name[j], pos=pool.pos[j], sal=int(pool.salary[j]), etr=pool.proj[j], ceil=pool.ceil[j],
                 own_cpt=r["own_cpt"], own_flx=(r["own_total"] or 0) - (r["own_cpt"] or 0))
        for tag, nm in (("c", "CPT"), ("f", "FLX")):
            for lv in LEVELS: d[f"{nm}_opt{int(lv*100)}"] = first_cross(x, g["opt_" + tag].values, lv)
            for lv in LEVELS: d[f"{nm}_good{int(lv*100)}"] = first_cross(x, g["good_" + tag].values, lv)
            d[f"{nm}_bad50"] = last_cross(x, g["bad_" + tag].values, .5)
            d[f"{nm}_g96_50"] = first_cross(x, g["g96_" + tag].values, .5); d[f"{nm}_g98_50"] = first_cross(x, g["g98_" + tag].values, .5)
        T.append(d)
    return pd.DataFrame(T)


def main():
    n_draw = int(sys.argv[1]) if len(sys.argv) > 1 else 150
    rows = load_etr_rows(str(tp.ETR), SHOWDOWN_POSITIONS)
    pool = pd.DataFrame([dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], proj=r["mean"], ceil=r["ceiling"]) for r in rows])
    pool = pool.sort_values("salary", ascending=False).reset_index(drop=True)
    rows = [next(r for r in rows if r["name"] == nm) for nm in pool.name]
    _, ev = pi.build_slates(); pools = pi.ratio_pools(ev)
    base, tb, mean = run(pool, pools, n_draw, 0.0, 21); T0 = tips(base, pool, rows)
    nz, tn, _ = run(pool, pools, n_draw, 0.2, 22); T1 = tips(nz, pool, rows)
    base.to_csv(OUT / "phase0_tiers_best_base_curves.csv", index=False)
    T0.to_csv(OUT / "phase0_tiers_best_base.csv", index=False); T1.to_csv(OUT / "phase0_tiers_best_noise.csv", index=False)
    cols = [c for c in T0.columns if c[:3] in ("CPT", "FLX")]
    diff = (T1[cols] - T0[cols]).abs()
    rel = (diff / T0[cols].abs().clip(lower=1)).replace([np.inf], np.nan)
    show = ["player", "pos", "sal", "etr", "ceil", "own_cpt", "own_flx", "CPT_opt50", "CPT_good50", "CPT_g96_50", "CPT_g98_50", "CPT_bad50", "FLX_opt50", "FLX_good50", "FLX_g96_50", "FLX_g98_50", "FLX_bad50"]
    rep = [f"# Phase 0 C-E v2: best-lineup tipping points, week 14 TNF MIN @ NE\n",
           f"- {len(pool)} ETR players (incl. K/DST with a gamma placeholder); {n_draw} draws; 14 scores per player; independent draws.",
           f"- sweep cost: {tb:.0f}s for one slate (3 solves per draw-score, ~{1000*tb/(len(pool)*14*n_draw):.1f} ms per draw-score). No field model needed.",
           f"- extra lines: g96 = best lineup reaches 0.96 x optimum (real top-0.1% line), g98 = 0.98 x (near-optimal).",
           f"- lines: GOOD = best lineup around him reaches {R_TOP} x optimum (real top-1% line); BAD = best lineup stays under {R_CASH} x (real cash line).",
           "- tipping point = score where the probability first reaches the level (25/50/75%); bad50 = highest score at which BAD is still >=50% likely. NaN = never within the sweep range.\n",
           "## Base run (rounded)\n```\n" + T0[show].round(1).to_string(index=False) + "\n```\n",
           "## Full CPT/FLEX 25/50/75 tipping points\n```\n" + T0[["player", "sal"] + cols].round(1).to_string(index=False) + "\n```\n",
           f"## Sensitivity: every ETR mean multiplied by an independent uniform(0.8, 1.2)\n"
           f"- median absolute change in a tipping point: {np.nanmedian(diff.values):.2f} pts; 90th percentile {np.nanpercentile(diff.values, 90):.2f} pts; "
           f"median relative change {100*np.nanmedian(rel.values):.1f}%\n"
           "```\n" + pd.concat([T0[["player"]], diff[["CPT_opt50", "CPT_good50", "FLX_opt50", "FLX_good50"]]], axis=1).round(1).to_string(index=False) + "\n```"]
    (OUT / "phase0_tiers_best.md").write_text("\n".join(rep), encoding="utf-8"); print("\n".join(rep))


if __name__ == "__main__":
    main()
