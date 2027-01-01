"""Phase 2 runner: tipping curves for one showdown slate from an ETR showdown file.

Inputs : ETR showdown CSV (default: week 14 TNF MIN @ NE), shape pools from src/nfl_sim/models/lineup_conditions_v_0_1_0.
Outputs: data/interim/lineup_conditions/<slate>_tipping.json (gitignored: it carries ETR numbers) and a printed table.
Purpose: run the Phase 2 engine (src/api/lineup_conditions.tipping_curves) once per slate, then show for every player the scores at
         which he becomes the optimal captain / optimal flex / a top-1%-line lineup piece, and the score below which the best
         lineup around him is more likely than not to miss the top-1% line.
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase2_run_slate.py [etr_csv] [draws] [workers] [seed]
"""
import json, sys, time
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
from src.api.etr_projections import load_etr_rows, SHOWDOWN_POSITIONS  # noqa: E402

DEFAULT = ROOT / "data" / "etr" / "week 14" / "TNF" / "DK NFL Showdown Projections.csv"
OUT = ROOT / "data" / "interim" / "lineup_conditions"


def fmt(v):
    return "  -  " if v is None or (isinstance(v, float) and np.isnan(v)) else f"{v:5.1f}"


def main():
    path = Path(sys.argv[1]) if len(sys.argv) > 1 else DEFAULT
    n_draw = int(sys.argv[2]) if len(sys.argv) > 2 else 150
    seed = int(sys.argv[4]) if len(sys.argv) > 4 else 21
    workers = int(sys.argv[3]) if len(sys.argv) > 3 else 8
    rows = load_etr_rows(str(path), SHOWDOWN_POSITIONS)
    pool = pd.DataFrame([dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], mean=r["mean"], ceiling=r["ceiling"],
                              own_total=r["own_total"], own_cpt=r["own_cpt"]) for r in rows]).sort_values("salary", ascending=False).reset_index(drop=True)
    marg = lc.Marginals(lc.load_pools())
    t0 = time.time(); res = lc.tipping_curves(pool, marg, n_draw=n_draw, seed=seed, workers=workers); dt = time.time() - t0
    tab = lc.player_table(pool, marg, res).merge(pool[["name", "own_total", "own_cpt"]], on="name")
    tab["own_flex"] = tab.own_total - tab.own_cpt
    print(f"{len(pool)} players, {len(res['groups'])} (pos, salary) groups, {n_draw} draws, {workers} workers: {dt:.0f}s\n")
    print("name                 pos  salary  ETR  | CPT: optimal>=  top1>=  P(reach) own% | FLEX: optimal range   top1>=  P(in range) own%")
    for r in tab.itertuples():
        print(f"{r.name[:20]:20s} {r.pos:3s} {r.salary:6d} {r.mean:5.1f} |      {fmt(r.cpt_opt_lo)}  {fmt(r.cpt_top1_lo)}  {r.p_cpt_opt if r.p_cpt_opt is not None else float('nan'):6.1%} {r.own_cpt or 0:5.1f} |"
              f"      {fmt(r.flex_opt_lo)} - {fmt(r.flex_opt_hi)}   {fmt(r.flex_top1_lo)}  {r.p_flex_opt if r.p_flex_opt is not None else float('nan'):6.1%} {r.own_flex or 0:5.1f}")
    OUT.mkdir(parents=True, exist_ok=True)
    def clean(o):
        if isinstance(o, np.ndarray): return o.round(4).tolist()
        if isinstance(o, dict): return {str(k): clean(v) for k, v in o.items()}
        if isinstance(o, (list, tuple)): return [clean(x) for x in o]
        if isinstance(o, (np.floating, np.integer)): return o.item()
        return o
    (OUT / f"{path.parent.name}_w{path.parts[-3].split()[-1]}_tipping.json").write_text(json.dumps(clean(res)), encoding="utf-8")
    tab.to_csv(OUT / "last_player_table.csv", index=False)


if __name__ == "__main__":
    main()
