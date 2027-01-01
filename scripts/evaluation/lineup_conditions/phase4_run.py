"""Phase 4, step A: run the tipping-curve engine on every finished Showdown slate that has real scores.

Inputs : phase4_data.load_slates() / salary_projection() (salaries at lock + real points; projection = leave-one-week-out salary
         regression, deliberately crude -- Cam's hypothesis is that projections barely matter, so this is the weakest sensible input).
Outputs: data/interim/lineup_conditions/phase4/<week>_<folder>.json (gitignored) holding the grid, one curve per (pos, salary)
         group and slot, and the players' groups. phase4_evaluate.py compares them with what REALLY happened.
Purpose: the engine is run exactly as the site runs it (Marginals from the shipped shape pools, independent draws), except the
         pool means come from the salary regression and the ceiling from DEFAULT_CEIL_RATIO because no ETR file exists for these
         slates. Weeks 13/14 slates could be rerun with ETR files for a second look (not done here: ETR numbers stay out of docs).
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase4_run.py [draws] [workers] [max_slates]
"""
import json, sys, time
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
import phase4_data as P  # noqa: E402

OUT = ROOT / "data" / "interim" / "lineup_conditions" / "phase4"


def make_pool(df: pd.DataFrame) -> pd.DataFrame:
    """Engine pool from a slate frame (needs name, team, pos, salary, proj). Ceiling = default per-position ratio x mean."""
    pool = df[["name", "team", "pos", "salary", "proj"]].rename(columns={"proj": "mean"}).copy()
    pool["ceiling"] = [m * lc.DEFAULT_CEIL_RATIO[p] for m, p in zip(pool["mean"], pool.pos)]
    return pool.reset_index(drop=True)


def main():
    n_draw = int(sys.argv[1]) if len(sys.argv) > 1 else 150
    workers = int(sys.argv[2]) if len(sys.argv) > 2 else 8
    max_sl = int(sys.argv[3]) if len(sys.argv) > 3 else 999
    OUT.mkdir(parents=True, exist_ok=True)
    slates = P.salary_projection(P.load_slates())[:max_sl]
    marg = lc.Marginals(lc.load_pools())
    for sl in slates:
        path = OUT / f"w{sl['week']:02d}_{sl['folder']}.json"
        if path.exists():
            print("have", path.name); continue
        pool = make_pool(sl["df"])
        t0 = time.time()
        res = lc.tipping_curves(pool, marg, n_draw=n_draw, seed=21, workers=workers)
        groups = [dict(pos=g["pos"], salary=int(g["salary"]), cpt=g["cpt"]["curves"].round(4).tolist(), flex=g["flex"]["curves"].round(4).tolist())
                  for g in res["groups"]]
        path.write_text(json.dumps(dict(week=sl["week"], folder=sl["folder"], n_draw=n_draw, grid=res["grid"].tolist(), groups=groups)), encoding="utf-8")
        print(f"{path.name}: {len(pool)} players, {len(groups)} groups, {time.time()-t0:.0f}s", flush=True)


if __name__ == "__main__":
    main()
