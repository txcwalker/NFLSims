"""Phase 2 noise check: how much do tipping points move with the random seed and the number of draws?

Inputs : week 14 TNF ETR showdown file (same as phase2_run_slate.py), 3 runs of 150 draws (seeds 1-3) and one of 600 draws.
Outputs: printed median / 90th-percentile absolute differences (points) between each 150-draw run and the 600-draw run.
Purpose: decide how many draws the site needs and how many decimals are honest to show (rule of thumb from the sim work:
         anything under the noise level is not a real difference between two players).
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase2_noise_check.py [workers]
"""
import sys
from pathlib import Path
import pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
from src.api.etr_projections import load_etr_rows, SHOWDOWN_POSITIONS  # noqa: E402


def main():
    workers = int(sys.argv[1]) if len(sys.argv) > 1 else 12
    rows = load_etr_rows(str(ROOT / "data/etr/week 14/TNF/DK NFL Showdown Projections.csv"), SHOWDOWN_POSITIONS)
    pool = pd.DataFrame([dict(name=r["name"], pos=r["pos"], team=r["team"], salary=r["salary"], mean=r["mean"], ceiling=r["ceiling"])
                         for r in rows]).sort_values("salary", ascending=False).reset_index(drop=True)
    m = lc.Marginals(lc.load_pools()); T = []
    for seed, n in ((1, 150), (2, 150), (3, 150), (4, 600)):
        r = lc.tipping_curves(pool, m, n_draw=n, seed=seed, workers=workers)
        T.append(lc.player_table(pool, m, r).set_index("name"))
    cols = ["cpt_opt_lo", "flex_opt_lo", "flex_opt_hi", "cpt_top1_lo", "flex_top1_lo"]
    base = T[3][cols].astype(float)
    for i in range(3):
        d = (T[i][cols].astype(float) - base).abs()
        print(f"150-draw seed {i+1} vs 600 draws: median |diff|", d.median().round(2).to_dict(), "| 90th pct", d.quantile(.9).round(2).to_dict())
    d = (T[0][cols].astype(float) - T[1][cols].astype(float)).abs()
    print("150-draw seed 1 vs seed 2: median |diff|", d.median().round(2).to_dict())
    print(base.round(1).head(6).to_string())


if __name__ == "__main__":
    main()
