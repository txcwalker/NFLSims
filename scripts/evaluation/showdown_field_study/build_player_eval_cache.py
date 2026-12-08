"""Build the graded player-game cache the Phase 3b scripts read.

Inputs : data/interim/dfs_week_N_players.parquet (sims) + real stat lines (src.evaluation.player_actuals) via
         src.evaluation.player_proj_eval.build_player_eval.
Outputs: data/interim/showdown_field_study/player_eval_w1_7.parquet   graded QB/RB/WR/TE player-games (sim mean/quantiles/PIT + actual)
         data/interim/showdown_field_study/player_noline_w1_7.parquet projected players with no real stat line
         data/interim/showdown_field_study/player_unproj_w1_7.parquet real lines the sim had no player for
Purpose: phase3b_calibration / ladder / anchor / volume_eff / ceiling all start from this table. ~80 s.
Usage  : python scripts/evaluation/showdown_field_study/build_player_eval_cache.py [last_week]   (default 7; the filename keeps
         'w1_7' because the scripts read that name - rerun after more weeks finish and update the name in one place if widening).
"""
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.evaluation import player_proj_eval as e          # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"


def main():
    last = int(sys.argv[1]) if len(sys.argv) > 1 else 7
    g, m, u = e.build_player_eval(2026, weeks=list(range(1, last + 1)))
    CACHE.mkdir(parents=True, exist_ok=True)
    g.to_parquet(CACHE / "player_eval_w1_7.parquet"); m.to_parquet(CACHE / "player_noline_w1_7.parquet"); u.to_parquet(CACHE / "player_unproj_w1_7.parquet")
    print(len(g), "graded,", len(m), "no stat line,", len(u), "unprojected")


if __name__ == "__main__":
    main()
