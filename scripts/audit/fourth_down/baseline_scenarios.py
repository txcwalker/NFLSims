"""
baseline_scenarios.py -- baseline grid for the 4th-down engine (2026-11-07).

Inputs : none (calls src.live.decision_engine.evaluate_fourth_down directly).
Outputs: a table on stdout; redirect to docs/audit/fourth_down_audit/baseline_scenarios.txt.
Purpose: Cam's baseline request -- Q2 and Q3, one-score games (score diff -8..+8), at the
         opponent's 30 (yardline_100 = 30) and our own 30 (yardline_100 = 70), for several
         distances. 7:30 left in the quarter, 3 timeouts each. In Q2 the second-half-kickoff flag
         is unknown, so WP is averaged over both possibilities (the same thing the manual
         calculator does for "Unknown").
Run    : venv\\Scripts\\python.exe scripts/audit/fourth_down/baseline_scenarios.py
"""
import os
import sys
import warnings

warnings.filterwarnings("ignore")
sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", "..")))

from src.live.decision_engine import evaluate_fourth_down  # noqa: E402

QUARTERS = {2: 1800 + 450, 3: 900 + 450}     # game_seconds_remaining with 7:30 left in the quarter
SPOTS = {"opp 30": 30, "own 30": 70}          # yardline_100
DISTANCES = [1, 3, 5, 8]
DIFFS = list(range(-8, 9))


def cell(r, key):
    v = r[key]
    return "  -- " if v is None else f"{v * 100:5.1f}"


def main():
    for q, secs in QUARTERS.items():
        for spot, yl in SPOTS.items():
            for d in DISTANCES:
                print(f"\nQ{q}, 7:30 left, {spot}, 4th & {d}  (3 TO each; "
                      f"{'2H kick unknown' if q == 2 else '2nd half'})")
                print(f"{'diff':>5} {'now':>6} {'GO':>6} {'PUNT':>6} {'FG':>6}  {'conv%':>6} {'FG%':>5}  best  margin")
                for diff in DIFFS:
                    st = {"down": 4, "yardline_100": yl, "ydstogo": d, "game_seconds_remaining": secs,
                          "score_differential": diff, "posteam_timeouts_remaining": 3,
                          "defteam_timeouts_remaining": 3, "receive_2h_ko": None if q == 2 else 0.0}
                    r = evaluate_fourth_down(st)
                    opts = {"go": r["go_for_it_ev"], "punt": r["punt_wp"], "fg": r["field_goal_ev"]}
                    live = sorted([(v, k) for k, v in opts.items() if v is not None], reverse=True)
                    margin = (live[0][0] - live[1][0]) * 100 if len(live) > 1 else float("nan")
                    print(f"{diff:>+5} {r['base_wp'] * 100:6.1f} {cell(r, 'go_for_it_ev'):>6} {cell(r, 'punt_wp'):>6} "
                          f"{cell(r, 'field_goal_ev'):>6}  {r['fd_prob'] * 100:6.1f} {r['fg_prob'] * 100:5.1f}  "
                          f"{live[0][1]:<4} {margin:5.1f}")


if __name__ == "__main__":
    main()
