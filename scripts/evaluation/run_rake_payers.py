"""Compute rake-payer shares (src/evaluation/rake_payers.py) for settled weeks.

    venv\\Scripts\\python.exe scripts/evaluation/run_rake_payers.py --weeks 1 2 3 4 5
    ... --weeks 5 --stems firstdown_1_20max      # one contest, to check timing
    ... --sample 20000                           # score fewer entries per contest

Writes data/eval/<year>/rake_payers/week_NN.json (regenerable; the API
/api/eval/rake_payers only reads it -- the compute is a few minutes a week).
Needs, per contest: the saved payout table (snapshot_contest_payouts.py), the
downloaded standings CSV, and that week's sim (dfs_week_N_players.parquet).
Classic main slate only. A run with --stems REPLACES that week's file, so
rerun the whole week afterwards if you used it for a spot check.
"""
import argparse
import os
import sys

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..")))
from src.evaluation import rake_payers  # noqa: E402


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--weeks", type=int, nargs="+", required=True)
    ap.add_argument("--stems", nargs="+", help="only these contest stems (e.g. firstdown_1_20max)")
    ap.add_argument("--sample", type=int, default=40000, help="max entries scored per contest (seeded random sample)")
    args = ap.parse_args()
    for wk in args.weeks:
        payload = rake_payers.run_week(args.year, wk, args.stems, args.sample)
        for c in payload["contests"]:
            z = (c.get("zones") or {}).get(rake_payers.STRICT_ZONE) or {}
            print(f"week {wk}  {c['name'][:48]:48s} fee ${c.get('entry_fee')}  field {c.get('field_entries'):,}"
                  f"  rake {c.get('rake_pct_post')}%  rake payers {z.get('rake_payer_pct')}%  ({c.get('seconds')}s)")


if __name__ == "__main__":
    main()
