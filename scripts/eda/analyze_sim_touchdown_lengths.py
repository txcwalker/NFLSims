"""Sim vs real touchdown-length distribution (companion to analyze_touchdown_lengths.py).

Purpose: does the engine produce the same offensive-TD length distribution (esp. the 1-yard share)
as real 2021-2025 play-by-play? Drives NFLGameEngine directly (BatchSimulator does not expose
per-play state) and, after every simulate_play_step(), flags offensive scrimmage TDs.

Detection (the engine has no per-play TD hook): on a step where last_play_scrimmage_mask is set and
the play is a pass/run, the possessing team's score rose by exactly 7 (engine awards a flat +7 per
TD, no PAT logic -- AGENTS.md section 0). Defensive TDs raise the OTHER team's score so they never
match; kickoff/punt/return TDs are not scrimmage lanes. Length = last_play_pre_yardline_100.

Inputs : real baseline from the cached PBP of analyze_touchdown_lengths.py; sim = 2025 weeks 1-4
         real matchups (same sample the full audit uses), year=2025 DNA, N iterations per matchup.
Outputs: docs/eda_outputs/touchdown_lengths/sim_vs_real_*.{csv,png}, sim_vs_real_summary.json
Usage  : venv\\Scripts\\python.exe scripts/eda/analyze_sim_touchdown_lengths.py [N_per_matchup]
"""
import json
import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from scipy import stats

sys.path.append(os.getcwd())
sys.path.append(os.path.join("scripts", "eda"))
from analyze_touchdown_lengths import BASE_YEARS, OUT, load, offensive_tds  # noqa: E402
from src.nfl_sim.batch import BatchSimulator  # noqa: E402
from src.nfl_sim.game_engine import NFLGameEngine  # noqa: E402

BUCKETS = [("1", 1, 1), ("2-3", 2, 3), ("4-9", 4, 9), ("10-19", 10, 19), ("20-39", 20, 39), ("40+", 40, 100)]


def sim_tds(n_per_matchup):
    """Input: iterations per matchup. Output: DataFrame of sim offensive TDs (length, kind)."""
    sched = pd.read_csv("data/external/schedule_2025.csv")
    games = sched[(sched["week"].isin([1, 2, 3, 4])) & (sched["game_type"] == "REG")]
    rows = []
    for _, g in games.iterrows():
        away, home = g["away_team"], g["home_team"]
        print(f"Simulating {away} @ {home} (N={n_per_matchup})", flush=True)
        batch = BatchSimulator(away, home, year=2025)
        eng = NFLGameEngine(away, home, year=2025, dna=batch.dna, team_coaches=batch.team_coaches,
                            rosters=batch.rosters, trench_tiers=batch.trench_tiers, N=n_per_matchup)
        while not np.all(eng.game_over):
            pre_poss = eng.possession_is_away.copy()
            pre_a, pre_h = eng.score_away.copy(), eng.score_home.copy()
            eng.simulate_play_step()
            off_gain = np.where(pre_poss, eng.score_away - pre_a, eng.score_home - pre_h)
            m = (eng.last_play_scrimmage_mask & (eng.last_play_is_pass | eng.last_play_is_run)
                 & ~eng.last_play_is_sack & (off_gain == 7))
            if m.any():
                for ln, is_pass in zip(eng.last_play_pre_yardline_100[m], eng.last_play_is_pass[m]):
                    rows.append((int(ln), "pass" if is_pass else "rush"))
    return pd.DataFrame(rows, columns=["length", "kind"])


def bucket_shares(s):
    """Input: length Series. Output: dict bucket -> % of TDs."""
    return {n: round(100 * s.between(lo, hi).mean(), 2) for n, lo, hi in BUCKETS}


def main():
    n = int(next((a for a in sys.argv[1:] if a.isdigit()), 200))
    real = offensive_tds(load()).query("season in @BASE_YEARS")
    raw_path = os.path.join(OUT, "sim_tds_raw.csv.gz")
    if "--from-raw" in sys.argv:  # reuse the saved sim TDs instead of re-simulating (~1 hr at N=60)
        sim = pd.read_csv(raw_path)
    else:
        sim = sim_tds(n)
        sim.to_csv(raw_path, index=False)
    n_zero = int((sim["length"] < 1).sum())  # engine artifact: a TD "from" the 0-yard line; excluded from buckets
    sim = sim[sim["length"] >= 1].reset_index(drop=True)
    sched = pd.read_csv("data/external/schedule_2025.csv")
    n_games = int(len(sched[(sched["week"].isin([1, 2, 3, 4])) & (sched["game_type"] == "REG")]) * n)

    rb, sb = bucket_shares(real["length"]), bucket_shares(sim["length"])
    cmp_df = pd.DataFrame({"real_pct": rb, "sim_pct": sb})
    cmp_df["diff_pp"] = (cmp_df["sim_pct"] - cmp_df["real_pct"]).round(2)
    cmp_df.to_csv(os.path.join(OUT, "sim_vs_real_buckets.csv"))

    # Bucket-count chi-square: sim counts vs real proportions (real is a 6k-TD sample, treated as truth).
    obs = np.array([sim["length"].between(lo, hi).sum() for _, lo, hi in BUCKETS])
    exp = np.array([real["length"].between(lo, hi).mean() for _, lo, hi in BUCKETS]) * len(sim)
    chi = stats.chisquare(obs, exp)
    ks = stats.ks_2samp(real["length"], sim["length"])

    kind = {k: {"real_one_yd_pct": round(100 * (real[real.kind == k]["length"] == 1).mean(), 2),
                "sim_one_yd_pct": round(100 * (sim[sim.kind == k]["length"] == 1).mean(), 2),
                "real_share_of_tds_pct": round(100 * (real.kind == k).mean(), 2),
                "sim_share_of_tds_pct": round(100 * (sim.kind == k).mean(), 2)} for k in ("rush", "pass")}

    summary = {
        "sim_games": n_games,
        "sim_tds": int(len(sim)), "sim_zero_length_tds_dropped": n_zero, "real_tds": int(len(real)),
        "one_yd_pct": {"real": round(100 * (real["length"] == 1).mean(), 2), "sim": round(100 * (sim["length"] == 1).mean(), 2)},
        "median_len": {"real": float(real["length"].median()), "sim": float(sim["length"].median())},
        "mean_len": {"real": round(float(real["length"].mean()), 2), "sim": round(float(sim["length"].mean()), 2)},
        "off_tds_per_game_sim": round(len(sim) / n_games, 3),
        "by_kind": kind, "bucket_chi2_p": float(chi.pvalue), "ks_stat": round(float(ks.statistic), 4), "ks_p": float(ks.pvalue),
    }
    with open(os.path.join(OUT, "sim_vs_real_summary.json"), "w") as f:
        json.dump(summary, f, indent=2)

    fig, ax = plt.subplots(figsize=(11, 5))
    bins = np.arange(0.5, 100.5, 1)
    ax.hist(real["length"], bins=bins, density=True, histtype="step", lw=1.6, label="real 2021-25", color="#3b6ea5")
    ax.hist(sim["length"], bins=bins, density=True, histtype="step", lw=1.6, label="sim", color="#e08a2e")
    ax.set_yscale("log")
    ax.set_xlabel("TD length (yards from goal line at snap)")
    ax.set_ylabel("Share of TDs (log scale)")
    ax.set_title(f"TD length: sim vs real (sim n={len(sim):,})")
    ax.legend()
    fig.tight_layout()
    fig.savefig(os.path.join(OUT, "sim_vs_real_histogram.png"), dpi=130)
    print(json.dumps(summary, indent=2))
    print(cmp_df)


if __name__ == "__main__":
    main()
