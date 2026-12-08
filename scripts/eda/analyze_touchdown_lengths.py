"""Touchdown length EDA: how often are offensive TDs from 1 yard, and which teams deviate?

Purpose: (1) count and share of 1-yard offensive TDs, 2021-2025 combined, each season, and the
current season to date; (2) histogram of TD length (yards from the goal line at the snap);
(3) which teams deviate from the league norm, with a binomial test so we do not mistake
small-sample noise for a real team trait; (4) the same per-team median TD length.

Definitions (stated so a later session does not redo the debate):
  * "Offensive TD" = regular-season rushing or passing TD scored by the possessing team
    (rush_touchdown / pass_touchdown == 1, td_team == posteam). Return, fumble-return and
    defensive TDs are excluded; they are not drives the offense finished.
  * "Length" = yardline_100 at the snap (yards from the goal line). For scrimmage TDs this
    equals yards gained on the play. 1-yard TD = length 1.
  * Baseline window = 2021-2025 (5 complete seasons); current season is shown separately.
  * Penalty-nullified plays are dropped by nflverse's own flags, so no extra filtering.

Inputs : nflverse PBP via nfl_data_py (cached slim parquet, data/interim/_td_length_pbp_cache.parquet)
Outputs: docs/eda_outputs/touchdown_lengths/{*.csv, *.png, summary.json}
         (the report .md next to them is hand-written from these numbers)
Usage  : venv\\Scripts\\python.exe scripts/eda/analyze_touchdown_lengths.py [--refresh]
"""
import json
import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import nfl_data_py as nfl
import numpy as np
import pandas as pd
from scipy import stats

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))))

OUT = os.path.join("docs", "eda_outputs", "touchdown_lengths")
CACHE = os.path.join("data", "interim", "_td_length_pbp_cache.parquet")
BASE_YEARS = list(range(2021, 2026))
CURRENT = 2026
COLS = ["game_id", "season", "season_type", "week", "posteam", "defteam", "td_team",
        "rush_touchdown", "pass_touchdown", "yardline_100", "yards_gained", "play_type"]


def load(refresh=False):
    """Inputs: refresh (bool) -- force re-pull. Output: slim regular-season PBP DataFrame (cached).
    The cache is also re-pulled when the current season has gained weeks since it was written."""
    if os.path.exists(CACHE) and not refresh:
        df = pd.read_parquet(CACHE)
        from src.data_pipeline.nflverse_schedule import import_schedules
        latest = import_schedules([CURRENT])
        done = latest[(latest["game_type"] == "REG") & latest["result"].notna()]["week"].max()
        if pd.isna(done) or df[df["season"] == CURRENT]["week"].max() >= done:
            return df
    df = nfl.import_pbp_data(BASE_YEARS + [CURRENT], columns=COLS, include_participation=False)
    df = df[df["season_type"] == "REG"].copy()
    os.makedirs(os.path.dirname(CACHE), exist_ok=True)
    df.to_parquet(CACHE)
    return df


def offensive_tds(df):
    """Inputs: PBP. Output: one row per offensive scrimmage TD with `length` and `kind` (rush/pass)."""
    td = df[((df["rush_touchdown"] == 1) | (df["pass_touchdown"] == 1)) & (df["td_team"] == df["posteam"])].copy()
    td["length"] = td["yardline_100"].astype(int)
    td["kind"] = np.where(td["rush_touchdown"] == 1, "rush", "pass")
    return td


def share_table(td, by):
    """Inputs: TD frame, grouping column(s). Output: n TDs, n 1-yd TDs, share, per group."""
    g = td.groupby(by)
    t = g.size().rename("tds").to_frame()
    t["one_yd"] = g["length"].apply(lambda s: int((s == 1).sum()))
    t["one_yd_pct"] = (100 * t["one_yd"] / t["tds"]).round(2)
    t["median_len"] = g["length"].median()
    t["mean_len"] = g["length"].mean().round(2)
    return t.reset_index()


def team_deviation(td, side):
    """Inputs: TDs, side ('posteam' offense scored / 'defteam' defense allowed).
    Output: per-team 1-yd share vs league (binomial two-sided p) and median length vs league
    (Mann-Whitney U p). Over the baseline window only."""
    league_p = (td["length"] == 1).mean()
    rows = []
    for team, g in td.groupby(side):
        n, k = len(g), int((g["length"] == 1).sum())
        rest = td[td[side] != team]["length"]
        rows.append({
            "team": team, "tds": n, "one_yd": k, "one_yd_pct": round(100 * k / n, 2),
            "league_pct": round(100 * league_p, 2),
            "diff_pp": round(100 * (k / n - league_p), 2),
            "binom_p": round(stats.binomtest(k, n, league_p).pvalue, 4),
            "median_len": g["length"].median(), "league_median": td["length"].median(),
            "mw_p": round(stats.mannwhitneyu(g["length"], rest).pvalue, 4),
        })
    return pd.DataFrame(rows).sort_values("diff_pp", ascending=False)


def dispersion_check(td):
    """Inputs: baseline TDs. Output: dict. Do team-seasons vary MORE than pure chance would
    produce? Compares the observed variance of team-season 1-yd share to the variance of 2,000
    simulated leagues where every TD is a 1-yd TD with the same league probability."""
    ts = td.groupby(["posteam", "season"])["length"].agg(n="size", k=lambda s: (s == 1).sum())
    p = ts["k"].sum() / ts["n"].sum()
    obs = (ts["k"] / ts["n"]).var()
    rng = np.random.default_rng(2026)
    sims = [(rng.binomial(ts["n"], p) / ts["n"]).var() for _ in range(2000)]
    return {"team_seasons": int(len(ts)), "observed_var": round(float(obs), 6),
            "chance_var_mean": round(float(np.mean(sims)), 6),
            "p_value_obs_ge_chance": round(float((np.array(sims) >= obs).mean()), 4)}


def plot_hist(td, path):
    """Histogram of TD length (1-yd bins) for the baseline window, rush vs pass stacked."""
    fig, ax = plt.subplots(figsize=(11, 5))
    bins = np.arange(0.5, 100.5, 1)
    ax.hist([td[td["kind"] == "rush"]["length"], td[td["kind"] == "pass"]["length"]], bins=bins,
            stacked=True, label=["rush", "pass"], color=["#3b6ea5", "#e08a2e"])
    ax.set_xlabel("TD length (yards from goal line at snap)")
    ax.set_ylabel("Touchdowns")
    ax.set_title(f"Offensive TD length, {BASE_YEARS[0]}-{BASE_YEARS[-1]} regular seasons (n={len(td):,})")
    ax.legend()
    fig.tight_layout()
    fig.savefig(path, dpi=130)
    plt.close(fig)


def plot_team_dev(dev, path):
    """Dot plot of team 1-yd share vs league with ~95% binomial band widening for small n."""
    d = dev.sort_values("one_yd_pct")
    lp = d["league_pct"].iloc[0] / 100
    fig, ax = plt.subplots(figsize=(8, 9))
    se = 100 * np.sqrt(lp * (1 - lp) / d["tds"])
    ax.errorbar(d["one_yd_pct"], d["team"], xerr=1.96 * se, fmt="o", color="#3b6ea5", ecolor="#b9c7d8")
    ax.axvline(100 * lp, color="#888", ls="--", label=f"league {100 * lp:.1f}%")
    ax.set_xlabel("1-yard share of offensive TDs (%)  [bars = 95% chance band for that team's TD count]")
    ax.set_title(f"Team 1-yd TD share, {BASE_YEARS[0]}-{BASE_YEARS[-1]}")
    ax.legend()
    fig.tight_layout()
    fig.savefig(path, dpi=130)
    plt.close(fig)


def main():
    os.makedirs(OUT, exist_ok=True)
    df = load(refresh="--refresh" in sys.argv)
    td = offensive_tds(df)
    base = td[td["season"].isin(BASE_YEARS)]
    cur = td[td["season"] == CURRENT]

    by_year = share_table(td, "season")
    by_year.to_csv(os.path.join(OUT, "one_yard_by_season.csv"), index=False)
    by_year_kind = share_table(td, ["season", "kind"])
    by_year_kind.to_csv(os.path.join(OUT, "one_yard_by_season_kind.csv"), index=False)
    total = share_table(base.assign(window="2021-2025"), "window")

    hist = base.groupby("length").size().rename("tds").reset_index()
    hist["pct"] = (100 * hist["tds"] / hist["tds"].sum()).round(3)
    hist.to_csv(os.path.join(OUT, "td_length_histogram_2021_2025.csv"), index=False)

    dev_off = team_deviation(base, "posteam")
    dev_def = team_deviation(base, "defteam")
    dev_off.to_csv(os.path.join(OUT, "team_deviation_offense.csv"), index=False)
    dev_def.to_csv(os.path.join(OUT, "team_deviation_defense.csv"), index=False)
    cur_team = share_table(cur, "posteam")
    cur_team.to_csv(os.path.join(OUT, "team_current_season.csv"), index=False)

    plot_hist(base, os.path.join(OUT, "td_length_histogram.png"))
    plot_team_dev(dev_off, os.path.join(OUT, "team_one_yard_share.png"))

    summary = {
        "baseline_total": total.to_dict("records")[0],
        "by_season": by_year.to_dict("records"),
        "current_season_weeks_through": int(df[df["season"] == CURRENT]["week"].max()),
        "length_percentiles_2021_2025": {str(q): float(np.percentile(base["length"], q)) for q in (10, 25, 50, 75, 90)},
        "share_of_tds_by_bucket_pct": {
            "1": round(100 * (base["length"] == 1).mean(), 2),
            "2-3": round(100 * base["length"].between(2, 3).mean(), 2),
            "4-9": round(100 * base["length"].between(4, 9).mean(), 2),
            "10-19": round(100 * base["length"].between(10, 19).mean(), 2),
            "20-39": round(100 * base["length"].between(20, 39).mean(), 2),
            "40+": round(100 * (base["length"] >= 40).mean(), 2)},
        "dispersion_team_seasons": dispersion_check(base),
        "teams_offense_binom_p_lt_0.05": dev_off[dev_off["binom_p"] < 0.05]["team"].tolist(),
        "teams_defense_binom_p_lt_0.05": dev_def[dev_def["binom_p"] < 0.05]["team"].tolist(),
        "teams_offense_median_len_mw_p_lt_0.05": dev_off[dev_off["mw_p"] < 0.05]["team"].tolist(),
        "n_teams_tested": int(len(dev_off)),
    }
    with open(os.path.join(OUT, "summary.json"), "w") as f:
        json.dump(summary, f, indent=2, default=str)
    print(json.dumps(summary, indent=2, default=str))
    print("\nTop/bottom offense 1-yd share:")
    print(dev_off.head(5).to_string(index=False))
    print(dev_off.tail(5).to_string(index=False))


if __name__ == "__main__":
    main()
