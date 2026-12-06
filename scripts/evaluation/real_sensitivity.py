"""Sim sensitivity, PHASE 4a: what do REAL games say moves points scored?

Purpose
    The sim's tornado (sim_sensitivity.py) says how much the ENGINE moves when an input moves 1 sigma.
    This script asks the same question of real NFL games 2021-2026, so the two can be laid side by side:
    regress a team's points scored in a game on standardized, point-in-time team-strength features
    (own offense + opponent defense) and report points per +1 sigma.

Point-in-time rule (no leakage)
    Every feature for game g uses ONLY games played before g: this season's games to date, blended with
    last season's full-season rate via a pseudo-count (PRIOR_GAMES games of prior-season volume). Week 1 is
    therefore mostly last season, week 17 mostly this season -- the same information a sim would have.

Inputs : play-by-play via nfl_data_py (cached at data/interim/_real_sens_pbp.parquet, gitignored).
Outputs: docs/eda_outputs/sim_sensitivity/phase4_real_effects.md, data/eval/2026/sensitivity/phase4_real.json.
Usage  : venv\\Scripts\\python.exe scripts/evaluation/real_sensitivity.py [--refresh] [--first 2021] [--last 2026]

Caveats built into the numbers (also printed in the report)
    * Observational: these are association sizes, attenuated by measurement noise in the features
      (a team's pre-game cpoe estimate is a noisy read of its true talent). Sim effects are causal do()
      effects. Compare RANKINGS and order of magnitude, never exact equality.
    * Team-level proxies: PBP has no OL/DL or WR1 breakdown, so "cpoe" is the team's passing, not the QB alone.
"""
import argparse
import json
import os

import numpy as np
import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
CACHE = os.path.join(ROOT, "data", "interim", "_real_sens_pbp.parquet")
OUT_MD = os.path.join(ROOT, "docs", "eda_outputs", "sim_sensitivity")
OUT_JSON = os.path.join(ROOT, "data", "eval", "2026", "sensitivity")
PRIOR_GAMES = 4   # pseudo-count: prior season counts as this many games of volume

PBP_COLS = ["game_id", "season", "week", "season_type", "posteam", "defteam", "home_team", "away_team",
            "pass", "rush", "sack", "qb_hit", "cpoe", "pass_attempt", "air_yards", "yards_gained",
            "pass_oe", "qb_scramble", "qb_kneel", "qb_spike", "home_score", "away_score"]

# feature -> (side, numerator col, denominator col). side: off = team's own offense, def = what its defense allowed/forced.
FEATURES = {
    "off_cpoe": ("off", "cpoe_sum", "cpoe_n"),
    "off_sack_rate_allowed": ("off", "sacks", "dropbacks"),
    "off_ypc": ("off", "rush_yds", "rushes"),
    "off_air_yards": ("off", "ay_sum", "ay_n"),
    "off_proe": ("off", "oe_sum", "oe_n"),
    "def_sack_rate": ("def", "sacks", "dropbacks"),
    "def_hit_rate": ("def", "hits", "dropbacks"),
    "def_ypc_allowed": ("def", "rush_yds", "rushes"),
    "def_cpoe_allowed": ("def", "cpoe_sum", "cpoe_n"),
}


def load_pbp(first, last, refresh):
    """Load (or pull + cache) regular-season PBP. Inputs: season range, refresh flag. Output: DataFrame."""
    if os.path.exists(CACHE) and not refresh:
        d = pd.read_parquet(CACHE)
        if d.season.min() <= first - 1 and d.season.max() >= last:
            return d
    import nfl_data_py as nfl
    d = nfl.import_pbp_data(list(range(first - 1, last + 1)), columns=PBP_COLS, downcast=True, cache=False)
    d = d[d.season_type == "REG"].copy()
    d.to_parquet(CACHE)
    return d


def team_game_table(d):
    """One row per (game, offense team) of raw counts. Output: DataFrame keyed game_id/team, incl. opponent + points."""
    d = d[(d.posteam.notna()) & (d.defteam.notna())].copy()
    d["dropback"] = (d["pass"] == 1).astype(int)
    d["attempt"] = ((d["pass_attempt"] == 1) & (d["sack"] != 1)).astype(int)
    d["is_rush"] = ((d["rush"] == 1) & (d["qb_scramble"] != 1) & (d["qb_kneel"] != 1) & (d["qb_spike"] != 1)).astype(int)
    d["cpoe_ok"] = d["cpoe"].notna().astype(int)
    d["ay_ok"] = (d["attempt"] == 1) & d["air_yards"].notna()
    d["oe_ok"] = (d["dropback"] == 1) & d["pass_oe"].notna()
    g = d.groupby(["game_id", "season", "week", "posteam", "defteam", "home_team", "away_team"], as_index=False).agg(
        dropbacks=("dropback", "sum"), sacks=("sack", "sum"), hits=("qb_hit", "sum"),
        cpoe_sum=("cpoe", "sum"), cpoe_n=("cpoe_ok", "sum"),
        rushes=("is_rush", "sum"), ay_n=("ay_ok", "sum"), oe_n=("oe_ok", "sum"),
        home_score=("home_score", "max"), away_score=("away_score", "max"))
    rush = d[d.is_rush == 1].groupby(["game_id", "posteam"]).yards_gained.sum().rename("rush_yds")
    ay = d[d.ay_ok].groupby(["game_id", "posteam"]).air_yards.sum().rename("ay_sum")
    oe = d[d.oe_ok].groupby(["game_id", "posteam"]).pass_oe.sum().rename("oe_sum")
    g = g.join(rush, on=["game_id", "posteam"]).join(ay, on=["game_id", "posteam"]).join(oe, on=["game_id", "posteam"])
    g[["rush_yds", "ay_sum", "oe_sum"]] = g[["rush_yds", "ay_sum", "oe_sum"]].fillna(0.0)
    g["is_home"] = (g.posteam == g.home_team).astype(int)
    g["points"] = np.where(g.is_home == 1, g.home_score, g.away_score)
    g["opp_points"] = np.where(g.is_home == 1, g.away_score, g.home_score)
    return g.rename(columns={"posteam": "team", "defteam": "opp"})


def point_in_time(tg, num, den, side):
    """Pre-game shrunken estimate of one rate for each (game, team). Inputs: team-game table, numerator and
    denominator column names, side ('off' = team's own offense rows, 'def' = opponent-offense rows against it).
    Output: DataFrame indexed (game_id, team) with est (pre-game estimate) plus that game's own n/dn; est = (S_num + K*dbar*p) / (S_den + K*dbar), S = this season's prior games,
    p/dbar = last season's rate and per-game denominator (K=PRIOR_GAMES). Purpose: leakage-free team strength."""
    key = "team" if side == "off" else "opp"
    rows = tg[["game_id", "season", "week", key, num, den]].rename(columns={key: "t", num: "n", den: "dn"})
    rows = rows.sort_values(["t", "season", "week"])
    tot = rows.groupby(["t", "season"]).agg(N=("n", "sum"), D=("dn", "sum"), G=("n", "size"))
    league = rows.groupby("season").agg(N=("n", "sum"), D=("dn", "sum"))
    rows["cn"] = rows.groupby(["t", "season"]).n.cumsum() - rows.n
    rows["cd"] = rows.groupby(["t", "season"]).dn.cumsum() - rows.dn
    est = []
    for r in rows.itertuples():
        pk = (r.t, r.season - 1)
        if pk in tot.index and tot.loc[pk, "D"] > 0:
            p, dbar = tot.loc[pk, "N"] / tot.loc[pk, "D"], tot.loc[pk, "D"] / tot.loc[pk, "G"]
        else:
            ls = league.loc[r.season - 1] if (r.season - 1) in league.index else league.loc[r.season]
            p, dbar = ls.N / ls.D, 0.0
        k = PRIOR_GAMES * dbar
        est.append((r.cn + k * p) / (r.cd + k) if (r.cd + k) > 0 else p)
    rows["est"] = est
    return rows.set_index(["game_id", "t"])[["est", "n", "dn"]]


def build_dataset(tg):
    """Team-game rows with every feature = own offense features + opponent-defense features (all point-in-time).
    Output: DataFrame with raw estimates (cols = FEATURES keys)."""
    ests = {}
    for name, (side, num, den) in FEATURES.items():
        # 'def' side uses rows of the opponent's offense; map back so the value belongs to the defending team
        s = point_in_time(tg, num, den, side)
        ests[name] = s
    out = tg[["game_id", "season", "week", "team", "opp", "is_home", "points", "opp_points"]].copy()
    for name, (side, _, _) in FEATURES.items():
        s = ests[name]["est"]
        if side == "off":    # own offense going in
            out[name] = [s.get((g, t), np.nan) for g, t in zip(out.game_id, out.team)]
        else:                # OPPONENT's defense going in: the defense of `opp`, who allowed these rows
            out[name] = [s.get((g, t), np.nan) for g, t in zip(out.game_id, out.opp)]
    return out.dropna(subset=list(FEATURES)).reset_index(drop=True)


# sim-side sigma (robust, across 32 teams) for the matching engine field, from phase1_inputs.csv
SIM_SIGMA = {"off_cpoe": 4.4335, "off_sack_rate_allowed": 0.033, "off_proe": 2.9891,
             "def_sack_rate": 0.0173, "def_hit_rate": 0.0194}


def calibration_slope(tg, name, first):
    """Noise correction for one feature. Regresses the team's realized single-game value (n/dn, weighted by dn) on its
    pre-game estimate. If the estimate is calibrated E[true | est] = a + c*est, then the points-on-estimate slope is
    beta_true * c, so beta_true = beta_est / c. Inputs: team-game table, feature name, first season kept.
    Output: (c, se_c). c near 1 = estimate is well calibrated; c well below 1 = estimate was over-dispersed (noisy)."""
    side, num, den = FEATURES[name]
    r = point_in_time(tg, num, den, side).reset_index()
    seas = tg.drop_duplicates("game_id").set_index("game_id").season
    r = r[(r.dn > 0) & (r.game_id.map(seas) >= first)]
    w = np.sqrt(r.dn.values)
    X = np.column_stack([np.ones(len(r)), r.est.values]) * w[:, None]
    c, se = ols_cluster(X, (r.n.values / r.dn.values) * w, r.game_id.values)
    return float(c[1]), float(se[1])


def ols_cluster(X, y, groups):
    """OLS with game-clustered SEs. Inputs: design (n x p, with intercept), y, cluster ids. Output: beta, se."""
    XtXi = np.linalg.inv(X.T @ X)
    b = XtXi @ X.T @ y
    e = y - X @ b
    meat = np.zeros((X.shape[1],) * 2)
    for gid in np.unique(groups):
        m = groups == gid
        s = X[m].T @ e[m]
        meat += np.outer(s, s)
    n, p = X.shape
    G = len(np.unique(groups))
    V = XtXi @ meat @ XtXi * (G / (G - 1)) * ((n - 1) / (n - p))
    return b, np.sqrt(np.diag(V))


def main():
    """Build the dataset, fit points ~ features, write markdown + json. Output: files; prints the table."""
    ap = argparse.ArgumentParser()
    ap.add_argument("--first", type=int, default=2021)
    ap.add_argument("--last", type=int, default=2025)
    ap.add_argument("--refresh", action="store_true")
    a = ap.parse_args()
    d = load_pbp(a.first, a.last, a.refresh)
    tg = team_game_table(d)
    df = build_dataset(tg)
    df = df[(df.season >= a.first) & (df.season <= a.last)].reset_index(drop=True)
    names = list(FEATURES)
    mu, sd = df[names].mean(), df[names].std()
    Z = (df[names] - mu) / sd
    X = np.column_stack([np.ones(len(df)), df.is_home.values, Z.values])
    y = df.points.values.astype(float)
    b, se = ols_cluster(X, y, df.game_id.values)
    def vif_of(j):
        """VIF of feature j: 1/(1-R^2) of regressing it on the other features. Output: float."""
        o, t = np.delete(Z.values, j, 1), Z.values[:, j]
        r = t - o @ np.linalg.lstsq(o, t, rcond=None)[0]
        return float((t @ t) / (r @ r))
    vif = [vif_of(j) for j in range(len(names))]
    ss_res = ((y - X @ b) ** 2).sum()
    r2 = 1 - ss_res / ((y - y.mean()) ** 2).sum()
    rows = []
    for j, nm in enumerate(names):
        side = FEATURES[nm][0]
        # margin effect: own-offense features move own points 1:1; a defense's feature moves the OPPONENT's points,
        # and the defending team's margin is the negative of that.
        eff = b[j + 2]
        c, sec = calibration_slope(tg, nm, a.first)
        sgn = 1.0 if side == "off" else -1.0
        raw, raw_se = eff / sd[nm], se[j + 2] / sd[nm]        # margin-signed, per natural unit of the feature
        corr = raw / c                                         # noise-corrected per natural unit
        corr_se = float(np.hypot(raw_se / c, raw * sec / c ** 2))
        rows.append(dict(feature=nm, side=side, sigma=float(sd[nm]), pts_per_sigma=float(eff), se=float(se[j + 2]),
                         margin_per_sigma=float(sgn * eff), vif=float(vif[j]), calib=c, calib_se=sec,
                         margin_per_unit=float(sgn * raw), margin_per_unit_corrected=float(sgn * corr),
                         margin_per_unit_corrected_se=corr_se,
                         margin_per_simsigma_corrected=(float(sgn * corr * SIM_SIGMA[nm]) if nm in SIM_SIGMA else None)))
    rows.sort(key=lambda r: -abs(r["margin_per_sigma"]))
    lines = [f"# Sim sensitivity -- Phase 4a: what real games say (seasons {a.first}-{a.last}, n={len(df)} team-games)", "",
             f"Points scored per team-game regressed on standardized point-in-time features (own offense + opponent "
             f"defense), home flag included. R^2 = {r2:.3f}. Game-clustered SEs. Home field = {b[1]:+.2f} pts. "
             f"Prior season blended in with a {PRIOR_GAMES}-game pseudo-count.", "",
             "| feature | 1 sigma | margin pts per +1 sigma | SE | VIF |", "|---|---|---|---|---|"]
    lines += [f"| {r['feature']} | {r['sigma']:.4f} | {r['margin_per_sigma']:+.2f} | {r['se']:.2f} | {r['vif']:.1f} |" for r in rows]
    lines += ["", "## Noise correction (calibration slope)", "",
              "c = slope of a team's realized single-game value on its pre-game estimate. c = 1 means the estimate is a calibrated "
              "read of true talent; c < 1 means it over-states real differences between teams, so the raw slope is attenuated by c "
              "and the corrected slope is raw / c. Margin sign: positive = good for the team the feature describes.", "",
              "| feature | c (SE) | pts per unit, raw | pts per unit, corrected (SE) | corrected pts per sim-sigma |", "|---|---|---|---|---|"]
    lines += [f"| {r['feature']} | {r['calib']:.2f} ({r['calib_se']:.2f}) | {r['margin_per_unit']:+.4g} | "
              f"{r['margin_per_unit_corrected']:+.4g} ({r['margin_per_unit_corrected_se']:.2g}) | "
              f"{'' if r['margin_per_simsigma_corrected'] is None else format(r['margin_per_simsigma_corrected'], '+.2f')} |" for r in rows]
    lines += ["", "Caveats: observational and attenuated by feature noise (so real effects look SMALLER than a true causal dial); "
              "features are team-level proxies (no QB/OL/WR1 split in PBP). Compare rankings and order of magnitude with the sim, not exact values."]
    os.makedirs(OUT_MD, exist_ok=True)
    os.makedirs(OUT_JSON, exist_ok=True)
    open(f"{OUT_MD}/phase4_real_effects.md", "w", encoding="utf-8").write("\n".join(lines) + "\n")
    json.dump(dict(n=len(df), r2=float(r2), home=float(b[1]), rows=rows), open(f"{OUT_JSON}/phase4_real.json", "w"), indent=1)
    print("\n".join(lines))


if __name__ == "__main__":
    main()
