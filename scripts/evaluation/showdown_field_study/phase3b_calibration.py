"""Phase 3b: is the sim's PROJECTION layer the hole? Player, team and game calibration against what happened.

Inputs : data/interim/showdown_field_study/player_eval_w1_7.parquet (src.evaluation.player_proj_eval.build_player_eval,
         weeks 1-7, every graded QB/RB/WR/TE player-game: sim mean/q10..q90/PIT + actual DK), the per-iteration sim files
         data/interim/dfs_week_N_{players,games}.parquet, data/external/schedule_2026.csv (real scores + Vegas), Phase 2
         lineup tables (showdown lineups with sim_mean and real points).
Outputs: docs/eda_outputs/showdown_field_study/phase3b_tables.md (also printed).
Purpose: separate WHERE the miss lives, bottom-up:
  1 player level   - is each player's distribution centred and wide enough? (bias, PIT, % above q90 / below q10)
  2 team/game level- are team DK totals and game scores calibrated? (PIT of actual vs the sim's own distribution)
  3 variance split - how much of the player miss is shared by a whole team/game (environment) vs player-specific, and does
                     the sim produce the same split in its own simulated games (the apples-to-apples test)?
  4 lineup level   - does the sim's lineup mean/ceiling rank real showdown lineups at all?
Conventions: PIT = share of the sim's draws below the actual (mid-rank), so a calibrated sim gives Uniform(0,1).
             Projection buckets use the sim mean DK; 'DFS-relevant' = proj >= 5.
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import OUT          # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
INTERIM = ROOT / "data" / "interim"
md = []


def to_md(df):
    """Minimal DataFrame -> GitHub markdown."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(2)) + "\n"); print(md[-1], flush=True)


def calib_row(g):
    """Calibration summary of one group of player-games."""
    return pd.Series(dict(n=len(g), proj_mean=g.proj_dk.mean(), actual_mean=g.dk_score_actual.mean(), bias=g.dk_score_miss.mean(),
                          bias_pct=100 * g.dk_score_miss.mean() / g.proj_dk.mean() if g.proj_dk.mean() else np.nan,
                          pct_above_q90=100 * (g.dk_score_actual > g.dk_score_q90).mean(), pct_below_q10=100 * (g.dk_score_actual < g.dk_score_q10).mean(),
                          pct_above_median=100 * (g.dk_score_actual > g.dk_score_q50).mean(), pit_mean=g.dk_score_pit.mean(),
                          pit_sd=g.dk_score_pit.std(), mae=g.dk_score_miss.abs().mean()))


def part1(d):
    d = d.copy()
    d["bucket"] = pd.cut(d.proj_dk, [-1, 3, 5, 8, 12, 16, 100], labels=["<3", "3-5", "5-8", "8-12", "12-16", "16+"])
    tbl("1a - Player calibration, all graded QB/RB/WR/TE player-games (wk 1-7)", pd.DataFrame({"all": calib_row(d)}).T,
        "Expected for a calibrated sim: pct_above_q90 = 10, pct_below_q10 = 10, pct_above_median = 50, pit_mean = 0.5, pit_sd = 0.289.")
    tbl("1b - by projection bucket", d.groupby("bucket", observed=True).apply(calib_row, include_groups=False))
    tbl("1c - by position (proj >= 5, the DFS-relevant players)", d[d.proj_dk >= 5].groupby("Pos").apply(calib_row, include_groups=False))
    x = d[d.proj_dk >= 5]
    tbl("1d - position x projection bucket (proj >= 5)", x.groupby(["Pos", "bucket"], observed=True).apply(calib_row, include_groups=False)[
        ["n", "proj_mean", "actual_mean", "bias", "pct_above_q90", "pct_below_q10", "pit_mean", "pit_sd"]])
    tbl("1e - by week (proj >= 5)", x.groupby("week").apply(calib_row, include_groups=False)[["n", "proj_mean", "actual_mean", "bias", "pct_above_q90", "pct_below_q10", "pit_sd"]])
    h = np.histogram(x.dk_score_pit.dropna(), bins=np.linspace(0, 1, 11))[0]
    tbl("1f - PIT histogram (proj >= 5): share of actuals falling in each sim decile (flat = 10 each)",
        pd.DataFrame({"decile": [f"{i * 10}-{i * 10 + 10}%" for i in range(10)], "pct": 100 * h / h.sum()}).set_index("decile"))
    # the user's ceiling definition: p90 of the player's own distribution
    top = x.sort_values("proj_dk", ascending=False)
    w = x.groupby("week").apply(lambda g: g.nlargest(25, "proj_dk"), include_groups=False)
    tbl("1g - the top-25 projected players of each week: bias and ceiling hit rate", pd.DataFrame({"top25/week": calib_row(w.reset_index(drop=True))}).T)
    # who is most over / under projected (stable names across weeks)
    pl = x.groupby(["Player", "Pos"]).agg(games=("week", "size"), proj=("proj_dk", "mean"), actual=("dk_score_actual", "mean")).reset_index()
    pl["bias"] = pl.actual - pl.proj; pl = pl[pl.games >= 4]
    tbl("1h - Largest repeat misses (players with >= 4 graded games): over-projected", pl.nsmallest(10, "bias").set_index("Player").round(1))
    tbl("1h - ... and under-projected", pl.nlargest(10, "bias").set_index("Player").round(1))


def team_sums(graded):
    """Per team-game: sim distribution of the summed DK of the graded players vs the actual sum."""
    rows, sims = [], {}
    for wk, g in graded.groupby("week"):
        p = pd.read_parquet(INTERIM / f"dfs_week_{wk}_players.parquet", columns=["game_id", "Team", "Player", "Pos", "iteration", "dk_score"])
        keys = g[["game_id", "Team", "Player", "Pos"]].drop_duplicates()
        p = p.merge(keys, on=["game_id", "Team", "Player", "Pos"])
        s = p.groupby(["game_id", "Team", "iteration"]).dk_score.sum().reset_index()
        act = g.groupby(["game_id", "Team"]).dk_score_actual.sum()
        for (gid, tm), a in act.items():
            v = s[(s.game_id == gid) & (s.Team == tm)].dk_score.values
            rows.append(dict(week=wk, game_id=gid, Team=tm, actual=a, sim_mean=v.mean(), sim_sd=v.std(), q10=np.quantile(v, .1), q90=np.quantile(v, .9),
                             pit=(v < a).mean() + .5 * (v == a).mean()))
    return pd.DataFrame(rows)


def part2(d):
    t = team_sums(d)
    t["miss"] = t.actual - t.sim_mean
    tbl("2a - Team DK totals (sum of graded QB/RB/WR/TE) vs the sim distribution", pd.DataFrame({"all team-games": pd.Series(dict(
        n=len(t), sim_mean=t.sim_mean.mean(), actual_mean=t.actual.mean(), bias=t.miss.mean(), sim_sd=t.sim_sd.mean(), actual_sd_of_miss=t.miss.std(),
        pct_above_q90=100 * (t.actual > t.q90).mean(), pct_below_q10=100 * (t.actual < t.q10).mean(), pit_sd=t.pit.std()))}).T,
        "If the sim's team-level uncertainty is right: actual_sd_of_miss ~ sim_sd, 10% outside each tail, pit_sd ~ 0.289.")
    h = np.histogram(t.pit, bins=np.linspace(0, 1, 11))[0]
    tbl("2b - PIT histogram of team DK totals", pd.DataFrame({"decile": [f"{i * 10}-{i * 10 + 10}%" for i in range(10)], "pct": 100 * h / h.sum()}).set_index("decile"))
    # game scores
    s = pd.read_csv(ROOT / "data" / "external" / "schedule_2026.csv")
    rows = []
    for wk in sorted(d.week.unique()):
        g = pd.read_parquet(INTERIM / f"dfs_week_{wk}_games.parquet", columns=["iteration", "away_score", "home_score", "game_id"])
        for gid, x in g.groupby("game_id"):
            r = s[s.game_id == gid]
            if r.empty or pd.isna(r.home_score.iat[0]): continue
            r = r.iloc[0]; tot = x.away_score + x.home_score; mar = x.home_score - x.away_score
            a_tot, a_mar = r.home_score + r.away_score, r.home_score - r.away_score
            pit = lambda v, a: float((v < a).mean() + .5 * (v == a).mean())
            rows.append(dict(week=wk, game=gid, sim_total=tot.mean(), vegas_total=r.total_line, actual_total=a_tot, sim_margin=mar.mean(), vegas_margin=r.spread_line,
                             actual_margin=a_mar, pit_total=pit(tot, a_tot), pit_margin=pit(mar, a_mar), sim_sd_total=tot.std(), sim_sd_margin=mar.std()))
    G = pd.DataFrame(rows).dropna(subset=["vegas_total"])
    summ = pd.DataFrame({
        "total": dict(games=len(G), sim_mean=G.sim_total.mean(), vegas=G.vegas_total.mean(), actual=G.actual_total.mean(),
                      mae_sim=(G.sim_total - G.actual_total).abs().mean(), mae_vegas=(G.vegas_total - G.actual_total).abs().mean(),
                      sim_sd=G.sim_sd_total.mean(), actual_sd_of_sim_miss=(G.actual_total - G.sim_total).std(), pit_sd=G.pit_total.std()),
        "margin (home-away)": dict(games=len(G), sim_mean=G.sim_margin.mean(), vegas=G.vegas_margin.mean(), actual=G.actual_margin.mean(),
                                   mae_sim=(G.sim_margin - G.actual_margin).abs().mean(), mae_vegas=(G.vegas_margin - G.actual_margin).abs().mean(),
                                   sim_sd=G.sim_sd_margin.mean(), actual_sd_of_sim_miss=(G.actual_margin - G.sim_margin).std(), pit_sd=G.pit_margin.std())}).T
    tbl("2c - Game total and margin: sim vs Vegas vs actual (games with real scores, wk 1-7)", summ,
        "mae_*: lower is better. sim_sd vs actual_sd_of_sim_miss tells whether the sim's game-level spread is right.")
    G["fav_edge"] = np.sign(G.sim_margin - G.vegas_margin)
    tbl("2d - Per game", G.set_index("game")[["week", "sim_total", "vegas_total", "actual_total", "sim_margin", "vegas_margin", "actual_margin", "pit_total", "pit_margin"]])
    return t


def adj_r2(e, grp):
    """Adjusted R^2 of group means (fraction of the variance in e that sits at the group level)."""
    e = np.asarray(e, float); g = pd.factorize(grp)[0]; n, k = len(e), g.max() + 1
    mu = np.bincount(g, e) / np.bincount(g); ss_b = ((mu[g] - e.mean()) ** 2).sum(); ss_t = ((e - e.mean()) ** 2).sum()
    r2 = ss_b / ss_t
    return 1 - (1 - r2) * (n - 1) / (n - k)


def part3(d):
    """Does a whole team / game miss together as much in reality as in the sim's own games?"""
    x = d[d.proj_dk >= 5].copy()
    x["tg"] = x.game_id + "|" + x.Team
    real = dict(game=adj_r2(x.dk_score_miss, x.game_id), team_game=adj_r2(x.dk_score_miss, x.tg), n=len(x))
    sim_res = []
    for wk, g in x.groupby("week"):
        p = pd.read_parquet(INTERIM / f"dfs_week_{wk}_players.parquet", columns=["game_id", "Team", "Player", "Pos", "iteration", "dk_score"])
        p = p.merge(g[["game_id", "Team", "Player", "Pos", "proj_dk"]], on=["game_id", "Team", "Player", "Pos"])
        for it in range(0, 10000, 250):                                    # 40 pseudo-seasons
            q = p[p.iteration == it]
            sim_res.append(dict(week=wk, it=it, game=None, team_game=None, q=q))
    # pool all weeks per pseudo-season
    out = []
    for it in range(0, 10000, 250):
        parts = [r["q"] for r in sim_res if r["it"] == it]
        q = pd.concat(parts); q["e"] = q.dk_score - q.proj_dk; q["tg"] = q.game_id + "|" + q.Team
        out.append((adj_r2(q.e, q.game_id), adj_r2(q.e, q.tg)))
    o = np.array(out)
    tbl("3 - Share of the player-level miss that is shared by the whole game / whole team (adjusted R^2 of group means)",
        pd.DataFrame({"real (wk1-7, proj>=5)": [100 * real["game"], 100 * real["team_game"]], "sim's own draws (mean of 40)": [100 * o[:, 0].mean(), 100 * o[:, 1].mean()],
                      "sim's own draws (sd of 40)": [100 * o[:, 0].std(), 100 * o[:, 1].std()]}, index=["game-level %", "team-game-level %"]),
        f"n={real['n']} player-games. If real >> sim, real outcomes are more correlated within a team/game than the sim produces (team-environment under-dispersed).")


def part4():
    """Lineup level (showdown): rank agreement between sim lineup mean / P(top1) and the real result."""
    rows = []
    for p in sorted((CACHE / "lineups").glob("*.parquet")):
        L = pd.read_parquet(p)
        L = L[L.n_unsim == 0]
        if len(L) < 50: continue
        w = L.dupes.values
        N = w.sum(); cut = np.ceil(.01 * N)
        top = (L["rank"].values <= cut)
        if top.sum() == 0 or top.all(): continue
        def auc(score):
            o = np.argsort(score); r = np.empty(len(o)); r[o] = np.arange(len(o))
            # weighted AUC approx: lineup-level (unweighted) rank-sum
            return (r[top].mean() - r[~top].mean()) / len(o) + .5
        rows.append(dict(contest=p.stem, n=len(L), spearman_mean_vs_points=pd.Series(L.sim_mean.values).corr(pd.Series(L.points.values), method="spearman"),
                         auc_sim_mean=auc(L.sim_mean.values), auc_p_top1=auc(L.p_top1.values), auc_ceil90=auc(L.ceil90.values),
                         auc_sim_ev=auc(L.sim_ev_pay.fillna(0).values)))
    r = pd.DataFrame(rows)
    tbl("4 - Lineup level: how well do sim lineup scores rank real showdown lineups (lineups fully in the sim)?",
        pd.DataFrame({"mean over contests": r.drop(columns=["contest", "n"]).mean(), "median": r.drop(columns=["contest", "n"]).median()}).T,
        "auc_*: probability that a random real top-1% lineup scores higher on that sim measure than a random non-top-1% lineup (0.5 = no skill). "
        "Distinct-lineup based, so duplicated chalk counts once.")


def main():
    d = pd.read_parquet(CACHE / "player_eval_w1_7.parquet")
    d = d[d.dk_score_actual.notna()]
    part1(d); part2(d); part3(d); part4()
    (OUT / "phase3b_tables.md").write_text("# Showdown field study - Phase 3b tables\n" + "".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
