"""Phase 3b-3: does anchoring the sim's game environment to Vegas fix the projection / lineup-ranking miss?

Inputs : data/interim/dfs_week_N_{games,players}.parquet (10k iterations per game), data/external/schedule_2026.csv
         (Vegas spread/total, real scores), player_eval_w1_7.parquet (graded player-games), Phase 2 lineup tables.
Outputs: docs/eda_outputs/showdown_field_study/phase3b_anchor_tables.md, phase3b_anchor_lineups.csv
Purpose: the sim's own game totals/margins are less accurate than Vegas (Phase 3b). Instead of re-running the engine, every
         sim iteration of a game is RE-WEIGHTED (exponential tilting, i.e. minimum-change reweighting) so that the weighted
         mean margin / total hit a target (Vegas, or a sim/Vegas blend). Each iteration stays a self-consistent simulated game,
         so teammate correlations and the engine's within-game distribution are untouched; only 'which game scripts are
         likely' moves. Same idea as shifting a distribution's centre while keeping its shape.
Variants: raw | M (margin->Vegas) | T (total->Vegas) | MT (both->Vegas) | MT50 (both halfway between sim and Vegas)
Scores : (a) player level - MAE/bias/PIT of the weighted projections vs real DK; (b) lineup level - AUC of the weighted lineup
         mean and weighted P(top 1%) for the real top 1% (same AUC as phase3b_ladder.py).
Caveats: tilting cannot create game scripts the sim never produces (a 60-pt game if the sim's max is 55); effective sample size
         is reported. The lineup P(top 1%) uses 400 of the 2000 stored iterations to keep runtime sane.
"""
import sys, math
from pathlib import Path
import numpy as np, pandas as pd
from scipy.optimize import minimize
from scipy.stats import rankdata

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import OUT                                                  # noqa: E402
from phase2_sim_scoring import slate_inputs, lineup_matrix, OUT as LINEUPS, N_ITER     # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
INTERIM = ROOT / "data" / "interim"
VARIANTS = {"raw": None, "M": ("m", 0.0), "T": ("t", 0.0), "MT": ("mt", 0.0), "MT50": ("mt", 0.5)}
md = []


def to_md(df):
    """Minimal DataFrame -> markdown."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(3)) + "\n"); print(md[-1], flush=True)


def tilt_weights(margin, total, tgt_m, tgt_t, use_m, use_t):
    """Normalised iteration weights whose weighted mean margin/total hit the targets (exponential tilting).
    Inputs: per-iteration margin & total (arrays), targets, flags for which moments to match. Output: weights summing to 1."""
    cols = [margin] * use_m + [total] * use_t
    tg = [tgt_m] * use_m + [tgt_t] * use_t
    if not cols: return np.full(len(margin), 1 / len(margin))
    X = np.stack(cols, 1).astype(float); mu, sd = X.mean(0), X.std(0) + 1e-9
    Z = (X - mu) / sd; T = (np.array(tg, float) - mu) / sd
    f = lambda a: np.log(np.exp(Z @ a - (Z @ a).max()).sum()) + (Z @ a).max() - a @ T       # convex dual
    a = minimize(f, np.zeros(Z.shape[1]), method="BFGS").x
    w = np.exp(Z @ a - (Z @ a).max()); return w / w.sum()


def game_tables(weeks):
    """Per game: per-iteration margin/total, Vegas, actual, plus weight vectors for every variant. Keyed by game_id."""
    s = pd.read_csv(ROOT / "data" / "external" / "schedule_2026.csv").set_index("game_id")
    out = {}
    for wk in weeks:
        g = pd.read_parquet(INTERIM / f"dfs_week_{wk}_games.parquet", columns=["iteration", "away_score", "home_score", "game_id"])
        for gid, x in g.groupby("game_id"):
            if gid not in s.index or pd.isna(s.at[gid, "spread_line"]) or pd.isna(s.at[gid, "home_score"]): continue
            x = x.sort_values("iteration"); m = (x.home_score - x.away_score).values; t = (x.home_score + x.away_score).values
            v_m, v_t = float(s.at[gid, "spread_line"]), float(s.at[gid, "total_line"])
            W = {}
            for k, spec in VARIANTS.items():
                if spec is None: W[k] = np.full(len(m), 1 / len(m)); continue
                what, lam = spec
                tm = lam * m.mean() + (1 - lam) * v_m; tt = lam * t.mean() + (1 - lam) * v_t
                W[k] = tilt_weights(m, t, tm, tt, "m" in what, "t" in what)
            out[gid] = dict(week=wk, it=x.iteration.values, m=m, t=t, vm=v_m, vt=v_t, am=float(s.at[gid, "home_score"] - s.at[gid, "away_score"]),
                            at=float(s.at[gid, "home_score"] + s.at[gid, "away_score"]), W=W)
    return out


def part_games(G):
    rows = []
    for gid, d in G.items():
        r = dict(game=gid, vegas_total=d["vt"], actual_total=d["at"], vegas_margin=d["vm"], actual_margin=d["am"])
        for k, w in d["W"].items():
            r[f"{k}_ess_pct"] = 100 / (len(w) * (w ** 2).sum()); r[f"{k}_mar"] = (w * d["m"]).sum(); r[f"{k}_tot"] = (w * d["t"]).sum()
        rows.append(r)
    R = pd.DataFrame(rows)
    sm = {}
    for k in VARIANTS:
        sm[k] = dict(mae_margin=(R[f"{k}_mar"] - R.actual_margin).abs().mean(), mae_total=(R[f"{k}_tot"] - R.actual_total).abs().mean(),
                     mean_total=R[f"{k}_tot"].mean(), total_sd_across_games=R[f"{k}_tot"].std(), min_ess_pct=R[f"{k}_ess_pct"].min(), mean_ess_pct=R[f"{k}_ess_pct"].mean())
    sm["Vegas"] = dict(mae_margin=(R.vegas_margin - R.actual_margin).abs().mean(), mae_total=(R.vegas_total - R.actual_total).abs().mean(),
                       mean_total=R.vegas_total.mean(), total_sd_across_games=R.vegas_total.std())
    sm["actual"] = dict(mean_total=R.actual_total.mean(), total_sd_across_games=R.actual_total.std())
    tbl(f"A - Game level ({len(R)} games, wk 1-7): the sim's totals are compressed", pd.DataFrame(sm).T,
        "total_sd_across_games: how much game totals differ from each other. The raw sim's spread is far narrower than Vegas's, which is far narrower than reality's.")
    c = pd.DataFrame({"corr(sim total, Vegas total)": [R.raw_tot.corr(R.vegas_total)], "slope of sim total on Vegas total": [np.polyfit(R.vegas_total, R.raw_tot, 1)[0]],
                      "sim max game total": [R.raw_tot.max()], "Vegas max total": [R.vegas_total.max()], "# games Vegas total >= 48": [(R.vegas_total >= 48).sum()],
                      "# games sim mean total >= 48": [(R.raw_tot >= 48).sum()]})
    tbl("A2 - Does the sim spread its totals the way Vegas does?", c)


def wq(vals, w, q):
    """Weighted quantile of a 1-D array."""
    o = np.argsort(vals); c = np.cumsum(w[o]); return vals[o][min(np.searchsorted(c, q * c[-1]), len(o) - 1)]


def part_players(G, d):
    d = d[d.proj_dk >= 5]
    res = {k: [] for k in VARIANTS}
    for wk, g in d.groupby("week"):
        p = pd.read_parquet(INTERIM / f"dfs_week_{wk}_players.parquet", columns=["game_id", "Team", "Player", "Pos", "iteration", "dk_score"])
        p = p.merge(g[["game_id", "Team", "Player", "Pos"]], on=["game_id", "Team", "Player", "Pos"])
        for (gid, tm, pl, ps), x in p.groupby(["game_id", "Team", "Player", "Pos"]):
            if gid not in G: continue
            arr = np.zeros(10000, np.float32); arr[x.iteration.values] = x.dk_score.values
            act = g[(g.game_id == gid) & (g.Player == pl) & (g.Team == tm)].dk_score_actual.iat[0]
            its = G[gid]["it"]; v = arr[its]
            for k, w in G[gid]["W"].items():
                mean = float((w * v).sum())
                res[k].append(dict(pos=ps, proj=mean, act=act, pit=float(w[v < act].sum() + .5 * w[v == act].sum()),
                                   q90=wq(v, w, .9), q10=wq(v, w, .1)))
    rows = {}
    for k, r in res.items():
        r = pd.DataFrame(r); e = r.act - r.proj
        rows[k] = dict(n=len(r), mae=e.abs().mean(), rmse=np.sqrt((e ** 2).mean()), bias=e.mean(), corr=r.proj.corr(r.act),
                       pct_above_q90=100 * (r.act > r.q90).mean(), pct_below_q10=100 * (r.act < r.q10).mean(), pit_sd=r.pit.std())
        if k in ("raw", "MT"): r.to_csv(OUT / f"phase3b_anchor_players_{k}.csv", index=False)
    tbl("B - Player level (proj >= 5, graded games with Vegas lines): do anchored projections score better?", pd.DataFrame(rows).T,
        "mae/rmse/corr: lower/lower/higher is better. A calibrated sim has pit_sd 0.289 and 10/10 in the tails.")


def auc(score, top):
    """Mann-Whitney AUC separating the real top 1% from the rest."""
    n1 = top.sum(); n0 = len(top) - n1
    if n1 == 0 or n0 == 0: return np.nan
    r = rankdata(score); return (r[top].sum() - n1 * (n1 + 1) / 2) / (n1 * n0)


def part_lineups(G, d, con):
    sub = np.linspace(0, N_ITER - 1, 400).astype(int)
    rows = []
    for c in con.contest:
        r = con[con.contest == c].iloc[0]
        if int(r.week) > 7 or not (LINEUPS / f"{c}.parquet").exists(): continue
        L0 = pd.read_parquet(LINEUPS / f"{c}.parquet"); N = int(L0.dupes.sum()); cut = math.ceil(.01 * N)
        L = L0[L0.n_unsim == 0].reset_index(drop=True)
        nz = lambda s: {x.replace("LAR", "LA") for x in s}
        gid = next((g for g in G if G[g]["week"] == r.week and nz(g.split("_")[2:4]) == nz(r.game.split("_"))), None)
        if gid is None or len(L) < 200 or len(L) > 40000: continue
        top = (L["rank"].values <= cut)
        if top.sum() < 3: continue
        inputs = slate_inputs(int(r.week), r.game); names = list(inputs.keys()); idx = {k: i for i, k in enumerate(names)}
        P = np.stack([inputs[k][2] for k in names]); Wm, _ = lineup_matrix(L.key.values, L.cpt.values, L.flex.values, inputs, idx, len(names))
        its_all = np.arange(0, 10000, 10000 // N_ITER)[:N_ITER]                      # slate_inputs' stored iterations
        pos_in = {it: i for i, it in enumerate(G[gid]["it"])}
        w_full = {k: w[[pos_in[it] for it in its_all]] for k, w in G[gid]["W"].items()}
        wt = L.dupes.values.astype(float); Ssub = (Wm @ P[:, sub]).astype(np.float32)
        out = dict(contest=c, week=int(r.week))
        for k, w in w_full.items():
            w = w / w.sum(); out[f"mean_{k}"] = auc(Wm @ (P @ w), top)
            ws = w[sub] / w[sub].sum(); p1 = np.zeros(len(L))
            for j in range(len(sub)):
                o = np.argsort(-Ssub[:, j], kind="stable"); end = np.cumsum(wt[o]); inn = np.zeros(len(L)); inn[o] = (end - wt[o] + 1) <= cut
                p1 += ws[j] * inn
            out[f"ptop1_{k}"] = auc(p1, top)
        rows.append(out); print(c, round(out["ptop1_raw"], 3), round(out["ptop1_MT"], 3), flush=True)
    R = pd.DataFrame(rows); R.to_csv(OUT / "phase3b_anchor_lineups.csv", index=False)
    m = R.drop(columns=["contest", "week"]).mean().to_frame("mean AUC")
    m["kind"] = [x.split("_")[0] for x in m.index]; m["variant"] = [x.split("_")[1] for x in m.index]
    t = m.pivot(index="variant", columns="kind", values="mean AUC").reindex(list(VARIANTS))
    t["n_contests"] = len(R)
    tbl("C - Lineup level: AUC for the real top 1% under each anchoring (0.5 = no skill; calibrated-sim expectation ~0.73 mean / ~0.78 P(top1))", t)
    return R


def main():
    d = pd.read_parquet(CACHE / "player_eval_w1_7.parquet"); d = d[d.dk_score_actual.notna()]
    con = pd.read_parquet(CACHE / "contests.parquet")
    G = game_tables(sorted(d.week.unique()))
    part_game = part_games(G); part_players(G, d); part_lineups(G, d, con)
    (OUT / "phase3b_anchor_tables.md").write_text("# Showdown field study - Phase 3b anchor test\n" + "".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
