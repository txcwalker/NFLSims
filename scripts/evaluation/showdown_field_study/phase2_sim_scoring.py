"""Phase 2 core: score every distinct lineup of every showdown contest against OUR sim, in the real field.

Inputs : load_showdown_contests tables; data/interim/dfs_week_N_players.parquet (per player x iteration dk_score),
         dfs_week_N_games.parquet (team points per iteration, used to model kickers), payout tiers (Phase 1
         resolve_payouts), data/overrides/2026/_nfl_com_roster.csv (kicker -> team).
Outputs: data/interim/showdown_field_study/lineups/<contest>.parquet - one row per DISTINCT lineup in that contest:
           real result (rank, points, payout, dupes) + sim view (expected payout, P(cash), P(top 1% / 0.1%),
           p90-ceiling score, cash-line score) + construction (captain team/pos, team split).
Purpose: lets Phase 2 answer Q4 (sim ROI of top finishers), Q7 (dead lineups), Q8 (construction), Q10 (dupe-bucket
         ROI) and Q11 (our own play) from one table.
Method : in each sampled sim iteration, every distinct lineup is scored, ranked WITH its real duplicate count as
         weight, and paid from the contest's payout table (tied/duplicated groups share the mean of the positions
         spanned). Iteration i is one self-contained simulated game, so teammates stay correlated.
Caveats (all intentional, reported with results):
  * The sim has no kickers: K score = 0.38*team points + N(0, 2.5), floored at 0 (crude, correlated to the sim game).
  * A player the sim lacks (deep backup) scores 0 and the lineup is flagged n_unsim>0.
  * Sim scores are the PRE-lock sim (kicked-off games are locked), so this is 'how we saw it', not hindsight.
"""
import sys, json, math
from pathlib import Path
from functools import lru_cache
from concurrent.futures import ProcessPoolExecutor
import numpy as np, pandas as pd
import scipy.sparse as sp

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from load_showdown_contests import load_all                              # noqa: E402
from phase1_field_analysis import resolve_payouts, payout_array           # noqa: E402
from src.scrapers.dk_scraper import normalize_player_name                # noqa: E402
from scripts.dfs_ownership.standings_parser import resolve_lineup_name, player_key  # noqa: E402

INTERIM = ROOT / "data" / "interim"
OUT = INTERIM / "showdown_field_study" / "lineups"
N_ITER = 2000                      # evenly strided out of the sim's 10,000 iterations
K_PER_TEAM_PT, K_SD = 0.38, 2.5


@lru_cache(maxsize=4)
def slate_inputs(week, game):
    """Per (week, game): dict key -> (team, pos, array[N_ITER]); plus kickers; DST keyed ('__dst__', team)."""
    away_home = game.split("_")
    cols = ["Player", "Team", "Pos", "iteration", "dk_score"]
    df = pd.read_parquet(INTERIM / f"dfs_week_{week}_players.parquet", columns=cols)
    df = df[df.Team.isin(away_home)]
    its = np.arange(0, int(df.iteration.max()) + 1, max(1, (int(df.iteration.max()) + 1) // N_ITER))[:N_ITER]
    df = df[df.iteration.isin(its)]
    pos_of = {it: i for i, it in enumerate(its)}
    out = {}
    for (pl, tm, ps), g in df.groupby(["Player", "Team", "Pos"]):
        arr = np.zeros(len(its), dtype=np.float32)
        arr[g.iteration.map(pos_of).values] = g.dk_score.values
        out[player_key(pl, tm, ps, normalize_player_name)] = (tm, ps, arr)
    # kickers: modelled from the sim game's team points
    games = pd.read_parquet(INTERIM / f"dfs_week_{week}_games.parquet", columns=["iteration", "away_score", "home_score", "away_team", "home_team"])
    games = games[(games.away_team.isin(away_home)) & (games.home_team.isin(away_home))]
    games = games[games.iteration.isin(its)].set_index("iteration").reindex(its)
    ros = pd.read_csv(ROOT / "data" / "overrides" / "2026" / "_nfl_com_roster.csv", encoding="latin-1")
    rng = np.random.default_rng(week * 100 + len(game))
    for r in ros[(ros.pos == "K") & ros.team.isin(away_home)].itertuples():
        pts = games.away_score.values if r.team == games.away_team.iloc[0] else games.home_score.values
        k = np.maximum(0, K_PER_TEAM_PT * pts + rng.normal(0, K_SD, len(its))).astype(np.float32)
        out[(normalize_player_name(r.player_name), None)] = (r.team, "K", k)
    return out


def lineup_matrix(keys, cpts, flexes, inputs, names_idx, n_players):
    """Sparse (U x players) weights (1.5 cpt, 1.0 flex) plus per-lineup n_unsim, has_k."""
    rows, cols, vals = [], [], []
    n_unsim = np.zeros(len(keys), dtype=int)
    for u, (c, f) in enumerate(zip(cpts, flexes)):
        for slot, nm in [(1.5, c)] + [(1.0, x) for x in f.split("|")]:
            k = resolve_lineup_name(nm, normalize_player_name)
            j = names_idx.get(k)
            if j is None:
                n_unsim[u] += 1; continue
            rows.append(u); cols.append(j); vals.append(slot)
    return sp.csr_matrix((vals, (rows, cols)), shape=(len(keys), n_players), dtype=np.float32), n_unsim


USER = "mcalker897"


def score_contest(contest_id, force=False):
    """Build the lineup table for one contest (see module docstring). Writes parquet; returns row count.
    Also saves <contest>_user.npz (our entries' per-iteration payouts) when USER has lineups in the contest,
    which the luck-vs-skill test in phase2_report.py resamples."""
    dest = OUT / f"{contest_id}.parquet"
    if dest.exists() and not force: return contest_id, -1
    cache = ROOT / "data" / "interim" / "showdown_field_study"
    con = resolve_payouts(pd.read_parquet(cache / "contests.parquet"))
    r = con[con.contest == contest_id].iloc[0]
    en = pd.read_parquet(cache / "entries.parquet", filters=[("contest", "==", contest_id)])
    N = len(en)
    inputs = slate_inputs(int(r.week), r.game)
    names = list(inputs.keys()); names_idx = {k: i for i, k in enumerate(names)}
    P = np.stack([inputs[k][2] for k in names])                                    # players x iter
    team = np.array([inputs[k][0] for k in names]); pos = np.array([inputs[k][1] for k in names])
    # distinct lineups, with real result
    g = en.groupby("key").agg(cpt=("cpt", "first"), flex=("flex", "first"), dupes=("rank", "size"),
                              rank=("rank", "min"), points=("points", "first"), users=("user", "nunique")).reset_index()
    rkc = en["rank"].value_counts()
    tiers = json.loads(r.tiers) if r.payout_src != "none" else None
    parr = payout_array(tiers, N) if tiers else None
    paying = int(r.paying) if tiers and not pd.isna(r.paying) else None
    if parr is not None:
        cum = np.cumsum(parr); grp = g["rank"].map(rkc).values
        hi = np.minimum(g["rank"].values + grp - 1, len(cum) - 1)
        g["real_payout"] = (cum[hi] - cum[g["rank"].values - 1]) / grp
    W, n_unsim = lineup_matrix(g.key.values, g.cpt.values, g.flex.values, inputs, names_idx, len(names))
    g["n_unsim"] = n_unsim
    w = g.dupes.values.astype(np.float64); U = len(g)
    cut1, cut01 = max(1, math.ceil(.01 * N)), max(1, math.ceil(.001 * N))
    ev = np.zeros(U); pcash = np.zeros(U); p1 = np.zeros(U); p01 = np.zeros(U); cashline = []
    S = (W @ P).astype(np.float32)                                                 # U x iter (fits: <=~150k x 2000 f32)
    cumpay = np.cumsum(parr) if parr is not None else None
    mine = en[en.user.str.lower() == USER].key.value_counts()
    track = np.where(g.key.isin(mine.index))[0] if cumpay is not None else np.array([], dtype=int)
    pay_iter = np.zeros((len(track), S.shape[1]), dtype=np.float32)
    for i in range(S.shape[1]):
        order = np.argsort(-S[:, i], kind="stable"); wo = w[order]
        end = np.cumsum(wo); start = end - wo + 1
        if cumpay is not None:
            e2 = np.minimum(end.astype(int), len(cumpay) - 1)
            pay_o = (cumpay[e2] - cumpay[start.astype(int) - 1]) / wo
            ev[order] += pay_o
            if len(track):
                pay_u = np.empty(U); pay_u[order] = pay_o; pay_iter[:, i] = pay_u[track]
            pcash[order] += (start <= paying)
            j = np.searchsorted(end, paying); cashline.append(S[order[min(j, U - 1)], i])
        p1[order] += (start <= cut1); p01[order] += (start <= cut01)
    n_it = S.shape[1]
    g["sim_ev_pay"] = ev / n_it if cumpay is not None else np.nan
    g["p_cash"] = pcash / n_it if cumpay is not None else np.nan
    g["p_top1"] = p1 / n_it; g["p_top01"] = p01 / n_it
    g["sim_mean"] = S.mean(axis=1)
    p90 = np.percentile(P, 90, axis=1)
    g["ceil90"] = (W @ p90.astype(np.float32))
    g["cashline_med"] = float(np.median(cashline)) if cashline else np.nan
    # construction (cpt side)
    kpos = {k: i for i, k in enumerate(names)}
    def info(nm):
        k = resolve_lineup_name(nm, normalize_player_name); j = kpos.get(k)
        return (team[j], pos[j]) if j is not None else (None, None)
    ci = [info(c) for c in g.cpt.values]
    g["cpt_team"] = [a for a, _ in ci]; g["cpt_pos"] = [b for _, b in ci]
    def n_same(c, f, t):
        return 1 + sum(1 for x in f.split("|") if info(x)[0] == t) if t else np.nan
    g["n_cpt_team"] = [n_same(c, f, t) for c, f, t in zip(g.cpt.values, g.flex.values, g.cpt_team.values)]
    g["has_k"] = [any(info(x)[1] == "K" for x in [c] + f.split("|")) for c, f in zip(g.cpt.values, g.flex.values)]
    g["contest"] = contest_id
    OUT.mkdir(parents=True, exist_ok=True)
    g.to_parquet(dest)
    if len(track):
        np.savez(OUT / f"{contest_id}_user.npz", keys=g.key.values[track], counts=mine.reindex(g.key.values[track]).values,
                 pay=pay_iter)
    return contest_id, U


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    _, _, con = load_all()
    todo = [c for c in con.contest if not (OUT / f"{c}.parquet").exists()]
    print(len(todo), "contests to score", flush=True)
    with ProcessPoolExecutor(max_workers=4) as ex:
        for cid, n in ex.map(score_contest, todo):
            print("done", cid, n, flush=True)


if __name__ == "__main__":
    main()
