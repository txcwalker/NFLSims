"""Phase 2 / Q4b: how close is a sim-driven process to the lineups that actually finished at the top?

Inputs : slate sim (phase2_sim_scoring.slate_inputs), salary pools (phase1 salary_lookup), a reference contest's
         lineup table (real field + duplication), real player scores (standings player tables).
Outputs: docs/eda_outputs/showdown_field_study/candidates_<week>_<game>.csv (top 50 sim-EV lineups + real result)
         docs/eda_outputs/showdown_field_study/phase2_candidates.csv (one summary row per slate)
Purpose: enumerate a pruned pool of salary-legal CPT+5 lineups, give each its sim expected payout against the REAL
         field (including the penalty for sharing a prize with duplicates), then ask (a) where did the real top-1%
         lineups sit in that EV ordering and (b) how would the sim's 20 best-EV lineups have actually finished?
Method : per sim iteration the reference field is sorted; a candidate's rank = 1 + field weight scoring strictly
         more; field lineups that tie its score share the prize with it (the duplication penalty), same chop rule
         as Phase 1.
Caveats: pool = top POOL players by sim mean, so top finishers using longer shots can fall outside it (coverage
         reported); pre-lock sim; kickers modelled crudely; one reference contest's field stands in for all.
"""
import sys, json, math, itertools
from pathlib import Path
from concurrent.futures import ProcessPoolExecutor
import numpy as np, pandas as pd
import scipy.sparse as sp

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import salary_lookup, resolve_payouts, payout_array, OUT as DOCS          # noqa: E402
from phase2_sim_scoring import slate_inputs, lineup_matrix, OUT as LINEUPS                           # noqa: E402
from src.scrapers.dk_scraper import normalize_player_name                                            # noqa: E402
from scripts.dfs_ownership.standings_parser import resolve_lineup_name                               # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
POOL, STRIDE, CAP = 26, 2, 50000        # STRIDE=2 -> 1000 of the 2000 stored iterations


def pick_reference(con, wk, game):
    """First Down ($1 20-max) if present, else the biggest contest that has a payout table."""
    c = con[(con.week == wk) & (con.game == game) & (con.payout_src != "none")]
    if c.empty: return None
    fd = c[c.stem.str.replace("_", "").str.contains("firstdown")]
    return (fd if len(fd) else c.sort_values("n_entries", ascending=False)).iloc[0]


def run_slate(args):
    wk, game = args
    con = resolve_payouts(pd.read_parquet(CACHE / "contests.parquet"))
    ref = pick_reference(con, wk, game)
    sal = salary_lookup().get((wk, frozenset(game.split("_"))))
    if ref is None or sal is None: return dict(week=wk, game=game, skipped="no salaries or payouts")
    inputs = slate_inputs(wk, game)
    skey = {}
    for r in sal.itertuples():
        k = ("__dst__", r.team) if str(r.pos).upper() == "DST" else (normalize_player_name(r.name), None)
        skey[k] = (r.name, r.salary)
    keys = [k for k in inputs if k in skey]
    keys.sort(key=lambda k: -inputs[k][2].mean())
    pool = keys[:POOL]
    Pm = np.stack([inputs[k][2] for k in pool])[:, ::STRIDE]                       # POOL x I
    sals = np.array([skey[k][1] for k in pool], dtype=float)
    combos = np.array(list(itertools.combinations(range(len(pool)), 6)), dtype=np.int16)
    tot = sals[combos].sum(1)
    members, cptcol = [], []
    for j in range(6):
        ok = tot + 0.5 * sals[combos[:, j]] <= CAP
        members.append(combos[ok]); cptcol.append(np.full(ok.sum(), j, dtype=np.int8))
    members = np.concatenate(members); cptcol = np.concatenate(cptcol)
    C = len(members)
    rows = np.repeat(np.arange(C), 6); cols = members.reshape(-1).astype(int)
    vals = np.ones((C, 6), dtype=np.float32); vals[np.arange(C), cptcol] = 1.5
    Wc = sp.csr_matrix((vals.reshape(-1), (rows, cols)), shape=(C, len(pool)))
    # real field (reference contest)
    L = pd.read_parquet(LINEUPS / f"{ref.contest}.parquet")
    names = list(inputs.keys()); idx = {k: i for i, k in enumerate(names)}
    Pall = np.stack([inputs[k][2] for k in names])[:, ::STRIDE]
    Wf, _ = lineup_matrix(L.key.values, L.cpt.values, L.flex.values, inputs, idx, len(names))
    F = (Wf @ Pall).astype(np.float32); wf = L.dupes.values.astype(np.float64); Wtot = wf.sum()
    N = int(ref.n_entries); parr = payout_array(json.loads(ref.tiers), N); cum = np.cumsum(parr); top = len(cum) - 1
    ev = np.zeros(C)
    for i in range(Pm.shape[1]):
        o = np.argsort(F[:, i]); fs = F[o, i]; cw = np.concatenate([[0.0], np.cumsum(wf[o])])
        sc = (Wc @ Pm[:, i]).astype(np.float32)
        r_ = np.searchsorted(fs, sc, "right"); l_ = np.searchsorted(fs, sc, "left")
        above = Wtot - cw[r_]; tie = cw[r_] - cw[l_]
        start = np.minimum(above + 1, top).astype(int); g = 1 + tie
        end = np.minimum(start + g - 1, top).astype(int)
        ev += (cum[end] - cum[start - 1]) / g
    ev /= Pm.shape[1]
    # real scores
    pla = pd.read_parquet(CACHE / "players.parquet", filters=[("contest", "==", ref.contest)])
    fl = pla[pla.slot == "FLEX"].set_index("player").fpts.to_dict(); cp = (pla[pla.slot == "CPT"].set_index("player").fpts / 1.5).to_dict()
    real = {resolve_lineup_name(p, normalize_player_name): v for p, v in {**cp, **fl}.items()}
    def real_pts(member_keys, cpt_j):
        return sum((1.5 if j == cpt_j else 1.0) * real.get(member_keys[j], 0.0) for j in range(6))
    fpts = L.points.values; fw = wf
    order = np.argsort(-ev)[:50]
    out = []
    for c in order:
        mk = [pool[j] for j in members[c]]
        pts = real_pts(mk, int(cptcol[c]))
        above = fw[fpts > pts + 1e-6].sum(); tie = fw[np.abs(fpts - pts) <= 1e-6].sum()
        s = int(min(above + 1, top)); gg = 1 + tie; e = int(min(s + gg - 1, top))
        out.append(dict(rank_by_ev=len(out) + 1, cpt=skey[mk[int(cptcol[c])]][0],
                        flex=" | ".join(skey[m][0] for j, m in enumerate(mk) if j != int(cptcol[c])),
                        sim_ev_roi=ev[c] / ref.fee - 1, real_points=pts, real_pctile=100 * (above + 1) / N,
                        real_payout=(cum[e] - cum[s - 1]) / gg))
    cand = pd.DataFrame(out); cand.to_csv(DOCS / f"candidates_{wk:02d}_{game}.csv", index=False)
    top20 = cand.head(20)
    # where did the real top-1% finishers sit in the candidate EV distribution?
    t1 = L[L["rank"] <= math.ceil(.01 * N)]
    ev_sorted = np.sort(ev)
    pct = np.searchsorted(ev_sorted, t1.sim_ev_pay.values) / C * 100
    pool_names = {k for k in pool}
    in_pool = np.array([all(resolve_lineup_name(n, normalize_player_name) in pool_names for n in [c_] + f_.split("|"))
                        for c_, f_ in zip(t1.cpt.values, t1.flex.values)])
    winner = L.sort_values("rank").iloc[0]
    return dict(week=wk, game=game, ref=ref.contest, fee=float(ref.fee), n_candidates=C, pool_coverage_top1_pct=100 * in_pool.mean(),
                top1_ev_pctile_median=float(np.median(pct)), top1_ev_pctile_mean=float(np.average(pct, weights=t1.dupes.values)),
                top1_pct_in_candidate_top5pct=100 * float(np.average(pct >= 95, weights=t1.dupes.values)),
                winner_ev_pctile=float(np.searchsorted(ev_sorted, winner.sim_ev_pay) / C * 100),
                best_candidate_ev_roi=float(cand.sim_ev_roi.iat[0]),
                top20_unique_captains=int(top20.cpt.nunique()),
                top20_real_roi=float(top20.real_payout.sum() / (20 * ref.fee) - 1), top20_best_real_pctile=float(top20.real_pctile.min()),
                top20_n_top1pct=int((top20.real_pctile <= 1).sum()), top20_mean_real_pctile=float(top20.real_pctile.mean()),
                top20_sim_ev_roi=float(top20.sim_ev_roi.mean()))


def main():
    con = pd.read_parquet(CACHE / "contests.parquet")
    sal = salary_lookup()
    slates = sorted({(int(r.week), r.game) for r in con.itertuples() if (int(r.week), frozenset(r.game.split("_"))) in sal})
    print(len(slates), "slates", flush=True)
    res = []
    with ProcessPoolExecutor(max_workers=3) as ex:
        for r in ex.map(run_slate, slates):
            print(r, flush=True); res.append(r)
    pd.DataFrame(res).to_csv(DOCS / "phase2_candidates.csv", index=False)


if __name__ == "__main__":
    main()
