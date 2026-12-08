"""Phase 3a (simulation half): (A) sim view of the hindsight-optimal lineup, (E) the 'dupe tax'.

Inputs : Phase 2 lineup tables + the pre-lock sim (phase2_sim_scoring.slate_inputs), hindsight_optimal.json,
         contest_metrics.csv (opt_played / opt_entries), payout tables (phase1 resolve_payouts).
Outputs: data/interim/showdown_field_study/tax/<contest>.parquet   per distinct lineup: sim EV paid at its real dupe count
                                                                    vs the same lineup paid as if it were unique
         docs/eda_outputs/showdown_field_study/phase3a_sim_tables.md
Purpose: (A) what EV/ceiling did the sim give the lineup that was truly optimal in hindsight (esp. when nobody played it)?
         (E) how much prize value does duplication destroy, as a function of dupe count and of the lineup's ceiling,
             so 'how many dupes is acceptable' has a number attached.
Method : same per-iteration ranking as phase2_sim_scoring.score_contest. The dupe tax of a lineup that lands at start
         position s with d copies is  1 - mean(prize[s..s+d-1]) / prize[s]  (averaged over iterations in EV terms:
         tax = 1 - EV_real / EV_solo). EV_solo ignores that d-1 copies below it would shift others down one place
         each - a negligible second-order effect.
Caveat : sim probabilities are overconfident (Phase 2 Q4): read ratios (tax %), not absolute EVs.
"""
import sys, json, math
from pathlib import Path
from concurrent.futures import ProcessPoolExecutor
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import resolve_payouts, payout_array, bucket_of, OUT as DOCS     # noqa: E402
from phase2_sim_scoring import slate_inputs, lineup_matrix, OUT as LINEUPS                   # noqa: E402
from src.scrapers.dk_scraper import normalize_player_name                                    # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
TAX = CACHE / "tax"
STRIDE = 4                      # 500 of the 2000 stored iterations
HIND = json.load(open(DOCS / "hindsight_optimal.json"))


def process(contest_id):
    """Returns (contest_id, optimal-lineup dict or None). Writes the per-lineup tax parquet."""
    con = resolve_payouts(pd.read_parquet(CACHE / "contests.parquet"))
    r = con[con.contest == contest_id].iloc[0]
    if r.payout_src == "none": return contest_id, None
    L = pd.read_parquet(LINEUPS / f"{contest_id}.parquet")
    N = int(L.dupes.sum()); parr = payout_array(json.loads(r.tiers), N); cum = np.cumsum(parr)            # parr[0]==0 is a pad, so cum[k] = total prize through place k
    top = len(cum) - 1
    inputs = slate_inputs(int(r.week), r.game)
    names = list(inputs.keys()); idx = {k: i for i, k in enumerate(names)}
    P = np.stack([inputs[k][2] for k in names])[:, ::STRIDE]
    W, _ = lineup_matrix(L.key.values, L.cpt.values, L.flex.values, inputs, idx, len(names))
    S = (W @ P).astype(np.float32); w = L.dupes.values.astype(np.float64); U = len(L)
    # optimal lineup (if known for this slate)
    h = HIND.get(f"{int(r.week)}_{r.game}") or HIND.get(f"{int(r.week)}_{'_'.join(r.game.split('_')[::-1])}")
    opt = None
    if h and h.get("opt"):
        Wo, nun = lineup_matrix(["opt"], [h["cpt"]], ["|".join(h["flex"])], inputs, idx, len(names))
        So = (Wo @ P).astype(np.float32)[0]
        opt = dict(contest=contest_id, week=int(r.week), game=r.game, bucket=bucket_of(r.fee, r.max_per_user), N=N, fee=float(r.fee),
                   opt_pts=h["opt"], n_unsim=int(nun[0]), sim_mean=float(So.mean()))
    ev_real = np.zeros(U); ev_solo = np.zeros(U)
    cut1 = max(1, math.ceil(.01 * N)); cut01 = max(1, math.ceil(.001 * N)); paying = int(r.paying) if not pd.isna(r.paying) else top
    o_ev = o_p1 = o_p01 = o_pc = 0.0; o_mean_pct = []
    for i in range(S.shape[1]):
        order = np.argsort(-S[:, i], kind="stable"); wo = w[order]
        end = np.cumsum(wo); start = end - wo + 1
        s_ = np.minimum(start, top).astype(int); e_ = np.minimum(end, top).astype(int)
        real = (cum[e_] - cum[s_ - 1]) / wo
        solo = cum[s_] - cum[s_ - 1]
        ev_real[order] += real; ev_solo[order] += solo
        if opt is not None:
            fs = S[order, i]                                   # field scores, descending
            sc = So[i]
            above = float(wo[: np.searchsorted(-fs, -sc - 1e-6, "left")].sum())       # field weight scoring strictly more
            pos = int(min(above + 1, top))
            o_ev += cum[pos] - cum[pos - 1]; o_p1 += pos <= cut1; o_p01 += pos <= cut01; o_pc += pos <= paying
    n_it = S.shape[1]
    out = pd.DataFrame(dict(key=L.key.values, dupes=L.dupes.values, rank=L["rank"].values, ev_real=ev_real / n_it, ev_solo=ev_solo / n_it,
                            p_top1=L.p_top1.values, p_top01=L.p_top01.values, sim_mean=L.sim_mean.values, n_unsim=L.n_unsim.values,
                            real_payout=L.real_payout.values))
    TAX.mkdir(parents=True, exist_ok=True); out.to_parquet(TAX / f"{contest_id}.parquet")
    if opt is not None:
        wt = w.sum()
        opt.update(sim_ev_roi=100 * (o_ev / n_it / r.fee - 1), sim_p_top1=100 * o_p1 / n_it, sim_p_top01=100 * o_p01 / n_it, sim_p_cash=100 * o_pc / n_it,
                   sim_mean_pctile_in_field=100 * float(w[L.sim_mean.values < opt["sim_mean"]].sum() / wt),
                   field_best_sim_mean=float(L.sim_mean.max()), field_median_ev_roi=100 * (float(np.average(ev_real / n_it, weights=w)) / r.fee - 1))
    return contest_id, opt


def main():
    con = pd.read_parquet(CACHE / "contests.parquet")
    m = pd.read_csv(DOCS / "contest_metrics.csv").set_index("contest")
    todo = list(con.contest)
    res = []
    with ProcessPoolExecutor(max_workers=4) as ex:
        for cid, opt in ex.map(process, todo):
            print("done", cid, flush=True)
            if opt:
                opt["opt_played"] = bool(m.opt_played.get(cid)); opt["opt_entries"] = int(m.opt_entries.get(cid, 0) or 0)
                res.append(opt)
    pd.DataFrame(res).to_csv(DOCS / "phase3a_optimal_in_sim.csv", index=False)


if __name__ == "__main__":
    main()
