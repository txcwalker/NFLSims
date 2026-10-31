"""Phase 3b-2: how much lineup-ranking skill should the sim have had, and what does knowing the game environment buy?

Inputs : Phase 2 lineup tables + per-iteration sim (phase2_sim_scoring.slate_inputs / lineup_matrix),
         player_eval_w1_7.parquet (real DK per player, for the team-environment oracle).
Outputs: docs/eda_outputs/showdown_field_study/phase3b_ladder.csv and phase3b_ladder_tables.md
Purpose: AUC (does a lineup score separate real top-1% finishers from the rest) is computed four ways per showdown contest:
  real_sim_mean   - lineup sim mean score vs the REAL top 1%                      (what we actually had)
  real_p_top1     - the sim's P(top 1%) vs the real top 1%                          (what we actually had)
  sim_expected_*  - the same measures against a SIMULATED 'truth' (one random sim iteration at a time). If the sim were
                    calibrated, real AUC would match this. The gap is the size of the calibration problem in ranking terms.
  oracle_env      - lineup mean score after re-scaling every team's players by (actual team DK / projected team DK):
                    'if we had known each team's scoring environment but nothing else'. The step up from real_sim_mean is
                    what a perfect game-script forecast would be worth; the remainder is player-level miss.
Rank-based Mann-Whitney AUC, on distinct lineups (duplicated chalk counts once), 'top' = real rank <= ceil(1% of entries).
"""
import sys, math
from pathlib import Path
import numpy as np, pandas as pd
from scipy.stats import rankdata

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import OUT                                                  # noqa: E402
from phase2_sim_scoring import slate_inputs, lineup_matrix, OUT as LINEUPS             # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
N_TRUTH = 60                    # sim iterations used as pseudo-truth per contest
MAX_U = 40000


def auc(score, top):
    """Mann-Whitney AUC of `score` for separating top (bool) from the rest."""
    n1 = top.sum(); n0 = len(top) - n1
    if n1 == 0 or n0 == 0: return np.nan
    r = rankdata(score)
    return (r[top].sum() - n1 * (n1 + 1) / 2) / (n1 * n0)


def one(contest, d, con):
    r = con[con.contest == contest].iloc[0]
    L = pd.read_parquet(LINEUPS / f"{contest}.parquet")
    L = L[L.n_unsim == 0].reset_index(drop=True)
    if len(L) < 200 or len(L) > MAX_U or int(r.week) > 7: return None
    N = int(pd.read_parquet(LINEUPS / f"{contest}.parquet").dupes.sum()); cut = math.ceil(.01 * N)
    top = (L["rank"].values <= cut)
    if top.sum() < 3: return None
    inputs = slate_inputs(int(r.week), r.game)
    names = list(inputs.keys()); idx = {k: i for i, k in enumerate(names)}
    P = np.stack([inputs[k][2] for k in names]); W, _ = lineup_matrix(L.key.values, L.cpt.values, L.flex.values, inputs, idx, len(names))
    team = np.array([inputs[k][0] for k in names]); pos = np.array([inputs[k][1] for k in names])
    # team-environment oracle factor from graded QB/RB/WR/TE
    dd = d[(d.week == r.week) & d.Team.isin(set(team))]
    f = np.ones(len(names)); ok = False
    for t, g in dd.groupby("Team"):
        if g.dk_score_mean.sum() > 0 and g.dk_score_actual.sum() > 0:
            f[team == t] = g.dk_score_actual.sum() / g.dk_score_mean.sum()      # same graded player set in numerator and denominator
            ok = True
    mean = P.mean(1)
    res = dict(contest=contest, week=int(r.week), game=r.game, lineups=len(L), top=int(top.sum()),
               real_sim_mean=auc(L.sim_mean.values, top), real_p_top1=auc(L.p_top1.values, top), real_ceil90=auc(L.ceil90.values, top),
               oracle_env=auc(W @ (mean * f), top) if ok else np.nan)
    S = (W @ P[:, np.linspace(0, P.shape[1] - 1, N_TRUTH).astype(int)]).astype(np.float32)
    w = L.dupes.values.astype(float); a_mean, a_p1 = [], []
    for i in range(S.shape[1]):
        o = np.argsort(-S[:, i], kind="stable"); end = np.cumsum(w[o]); t_ = np.zeros(len(L), bool); t_[o] = (end - w[o] + 1) <= cut
        if t_.sum() < 3: continue
        a_mean.append(auc(L.sim_mean.values, t_)); a_p1.append(auc(L.p_top1.values, t_))
    res.update(sim_expected_sim_mean=np.nanmean(a_mean), sim_expected_p_top1=np.nanmean(a_p1))
    return res


def main():
    from concurrent.futures import ProcessPoolExecutor
    d = pd.read_parquet(CACHE / "player_eval_w1_7.parquet"); d = d[d.dk_score_actual.notna()]
    con = pd.read_parquet(CACHE / "contests.parquet")
    todo = [c for c in con.contest if (LINEUPS / f"{c}.parquet").exists()]
    rows = []
    for c in todo:
        x = one(c, d, con)
        if x: rows.append(x); print(x["contest"], round(x["real_p_top1"], 3), round(x["sim_expected_p_top1"], 3), flush=True)
    R = pd.DataFrame(rows); R.to_csv(OUT / "phase3b_ladder.csv", index=False)
    m = R.drop(columns=["contest", "week", "game"]).agg(["mean", "median", "count"]).T
    s = ("# Phase 3b ladder\n\nAUC for separating the real top 1%% (0.5 = no skill), mean over %d showdown contests (weeks 1-7, <=%d lineups):\n\n" % (len(R), MAX_U)
         + m.round(3).to_string())
    (OUT / "phase3b_ladder_tables.md").write_text(s, encoding="utf-8"); print(s)


if __name__ == "__main__":
    main()
