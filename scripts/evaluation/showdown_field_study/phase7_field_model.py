"""Phase 7a: a lineup-level model of the showdown FIELD (read-only analysis, nothing in the engine/optimizer changes).

Inputs : ETR showdown projection CSV for one game (Player, Pos, Team, Salary, Proj, Ceiling, Total Own, CPT Own,
         CPT Salary, CPT Proj), and DK standings CSVs of that game (via load_showdown_contests.load_contest).
Outputs: (importable) pool loader, lineup-universe enumerator, max-entropy field model fit/predict helpers.
Purpose: answer "which lineups does the field hold, and which players travel together?" for a slate BEFORE lock.
         Every legal lineup (CPT + 5 FLEX, <= $50,000, both teams present) gets a probability

             log w(L) = a_cpt[captain] + sum_j a_flex[flex_j] + theta . psi(L)

         * a_*   : one number per player-slot. Chosen so the model reproduces each player's CPT / FLEX ownership
                   exactly (either the realised contest ownership = oracle, or the ETR projection = production).
         * psi   : projected points, salary left over, team split, QB/kicker/DST pairings (see `lineup_features`).
         * theta : how the field tilts toward projection and structure. FITTED on real standings by maximum
                   likelihood (a convex problem; gradient = observed minus expected sufficient statistics).
         theta['proj'] is the "sharpness" of a contest: 0 means people pick by ownership/salary only, larger means
         the field leans toward high-projection lineups.
Tricky : the number of legal lineups is ~1-2 million per slate, so everything is vectorised numpy over a fixed
         universe; a real lineup is mapped into the universe by an integer key (captain, sorted flex).
Run    : imported by phase7_partner_table.py.
"""
import itertools
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.optimize import minimize

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from phase4_dupe_measurement import nname  # noqa: E402

sys.path.insert(0, str(HERE.parents[2]))
# The model itself lives in src/nfl_sim/showdown_field_model.py (shared with the API); this file keeps the study-only
# parts: ETR file loader, real-lineup counting, maximum-likelihood fit on real standings.
from src.nfl_sim.showdown_field_model import (CAP, FEATURES, MAX_LEFT, encode, enumerate_universe,  # noqa: E402,F401
                                              lineup_features, marginal_fit, probs_from_params, _softmax)

def _pct(s):
    return float(str(s).replace("%", "").replace("$", "").replace(",", ""))


def load_pool(etr_csv):
    """ETR showdown file -> player table. Inputs: csv path. Output: DataFrame indexed 0..n-1 with columns
    key (normalised name), name, pos, team_code (0/1), team, salary, cpt_salary, proj, ceil, own_cpt, own_flex
    (fractions of lineups). Purpose: the pool the universe is built from; ETR salary/own are what is known pre-lock."""
    d = pd.read_csv(etr_csv, encoding="utf-8-sig")
    p = pd.DataFrame(dict(name=d["Player"], key=d["Player"].map(nname), pos=d["Pos"], team=d["Team"],
                          salary=d["Salary"].map(_pct).astype(int), cpt_salary=d["CPT Salary"].map(_pct).astype(int),
                          proj=d["Proj"].astype(float), ceil=d["Ceiling"].astype(float),
                          own_cpt=d["CPT Own"].map(_pct) / 100.0))
    p["own_flex"] = d["Total Own"].map(_pct).values / 100.0 - p["own_cpt"]
    p["own_flex"] = p["own_flex"].clip(lower=0.0)
    teams = sorted(p["team"].unique())
    p["team_code"] = p["team"].map({t: i for i, t in enumerate(teams)})
    return p.reset_index(drop=True)


def real_counts(en, pool, U):
    """Real lineups -> counts per universe row. Inputs: entries (cpt, flex columns), pool, universe. Output:
    (counts float64 per universe row, n_used, n_dropped). A lineup is dropped when a player is not in the ETR pool
    or the lineup is not legal under the pool's salaries (about 1-2% of entries)."""
    idx = {k: i for i, k in enumerate(pool["key"])}
    n = U["n"]
    rows = []
    for c, f in zip(en["cpt"], en["flex"]):
        ci = idx.get(nname(c))
        fi = [idx.get(nname(x)) for x in f]
        if ci is None or any(v is None for v in fi) or len(set(fi)) != 5 or ci in fi:
            rows.append(-1); continue
        rows.append(int(encode(np.array([ci], dtype=np.int16), np.array([sorted(fi)], dtype=np.int16), n)[0]))
    rows = np.array(rows)
    good = rows >= 0
    pos = np.searchsorted(U["key"], rows[good])
    pos = np.minimum(pos, len(U["key"]) - 1)
    match = U["key"][pos] == rows[good]
    counts = np.bincount(pos[match], minlength=len(U["key"])).astype(np.float64)
    return counts, int(match.sum()), int(len(rows) - match.sum())


def fit_maxent(U, X, counts, ridge=1e-3, fixed_theta=None, theta_mask=None, maxiter=150):
    """Maximum-likelihood field model. Inputs: universe U, features X, observed counts per universe row.
    Output: dict(a_cpt, a_flex, theta, nll). Gradient = observed - expected sufficient statistics (marginal counts of
    each player-slot and the feature sums), so the fit reproduces every observed player-slot ownership exactly.
    `fixed_theta` (array) freezes theta and fits only the a's; `theta_mask` (bool array) zeroes chosen features
    (used for the no-projection baseline). A tiny ridge keeps small contests stable."""
    n, K = U["n"], X.shape[1]
    N = counts.sum()
    cpt, flex = U["cpt"], U["flex"]
    obs_c = np.bincount(cpt, weights=counts, minlength=n)
    obs_f = sum(np.bincount(flex[:, j], weights=counts, minlength=n) for j in range(5))
    obs_x = counts @ X
    mask = np.ones(K, bool) if theta_mask is None else np.asarray(theta_mask, bool)
    train_theta = fixed_theta is None

    def unpack(v):
        th = (v[2 * n:] if train_theta else fixed_theta) * mask
        return v[:n], v[n:2 * n], th

    def fg(v):
        ac, af, th = unpack(v)
        z = ac[cpt] + sum(af[flex[:, j]] for j in range(5)) + X @ th
        p, lse = _softmax(z.astype(np.float64))
        nll = -(counts @ z) + N * lse
        g_c = -obs_c + N * np.bincount(cpt, weights=p, minlength=n)
        g_f = -obs_f + N * sum(np.bincount(flex[:, j], weights=p, minlength=n) for j in range(5))
        pen = ridge * (np.sum(ac ** 2) + np.sum(af ** 2) + np.sum(th ** 2))
        grads = [g_c + 2 * ridge * ac, g_f + 2 * ridge * af]
        if train_theta:
            grads.append((-obs_x + N * (p @ X)) * mask + 2 * ridge * th)
        return nll + pen, np.concatenate(grads)

    v0 = np.zeros(2 * n + (K if train_theta else 0))
    r = minimize(fg, v0, jac=True, method="L-BFGS-B", options=dict(maxiter=maxiter, maxfun=maxiter * 2))
    ac, af, th = unpack(r.x)
    return dict(a_cpt=ac, a_flex=af, theta=th, nll=float(r.fun), n=float(N), converged=bool(r.success))


def partner_table(U, p, pool, cpt_name=None, flex_names=(), top=12):
    """Conditional partner frequencies from any lineup distribution. Inputs: universe, probability vector p (model
    or real counts / N), pool, a captain name (optional) and flex names already in the core. Output: DataFrame of
    the other flex players with P(player in flex | core) plus the core's own share of the field."""
    idx = {k: i for i, k in enumerate(pool["key"])}
    m = np.ones(len(p), bool)
    if cpt_name is not None:
        m &= U["cpt"] == idx[nname(cpt_name)]
    for nm in flex_names:
        m &= (U["flex"] == idx[nname(nm)]).any(1)
    share = p[m].sum()
    if share <= 0:
        return None, 0.0
    rows = []
    for i in range(U["n"]):
        if cpt_name is not None and i == idx[nname(cpt_name)]:
            continue
        has = (U["flex"][m] == i).any(1)
        rows.append((pool["name"][i], pool["pos"][i], pool["team"][i], float(p[m][has].sum() / share)))
    t = pd.DataFrame(rows, columns=["player", "pos", "team", "p_flex_given_core"]).sort_values("p_flex_given_core", ascending=False)
    return t.head(top).reset_index(drop=True), float(share)
