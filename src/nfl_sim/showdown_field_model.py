"""Showdown field model: who the field holds, who travels together, and how crowded a lineup is (pre-lock).

Status: v0.1.0, learned on two games (week 13 DAL@SEA, week 14 MIN@NE; 36 contests). Since 2026-12-22 it is also the
        opponent field /api/optimize_showdown ranks lineups against (`sample_field()`); it still feeds no objective or
        ownership number directly. Study scripts: scripts/evaluation/showdown_field_study/phase7_*.py;
        findings: docs/eda_outputs/showdown_field_study/partner_table/report.md.

Inputs : a player pool for ONE showdown game (name, pos, team, salary, projection, CPT/FLEX ownership %) and the
         contest's field size (entries).
Outputs: * `build_field()`    -> a `Field`: probability of every legal lineup (CPT + 5 FLEX, <= $50,000, both teams,
                                  < $10,000 unused) with ownership matched to the inputs.
         * `partner_view()`   -> for a core (captain and/or flex players): how many lineups hold it and who its
                                  partners are; plus the most common completions with calibrated expected copies.
         * `crowding()`       -> expected copies + crowdedness percentile of specific lineups.
Purpose: Cam's "joint / product ownership" idea. A player's ownership alone does not say how many lineups he will share
         with the rest of a build; the pairing does (Gibbs + JSN are both expensive, so few lineups hold both).

Model  : log w(L) = a_cpt[captain] + sum a_flex[flex_j] + theta . psi(L)
         * a_*   chosen (iterative proportional fitting) so the model reproduces the given CPT / FLEX ownership.
         * psi   salary left over, team split, QB / pass-catcher / RB / DST / kicker pairings, projected points.
         * theta learned from real standings (params.json, one vector per field-size tier).
         * p(L) is then sharpened (p^gamma) and expected copies = kappa * field_size * p(L): real fields are more
           concentrated than ownership + structure imply, and ETR ownership error under-counts copies.
Honest limits: two games only; ownership is the caller's (ETR's) large-field number; the correction is a uniform level
         per tier (held-out ratio 1.0-1.07 on average, individual contests off by up to ~1.6x, and the most crowded
         lineups slightly over-predicted); exact copies only, a near-duplicate is not counted.
"""
import itertools
import json
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
PARAMS_PATH = ROOT / "src" / "nfl_sim" / "models" / "showdown_field_v_0_1_0" / "params.json"
CAP = 50000
MAX_LEFT = 10000          # the universe keeps lineups leaving < $10,000 unused (99.7% of real entries)
MAX_POOL = 36             # largest pool enumerated: keeps the universe near 10M combos before the cap filter
MIN_FLEX_OWN, MIN_CPT_OWN = 0.01, 0.005
FEATURES = ["proj",
            "left_100_500", "left_500_1500", "left_1500_3000", "left_3000_6000", "left_6000p",
            "team1", "team2", "team4", "team5",
            "cpt_pc_with_qb", "cpt_qb_with_pc", "cpt_rb_with_dst", "cpt_dst_with_rb", "dst_vs_cpt_offence",
            "k_with_cpt_team"]
_SUFFIX = re.compile(r"\b(jr|sr|ii|iii|iv)\b")


def norm_name(s: Any) -> str:
    """'Aaron Jones Sr.' / 'Aaron Jones' -> 'aaron jones'. Input: any name. Output: lower-case key without suffix/punctuation."""
    s = re.sub(r"[^a-z ]", "", str(s).lower().replace(".", ""))
    return re.sub(r"\s+", " ", _SUFFIX.sub("", s)).strip()


# ---------------------------------------------------------------- universe -----------------------------------------
def encode(cpt: np.ndarray, flex: np.ndarray, n: int) -> np.ndarray:
    """(captain, sorted flex) -> int64 key (base-n positional code). Used to look real lineups up in the universe."""
    k = cpt.astype(np.int64)
    for j in range(5):
        k = k * n + flex[:, j].astype(np.int64)
    return k


def enumerate_universe(pool: pd.DataFrame, max_left: int = MAX_LEFT) -> Dict[str, Any]:
    """All legal lineups leaving under `max_left` unused. Input: pool with salary, cpt_salary, team_code.
    Output: dict(cpt int16[N], flex int16[N,5] sorted, key int64[N] ascending, n). Legal = captain + 5 distinct flex,
    cpt_salary + flex salaries <= $50,000, both teams present."""
    n = len(pool)
    combos = np.array(list(itertools.combinations(range(n - 1), 5)), dtype=np.int16)
    sal, csal, tc = pool["salary"].values, pool["cpt_salary"].values, pool["team_code"].values
    cpts, flexes = [], []
    for c in range(n):
        others = np.array([i for i in range(n) if i != c], dtype=np.int16)
        fl = others[combos]
        used = csal[c] + sal[fl].sum(1)
        ok = (used <= CAP) & (CAP - used < max_left)
        if tc.max() > 0:
            ok &= ~(tc[fl] == tc[c]).all(1)
        fl = fl[ok]
        cpts.append(np.full(len(fl), c, dtype=np.int16))
        flexes.append(fl)
    cpt, flex = np.concatenate(cpts), np.vstack(flexes)
    key = encode(cpt, flex, n)
    order = np.argsort(key)
    return dict(cpt=cpt[order], flex=flex[order], key=key[order], n=n)


def lineup_features(U: Dict[str, Any], pool: pd.DataFrame) -> np.ndarray:
    """psi(L) for every universe lineup, columns in FEATURES order (float32, N x 16). Inputs: universe, pool with
    salary, cpt_salary, team_code, pos, proj. Output: feature matrix (see module docstring)."""
    cpt, flex = U["cpt"], U["flex"]
    N = len(cpt)
    sal, csal, tc = pool["salary"].values, pool["cpt_salary"].values, pool["team_code"].values
    proj, pos = pool["proj"].values, pool["pos"].values
    is_pos = lambda s: np.isin(pos, s)
    pc, qb, rb, dst, kk = is_pos(["WR", "TE"]), is_pos(["QB"]), is_pos(["RB"]), is_pos(["DST"]), is_pos(["K"])
    X = np.zeros((N, len(FEATURES)), dtype=np.float32)
    X[:, 0] = (1.5 * proj[cpt] + proj[flex].sum(1)) / 10.0
    left = CAP - csal[cpt] - sal[flex].sum(1)
    X[:, 1] = (left >= 100) & (left < 500)
    X[:, 2] = (left >= 500) & (left < 1500)
    X[:, 3] = (left >= 1500) & (left < 3000)
    X[:, 4] = (left >= 3000) & (left < 6000)
    X[:, 5] = left >= 6000
    same = tc[flex] == tc[cpt][:, None]
    n_team = 1 + same.sum(1)
    for col, v in zip((6, 7, 8, 9), (1, 2, 4, 5)):
        X[:, col] = n_team == v
    any_same = lambda m: (m[flex] & same).any(1)
    X[:, 10] = pc[cpt] & any_same(qb)
    X[:, 11] = qb[cpt] & any_same(pc)
    X[:, 12] = rb[cpt] & any_same(dst)
    X[:, 13] = dst[cpt] & any_same(rb)
    X[:, 14] = (qb | pc | rb)[cpt] & (dst[flex] & ~same).any(1)
    X[:, 15] = (kk[flex] & same).any(1)
    return X


# ---------------------------------------------------------------- fitting ------------------------------------------
def _softmax(z: np.ndarray):
    m = z.max()
    e = np.exp(z - m)
    s = e.sum()
    return e / s, m + np.log(s)


def probs_from_params(U, X, a_cpt, a_flex, theta) -> np.ndarray:
    """Model probability of every universe lineup (float64, sums to 1)."""
    z = a_cpt[U["cpt"]] + sum(a_flex[U["flex"][:, j]] for j in range(5)) + X @ theta
    return _softmax(z.astype(np.float64))[0]


def marginal_fit(U, X, theta, tgt_cpt, tgt_flex, iters: int = 60, tol: float = 2e-4):
    """With theta fixed, find the a's so the model's player-slot ownership equals the targets. Inputs: theta, target CPT
    share per player (sums to 1), target FLEX share per player (sums to 5). Output: (a_cpt, a_flex). Iterative
    proportional fitting on the log scale; stops when the largest miss is under `tol`."""
    n = U["n"]
    ac, af = np.zeros(n), np.zeros(n)
    base = X @ theta
    for _ in range(iters):
        z = ac[U["cpt"]] + sum(af[U["flex"][:, j]] for j in range(5)) + base
        p = _softmax(z.astype(np.float64))[0]
        mc = np.bincount(U["cpt"], weights=p, minlength=n)
        mf = sum(np.bincount(U["flex"][:, j], weights=p, minlength=n) for j in range(5))
        if max(np.abs(mc - tgt_cpt).max(), np.abs(mf - tgt_flex).max()) < tol:
            break
        ac += np.log(np.maximum(tgt_cpt, 1e-5) / np.maximum(mc, 1e-9))
        af += np.log(np.maximum(tgt_flex, 1e-5) / np.maximum(mf, 1e-9))
    return ac, af


def sharpen(p: np.ndarray, gamma: float) -> np.ndarray:
    """p -> p^gamma renormalised (gamma > 1 concentrates the field on its most likely lineups)."""
    lp = np.log(np.maximum(p, 1e-300))
    q = np.exp(gamma * (lp - lp.max()))
    return q / q.sum()


# ---------------------------------------------------------------- production ---------------------------------------
_PARAMS: Optional[Dict[str, Any]] = None


def load_params() -> Dict[str, Any]:
    """Learned parameters (cached). Raises FileNotFoundError if params.json has not been generated
    (scripts/evaluation/showdown_field_study/phase7_params.py)."""
    global _PARAMS
    if _PARAMS is None:
        _PARAMS = json.loads(PARAMS_PATH.read_text(encoding="utf-8"))
        assert _PARAMS["features"] == FEATURES, "params.json was learned with a different feature list"
    return _PARAMS


def tier_for(field_size: float, params: Optional[Dict[str, Any]] = None) -> Dict[str, Any]:
    """Parameter tier for a contest size. Input: entries. Output: that tier's dict (nearest tier when outside all)."""
    params = params or load_params()
    tiers = params["tiers"]
    for name, t in tiers.items():
        if t["min_entries"] <= field_size < t["max_entries"]:
            return dict(t, name=name)
    name = min(tiers, key=lambda k: min(abs(field_size - tiers[k]["min_entries"]), abs(field_size - tiers[k]["max_entries"])))
    return dict(tiers[name], name=name)


def pool_name(p: Dict[str, Any]) -> str:
    """The name a player goes by inside the model. Input: player dict (name, pos, team). Output: his name, except that a
    defence posted as plain "Defense" (both teams are) becomes "<TEAM> Defense" so the two stay apart."""
    if p["pos"] == "DST" and norm_name(p["name"]) in ("defense", "defence", "dst"):
        return f"{p['team']} Defense"
    return p["name"]


def prepare_pool(players: Sequence[Dict[str, Any]]) -> pd.DataFrame:
    """Clean a posted player list into the model's pool. Inputs: dicts with name, pos, team, salary, projection and
    ownership_pct (FLEX %) / cpt_ownership_pct (CPT %); optional cpt_salary, excluded. Output: DataFrame (index 0..n-1)
    with fractions for ownership. Players with negligible ownership are dropped (the universe has to stay small);
    the pool is capped at MAX_POOL by ownership. Raises ValueError unless exactly two teams remain."""
    rows = []
    for p in players:
        if p.get("excluded"):
            continue
        fl = float(p.get("ownership_pct") or 0) / 100.0
        cp = float(p.get("cpt_ownership_pct") or 0) / 100.0
        if fl < MIN_FLEX_OWN and cp < MIN_CPT_OWN:
            continue
        sal = int(round(float(p["salary"])))
        name = pool_name(p)
        rows.append(dict(name=name, key=norm_name(name), pos=p["pos"], team=p["team"], salary=sal,
                         cpt_salary=int(round(float(p.get("cpt_salary") or 1.5 * sal))),
                         proj=float(p.get("projection") or 0.0), own_cpt=cp, own_flex=fl))
    d = pd.DataFrame(rows)
    if d.empty:
        raise ValueError("no players with ownership in the pool")
    if len(d) > MAX_POOL:
        d = d.assign(_s=d["own_flex"] + 5 * d["own_cpt"]).sort_values("_s", ascending=False).head(MAX_POOL).drop(columns="_s")
    teams = sorted(d["team"].unique())
    if len(teams) != 2:
        raise ValueError(f"expected two teams, got {teams}")
    d["team_code"] = d["team"].map({t: i for i, t in enumerate(teams)})
    return d.sort_values(["team", "salary"], ascending=[True, False]).reset_index(drop=True)


@dataclass
class Field:
    """A built field. `p` = sharpened probability per universe lineup; expected copies = scale * p."""
    pool: pd.DataFrame
    U: Dict[str, Any]
    p: np.ndarray
    scale: float            # kappa * field_size
    tier: str
    field_size: int
    gamma: float
    kappa: float


_CACHE: Dict[Any, Field] = {}


def build_field(players: Sequence[Dict[str, Any]], field_size: int) -> Field:
    """Build (and cache, last 6) the field for a pool + contest size. Inputs: players (see prepare_pool), entries in the
    contest. Output: Field. About 1-3 s for a 30-player pool."""
    pool = prepare_pool(players)
    tier = tier_for(field_size)
    key = (tuple(pool[["name", "salary", "proj", "own_cpt", "own_flex"]].round(4).itertuples(index=False, name=None)), tier["name"], int(field_size))
    if key in _CACHE:
        return _CACHE[key]
    U = enumerate_universe(pool)
    X = lineup_features(U, pool)
    theta = np.array(tier["theta"])
    tc = pool["own_cpt"].values / pool["own_cpt"].sum()
    tf = pool["own_flex"].values / pool["own_flex"].sum() * 5.0
    ac, af = marginal_fit(U, X, theta, tc, tf)
    p = sharpen(probs_from_params(U, X, ac, af, theta), tier["gamma"])
    f = Field(pool=pool, U=U, p=p, scale=tier["kappa"] * float(field_size), tier=tier["name"],
              field_size=int(field_size), gamma=tier["gamma"], kappa=tier["kappa"])
    if len(_CACHE) >= 6:
        _CACHE.pop(next(iter(_CACHE)))
    _CACHE[key] = f
    return f


def sample_field(players: Sequence[Dict[str, Any]], field_size: int, n_lineups: int,
                 seed: Optional[int] = None) -> List[Dict[str, Any]]:
    """Opponent lineups for a contest simulation, drawn from the field model (the optimizer's synthetic field).

    Inputs : players = the optimizer's pool (see prepare_pool; an `excluded` flag is IGNORED, because it limits only our
             own lineups and the public can still play that player), field_size = contest entries, n_lineups = how many
             to draw, seed = for a repeatable field.
    Output : [{'cpt': i, 'flex': [5 sorted i]}] with i = index into `players`. Drawn WITH replacement, so popular
             lineups repeat as they do in a real contest.
    Raises : ValueError (no ownership, or not two teams), KeyError (a required field missing), FileNotFoundError (no
             params.json), MemoryError."""
    f = build_field([dict(p, excluded=False) for p in players], int(field_size))
    col: Dict[Any, int] = {}
    for i, p in enumerate(players):
        col.setdefault((p["team"], norm_name(pool_name(p))), i)
    to_caller = np.array([col[(t, norm_name(n))] for n, t in zip(f.pool["name"], f.pool["team"])])
    pick = np.random.default_rng(seed).choice(len(f.p), size=n_lineups, p=f.p / f.p.sum())
    cpt = to_caller[f.U["cpt"][pick]]
    flex = np.sort(to_caller[f.U["flex"][pick]], axis=1)
    return [{"cpt": int(c), "flex": [int(i) for i in row]} for c, row in zip(cpt, flex)]


def _index(f: Field, name: str) -> int:
    k = norm_name(name)
    hits = f.pool.index[f.pool["key"] == k]
    if len(hits) == 0:
        raise KeyError(name)
    return int(hits[0])


def _lineup_dict(f: Field, row: int, share_in_core: Optional[float] = None) -> Dict[str, Any]:
    c = int(f.U["cpt"][row])
    fl = [int(i) for i in f.U["flex"][row]]
    d = dict(cpt=f.pool["name"][c], flex=[f.pool["name"][i] for i in fl],
             salary=int(f.pool["cpt_salary"][c] + f.pool["salary"][fl].sum()),
             projection=round(float(1.5 * f.pool["proj"][c] + f.pool["proj"][fl].sum()), 1),
             expected_copies=round(float(f.scale * f.p[row]), 2))
    if share_in_core is not None:
        d["share_of_core"] = round(share_in_core, 4)
    return d


def partner_view(f: Field, cpt: Optional[str] = None, flex: Sequence[str] = (), top_partners: int = 14,
                 top_lineups: int = 10) -> Dict[str, Any]:
    """The partner table for a core. Inputs: a Field, optional captain name, flex names already in the core.
    Output: dict(core_share = fraction of field entries holding the core, core_expected_entries, partners = flex players
    ranked by P(in flex | core), captain_mix = who captains the core when no captain is given, completions = most common
    full lineups containing the core with expected copies). Raises KeyError for a name not in the pool."""
    n = f.U["n"]
    m = np.ones(len(f.p), bool)
    ci = None
    if cpt:
        ci = _index(f, cpt)
        m &= f.U["cpt"] == ci
    fis = [_index(f, x) for x in flex]
    for i in fis:
        m &= (f.U["flex"] == i).any(1)
    share = float(f.p[m].sum())
    out: Dict[str, Any] = dict(core_share=round(share, 4), core_expected_entries=round(share * f.scale, 1),
                               field_size=f.field_size, tier=f.tier, partners=[], completions=[])
    if share <= 0:
        return out
    pm = f.p[m]
    fm, cm = f.U["flex"][m], f.U["cpt"][m]
    core_set = set(fis) | ({ci} if ci is not None else set())
    rows = []
    for i in range(n):
        if i in core_set:
            continue
        as_flex = float(pm[(fm == i).any(1)].sum() / share)
        as_cpt = float(pm[cm == i].sum() / share) if ci is None else 0.0
        rows.append(dict(player=f.pool["name"][i], pos=f.pool["pos"][i], team=f.pool["team"][i],
                         salary=int(f.pool["salary"][i]), p_flex=round(as_flex, 4), p_captain=round(as_cpt, 4)))
    rows.sort(key=lambda r: -(r["p_flex"] + r["p_captain"]))
    out["partners"] = rows[:top_partners]
    idx = np.where(m)[0]
    best = idx[np.argsort(-pm)[:top_lineups]]
    out["completions"] = [_lineup_dict(f, int(r), float(f.p[r] / share)) for r in best]
    return out


def crowding(f: Field, lineups: Sequence[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Expected copies and crowdedness of specific lineups. Inputs: Field, [{cpt, flex[5]}]. Output: one dict per lineup
    with expected_copies (calibrated), crowd_pct = share of the field's entries holding lineups at least as common as
    this one (lower = the lineup is among the field's most common), and `error` for unknown names / illegal lineups."""
    order = np.argsort(-f.p)
    cum = np.cumsum(f.p[order])
    rank = np.empty(len(order), dtype=np.int64)
    rank[order] = np.arange(len(order))
    res = []
    for lu in lineups:
        try:
            c = _index(f, lu["cpt"])
            fl = sorted(_index(f, x) for x in lu["flex"])
            if len(set(fl)) != 5 or c in fl:
                raise ValueError("need a captain and five different flex players")
            k = encode(np.array([c], dtype=np.int16), np.array([fl], dtype=np.int16), f.U["n"])[0]
            pos = int(np.searchsorted(f.U["key"], k))
            if pos >= len(f.U["key"]) or f.U["key"][pos] != k:
                raise ValueError("not a legal lineup under these salaries")
            res.append(dict(cpt=lu["cpt"], flex=list(lu["flex"]), expected_copies=round(float(f.scale * f.p[pos]), 3),
                            crowd_pct=round(float(cum[rank[pos]]), 4)))
        except (KeyError, ValueError) as e:
            res.append(dict(cpt=lu.get("cpt"), flex=list(lu.get("flex", [])), error=str(e)))
    return res
