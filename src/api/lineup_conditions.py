"""Lineup tipping points: per-player score distributions anchored to ETR (Phase 1 of docs/implementation_plans/lineup_conditions_plan.md).

Status : Phase 1 (marginals only). Nothing here is wired into the API or the site yet.
Inputs : ETR mean (`DK Proj`) and ceiling (`DK Ceiling`) per player, position, and a shape artifact built from nflverse
         player-games 2021-2025 by scripts/evaluation/lineup_conditions/phase1_build.py.
Outputs: * dk_points_*()      real DraftKings fantasy points from nflverse stat rows (QB/RB/WR/TE, K, DST).
         * build_shape_pools() mean-1 "actual / expected" ratio samples by position and projection bucket.
         * Marginals.draw()    n scores for a player: shape x ETR mean, with the shape's spread stretched (power transform,
                               mean kept) so its ETR_CEILING_QUANTILE quantile equals ETR's ceiling.
Purpose: the tipping-point engine needs each player's whole score distribution, not just ETR's three numbers. History supplies
         the SHAPE (how skewed, how often a dud); ETR supplies the LEVEL (mean) and how fat the right tail is (ceiling).
Notes  : ratios are actual / trailing mean of the player's previous games (a deliberately weaker projection than ETR's), so the
         raw shape is wider than ETR-quality projections would give; the ceiling anchoring corrects the spread per player.
         ETR_CEILING_QUANTILE comes from Phase 0 (about 0.87, 308 player-games, provisional: re-measure as ETR files accumulate).
"""
import json
from pathlib import Path
from typing import Dict, Optional

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
ARTIFACT_DIR = ROOT / "src" / "nfl_sim" / "models" / "lineup_conditions_v_0_1_0"
ETR_CEILING_QUANTILE = 0.87          # Phase 0: 12.7% of players finished at/above ETR's DK Ceiling
ANCHOR_STRENGTH = 1.0                # Phase 1 calibration (weeks 13-14): tail stretch to ETR's ceiling scores the same as the raw history shape (CRPS 4.095 vs 4.095); the power transform was worse (4.81) and is kept only for comparison
# projection-bucket edges per position (projection = trailing mean of DK points before the game)
BUCKET_EDGES = {
    "QB": [0, 14, 18, 100], "RB": [0, 6, 10, 14, 100], "WR": [0, 6, 10, 14, 100],
    "TE": [0, 6, 9, 100], "K": [0, 7, 9, 100], "DST": [0, 5, 7, 9, 100],
}
DEFAULT_CEIL_RATIO = {"QB": 1.56, "RB": 1.88, "WR": 2.05, "TE": 2.07, "K": 1.7, "DST": 1.9}   # Phase 0 medians, used when ETR gives none


def _z(df: pd.DataFrame, col: str) -> pd.Series:
    """Column as float with missing -> 0 (nflverse leaves blanks for 'did not record one')."""
    return df[col].fillna(0).astype(float) if col in df else pd.Series(0.0, index=df.index)


def dk_points_player(df: pd.DataFrame) -> pd.Series:
    """Real DK points for nflverse stats_player rows (QB/RB/WR/TE).
    Input: DataFrame with nflverse columns. Output: Series of DK points. Includes the 300/100/100 yard bonuses,
    fumbles LOST (-1), 2-point conversions (+2) and special-teams TDs (+6), unlike src/nfl_sim/scoring.py (sim convention)."""
    py, ry, cy = _z(df, "passing_yards"), _z(df, "rushing_yards"), _z(df, "receiving_yards")
    pts = (py * 0.04 + _z(df, "passing_tds") * 4 - _z(df, "passing_interceptions") + (py >= 300) * 3
           + ry * 0.1 + _z(df, "rushing_tds") * 6 + (ry >= 100) * 3
           + _z(df, "receptions") + cy * 0.1 + _z(df, "receiving_tds") * 6 + (cy >= 100) * 3
           - _z(df, "sack_fumbles_lost") - _z(df, "rushing_fumbles_lost") - _z(df, "receiving_fumbles_lost")
           + 2 * (_z(df, "passing_2pt_conversions") + _z(df, "rushing_2pt_conversions") + _z(df, "receiving_2pt_conversions"))
           + 6 * _z(df, "special_teams_tds"))
    return pts.astype(float)


def dk_points_kicker(df: pd.DataFrame, miss_penalty: float = 0.0) -> pd.Series:
    """DK showdown kicker points: FG 0-39 = 3, 40-49 = 4, 50+ = 5, PAT = 1; `miss_penalty` per missed FG/PAT (verified in Phase 1)."""
    made = (3 * (_z(df, "fg_made_0_19") + _z(df, "fg_made_20_29") + _z(df, "fg_made_30_39")) + 4 * _z(df, "fg_made_40_49")
            + 5 * (_z(df, "fg_made_50_59") + _z(df, "fg_made_60_")) + _z(df, "pat_made"))
    missed = _z(df, "fg_missed") + _z(df, "pat_missed")
    return (made - miss_penalty * missed).astype(float)


def dk_points_dst(df: pd.DataFrame, points_allowed: pd.Series) -> pd.Series:
    """DK defense points from nflverse stats_team rows plus points allowed.
    Sack 1, INT 2, fumble recovery 2, defensive / special-teams TD 6, safety 2, blocked kick 2, and the points-allowed ladder."""
    pa = points_allowed
    ladder = np.select([pa == 0, pa <= 6, pa <= 13, pa <= 20, pa <= 27, pa <= 34], [10, 7, 4, 1, 0, -1], default=-4)
    return (_z(df, "def_sacks") + 2 * _z(df, "def_interceptions") + 2 * _z(df, "fumble_recovery_opp")
            + 6 * (_z(df, "def_tds") + _z(df, "special_teams_tds")) + 2 * _z(df, "def_safeties")
            + 2 * (_z(df, "def_punt_blocks") + _z(df, "def_fg_blocks") + _z(df, "def_pat_blocks")) + ladder).astype(float)


def with_trailing_projection(g: pd.DataFrame, id_col: str, n: int = 8, min_games: int = 4) -> pd.DataFrame:
    """Add `proj` = mean DK points over the previous <= n games of the same player/team (needs min_games), no leakage.
    Input: g with columns id_col, season, week, dk. Output: g sorted by (id, season, week) with a `proj` column."""
    g = g.sort_values([id_col, "season", "week"]).copy()
    g["proj"] = g.groupby(id_col)["dk"].transform(lambda s: s.shift(1).rolling(n, min_periods=min_games).mean())
    return g


def bucket_of(pos: str, proj: float) -> int:
    """Index of the projection bucket for a position (see BUCKET_EDGES)."""
    e = BUCKET_EDGES[pos]
    return int(np.clip(np.digitize(proj, e) - 1, 0, len(e) - 2))


def build_shape_pools(games: pd.DataFrame, min_proj: Dict[str, float]) -> Dict[str, np.ndarray]:
    """Mean-1 ratio samples keyed 'POS|bucket'. Input: games with pos, proj, dk. Output: dict of float32 arrays.
    Each pool is divided by its own mean so a draw x player_mean has mean exactly player_mean."""
    pools: Dict[str, np.ndarray] = {}
    for pos, e in BUCKET_EDGES.items():
        g = games[(games.pos == pos) & (games.proj >= min_proj.get(pos, 3.0))]
        b = np.clip(np.digitize(g.proj.values, e) - 1, 0, len(e) - 2)
        for k in range(len(e) - 1):
            r = (g.dk.values[b == k] / g.proj.values[b == k]).clip(min=-0.5)
            if len(r) >= 30:
                pools[f"{pos}|{k}"] = (r / r.mean()).astype(np.float32)
    return pools


def save_pools(pools: Dict[str, np.ndarray], meta: dict, directory: Path = ARTIFACT_DIR) -> None:
    """Writes shapes.npz + metadata.json into the artifact folder."""
    directory.mkdir(parents=True, exist_ok=True)
    np.savez_compressed(directory / "shapes.npz", **{k.replace("|", "_"): v for k, v in pools.items()})
    (directory / "metadata.json").write_text(json.dumps(meta, indent=2), encoding="utf-8")


def load_pools(directory: Path = ARTIFACT_DIR) -> Dict[str, np.ndarray]:
    """Reads shapes.npz back into {'POS|bucket': array}."""
    z = np.load(directory / "shapes.npz")
    return {k.replace("_", "|", 1): z[k] for k in z.files}


def _anchored(r: np.ndarray, target_ratio: float, q: float, strength: float = 1.0) -> np.ndarray:
    """Power-transform the mean-1 ratios (r^k / mean(r^k)) so the q-quantile equals `target_ratio`; bisection on k.
    Zeros stay zero, the mean stays 1, and the transform is monotone so ordering is kept. Clamped to k in [0.35, 3].
    `strength` in [0, 1] moves k only part of the way from 1 (0 = raw history shape, 1 = full ceiling anchor)."""
    rp = np.clip(r, 1e-6, None)
    lo, hi = 0.35, 3.0
    def qk(k):
        t = rp ** k
        return np.quantile(t / t.mean(), q)
    if target_ratio <= qk(lo): k = lo
    elif target_ratio >= qk(hi): k = hi
    else:
        for _ in range(30):
            mid = 0.5 * (lo + hi)
            if qk(mid) < target_ratio: lo = mid
            else: hi = mid
        k = 0.5 * (lo + hi)
    k = 1.0 + strength * (k - 1.0)
    t = np.where(r > 1e-6, rp ** k, 0.0)
    return t / t.mean()


def _tail_stretched(r: np.ndarray, target_ratio: float, q: float, strength: float = 1.0) -> np.ndarray:
    """Stretch only the part of the mean-1 ratio sample ABOVE its median, then renormalise the mean to 1, choosing the stretch
    factor f (bisection, f in [0.5, 3]) so the q-quantile of the RESULT equals `target_ratio`. Unlike the power transform the
    low end (the duds) is left where history put it, apart from the final mean renormalisation.
    `strength` in [0, 1] blends f with 1 (0 = raw). If the target is unreachable f is clamped to the nearest end."""
    m0 = np.quantile(r, 0.5)
    def apply(f):
        t = np.where(r > m0, m0 + f * (r - m0), r)
        return t / t.mean()
    lo, hi = 0.5, 3.0
    if np.quantile(apply(lo), q) >= target_ratio: f = lo
    elif np.quantile(apply(hi), q) <= target_ratio: f = hi
    else:
        for _ in range(40):
            mid = 0.5 * (lo + hi)
            if np.quantile(apply(mid), q) < target_ratio: lo = mid
            else: hi = mid
        f = 0.5 * (lo + hi)
    return apply(1.0 + strength * (f - 1.0))


class Marginals:
    """Per-player score distributions: history shape x ETR mean, stretched to ETR's ceiling.
    Inputs: pools from load_pools()/build_shape_pools(), ceiling quantile q. Use draw() per player."""
    def __init__(self, pools: Dict[str, np.ndarray], ceiling_q: float = ETR_CEILING_QUANTILE, strength: float = ANCHOR_STRENGTH, method: str = "tail"):
        self.pools, self.q, self.strength, self.method = pools, ceiling_q, strength, method

    def pool_for(self, pos: str, mean: float) -> np.ndarray:
        """Shape pool for (position, projection level); falls back to the nearest populated bucket."""
        k = bucket_of(pos, mean)
        for kk in sorted(range(len(BUCKET_EDGES[pos]) - 1), key=lambda x: abs(x - k)):
            if f"{pos}|{kk}" in self.pools:
                return self.pools[f"{pos}|{kk}"]
        raise KeyError(pos)

    def shaped(self, pos: str, mean: float, ceiling: Optional[float]) -> np.ndarray:
        """The anchored mean-1 ratio sample for this player (before scaling by `mean`)."""
        r = self.pool_for(pos, mean).astype(float)
        if ceiling is None or ceiling <= mean or mean <= 0:
            tgt = DEFAULT_CEIL_RATIO[pos]
        else:
            tgt = ceiling / mean
        if self.strength <= 0: return r / r.mean()
        return (_tail_stretched if self.method == "tail" else _anchored)(r, tgt, self.q, self.strength)

    def draw(self, pos: str, mean: float, ceiling: Optional[float], n: int, rng: np.random.Generator) -> np.ndarray:
        """n independent scores for one player (mean ~ `mean`, q-quantile ~ `ceiling`)."""
        if mean <= 0:
            return np.zeros(n)
        return mean * rng.choice(self.shaped(pos, mean, ceiling), size=n)

    def cdf_sample(self, pos: str, mean: float, ceiling: Optional[float]) -> np.ndarray:
        """Sorted full sample of the player's anchored distribution (for CDF / probability queries)."""
        return np.sort(mean * self.shaped(pos, mean, ceiling))


# ---------------------------------------------------------------------------------------------------------------------
# Helpers for the tipping-point sweep (Phase 1: pure functions, no solver here yet)
# ---------------------------------------------------------------------------------------------------------------------
SCORE_GRID_MAX = 45.0     # one common upper bound for every player's sweep (a cheap player's optimal-captain level was cut off before)
REGRET_BANDS = (          # (label, max regret as a share of the unforced optimum). Lines match real score lines from Phase 0.
    ("optimal", 0.0), ("near-optimal", 0.02), ("top 0.1% line", 0.04), ("top 1% line", 0.085), ("cash line", 0.23))


def score_grid(step: float = 2.0, top: float = SCORE_GRID_MAX) -> np.ndarray:
    """Common scores (0, step, 2*step ... top) to test every player at. Output: float array."""
    g = np.arange(0.0, top + 1e-9, step)
    return g if abs(g[-1] - top) < 1e-9 else np.append(g, top)


def group_by_pos_salary(players: pd.DataFrame) -> Dict[tuple, list]:
    """Group players that are interchangeable for the question 'what score does a $X <pos> need?'.
    Input: DataFrame with columns pos, salary (index = player id). Output: {(pos, salary): [index, ...]}.
    Only salaries somebody is actually priced at appear, so nothing is computed for unpriced salaries. Showdown has a unique
    salary per star but many ties at the minimum ($200/$400); classic has many ties at every position's minimum."""
    out: Dict[tuple, list] = {}
    for idx, r in players.iterrows():
        out.setdefault((r["pos"], int(r["salary"])), []).append(idx)
    return out


def regret_band(opt_total: float, best_with_player: float) -> str:
    """Label for how much a forced player costs versus the unforced optimum. Regret = (OPT - B) / OPT, B = best lineup
    containing him in the tested slot. Returns the first band in REGRET_BANDS that contains the regret, else 'below cash line'."""
    if opt_total <= 0:
        return "optimal"
    regret = max(0.0, (opt_total - best_with_player) / opt_total)
    if regret <= 1e-9:
        return "optimal"
    for label, cap in REGRET_BANDS[1:]:
        if regret <= cap:
            return label
    return "below cash line"


# ---------------------------------------------------------------------------------------------------------------------
# Phase 2: tipping-curve engine
# ---------------------------------------------------------------------------------------------------------------------
from concurrent.futures import ProcessPoolExecutor  # noqa: E402
from src.api.showdown_forced_solver import best_lineup  # noqa: E402

BAND_NAMES = [b[0] for b in REGRET_BANDS]                 # optimal, near-optimal, top 0.1% line, top 1% line, cash line
LEVELS = (0.25, 0.5, 0.75)


def _sweep_group(args):
    """Worker: one (position, salary) group. Inputs: (j, salaries, teams, draws[n_draw, n], grid). Output: dict slot ->
    array[len(grid), len(REGRET_BANDS)] of P(regret <= band cap), plus the number of usable draws per slot.
    For every grid score v and draw: pin player j at v, OPT = unforced optimum, B = best lineup holding j in the slot;
    regret = (OPT - B) / OPT. Common random numbers: every group and score sees the SAME draws of everyone else."""
    j, sal, teams, draws, grid = args
    caps = np.array([c for _, c in REGRET_BANDS])
    out = {s: np.zeros((len(grid), len(caps))) for s in ("cpt", "flex")}
    used = {s: np.zeros(len(grid)) for s in ("cpt", "flex")}
    for gi, v in enumerate(grid):
        for m in range(draws.shape[0]):
            s = draws[m].copy(); s[j] = v
            o = best_lineup(sal, s, teams)[0]
            for slot in ("cpt", "flex"):
                b = best_lineup(sal, s, teams, force=(slot, j))[0]
                if b is None:
                    continue
                used[slot][gi] += 1
                regret = 0.0 if o <= 0 else max(0.0, (o - b) / o)
                out[slot][gi] += (regret <= caps + 1e-9)        # band 0 has cap 0 -> "is optimal"
    for slot in out:
        out[slot] = out[slot] / np.maximum(used[slot], 1)[:, None]
    return out


def draw_slate(pool: pd.DataFrame, marg: "Marginals", n_draw: int, seed: int) -> np.ndarray:
    """Independent score draws for every player. Input: pool (pos, mean, ceiling columns). Output: float array [n_draw, n]."""
    rng = np.random.default_rng(seed)
    return np.column_stack([marg.draw(r.pos, float(r.mean), (None if pd.isna(r.ceiling) else float(r.ceiling)), n_draw, rng)
                            for r in pool.itertuples()])


def level_range(x: np.ndarray, y: np.ndarray, level: float):
    """Scores where curve y first reaches `level` and last stays at/above it. Returns (lo, hi): lo None = never; hi None = still
    at/above the level at the end of the grid (open-ended). Linear interpolation between grid points."""
    idx = np.where(y >= level)[0]
    if len(idx) == 0:
        return None, None
    i, k = idx[0], idx[-1]
    lo = float(x[0]) if i == 0 else float(x[i - 1] + (x[i] - x[i - 1]) * (level - y[i - 1]) / (y[i] - y[i - 1]))
    hi = None if k == len(x) - 1 else float(x[k] + (x[k + 1] - x[k]) * (y[k] - level) / (y[k] - y[k + 1]))
    return lo, hi


def initial_run_end(x: np.ndarray, y: np.ndarray, level: float):
    """Score where curve y, starting at/above `level` at the lowest score, first drops below it. None if y[0] < level (never true
    at the bottom of the grid) or it never drops. Used for 'poor below X' statements."""
    if y[0] < level:
        return None
    for i in range(1, len(x)):
        if y[i] < level:
            return float(x[i - 1] + (x[i] - x[i - 1]) * (y[i - 1] - level) / (y[i - 1] - y[i]))
    return None


def tips_from_curves(grid: np.ndarray, cum: np.ndarray) -> dict:
    """Tipping points for one slot from cum[len(grid), len(REGRET_BANDS)] = P(regret <= band cap).
    Output: {'opt'|'near'|'top01'|'top1': {level: (lo, hi)}, 'poor_below': score, 'bust_below': score} where
    opt = optimal, near = within 2% of the best lineup, top01 = within 4% (real top-0.1% line), top1 = within 8.5% (top-1% line);
    poor_below = highest score at which the best lineup around him is MORE likely than not to miss the top-1% line;
    bust_below = same for the cash line. For FLEX the 'hi' ends mean he becomes better as a captain."""
    keys = {"opt": 0, "near": 1, "top01": 2, "top1": 3}
    t = {k: {lv: level_range(grid, cum[:, i], lv) for lv in LEVELS} for k, i in keys.items()}
    t["poor_below"] = initial_run_end(grid, 1 - cum[:, 3], 0.5)
    t["bust_below"] = initial_run_end(grid, 1 - cum[:, 4], 0.5)
    return t


def tipping_curves(pool: pd.DataFrame, marg: "Marginals", n_draw: int = 150, seed: int = 21,
                   grid: Optional[np.ndarray] = None, workers: int = 1) -> dict:
    """The Phase 2 engine. Input: pool with columns name, pos, team, salary, mean, ceiling (one row per player; ETR mean/ceiling).
    Output: {'grid', 'groups': [{'pos','salary','members','cpt'|'flex': {'curves', 'tips'}}], 'meta'} -- JSON-friendly after
    `.tolist()`. One sweep per (position, salary) group, using its first member as the pinned stand-in (his own projection never
    matters while pinned; only his salary, position and team do). Cost ~ groups x grid x draws x 3 solves (about 90 s for
    a 29-player slate at 150 draws, 1 worker)."""
    pool = pool.reset_index(drop=True)
    grid = score_grid() if grid is None else np.asarray(grid, float)
    draws = draw_slate(pool, marg, n_draw, seed)
    sal = pool.salary.values.astype(float); teams = list(pool.team)
    groups = group_by_pos_salary(pool.assign(pos=pool.pos))
    keys = list(groups)
    jobs = [(groups[k][0], sal, teams, draws, grid) for k in keys]
    if workers > 1:
        with ProcessPoolExecutor(max_workers=workers) as ex:
            res = list(ex.map(_sweep_group, jobs))
    else:
        res = [_sweep_group(a) for a in jobs]
    out = []
    for k, r in zip(keys, res):
        g = {"pos": k[0], "salary": k[1], "members": [pool.name[i] for i in groups[k]]}
        for slot in ("cpt", "flex"):
            g[slot] = {"curves": r[slot], "tips": tips_from_curves(grid, r[slot])}
        out.append(g)
    return {"grid": grid, "groups": out, "meta": {"n_draw": n_draw, "seed": seed, "bands": REGRET_BANDS}}


def player_table(pool: pd.DataFrame, marg: "Marginals", result: dict) -> pd.DataFrame:
    """One row per player: his group's tipping points (50% level) plus the chance HE reaches them, from his own distribution.
    Output columns: name, pos, team, salary, mean, ceiling, cpt_opt_lo, cpt_top1_lo, cpt_poor_below, flex_opt_lo, flex_opt_hi,
    flex_top1_lo, flex_poor_below, p_cpt_opt (P(score >= cpt_opt_lo)), p_flex_opt (P(flex_opt_lo <= score <= flex_opt_hi))."""
    by_key = {(g["pos"], g["salary"]): g for g in result["groups"]}
    rows = []
    for r in pool.itertuples():
        g = by_key[(r.pos, int(r.salary))]
        c, f = g["cpt"]["tips"], g["flex"]["tips"]
        s = marg.cdf_sample(r.pos, float(r.mean), (None if pd.isna(r.ceiling) else float(r.ceiling)))
        clo = c["opt"][0.5][0]; flo, fhi = f["opt"][0.5]
        rows.append(dict(name=r.name, pos=r.pos, team=r.team, salary=int(r.salary), mean=r.mean, ceiling=r.ceiling,
                         cpt_opt_lo=clo, cpt_top1_lo=c["top1"][0.5][0], cpt_poor_below=c["poor_below"],
                         flex_opt_lo=flo, flex_opt_hi=fhi, flex_top1_lo=f["top1"][0.5][0], flex_poor_below=f["poor_below"],
                         p_cpt_opt=None if clo is None else float((s >= clo).mean()),
                         p_flex_opt=None if flo is None else float(((s >= flo) & (s <= (fhi if fhi is not None else 1e9))).mean())))
    return pd.DataFrame(rows)
