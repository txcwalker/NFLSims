"""Sim sensitivity, PHASE 2: paired +/-1 sigma perturbation harness ("tornado" data).

Purpose
    Answers "which inputs does the sim care about?" in football units. For each input spec
    (a field, a bundle of related fields, or an engine calibration constant) it runs the SAME
    game three times -- baseline, input shifted -1 sigma, input shifted +1 sigma -- with a shared
    random seed, and records how far points / margin / yards / DK points move.
    Extends (does not replace) sim_attribution.py: that tool swaps whole units to league average
    for ONE real game; this one sweeps single fields +/-1 sigma and pools the answer.

Inputs
    docs/eda_outputs/sim_sensitivity/phase1_inputs.csv   (robust sigma per field; Phase 1 output)
    data/current_rosters/dfs/*_traits_2026.json + data/dna/*  (via sim_attribution.load_league)
    data/external/schedule_2026.csv                       (--baseline week:N)

Outputs
    data/eval/2026/sensitivity/<tag>.json   machine-readable (config, baselines, one row per
                                            spec x direction x team). Consumed by Phase 4/5.
    docs/eda_outputs/sim_sensitivity/<tag>.md   readable table sorted by margin impact.

Baselines
    neutral     both teams' 16 units replaced by league average (attribution's "all-average" game,
                home-field + noise only). Cleanest read of "what is a sigma of X worth".
    week:N      real inputs for week N's games (or --games A@H,...). Checks the answer holds in
                real, non-neutral contexts.

Shift sizes (see Phase 1)
    QB / trench / coach fields: league robust sigma (1.4826*MAD) of the 2026 values.
    team-scope catcher/RB fields: sigma of the 32 teams' usage-weighted mean (shifting every
        catcher by a PLAYER sigma would be a far bigger team move than a team sigma).
    player-scope fields: the player-level robust sigma; target/carry share shifts renormalize
        the teammates so the pool still sums to the same total.
    dials (engine constants): +/-25% relative (fixed absolute step where noted).

Sign convention
    k=-1 / k=+1 is the input moved DOWN / UP by one sigma in raw field units. "Bundle" specs move
    each member field in its QUALITY direction (+1 = better unit), noted in the spec label.
    Every effect is reported from the PERTURBED TEAM's view: margin = own - opp points.

Noise
    All variants of a game share np.random seed (common random numbers). Streams drift apart
    once a variant changes play counts, so each effect carries a paired standard error
    (std of per-iteration margin differences / sqrt(n)); a baseline re-run with another seed
    gives a noise floor. Effects are only trustworthy where |effect| > ~2 SE.

Usage
    venv\\Scripts\\python.exe scripts/evaluation/sim_sensitivity.py --baseline neutral --n 3000
    venv\\Scripts\\python.exe scripts/evaluation/sim_sensitivity.py --baseline week:8 --games PHI@WAS --side both
    ...  --list            print the spec table and exit (no sims)
    ...  --only cpoe,pace  run only specs whose name contains any of these substrings
    ...  --groups team,player,dials   (default: all)
"""
import argparse
import json
import math
import os
import sys
import time
from dataclasses import dataclass, field
from typing import Callable, Optional

import numpy as np
import pandas as pd

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sim_attribution as sa  # noqa: E402  (chdir's to repo root, exposes loaders + field lists)
import src.nfl_sim.game_engine as ge  # noqa: E402
from src.nfl_sim.game_engine import NFLGameEngine  # noqa: E402
from src.nfl_sim.proe_overlay_v_0_1_0 import _proe_to_logit_offset  # noqa: E402

YEAR = sa.YEAR
INV_CSV = "docs/eda_outputs/sim_sensitivity/phase1_inputs.csv"
OUT_JSON = "data/eval/2026/sensitivity"
OUT_MD = "docs/eda_outputs/sim_sensitivity"

CATCHER_SPEC_FIELDS = ["catch_rate", "adot", "elusiveness", "broken_tackle_rate",
                       "avg_separation_yds", "contested_catch_rate", "deep_target_rate"]
RB_SPEC_FIELDS = ["elusiveness", "broken_tackle_rate", "catch_rate", "adot"]
QB_SINGLE_FIELDS = ["avg_air_yards_per_att", "scramble_rate", "sack_rate", "avg_time_to_throw_sec"]
BOUNDED_01 = {"catch_rate", "broken_tackle_rate", "contested_catch_rate", "deep_target_rate",
              "scramble_rate", "sack_rate", "sack_rate_allowed", "sack_rate_allowed_l4",
              "def_pressure_rate", "def_sack_rate", "def_sack_rate_l4"}
# Trench singles move in RAW direction. Bundles move members in quality direction (+1 = better unit):
# member -> sign of the quality direction in raw units.
TRENCH_SINGLES = ["pass_block_off_z", "sack_rate_allowed", "run_block_off_z", "pass_def_z",
                  "def_pressure_rate", "def_sack_rate", "run_def_z"]
TRENCH_LINKED = {"sack_rate_allowed": ["sack_rate_allowed_l4"], "def_sack_rate": ["def_sack_rate_l4"]}
TRENCH_BUNDLES = {
    "OL pass-block quality": {"pass_block_off_z": +1, "sack_rate_allowed": -1, "sack_rate_allowed_l4": -1},
    "DL pass-rush quality": {"pass_def_z": +1, "def_pressure_rate": +1, "def_sack_rate": +1, "def_sack_rate_l4": +1},
}
# (name, relative step or ("abs", step)). Local variables inside functions (SACK_PROB_CALIBRATION_MULT,
# SACK_FUMBLE_RATE) cannot be patched from outside and are therefore NOT here.
DIALS = [("QB_CPOE_COMPLETION_GAIN", 0.25), ("PASS_DEF_COMPLETION_SCALE", 0.25), ("SEP_BONUS_SCALE", 0.25),
         ("TRENCH_TAIL_GAIN", 0.25), ("PROE_FADE_SLOPE", 0.25), ("CLEAN_POCKET_THROWAWAY_RATE", 0.25),
         ("PRESSURE_THROWAWAY_DIVERT", 0.25), ("SKILL_SHRINK", 0.25), ("ADOT_ANCHOR_COMPRESS", 0.25),
         ("OPEN_FIELD_CALIBRATION_OFFSET", ("abs", 0.02)), ("PACE_NUDGE_SECONDS", ("abs", 1))]


@dataclass
class Spec:
    """One perturbable thing.
    name   : unique id (also the --only filter key).      group: team | player | dials.
    scope  : team (whole unit) | player (one player) | global (constant).
    sigma  : size of ONE step in the spec's own units (0 for dials, see `step`).
    apply  : fn(ctx, team, k) -> (n_touched, post_init_fn|None). Mutates ctx in place BEFORE the engine is built;
             post_init_fn(eng) adjusts engine state built inside __init__ (coach levers).
    dial   : (const_name, step) for group=="dials"."""
    name: str
    group: str
    scope: str
    label: str
    sigma: float = 0.0
    apply: Optional[Callable] = None
    dial: Optional[tuple] = None
    note: str = ""


# ----------------------------------------------------------------------------- helpers
def _clip(f, v):
    """Clamp rates to [0, 1]. Inputs: field name, value. Output: float."""
    return min(1.0, max(0.0, v)) if f in BOUNDED_01 else v


def _bump(d, f, delta):
    """d[f] += delta (clamped for rate fields). Returns 1 if applied, 0 if field missing/None."""
    if isinstance(d, dict) and d.get(f) is not None:
        d[f] = _clip(f, float(d[f]) + delta)
        return 1
    return 0


def _bump_zones(p, f, delta):
    """Same shift on a player's zone splits (primary/redzone/goalline) when they carry the field."""
    n = 0
    for z in (p.get("splits") or {}).values():
        n += _bump(z, f, delta)
    return n


def active(ros, pos_set, share_key=None, min_share=0.0):
    """Active players of given positions with share >= min_share. Output: list[(name, traits)]."""
    return [(n, p) for n, p in ros.items() if p.get("pos") in pos_set and p.get("status", "active") == "active"
            and (share_key is None or (p.get(share_key) or 0.0) >= min_share)]


def top_player(ros, pos_set, share_key, rank=0):
    """rank-th player by usage share among active players of pos_set. Output: (name, traits) or None."""
    pl = sorted(active(ros, pos_set), key=lambda np_: -(np_[1].get(share_key) or 0.0))
    return pl[rank] if len(pl) > rank else None


def starter_qb_name(ros, qb_dna):
    """Engine-equivalent starting QB (starter_override else most career attempts). Output: str."""
    return sa.starter_qb(ros, qb_dna)


# ----------------------------------------------------------------------------- spec builders
def load_sigmas(L):
    """Shift sizes. Inputs: league data L. Output: dict with keys
       'inv' {(unit,field): robust_sigma}, 'team_catcher' {field: sigma}, 'team_rb' {field: sigma},
       'qb_cpoe_z': sigma of the tier z used with the cpoe bundle."""
    inv = pd.read_csv(INV_CSV)
    s = {"inv": {(r.unit, r.field): float(r.robust_sigma) for r in inv.itertuples() if pd.notna(r.robust_sigma)}}

    def team_sig(pos_set, share_key, min_share, fields):
        out = {}
        for f in fields:
            means = []
            for t in L["teams"]:
                pl = [(sa._num(p.get(f)), p.get(share_key) or 0.0) for _, p in active(L["rosters"][t], pos_set, share_key, min_share)]
                pl = [(v, w) for v, w in pl if v is not None]
                if pl and sum(w for _, w in pl) > 0:
                    means.append(np.average([v for v, _ in pl], weights=[w for _, w in pl]))
            m = np.array(means)
            out[f] = float(1.4826 * np.median(np.abs(m - np.median(m)))) if len(m) >= 5 else 0.0
        return out
    s["team_catcher"] = team_sig({"WR", "TE"}, "target_share", 0.03, CATCHER_SPEC_FIELDS)
    s["team_rb"] = team_sig({"RB"}, "carry_share", 0.05, RB_SPEC_FIELDS)
    s["qb_cpoe_z"] = s["inv"].get(("QB_tier", "qb_cpoe_z"), 1.0)
    return s


def build_specs(L, sig):
    """Build the full list of Spec objects. Inputs: league data, sigma tables. Output: list[Spec]."""
    S = []
    inv = sig["inv"]

    # ---- QB (team scope: the starting QB) ----
    def qb_of(ctx, team):
        r = ctx["rosters"][team]
        return r[starter_qb_name(r, L["qb_dna"])]

    def apply_cpoe(ctx, team, k):
        d = k * inv[("QB", "cpoe")]
        q = qb_of(ctx, team)
        n = _bump(q, "cpoe", d) + _bump_zones(q, "cpoe", d)
        row = ctx["tiers"].setdefault(team, {})            # engine also reads the standardized qb_cpoe_z
        row["qb_cpoe_z"] = row.get("qb_cpoe_z", 0.0) + k * sig["qb_cpoe_z"]
        return n + 1, None
    S.append(Spec("QB cpoe", "team", "team", "QB completion over expected (cpoe + zone cpoe + qb_cpoe_z)",
                  inv[("QB", "cpoe")], apply_cpoe))
    for f in QB_SINGLE_FIELDS:
        S.append(Spec(f"QB {f}", "team", "team", f"QB {f}", inv[("QB", f)],
                      (lambda f: lambda ctx, team, k: (_bump(qb_of(ctx, team), f, k * inv[("QB", f)]), None))(f)))

    # ---- Catchers / RBs, team scope (every qualifying player shifted by the TEAM sigma) ----
    def team_unit(pos_set, share_key, min_share, f, sg):
        def ap(ctx, team, k):
            n = 0
            for _, p in active(ctx["rosters"][team], pos_set, share_key, min_share):
                n += _bump(p, f, k * sg) + (_bump_zones(p, f, k * sg) if f == "catch_rate" else 0)
            return n, None
        return ap
    for f in CATCHER_SPEC_FIELDS:
        sg = sig["team_catcher"][f]
        S.append(Spec(f"Catchers {f}", "team", "team", f"WR/TE corps {f} (team sigma)", sg,
                      team_unit({"WR", "TE"}, "target_share", 0.03, f, sg)))
    for f in RB_SPEC_FIELDS:
        sg = sig["team_rb"][f]
        S.append(Spec(f"RBs {f}", "team", "team", f"RB group {f} (team sigma)", sg,
                      team_unit({"RB"}, "carry_share", 0.05, f, sg)))

    # ---- Trench singles, bundles ----
    def trench_row(ctx, team):
        return ctx["trench"][str(YEAR)][team]

    def trench_single(f):
        unit = next(u for u, fl in sa.TRENCH_FIELDS.items() if f in fl)
        sg = inv[(unit, f)]

        def ap(ctx, team, k):
            n = 0
            for ff in [f] + TRENCH_LINKED.get(f, []):      # *_l4 copies are literal duplicates -> move together
                n += _bump(trench_row(ctx, team), ff, k * sg)
            return n, None
        return Spec(f"Trench {f}", "team", "team", f"{unit} {f}", sg, ap,
                    note="raw direction (higher z = better unit; higher sack-rate-allowed = WORSE OL)")
    S += [trench_single(f) for f in TRENCH_SINGLES]

    for bname, members in TRENCH_BUNDLES.items():
        def ap(ctx, team, k, members=members):
            n = 0
            for f, sgn in members.items():
                unit = next(u for u, fl in sa.TRENCH_FIELDS.items() if f in fl)
                n += _bump(trench_row(ctx, team), f, sgn * k * inv[(unit, f)])
            return n, None
        S.append(Spec(f"Bundle {bname}", "team", "team", f"{bname} (+1 = better; each member moves 1 sigma)", 1.0, ap))

    # ---- Coach levers actually read by the engine ----
    def ap_proe(ctx, team, k):
        d = _proe_to_logit_offset(k * inv[("COACH", "proe")]) - _proe_to_logit_offset(0.0)
        return 1, (lambda eng: eng.proe_offsets.__setitem__(team, eng.proe_offsets[team] + d))
    S.append(Spec("Coach proe", "team", "team", "Coach pass-rate-over-expected (pct points)", inv[("COACH", "proe")], ap_proe))

    def ap_dsr(ctx, team, k):                                  # engine: aggression = (deep_shot_rate - 0.12) * 2
        d = k * inv[("COACH", "deep_shot_rate")] * 2.0
        return 1, (lambda eng: eng.coach_aggression.__setitem__(team, eng.coach_aggression[team] + d))
    S.append(Spec("Coach deep_shot_rate", "team", "team", "Coach deep-shot rate", inv[("COACH", "deep_shot_rate")], ap_dsr))

    # ---- Player scope: WR1 (by target share), TE1, RB1 ----
    def player_spec(label, pos_set, share_key, rank, f, sg):
        def ap(ctx, team, k):
            t = top_player(ctx["rosters"][team], pos_set, share_key, rank)
            if t is None:
                return 0, None
            n = _bump(t[1], f, k * sg) + (_bump_zones(t[1], f, k * sg) if f == "catch_rate" else 0)
            return n, None
        return Spec(f"{label} {f}", "player", "player", f"{label} {f}", sg, ap)

    def share_spec(label, pos_set, share_key, rank, sg):
        """Shift one player's usage share by +/-sg and scale every OTHER player's share so the column total is unchanged."""
        def ap(ctx, team, k):
            ros = ctx["rosters"][team]
            t = top_player(ros, pos_set, share_key, rank)
            if t is None:
                return 0, None
            old = t[1].get(share_key) or 0.0
            if old <= 0:
                return 0, None
            ratio = min(0.95, max(0.0, old + k * sg)) / old     # same RELATIVE change in every zone
            n = 0
            # The engine reads zone-specific shares (splits.primary/redzone/goalline), not just the flat field,
            # so every column is shifted and renormalized separately (flat + each zone).
            for zone in [None] + list((t[1].get("splits") or {}).keys()):
                get = (lambda p: p.get(share_key)) if zone is None else (lambda p: (p.get("splits") or {}).get(zone, {}).get(share_key))

                def put(p, v):
                    (p if zone is None else p["splits"][zone])[share_key] = v
                mine = get(t[1]) or 0.0
                new = min(0.95, mine * ratio)
                others = [p for nm, p in ros.items() if nm != t[0] and p.get("status", "active") == "active" and (get(p) or 0.0) > 0]
                tot = sum(get(p) for p in others)
                scale = (tot - (new - mine)) / tot if tot > 0 else 1.0
                for p in others:
                    put(p, max(0.0, get(p) * scale))
                    n += 1
                if mine > 0:
                    put(t[1], new)
                    n += 1
            return n, None
        return Spec(f"{label} {share_key}", "player", "player", f"{label} {share_key} (teammates renormalized)", sg, ap)

    for f in CATCHER_SPEC_FIELDS:
        S.append(player_spec("WR1", {"WR"}, "target_share", 0, f, inv[("PASS_CATCHERS", f)]))
    S.append(share_spec("WR1", {"WR"}, "target_share", 0, inv[("PASS_CATCHERS", "target_share")]))
    S.append(share_spec("TE1", {"TE"}, "target_share", 0, inv[("PASS_CATCHERS", "target_share")]))
    for f in RB_SPEC_FIELDS:
        S.append(player_spec("RB1", {"RB"}, "carry_share", 0, f, inv[("RB", f)]))
    S.append(share_spec("RB1", {"RB"}, "carry_share", 0, inv[("RB", "carry_share")]))

    # ---- Dials ----
    for name, step in DIALS:
        base = getattr(ge, name)
        d = step[1] if isinstance(step, tuple) else abs(base) * step
        S.append(Spec(f"Dial {name}", "dials", "global", f"{name} (base {base:g}, +/-{d:g})", d,
                      dial=(name, d), note="engine constant, patched before the engine is built"))
    return S


# ----------------------------------------------------------------------------- simulation
def dk_arr(s):
    """Vectorized DraftKings points for one player's per-iteration stat arrays (mirrors scoring.calculate_fantasy_points).
    Input: dict of np arrays (pYds,pTD,int,rYds,rTD,rec,recYds,recTD,fumbles). Output: np.ndarray."""
    return (s["pYds"] * 0.04 + s["pTD"] * 4 - s["int"] + 3 * (s["pYds"] >= 300)
            + s["rYds"] * 0.1 + s["rTD"] * 6 + 3 * (s["rYds"] >= 100)
            + s["rec"] + s["recYds"] * 0.1 + s["recTD"] * 6 + 3 * (s["recYds"] >= 100) - s["fumbles"])


def tracked_players(ros, qb_dna):
    """The players whose DK points we track for a team: starting QB, WR1, WR2, TE1, RB1. Output: dict role -> name."""
    out = {"QB": starter_qb_name(ros, qb_dna)}
    for role, pos, rank, key in (("WR1", {"WR"}, 0, "target_share"), ("WR2", {"WR"}, 1, "target_share"),
                                 ("TE1", {"TE"}, 0, "target_share"), ("RB1", {"RB"}, 0, "carry_share")):
        t = top_player(ros, pos, key, rank)
        if t:
            out[role] = t[0]
    return out


def run_variant(L, N_, away, home, neutral, spec, team, k, n_iter, seed):
    """One sim. Inputs: league data/neutrals, matchup, `neutral` set of (team, unit) to league-average (baseline mode),
    spec+team+k to perturb (spec None = baseline), iteration count, seed.
    Output: dict(means..., margin=np.ndarray, total=np.ndarray, touched=int).
    Constants are patched on the engine module for the build only and always restored."""
    dna, rosters, tiers, coach_patch = sa.build_variant_inputs(L, N_, away, home, neutral)
    ctx = dict(dna=dna, rosters=rosters, tiers=tiers, trench=dna["trench"])
    post, touched, restore = [], 0, []
    if spec is not None and spec.dial is None:
        touched, fn = spec.apply(ctx, team, k)
        if fn:
            post.append(fn)
    elif spec is not None:
        name, d = spec.dial
        old = getattr(ge, name)
        new = type(old)(old + k * d) if not isinstance(old, int) else int(round(old + k * d))
        restore.append((name, old))
        setattr(ge, name, new)
        touched = 1
    try:
        np.random.seed(seed)
        eng = NFLGameEngine(away, home, year=YEAR, dna=dna, team_coaches=L["team_coaches"], rosters=rosters,
                            trench_tiers=tiers, N=n_iter, rosters_dir=sa.ROSTERS_DIR)
        for t in coach_patch:                                   # baseline-mode coach neutralization (same as attribution)
            eng.coach_aggression[t] = 0.0
            eng.proe_offsets[t] = _proe_to_logit_offset(0.0)
            if t in eng.team_pace_tab:
                eng.team_pace_tab[t] = {"pace": np.zeros(3), "nh": eng.league_nh_rate.copy()}
        for fn in post:
            fn(eng)
        np.random.seed(seed)
        eng.run_game()
    finally:
        for name, old in restore:
            setattr(ge, name, old)

    a, h = np.asarray(eng.score_away, float), np.asarray(eng.score_home, float)
    ps = eng.player_stats

    def team_sum(team, key):
        return float(sum(np.asarray(v[key], float) for n, v in ps[team].items() if n != "Defense").mean())
    out = dict(margin=h - a, total=h + a, away_pts=float(a.mean()), home_pts=float(h.mean()), touched=touched)
    for tm, lab in ((away, "away"), (home, "home")):
        out[f"{lab}_pass_yds"] = team_sum(tm, "pYds")
        out[f"{lab}_rush_yds"] = team_sum(tm, "rYds")
        out[f"{lab}_sacks"] = team_sum(tm, "sacks_taken")
        out[f"{lab}_ints"] = team_sum(tm, "int")
        out[f"{lab}_dk"] = {role: float(dk_arr({k_: np.asarray(ps[tm][nm][k_], float) for k_ in
                            ("pYds", "pTD", "int", "rYds", "rTD", "rec", "recYds", "recTD", "fumbles")}).mean())
                            for role, nm in tracked_players(rosters[tm], L["qb_dna"]).items() if nm in ps[tm]}
    return out


def effect_row(B, V, away, home, team, spec, k, n_iter):
    """Difference V - B from the perturbed team's view. Inputs: baseline/variant outputs, matchup, perturbed team, spec, k.
    Output: JSON-able dict (margin, total, own/opp points, own/opp yards, DK deltas, paired SEs)."""
    sgn = 1.0 if team == home else -1.0
    me, op = ("home", "away") if team == home else ("away", "home")
    dm = V["margin"] - B["margin"]
    dt = V["total"] - B["total"]
    se = lambda x: float(x.std(ddof=1) / math.sqrt(len(x)))   # noqa: E731  paired SE of a mean difference
    return dict(game=f"{away}@{home}", team=team, spec=spec.name, group=spec.group, scope=spec.scope, k=k,
                step=spec.sigma, touched=V["touched"],
                margin=sgn * float(dm.mean()), margin_se=se(dm), total=float(dt.mean()), total_se=se(dt),
                own_pts=V[f"{me}_pts"] - B[f"{me}_pts"], opp_pts=V[f"{op}_pts"] - B[f"{op}_pts"],
                own_pass_yds=V[f"{me}_pass_yds"] - B[f"{me}_pass_yds"], own_rush_yds=V[f"{me}_rush_yds"] - B[f"{me}_rush_yds"],
                opp_pass_yds=V[f"{op}_pass_yds"] - B[f"{op}_pass_yds"], opp_rush_yds=V[f"{op}_rush_yds"] - B[f"{op}_rush_yds"],
                own_sacks=V[f"{me}_sacks"] - B[f"{me}_sacks"], own_ints=V[f"{me}_ints"] - B[f"{me}_ints"],
                dk_own={r: V[f"{me}_dk"].get(r, 0.0) - B[f"{me}_dk"].get(r, 0.0) for r in B[f"{me}_dk"]},
                dk_opp={r: V[f"{op}_dk"].get(r, 0.0) - B[f"{op}_dk"].get(r, 0.0) for r in B[f"{op}_dk"]})


def write_outputs(tag, config, baselines, rows):
    """Write the JSON (full detail) and a readable markdown table sorted by margin range. Inputs: run tag, config dict,
    baseline summaries, list of effect rows. Outputs: two files (see module docstring)."""
    os.makedirs(OUT_JSON, exist_ok=True)
    os.makedirs(OUT_MD, exist_ok=True)
    json.dump(dict(config=config, baselines=baselines, rows=rows), open(f"{OUT_JSON}/{tag}.json", "w"), indent=1)
    if not rows:
        return
    df = pd.DataFrame(rows)
    g = df.groupby(["spec", "group"])
    lo = df[df.k < 0].groupby(["spec", "group"])[["margin", "total", "own_pts", "opp_pts"]].mean()
    hi = df[df.k > 0].groupby(["spec", "group"])[["margin", "total", "own_pts", "opp_pts"]].mean()
    se = g["margin_se"].mean()
    t = pd.DataFrame({"margin_down": lo.margin, "margin_up": hi.margin, "total_down": lo.total, "total_up": hi.total,
                      "margin_se": se})
    t["range"] = (t.margin_up - t.margin_down).abs()
    t["total_range"] = (t.total_up - t.total_down).abs()
    t = t.sort_values("range", ascending=False).round(3).reset_index()
    lines = [f"# Sim sensitivity -- {tag}", "",
             f"Config: `{json.dumps(config)}`", "",
             "Effects are points, from the perturbed team's view (margin = own - opp). `down`/`up` = input moved -1/+1 step "
             "(see spec for the step size). `margin_se` = paired standard error; treat |effect| < 2 x SE as noise.", "",
             "| spec | group | margin down | margin up | total down | total up | margin SE |", "|---|---|---|---|---|---|---|"]
    lines += [f"| {r.spec} | {r.group} | {r.margin_down:+.2f} | {r.margin_up:+.2f} | {r.total_down:+.2f} | {r.total_up:+.2f} | {r.margin_se:.2f} |"
              for r in t.itertuples()]
    open(f"{OUT_MD}/{tag}.md", "w", encoding="utf-8").write("\n".join(lines) + "\n")


def main():
    """CLI entry: pick baseline games, build specs, run baseline + 2 sims per spec/team, write outputs incrementally."""
    ap = argparse.ArgumentParser()
    ap.add_argument("--baseline", default="neutral", help="neutral | week:N")
    ap.add_argument("--games", default="", help="AWAY@HOME list (week mode), or ONE pair for neutral (default DAL@NYG)")
    ap.add_argument("--n", type=int, default=3000)
    ap.add_argument("--side", default="home", choices=["home", "away", "both"])
    ap.add_argument("--groups", default="team,player,dials")
    ap.add_argument("--only", default="", help="comma list of substrings; keep specs whose name contains any")
    ap.add_argument("--seed", type=int, default=1000)
    ap.add_argument("--tag", default="")
    ap.add_argument("--list", action="store_true")
    a = ap.parse_args()

    L = sa.load_league()
    sig = load_sigmas(L)
    specs = [s for s in build_specs(L, sig) if s.group in a.groups.split(",")]
    if a.only:
        keys = [x.strip().lower() for x in a.only.split(",")]
        specs = [s for s in specs if any(x in s.name.lower() for x in keys)]
    if a.list:
        print(pd.DataFrame([dict(name=s.name, group=s.group, scope=s.scope, step=round(s.sigma, 4), note=s.note) for s in specs]).to_string(index=False))
        return

    if a.baseline == "neutral":
        pair = tuple((a.games or "DAL@NYG").split(",")[0].split("@"))
        games, neutral_mode = [pair], True
        N_ = sa.league_neutrals(L)
    else:
        wk = int(a.baseline.split(":")[1])
        s = pd.read_csv("data/external/schedule_2026.csv")
        s = s[s.week == wk]
        games = [(r.away_team, r.home_team) for r in s.itertuples()]
        if a.games:
            want = {tuple(g.split("@")) for g in a.games.split(",")}
            games = [g for g in games if g in want]
        neutral_mode, N_ = False, sa.league_neutrals(L)
    tag = a.tag or (f"{a.baseline.replace(':', '_')}_{'-'.join(g[0] + g[1] for g in games[:3])}_n{a.n}")
    config = dict(baseline=a.baseline, games=[f"{x}@{y}" for x, y in games], n=a.n, side=a.side, groups=a.groups,
                  only=a.only, seed=a.seed, n_specs=len(specs))
    print(f"{len(specs)} specs x 2 directions x {len(games)} game(s) x sides={a.side}; N={a.n}", flush=True)

    rows, baselines, t0 = [], {}, time.time()
    for gi, (away, home) in enumerate(games):
        neutral = {(t, u) for t in (away, home) for u in sa.UNITS} if neutral_mode else set()
        seed = a.seed + gi
        B = run_variant(L, N_, away, home, neutral, None, None, 0, a.n, seed)
        B2 = run_variant(L, N_, away, home, neutral, None, None, 0, a.n, seed + 7919)
        baselines[f"{away}@{home}"] = dict(margin=float(B["margin"].mean()), total=float(B["total"].mean()),
                                           away_pts=B["away_pts"], home_pts=B["home_pts"],
                                           noise_floor_margin=abs(float(B["margin"].mean() - B2["margin"].mean())),
                                           noise_floor_total=abs(float(B["total"].mean() - B2["total"].mean())),
                                           away_dk=B["away_dk"], home_dk=B["home_dk"])
        print(f"{away}@{home} baseline margin {B['margin'].mean():+.2f} total {B['total'].mean():.1f} "
              f"noise floor {baselines[f'{away}@{home}']['noise_floor_margin']:.2f} [{time.time()-t0:.0f}s]", flush=True)
        teams = {"home": [home], "away": [away], "both": [away, home]}[a.side]
        for spec in specs:
            for team in ([home] if spec.group == "dials" else teams):     # dials are global: one pass
                for k in (-1, +1):
                    V = run_variant(L, N_, away, home, neutral, spec, team, k, a.n, seed)
                    r = effect_row(B, V, away, home, team, spec, k, a.n)
                    rows.append(r)
                    flag = "" if V["touched"] else "  [NOT APPLIED: 0 fields touched]"
                    print(f"  {spec.name:<34} {team} k={k:+d} margin {r['margin']:+.2f} (se {r['margin_se']:.2f}) "
                          f"total {r['total']:+.2f}{flag}", flush=True)
            write_outputs(tag, config, baselines, rows)                  # incremental: partial run stays readable
    print(f"done in {time.time()-t0:.0f}s -> {OUT_JSON}/{tag}.json, {OUT_MD}/{tag}.md")


if __name__ == "__main__":
    main()
