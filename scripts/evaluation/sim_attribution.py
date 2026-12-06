"""Sim attribution, QUICK tier: which input UNITS drive each game's sim result?

Purpose
    For each game, re-run the sim with one team-unit at a time swapped to a
    league-average replacement and measure how far the margin / total / team
    points move. Answers "why does the sim think this game is X?" and, averaged
    over a slate, "which inputs matter most to the sim overall?".

Units (per team, 8 each)
    QB            starting QB's rate fields (+ zone cpoe, trench_tiers qb_cpoe_z)
    PASS_CATCHERS every WR/TE's efficiency fields (usage/shares are NOT touched)
    RB            every RB's efficiency fields
    OL_PASS / OL_RUN / DL_PASS / DL_RUN   the trench_dna.json fields of each side
    COACH         deep-shot aggression, PROE offset, team pace/no-huddle tendency
    Defense has no LB/secondary inputs in the sim, so only the trench units
    represent it (known gap, planned for the off-season).

Method (quick tier = 1 + 16 sims per game, plus ONE league baseline sim)
    R        real inputs
    R_-u     real inputs but unit u -> league-average replacement
    effect_u = R - R_-u, signed from that team's point of view, in POINTS of
               score (margin = home - away, total = home + away, team points).
    B        all 16 units league-average (= home-field + pure-noise baseline).
    R - B minus sum(effects) = interaction residual (non-additive part).
    Every variant of a game uses the same np.random seed (common random numbers)
    -- ONLY inside this tool. Production sims are NOT seeded. Streams stay
    aligned only until a variant changes how many plays a lane takes, so the
    seed reduces but does not remove noise; the report prints a noise floor
    from re-running R with a second seed.

Inputs : data/current_rosters/dfs/*_traits_2026.json (what the week sim used),
         data/dna/{trench_dna,coach_dna,qb_dna,trench_tiers_2026,team_pace_2026}.json
Outputs: data/eval/2026/attribution/week_NN.json (regenerable) and
         docs/reports/2026/attribution_week_NN.md. Nothing else is written.
Usage  : venv\\Scripts\\python.exe scripts/evaluation/sim_attribution.py <week> [--games HOU@JAX,TEN@IND] [--n 2000]
"""
import argparse
import copy
import json
import math
import os
import sys
import time

import numpy as np
import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)
os.chdir(ROOT)

from src.nfl_sim.batch import BatchSimulator  # noqa: E402
from src.nfl_sim.game_engine import NFLGameEngine  # noqa: E402
from src.nfl_sim.proe_overlay_v_0_1_0 import _proe_to_logit_offset  # noqa: E402

YEAR = 2026
ROSTERS_DIR = "data/current_rosters/dfs"
UNITS = ["QB", "PASS_CATCHERS", "RB", "OL_PASS", "OL_RUN", "DL_PASS", "DL_RUN", "COACH"]

QB_FIELDS = ["cpoe", "avg_air_yards_per_att", "deep_ball_rate", "scramble_rate", "sack_rate", "pressure_rate",
             "under_pressure_cpoe", "avg_time_to_throw_sec", "ngs_aggressiveness_index", "play_action_rate"]
CATCHER_FIELDS = ["catch_rate", "adot", "yac_per_rec", "elusiveness", "broken_tackle_rate", "avg_separation_yds",
                  "contested_catch_rate", "deep_target_rate", "ypc"]
RB_FIELDS = ["ypc", "elusiveness", "broken_tackle_rate", "catch_rate", "yac_per_rec", "adot", "avg_separation_yds"]
TRENCH_FIELDS = {
    "OL_PASS": ["pass_block_off_z", "sack_rate_allowed", "sack_rate_allowed_l4", "pressured_pct_allowed",
                "hurry_rate_allowed", "hit_rate_allowed"],
    "OL_RUN": ["run_block_off_z", "ybc_per_att", "stuff_rate", "avg_time_to_los", "rush_pct_over_expected"],
    "DL_PASS": ["pass_def_z", "def_pressure_rate", "def_sack_rate", "def_sack_rate_l4", "pressure_rate_forced",
                "hurry_rate_forced", "hit_rate_forced"],
    "DL_RUN": ["run_def_z", "stuff_rate_forced", "aly_allowed", "ybc_allowed_per_att",
               "rush_pct_over_expected_allowed"],
}
TIER_FIELDS = {"OL_PASS": "pass_block_tier", "OL_RUN": "run_block_tier", "DL_PASS": "pass_rush_tier",
               "DL_RUN": "run_stuff_tier", "QB": "qb_cpoe_z"}


def _num(x):
    """float(x) or None for missing/NaN/non-numeric (dtype: Any -> float|None)."""
    try:
        v = float(x)
        return None if math.isnan(v) else v
    except (TypeError, ValueError):
        return None


def starter_qb(traits, qb_dna):
    """Name of the QB the engine will start: explicit starter_override, else most career attempts
    among active QBs (mirrors NFLGameEngine._get_starter_static). Inputs: one team's traits dict,
    qb_dna dict. Output: str."""
    q = [n for n, v in traits.items() if v.get("pos") == "QB" and v.get("status", "active") == "active"]
    ov = [n for n in q if traits[n].get("starter_override")]
    return ov[0] if ov else max(q, key=lambda n: qb_dna.get(n, {}).get("total_attempts", 0))


def load_league():
    """Load every team's compiled DFS roster + shared DNA once. Output: dict of inputs."""
    teams = sorted(f.split("_")[0] for f in os.listdir(ROSTERS_DIR) if f.endswith(f"_traits_{YEAR}.json"))
    rosters = {t: json.load(open(f"{ROSTERS_DIR}/{t}_traits_{YEAR}.json"))["traits"] for t in teams}
    return dict(
        teams=teams, rosters=rosters,
        qb_dna=json.load(open("data/dna/qb_dna.json")),
        trench=json.load(open("data/dna/trench_dna.json")),
        tiers=json.load(open(f"data/dna/trench_tiers_{YEAR}.json")),
        coach=json.load(open("data/dna/coach_dna.json")),
        team_coaches=json.load(open(f"data/dna/team_to_coach_{YEAR}.json")),
    )


def league_neutrals(L):
    """League-average replacement values. QB: mean over the 32 starters. Catchers/RBs: share-weighted
    mean over players with real usage. Trench/tier fields: plain mean over teams.
    Output: dict(qb={field:v}, catcher={...}, rb={...}, trench={field:v}, tier={field:v})."""
    qbs = [L["rosters"][t][starter_qb(L["rosters"][t], L["qb_dna"])] for t in L["teams"]]
    qb = {f: float(np.mean([v for v in (_num(q.get(f)) for q in qbs) if v is not None])) for f in QB_FIELDS}

    def weighted(pos_set, share_key, min_share, fields):
        out = {}
        for f in fields:
            pairs = [(_num(p.get(f)), p.get(share_key, 0.0)) for t in L["teams"] for p in L["rosters"][t].values()
                     if p.get("pos") in pos_set and p.get("status", "active") == "active"
                     and (p.get(share_key) or 0.0) >= min_share]
            pairs = [(v, w) for v, w in pairs if v is not None]
            out[f] = float(np.average([v for v, _ in pairs], weights=[w for _, w in pairs])) if pairs else None
        return out

    trench_all = [L["trench"][str(YEAR)][t] for t in L["teams"]]
    allf = {f for fl in TRENCH_FIELDS.values() for f in fl}
    trench = {f: float(np.mean([v for v in (_num(r.get(f)) for r in trench_all) if v is not None])) for f in allf}
    tiers = {}
    for f in set(TIER_FIELDS.values()):
        vals = [_num(L["tiers"].get(t, {}).get(f)) for t in L["teams"]]
        vals = [v for v in vals if v is not None]
        tiers[f] = float(np.mean(vals)) if vals else 0.0
    return dict(qb=qb, catcher=weighted({"WR", "TE"}, "target_share", 0.03, CATCHER_FIELDS),
                rb=weighted({"RB"}, "carry_share", 0.05, RB_FIELDS), trench=trench, tier=tiers)


def build_variant_inputs(L, N_, away, home, neutral):
    """Deep-copy just the two teams' inputs and overwrite the neutralized units with league averages.
    Inputs: league data L, neutrals N_, the two teams, `neutral` = set of (team, unit).
    Output: (dna, rosters, tiers, coach_patch) where coach_patch = {team} to neutralize post-init."""
    rosters = {t: copy.deepcopy(L["rosters"][t]) for t in (away, home)}
    trench = copy.deepcopy(L["trench"])
    tiers = copy.deepcopy(L["tiers"])
    coach_patch = set()
    for team, unit in neutral:
        tr = rosters[team]
        if unit == "QB":
            q = tr[starter_qb(tr, L["qb_dna"])]
            for f in QB_FIELDS:
                if f in q or f == "cpoe":
                    q[f] = N_["qb"][f]
            for zone in q.get("splits", {}).values():
                if "cpoe" in zone:
                    zone["cpoe"] = N_["qb"]["cpoe"]
            tiers.setdefault(team, {})["qb_cpoe_z"] = N_["tier"]["qb_cpoe_z"]
        elif unit in ("PASS_CATCHERS", "RB"):
            pos_set, fields, nv = (("WR", "TE"), CATCHER_FIELDS, N_["catcher"]) if unit == "PASS_CATCHERS" \
                else (("RB",), RB_FIELDS, N_["rb"])
            for p in tr.values():
                if p.get("pos") not in pos_set:
                    continue
                for f in fields:
                    if nv.get(f) is not None and f in p:
                        p[f] = nv[f]
                for zone in p.get("splits", {}).values():
                    if "catch_rate" in zone and nv.get("catch_rate") is not None:
                        zone["catch_rate"] = nv["catch_rate"]
        elif unit in TRENCH_FIELDS:
            row = trench[str(YEAR)][team]
            for f in TRENCH_FIELDS[unit]:
                if f in row:
                    row[f] = N_["trench"][f]
            tiers.setdefault(team, {})[TIER_FIELDS[unit]] = N_["tier"][TIER_FIELDS[unit]]
        elif unit == "COACH":
            coach_patch.add(team)
    dna = {"qb": L["qb_dna"], "skill": BatchSimulator._load_skill_dna(_Shim()), "coach": L["coach"], "trench": trench}
    return dna, rosters, tiers, coach_patch


class _Shim:
    """Minimal stand-in so BatchSimulator._load_skill_dna (merged rb/wr/te DNA) can be reused without
    building a full BatchSimulator. Needs the same _json_cache/_require_json/_load_json/year surface."""
    year = YEAR
    _json_cache = BatchSimulator._json_cache
    _require_json = BatchSimulator._require_json
    _load_json = BatchSimulator._load_json
    team_off = team_def = "n/a"


def run_variant(L, N_, away, home, neutral, n_iter, seed):
    """One sim. Returns dict(margin, total, away_pts, home_pts, margin_sd) -- means over n_iter games.
    Seeds np.random first so variants of the same game share random numbers."""
    dna, rosters, tiers, coach_patch = build_variant_inputs(L, N_, away, home, neutral)
    np.random.seed(seed)
    eng = NFLGameEngine(away, home, year=YEAR, dna=dna, team_coaches=L["team_coaches"], rosters=rosters,
                        trench_tiers=tiers, N=n_iter, rosters_dir=ROSTERS_DIR)
    for team in coach_patch:                      # coach tendencies are resolved inside __init__ -> patch after
        eng.coach_aggression[team] = 0.0          # deep_shot_rate == 0.12 (league default) -> zero aggression
        eng.proe_offsets[team] = _proe_to_logit_offset(0.0)
        if team in eng.team_pace_tab:
            eng.team_pace_tab[team] = {"pace": np.zeros(3), "nh": eng.league_nh_rate.copy()}
    np.random.seed(seed)                          # re-seed: __init__ may consume randomness
    eng.run_game()
    a, h = np.asarray(eng.score_away, float), np.asarray(eng.score_home, float)
    m = h - a
    return dict(margin=float(m.mean()), total=float((h + a).mean()), away_pts=float(a.mean()),
                home_pts=float(h.mean()), margin_sd=float(m.std()), n=n_iter)


def attribute_game(L, N_, away, home, n_iter, seed, baseline):
    """Quick tier for one game: R, noise-floor rerun, and 16 leave-one-unit-out sims.
    Output: dict with real result, per-unit effects (margin/total/team points from that team's view),
    additivity residual and noise floor."""
    all_units = {(t, u) for t in (away, home) for u in UNITS}
    R = run_variant(L, N_, away, home, set(), n_iter, seed)
    R2 = run_variant(L, N_, away, home, set(), n_iter, seed + 7919)
    se = R["margin_sd"] / math.sqrt(n_iter)
    effects = []
    for team in (away, home):
        sign = 1.0 if team == home else -1.0         # margin is home - away: +ve helps home
        for unit in UNITS:
            V = run_variant(L, N_, away, home, {(team, unit)}, n_iter, seed)
            own = "home_pts" if team == home else "away_pts"
            opp = "away_pts" if team == home else "home_pts"
            effects.append(dict(team=team, unit=unit,
                                margin=sign * (R["margin"] - V["margin"]),   # points of margin this unit gives its team
                                total=R["total"] - V["total"],
                                own_pts=R[own] - V[own], opp_pts=R[opp] - V[opp]))
    rb = {k: R[k] - baseline[k] for k in ("margin", "total")}
    resid = rb["margin"] - sum(e["margin"] * (1.0 if e["team"] == home else -1.0) for e in effects)
    return dict(away=away, home=home, run_at=time.time(), real=R, noise_floor=dict(margin=abs(R["margin"] - R2["margin"]),
                total=abs(R["total"] - R2["total"]), se_margin=se),
                vs_baseline=rb, interaction_residual_margin=resid, effects=effects)


def merge_with_existing(week, new_results, order):
    """Fold freshly computed games into the week's existing JSON instead of overwriting it, so a single-game re-run
    (the resim chain) keeps every other game's attribution. Inputs: week, list of new per-game dicts, `order` = list of
    (away, home) in schedule order. Output: merged list ordered by schedule; games not in `order` keep file order last.
    Re-reads the file at call time so two overlapping runs only ever lose a game inside a few-millisecond window."""
    path = f"data/eval/2026/attribution/week_{week:02d}.json"
    have = {}
    try:
        for g in json.load(open(path, encoding="utf-8")).get("games", []):
            have[(g["away"], g["home"])] = g
    except (OSError, ValueError):
        pass
    for g in new_results:
        have[(g["away"], g["home"])] = g
    ordered = [have.pop(k) for k in order if k in have]
    return ordered + list(have.values())


def write_report(week, results, baseline, schedule, n_iter):
    """Write JSON + markdown. Inputs: per-game result dicts. Outputs: two files (see module docstring)."""
    os.makedirs("data/eval/2026/attribution", exist_ok=True)
    os.makedirs("docs/reports/2026", exist_ok=True)
    out = f"data/eval/2026/attribution/week_{week:02d}.json"
    json.dump(dict(week=week, n_iter=n_iter, baseline=baseline, games=results), open(out + ".tmp", "w"), indent=1)
    os.replace(out + ".tmp", out)          # atomic: the API never reads a half-written file
    lines = [f"# Sim attribution -- Week {week} (quick tier, {n_iter} iterations/variant)", "",
             "Effects are POINTS of score. `margin` effect = points of spread a unit gives its own team vs a "
             "league-average replacement (positive = helps that team). `total` effect = change in combined score "
             "when the unit is replaced by average (positive = unit raises the total). Defense = trench units only.", "",
             f"League baseline (all units average): margin {baseline['margin']:+.2f} (home field), total {baseline['total']:.1f}.", ""]
    for g in results:
        sl = schedule.get((g["away"], g["home"]), (np.nan, np.nan))
        r = g["real"]
        lines += [f"## {g['away']} @ {g['home']}",
                  f"Sim margin {r['margin']:+.1f} (home-away) / total {r['total']:.1f}  |  Vegas {sl[0]:+.1f} / {sl[1]:.1f}  |  "
                  f"noise floor +/-{g['noise_floor']['margin']:.2f} margin, {g['noise_floor']['total']:.2f} total; "
                  f"interaction residual {g['interaction_residual_margin']:+.1f}", "",
                  "| Team | Unit | Margin pts | Total pts | Own pts | Opp pts |", "|---|---|---|---|---|---|"]
        for e in sorted(g["effects"], key=lambda e: -abs(e["margin"])):
            lines.append(f"| {e['team']} | {e['unit']} | {e['margin']:+.2f} | {e['total']:+.2f} | {e['own_pts']:+.2f} | {e['opp_pts']:+.2f} |")
        lines.append("")
    rows = [dict(unit=e["unit"], am=abs(e["margin"]), atot=abs(e["total"])) for g in results for e in g["effects"]]
    df = pd.DataFrame(rows).groupby("unit").mean().sort_values("am", ascending=False)
    lines += ["## Overall: average |effect| per unit across this slate (points)", "",
              "| Unit | mean abs margin | mean abs total |", "|---|---|---|"]
    lines += [f"| {u} | {r.am:.2f} | {r.atot:.2f} |" for u, r in df.iterrows()]
    # Replacement-value sanity check: if the league-average replacement were unbiased, each unit's effect
    # would average ~0 across teams. A nonzero mean means the replacement is better (negative) or worse
    # (positive) than the typical real unit -- read single-game numbers with that offset in mind.
    bias = pd.DataFrame([dict(unit=e["unit"], m=e["margin"], t=e["total"]) for g in results for e in g["effects"]]
                        ).groupby("unit").mean()
    lines += ["", "## Replacement bias check: mean effect per unit across all teams (should be ~0)", "",
              "| Unit | mean margin | mean total |", "|---|---|---|"]
    lines += [f"| {u} | {r.m:+.2f} | {r.t:+.2f} |" for u, r in bias.iterrows()]
    open(f"docs/reports/2026/attribution_week_{week:02d}.md", "w", encoding="utf-8").write("\n".join(lines) + "\n")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("week", type=int)
    ap.add_argument("--games", default="", help="comma list AWAY@HOME; default = whole week")
    ap.add_argument("--n", type=int, default=2500)
    ap.add_argument("--skip-locked", action="store_true",
                    help="skip games that already kicked off AND already have an attribution (mirrors the sim's kickoff "
                         "lock: a locked game's rosters may have changed since its sim, so it is never re-graded)")
    a = ap.parse_args()
    s = pd.read_csv("data/external/schedule_2026.csv")
    s = s[s.week == a.week]
    pairs = [(r.away_team, r.home_team) for r in s.itertuples()]
    if a.games:
        want = {tuple(g.split("@")) for g in a.games.split(",")}
        pairs = [p for p in pairs if p in want]
    schedule = {(r.away_team, r.home_team): (r.spread_line, r.total_line) for r in s.itertuples()}
    order = [(r.away_team, r.home_team) for r in s.itertuples()]
    if a.skip_locked:
        sys.path.insert(0, os.path.join(ROOT, "scripts", "simulation_runners"))
        from sim_run_status import has_kicked_off                        # noqa: E402
        done = {(g["away"], g["home"]) for g in
                (json.load(open(f"data/eval/2026/attribution/week_{a.week:02d}.json", encoding="utf-8")).get("games", [])
                 if os.path.exists(f"data/eval/2026/attribution/week_{a.week:02d}.json") else [])}
        rows = {(r.away_team, r.home_team): r for r in s.itertuples()}
        pairs = [p for p in pairs if not (p in done and has_kicked_off(rows[p]._asdict()))]
        if not pairs:
            print("nothing to do: every requested game has kicked off and already has an attribution")
            return
    L = load_league()
    N_ = league_neutrals(L)
    t0 = time.time()
    a0, h0 = pairs[0]
    base = run_variant(L, N_, a0, h0, {(t, u) for t in (a0, h0) for u in UNITS}, a.n, 1)
    print(f"baseline (all-average) margin {base['margin']:+.2f} total {base['total']:.1f}  [{time.time()-t0:.0f}s]", flush=True)
    results = []
    for i, (away, home) in enumerate(pairs):
        g = attribute_game(L, N_, away, home, a.n, 1000 + i, base)
        results.append(g)
        merged = merge_with_existing(a.week, results, order)
        print(f"{away}@{home} done [{time.time()-t0:.0f}s] margin {g['real']['margin']:+.1f} noise {g['noise_floor']['margin']:.2f}", flush=True)
        write_report(a.week, merged, base, schedule, a.n)    # incremental: partial slate is still readable
    print(f"wrote docs/reports/2026/attribution_week_{a.week:02d}.md")


if __name__ == "__main__":
    main()
