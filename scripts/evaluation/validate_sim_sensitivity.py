"""Sim sensitivity, PHASE 3 (simulation half): does the harness measure what we think it measures?

Purpose
    Before any tornado number is believed, check the instrument. Runs real sims (neutral DAL@NYG,
    N iterations each) and tests:
      A  null       two baselines with different seeds agree within sampling noise.
      B  dead field perturbing inputs the engine provably never reads gives EXACTLY zero (same seed,
                    identical per-iteration arrays) -- also proves the harness adds no noise of its own.
      C  symmetry   the same spec applied to the home vs the away team gives the same effect from
                    that team's view (within combined SE).
      D  repeat     a second, independent seed reproduces the QB-cpoe effect.
      E  dose       QB cpoe at -2,-1,+1,+2 sigma is monotone and roughly linear.
      F  restore    engine constants are unchanged after dial runs.
    Cheap unit checks (DK equivalence, no-op specs, exact shifts, share conservation) are in
    tests/test_sim_sensitivity.py.

Inputs : same as sim_sensitivity.py.  Outputs: docs/eda_outputs/sim_sensitivity/phase3_validation.md (+ .json
         beside it in data/eval/2026/sensitivity/).
Usage  : venv\\Scripts\\python.exe scripts/evaluation/validate_sim_sensitivity.py [--n 10000]
"""
import argparse
import json
import math
import os
import sys
import time

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sim_attribution as sa  # noqa: E402
import sim_sensitivity as ss  # noqa: E402

AWAY, HOME = "DAL", "NYG"
Z_OK = 2.5   # |z| below this counts as "consistent with noise" (two-sided ~1.2% false-alarm each)


def run(L, N_, spec, team, k, n, seed):
    """Neutral-baseline sim of AWAY@HOME with one spec/direction applied (spec None = baseline)."""
    neutral = {(t, u) for t in (AWAY, HOME) for u in sa.UNITS}
    return ss.run_variant(L, N_, AWAY, HOME, neutral, spec, team, k, n, seed)


def z_two_means(a, b):
    """z of the difference of two independent sample means. Inputs: two arrays. Output: float."""
    return float((a.mean() - b.mean()) / math.sqrt(a.var(ddof=1) / len(a) + b.var(ddof=1) / len(b)))


def own_margin(V, team):
    """Per-iteration margin from `team`'s view. Output: array."""
    return V["margin"] if team == HOME else -V["margin"]


def main():
    """Run checks A-F, print a pass/fail table, write markdown + json."""
    ap = argparse.ArgumentParser()
    ap.add_argument("--n", type=int, default=10000)
    a = ap.parse_args()
    n = a.n
    L = sa.load_league()
    N_ = sa.league_neutrals(L)
    sig = ss.load_sigmas(L)
    specs = {s.name: s for s in ss.build_specs(L, sig)}
    res, t0 = [], time.time()

    def log(check, name, ok, detail):
        res.append(dict(check=check, name=name, ok=bool(ok), detail=detail))
        print(f"[{'PASS' if ok else 'FAIL'}] {check} {name}: {detail}  [{time.time()-t0:.0f}s]", flush=True)

    consts_before = {nm: getattr(ss.ge, nm) for nm, _ in ss.DIALS}

    # ---- A: null ----
    B1, B2, B3 = (run(L, N_, None, None, 0, n, s) for s in (1000, 1001, 1002))
    for nm, x, y in (("margin 1v2", B1["margin"], B2["margin"]), ("margin 1v3", B1["margin"], B3["margin"]),
                     ("total 1v2", B1["total"], B2["total"]), ("total 1v3", B1["total"], B3["total"])):
        z = z_two_means(x, y)
        log("A null", nm, abs(z) < Z_OK, f"diff {x.mean()-y.mean():+.3f} pts, z={z:+.2f}")
    emp = float(np.std([B.mean() for B in (B1["margin"], B2["margin"], B3["margin"])], ddof=1))
    theo = float(B1["margin"].std() / math.sqrt(n))
    log("A null", "seed-to-seed SD vs theory", emp < 3 * theo, f"empirical {emp:.3f} vs theoretical SE {theo:.3f}")

    # ---- B: dead fields: same seed => bit-identical ----
    def dead_trench(ctx, team, k):
        ctx["trench"][str(sa.YEAR)][team]["hurry_rate_allowed"] += 0.05 * k
        ctx["trench"][str(sa.YEAR)][team]["stuff_rate"] += 0.05 * k
        return 1, None

    def dead_coach(ctx, team, k):
        c = ctx["dna"]["coach"].setdefault(L["team_coaches"][team], {})
        c["screen_rate"] = c.get("screen_rate", 0.1) + 0.1 * k
        c["no_huddle_rate"] = c.get("no_huddle_rate", 0.1) + 0.1 * k
        return 1, None
    for nm, fn in (("unread trench fields (hurry_rate_allowed, stuff_rate)", dead_trench),
                   ("documented-dead coach levers (screen_rate, no_huddle_rate)", dead_coach)):
        sp = ss.Spec(nm, "team", "team", nm, 0.05, fn)
        V = run(L, N_, sp, HOME, +1, n, 1000)
        same = np.array_equal(V["margin"], B1["margin"]) and np.array_equal(V["total"], B1["total"])
        log("B dead", nm, same, "per-iteration arrays identical" if same else
            f"DIFFERS: margin {np.mean(V['margin']-B1['margin']):+.3f} (field IS read, or harness adds noise)")

    # ---- C: symmetry ----
    for sn in ("QB cpoe", "Bundle OL pass-block quality", "WR1 catch_rate"):
        sp = specs[sn]
        for k in (-1, +1):
            eh = own_margin(run(L, N_, sp, HOME, k, n, 1000), HOME) - own_margin(B1, HOME)
            ea = own_margin(run(L, N_, sp, AWAY, k, n, 1000), AWAY) - own_margin(B1, AWAY)
            se = math.sqrt(eh.var(ddof=1) / n + ea.var(ddof=1) / n)
            z = (eh.mean() - ea.mean()) / se
            log("C symmetry", f"{sn} k={k:+d}", abs(z) < Z_OK,
                f"home {eh.mean():+.2f} vs away {ea.mean():+.2f} (SE {se:.2f}, z={z:+.2f})")

    # ---- D: repeat on an independent seed ----
    sp = specs["QB cpoe"]
    Bs = run(L, N_, None, None, 0, n, 2000)
    for k in (-1, +1):
        e1 = own_margin(run(L, N_, sp, HOME, k, n, 1000), HOME) - own_margin(B1, HOME)
        e2 = own_margin(run(L, N_, sp, HOME, k, n, 2000), HOME) - own_margin(Bs, HOME)
        se = math.sqrt(e1.var(ddof=1) / n + e2.var(ddof=1) / n)
        z = (e1.mean() - e2.mean()) / se
        log("D repeat", f"QB cpoe k={k:+d}", abs(z) < Z_OK, f"seed1000 {e1.mean():+.2f} vs seed2000 {e2.mean():+.2f} (z={z:+.2f})")

    # ---- E: dose-response (QB cpoe) ----
    eff = {}
    for k in (-2, -1, +1, +2):
        eff[k] = float((own_margin(run(L, N_, sp, HOME, k, n, 1000), HOME) - own_margin(B1, HOME)).mean())
    mono = eff[-2] < eff[-1] < 0 < eff[1] < eff[2]
    log("E dose", "QB cpoe monotone over -2..+2 sigma", mono, ", ".join(f"{k:+d}s {v:+.2f}" for k, v in eff.items()))
    lin = abs(eff[2] / eff[1] - 2) if eff[1] else 99
    log("E dose", "QB cpoe linearity (+2s / +1s should be ~2)", lin < 0.6, f"ratio {eff[2]/eff[1]:.2f}; lower side {eff[-2]/eff[-1]:.2f}")

    # ---- F: constants restored ----
    after = {nm: getattr(ss.ge, nm) for nm, _ in ss.DIALS}
    log("F restore", "engine constants unchanged after runs (no dial runs here: patch-restore path checked below)",
        after == consts_before, "unchanged")
    dsp = specs["Dial PACE_NUDGE_SECONDS"]
    run(L, N_, dsp, HOME, +1, 300, 1)
    log("F restore", "constants unchanged after a dial run", getattr(ss.ge, "PACE_NUDGE_SECONDS") == consts_before["PACE_NUDGE_SECONDS"], "restored")

    ok = sum(r["ok"] for r in res)
    lines = [f"# Sim sensitivity -- Phase 3 validation (N={n}, neutral {AWAY}@{HOME})", "",
             f"**{ok}/{len(res)} checks passed.** z threshold {Z_OK}. Generated by `scripts/evaluation/validate_sim_sensitivity.py`.", "",
             "| check | name | result | detail |", "|---|---|---|---|"]
    lines += [f"| {r['check']} | {r['name']} | {'PASS' if r['ok'] else '**FAIL**'} | {r['detail']} |" for r in res]
    os.makedirs(ss.OUT_MD, exist_ok=True)
    os.makedirs(ss.OUT_JSON, exist_ok=True)
    open(f"{ss.OUT_MD}/phase3_validation.md", "w", encoding="utf-8").write("\n".join(lines) + "\n")
    json.dump(res, open(f"{ss.OUT_JSON}/phase3_validation.json", "w"), indent=1)
    print(f"\n{ok}/{len(res)} passed -> {ss.OUT_MD}/phase3_validation.md")


if __name__ == "__main__":
    main()
