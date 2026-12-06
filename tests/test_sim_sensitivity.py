"""Phase 3 (cheap half): unit tests for scripts/evaluation/sim_sensitivity.py that need NO simulation.

Covers: vectorized DK points == scoring.calculate_fantasy_points; every non-dial spec actually touches
at least one field on a real matchup (catches silent no-ops); shifts are exactly +/- one step; rate
fields stay inside [0, 1]; usage-share specs conserve each share column's total (flat + every zone).
The simulation-based checks (null, dead field, symmetry, repeat) live in
scripts/evaluation/validate_sim_sensitivity.py because they take minutes.
"""
import copy
import os
import sys

import numpy as np
import pytest

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, os.path.join(ROOT, "scripts", "evaluation"))
sys.path.insert(0, ROOT)

import sim_sensitivity as ss  # noqa: E402
import sim_attribution as sa  # noqa: E402
from src.nfl_sim.scoring import calculate_fantasy_points  # noqa: E402


@pytest.fixture(scope="module")
def world():
    """League data, sigma tables, spec list and a fresh perturbation context for DAL@NYG (real inputs)."""
    L = sa.load_league()
    sig = ss.load_sigmas(L)
    specs = ss.build_specs(L, sig)
    return L, sig, specs


def fresh_ctx(L, away="DAL", home="NYG"):
    """Deep-copied inputs for one matchup, same shape run_variant builds. Output: ctx dict."""
    N_ = sa.league_neutrals(L)
    dna, rosters, tiers, _ = sa.build_variant_inputs(L, N_, away, home, set())
    return dict(dna=dna, rosters=rosters, tiers=tiers, trench=dna["trench"])


def test_dk_matches_scoring():
    rng = np.random.default_rng(0)
    keys = ["pYds", "pTD", "int", "rYds", "rTD", "rec", "recYds", "recTD", "fumbles"]
    hi = dict(pYds=450, pTD=6, int=4, rYds=180, rTD=3, rec=14, recYds=190, recTD=3, fumbles=3)
    arrs = {k: rng.integers(0, hi[k] + 1, 500).astype(float) for k in keys}
    vec = ss.dk_arr(arrs)
    ref = np.array([calculate_fantasy_points({k: arrs[k][i] for k in keys}, "DK") for i in range(500)])
    assert np.allclose(vec, ref, atol=0.01)


def test_every_spec_touches_something(world):
    L, _, specs = world
    dead = []
    for sp in specs:
        if sp.dial:
            assert hasattr(ss.ge, sp.dial[0])
            continue
        ctx = fresh_ctx(L)
        n, _ = sp.apply(ctx, "NYG", +1)
        if not n:
            dead.append(sp.name)
    assert not dead, f"specs that modify nothing on a real matchup: {dead}"


def test_qb_cpoe_shift_is_exactly_one_sigma(world):
    L, sig, specs = world
    sp = next(s for s in specs if s.name == "QB cpoe")
    base = fresh_ctx(L)
    name = sa.starter_qb(base["rosters"]["NYG"], L["qb_dna"])
    b = base["rosters"]["NYG"][name]["cpoe"]
    for k in (-1, +1):
        ctx = copy.deepcopy(base)
        sp.apply(ctx, "NYG", k)
        assert ctx["rosters"]["NYG"][name]["cpoe"] == pytest.approx(b + k * sp.sigma)
        # the other team is untouched
        assert ctx["rosters"]["DAL"] == base["rosters"]["DAL"]


def test_rate_fields_stay_in_unit_interval(world):
    L, _, specs = world
    ctx = fresh_ctx(L)
    for sp in specs:
        if sp.dial or "catch_rate" not in sp.name and "rate" not in sp.name:
            continue
        sp.apply(ctx, "NYG", +1)
        sp.apply(ctx, "NYG", +1)
        sp.apply(ctx, "NYG", +1)   # pile on: must still clamp
    for p in ctx["rosters"]["NYG"].values():
        for f in ss.BOUNDED_01:
            if p.get(f) is not None:
                assert 0.0 <= p[f] <= 1.0


@pytest.mark.parametrize("spec_name,pos,key", [("WR1 target_share", "WR", "target_share"),
                                               ("TE1 target_share", "TE", "target_share"),
                                               ("RB1 carry_share", "RB", "carry_share")])
def test_share_specs_conserve_column_totals(world, spec_name, pos, key):
    L, _, specs = world
    sp = next(s for s in specs if s.name == spec_name)

    def totals(ros):
        out = {"flat": sum(p.get(key) or 0 for p in ros.values() if p.get("status", "active") == "active")}
        for z in ("primary", "redzone", "goalline"):
            out[z] = sum(((p.get("splits") or {}).get(z, {}).get(key) or 0) for p in ros.values()
                         if p.get("status", "active") == "active")
        return out
    base = fresh_ctx(L)
    before = totals(base["rosters"]["NYG"])
    for k in (-1, +1):
        ctx = copy.deepcopy(base)
        n, _ = sp.apply(ctx, "NYG", k)
        assert n > 0
        after = totals(ctx["rosters"]["NYG"])
        for col in before:
            assert after[col] == pytest.approx(before[col], rel=1e-6, abs=1e-9), (spec_name, k, col)
        # and the target player actually moved
        t0 = ss.top_player(base["rosters"]["NYG"], {pos}, key, 0)
        t1 = ss.top_player(ctx["rosters"]["NYG"], {pos}, key, 0)
        assert (t1[1][key] > t0[1][key]) == (k > 0) or abs(t1[1][key] - t0[1][key]) < 1e-9


def test_linked_l4_fields_move_together(world):
    L, _, specs = world
    sp = next(s for s in specs if s.name == "Trench sack_rate_allowed")
    ctx = fresh_ctx(L)
    row0 = dict(ctx["trench"]["2026"]["NYG"])
    sp.apply(ctx, "NYG", +1)
    row1 = ctx["trench"]["2026"]["NYG"]
    assert row1["sack_rate_allowed"] - row0["sack_rate_allowed"] == pytest.approx(
        row1["sack_rate_allowed_l4"] - row0["sack_rate_allowed_l4"])
