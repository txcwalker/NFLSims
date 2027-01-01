"""The optimizer's synthetic showdown field: field-model sampling and the plain ownership-draw fallback (2026-12-22).

Covers  : src/nfl_sim/showdown_field_model.sample_field and src/api/app.py _build_showdown_field.
Purpose : the old draw ignored salary and let lineups break the cap, so the table's cash / Top% / EV ran high.
"""
import numpy as np
import pytest

from src.nfl_sim import showdown_field_model as sf

ENTRIES = 50000


def _players():
    """A 22-player two-team showdown pool in the optimizer's shape. Inputs: none. Output: list of dicts (name, team, pos,
    salary, projection, ownership_pct = FLEX %, cpt_ownership_pct). Ownership sums to about 500% FLEX and 100% CPT, both
    defences are named plain "Defense", and the dearest players are the most owned."""
    shape = [("QB", 10800), ("RB", 9600), ("WR", 9000), ("WR", 7600), ("TE", 6200), ("RB", 5200), ("WR", 4400),
             ("K", 4200), ("DST", 3800), ("TE", 2600), ("WR", 1400)]
    out = []
    for team in ("AAA", "BBB"):
        for i, (pos, sal) in enumerate(shape):
            out.append(dict(name="Defense" if pos == "DST" else f"{team} Player{'abcdefghijk'[i]}", team=team, pos=pos,
                            salary=sal, projection=sal / 600.0, ownership_pct=float(sal), cpt_ownership_pct=float(sal) ** 2))
    flex, cpt = sum(p["ownership_pct"] for p in out), sum(p["cpt_ownership_pct"] for p in out)
    for p in out:
        p["ownership_pct"] = 500.0 * p["ownership_pct"] / flex
        p["cpt_ownership_pct"] = 100.0 * p["cpt_ownership_pct"] / cpt
    return out


def _spend(players, lineup):
    """Input: pool, one {'cpt', 'flex'} lineup. Output: DK salary used (captain at 1.5x)."""
    return 1.5 * players[lineup["cpt"]]["salary"] + sum(players[i]["salary"] for i in lineup["flex"])


def _assert_legal(players, field):
    """Every lineup: six different players, both teams, at or under $50,000."""
    for lu in field:
        six = [lu["cpt"], *lu["flex"]]
        assert len(set(six)) == 6
        assert {players[i]["team"] for i in six} == {"AAA", "BBB"}
        assert _spend(players, lu) <= 50000


def test_model_field_is_legal_and_spends_the_cap():
    players = _players()
    field = sf.sample_field(players, ENTRIES, 2000, seed=1)
    assert len(field) == 2000
    _assert_legal(players, field)
    assert np.median([_spend(players, lu) for lu in field]) >= 47000


def test_model_field_indices_point_at_the_callers_players():
    """Captain shares follow the posted ownership, and each team's "Defense" maps back to its own row."""
    players = _players()
    field = sf.sample_field(players, ENTRIES, 5000, seed=2)
    cpt_share = np.bincount([lu["cpt"] for lu in field], minlength=len(players)) / len(field) * 100
    top = max(range(len(players)), key=lambda i: players[i]["cpt_ownership_pct"])
    assert cpt_share[top] == pytest.approx(players[top]["cpt_ownership_pct"], abs=6)
    used = {i for lu in field for i in lu["flex"]}
    assert {i for i, p in enumerate(players) if p["pos"] == "DST"} <= used


def test_our_exclusions_do_not_remove_players_from_the_field():
    """`excluded` limits our own lineups only; the public still rosters that player."""
    players = _players()
    players[0]["excluded"] = True
    field = sf.sample_field(players, ENTRIES, 1000, seed=3)
    assert any(0 in (lu["cpt"], *lu["flex"]) for lu in field)


def test_model_field_repeats_with_the_same_seed():
    players = _players()
    assert sf.sample_field(players, ENTRIES, 200, seed=9) == sf.sample_field(players, ENTRIES, 200, seed=9)


def test_no_ownership_is_reported_as_an_error():
    players = [{k: v for k, v in p.items() if "ownership" not in k} for p in _players()]
    with pytest.raises(ValueError):
        sf.sample_field(players, ENTRIES, 100)


def test_fallback_draw_never_breaks_the_cap():
    from src.api import app
    players = _players()
    field = app._build_showdown_field(players, 50000, n_field=1000, seed=4)
    assert len(field) == 1000
    _assert_legal(players, field)
    assert min(_spend(players, lu) for lu in field) >= 47000


def test_fallback_draw_still_fills_a_pool_too_cheap_for_the_floor():
    """Nothing in this pool can reach $47K, so the spend floor has to give way."""
    from src.api import app
    players = [dict(p, salary=p["salary"] // 3) for p in _players()]
    field = app._build_showdown_field(players, 50000, n_field=200, seed=5)
    assert len(field) == 200
