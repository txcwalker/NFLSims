"""2026-10-28: week sheets must show the live blend for EVERY tunable stat (not just shares),
QB hand overrides must show in the sheet, a hand-edited efficiency cell must reach the sim, and
the engine must cap QB CPOE at the sim-read point."""
import os
import sys

import pytest

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
sys.path.insert(0, ROOT)
sys.path.insert(0, os.path.join(ROOT, "scripts", "roster_management"))

import apply_team_week_overrides_v_0_1_0 as apply_wk  # noqa: E402
import build_week_overrides_v_0_1_0 as bwo  # noqa: E402

COLS = ("player_name", "team", "pos", "player_id", "roster_slot", "return_week", "note", "hand_edit",
        "target_share", "carry_share", "rz_target_share", "rz_carry_share", "gl_target_share", "gl_carry_share",
        *bwo.EFFICIENCY_COLS)


def _row(name, pos="WR", hand="", **kw):
    r = {c: "" for c in COLS}
    r.update(player_name=name, team="AAA", pos=pos, roster_slot="active", hand_edit=hand,
             target_share="0.2", carry_share="0.0", rz_target_share="0.2", rz_carry_share="0.0",
             gl_target_share="0.2", gl_carry_share="0.0", catch_rate="0.6", cpoe="1.0", adot="9.0")
    r.update({k: str(v) for k, v in kw.items()})
    return r


def _live(**kw):
    t = {"target_share": 0.2, "carry_share": 0.0, "catch_rate": 0.7, "cpoe": 3.0, "adot": 8.0,
         "avg_time_to_throw_sec": 2.9, "splits": {"redzone": {}, "goalline": {}}}
    t.update(kw)
    return t


def test_efficiency_columns_follow_live_blend_even_on_hand_edit_rows():
    rows = [_row("A WR"), _row("B WR", hand="TRUE"), _row("C WR", hand="LOCK")]
    live = {n: _live() for n in ("A WR", "B WR", "C WR")}
    out = {r["player_name"]: r for r in bwo.fill_live_shares(rows, live)}
    assert float(out["A WR"]["catch_rate"]) == pytest.approx(0.7)
    assert float(out["A WR"]["cpoe"]) == pytest.approx(3.0)
    # hand_edit / LOCK protect SHARES only; efficiency stats keep following the live blend
    assert float(out["B WR"]["catch_rate"]) == pytest.approx(0.7)
    assert float(out["C WR"]["adot"]) == pytest.approx(8.0)
    assert float(out["B WR"]["target_share"]) == pytest.approx(0.2)


def test_missing_live_value_never_blanks_a_sheet_cell():
    rows = [_row("A WR", avg_separation_yds="3.1")]
    live = {"A WR": _live(avg_separation_yds=float("nan"))}
    out = bwo.fill_live_shares(rows, live)[0]
    assert float(out["avg_separation_yds"]) == pytest.approx(3.1)


def test_filled_sheet_overlays_nothing_but_a_deliberate_edit_still_applies():
    live = _live()
    unmarked = bwo.fill_live_shares([_row("A WR")], {"A WR": live})[0]
    assert not any(c in apply_wk._redistribution_only_row(unmarked, live) for c in apply_wk.EFFICIENCY_COLS)
    edited = dict(unmarked, catch_rate="0.55")                      # typed into the sheet afterwards
    got = apply_wk._redistribution_only_row(edited, live)
    assert float(got["catch_rate"]) == pytest.approx(0.55) and "cpoe" not in got


def test_qb_override_shows_in_sheet_cell(tmp_path):
    ov = tmp_path / "ov.csv"
    ov.write_text("team,player_name,field,value,effective_week,end_week,note\n"
                  "AAA,Q B,cpoe,-4.0,5,,test\nAAA,Q B,sack_rate,0.09,9,,not yet\n")
    rows = [_row("Q B", pos="QB", cpoe="1.0", sack_rate="0.05"), _row("A WR")]
    out = {r["player_name"]: r for r in bwo.apply_qb_overrides_to_rows(rows, "AAA", 8, path=str(ov))}
    assert float(out["Q B"]["cpoe"]) == pytest.approx(-4.0)
    assert float(out["Q B"]["sack_rate"]) == pytest.approx(0.05)     # effective_week 9 > 8
    assert float(out["A WR"]["cpoe"]) == pytest.approx(1.0)


def test_engine_caps_qb_cpoe_at_sim_read_point():
    from src.nfl_sim import game_engine as ge
    lo, hi = ge.QB_CPOE_CAP
    assert (lo, hi) == (-7.02, 6.64)
    assert ge._cap_cpoe(8.3) == hi and ge._cap_cpoe(-14.0) == lo and ge._cap_cpoe(2.5) == 2.5
