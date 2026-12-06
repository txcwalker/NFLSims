"""Tests for src/api/etr_projections.py (ETR mode name matching) and the
optimizer_store `variant` namespace. Pure/synthetic -- no ETR file needed."""
import os

import pytest

from src.api import etr_projections as E
from src.api import optimizer_store as S


def _pool():
    return [
        {"name": "Amon-Ra St. Brown", "team": "DET", "pos": "WR", "salary": 8000, "dk_score": 17.0},
        {"name": "JMichael Sturdivant", "team": "GB", "pos": "WR", "salary": 3000, "dk_score": 6.0},
        {"name": "Kenneth Walker III", "team": "SEA", "pos": "RB", "salary": 7000, "dk_score": 15.0},
        {"name": "Defense", "team": "DEN", "pos": "DST", "salary": 3000, "dk_score": 8.0},
        {"name": "Zach Wilson", "team": "NO", "pos": "QB", "salary": 4500, "dk_score": 9.7},
    ]


def _etr(name, pos, team, mean=10.0, ceil=20.0, opp="ATL"):
    return {"name": name, "pos": pos, "team": team, "opp": opp, "mean": mean, "ceiling": ceil, "slate": "Main"}


def test_norm_name_strips_punctuation_accents_suffixes():
    assert E.norm_name("Amon-Ra St Brown") == E.norm_name("Amon-Ra St. Brown")
    assert E.norm_name("Kenneth Walker III") == E.norm_name("Kenneth Walker")
    assert E.norm_name("Ke'Shawn Williams") == "keshawn williams"


def test_exact_fuzzy_dst_and_unmatched():
    rows = [
        _etr("Amon-Ra St Brown", "WR", "DET"),       # punctuation only -> exact
        _etr("J Michael Sturdivant", "WR", "GB"),    # spacing drift -> fuzzy
        _etr("Kenneth Walker", "RB", "SEA"),          # suffix -> exact
        _etr("DEN DST", "DST", "DEN"),                # DST by team
        _etr("Spencer Rattler", "QB", "NO"),          # different starter than the pool -> unmatched
    ]
    m = E.match_to_pool(rows, _pool())
    assert set(m["matches"]) == {"Amon-Ra St. Brown_DET", "JMichael Sturdivant_GB",
                                 "Kenneth Walker III_SEA", "Defense_DEN"}
    assert [f["how"] for f in m["fuzzy"]] == ["fuzzy"]
    assert [u["name"] for u in m["unmatched"]] == ["Spencer Rattler"]


def test_name_on_wrong_team_is_not_applied():
    m = E.match_to_pool([_etr("Zach Wilson", "QB", "NYJ")], _pool())
    # NYJ isn't a pool team at all -> skipped, not reported as a miss
    assert m["matches"] == {} and m["unmatched"] == []
    pool = _pool() + [{"name": "Someone", "team": "NYJ", "pos": "QB", "salary": 1, "dk_score": 1}]
    m = E.match_to_pool([_etr("Zach Wilson", "QB", "NYJ")], pool)
    assert m["matches"] == {} and len(m["unmatched"]) == 1


def test_week_check_flags_stale_file():
    rows = [_etr("A", "WR", "DET", opp="ATL"), _etr("B", "WR", "SEA", opp="DAL")]
    assert E.week_check(rows, [("DET", "ATL"), ("DAL", "SEA")])["share"] == 1.0
    assert E.week_check(rows, [("KC", "LA")])["share"] == 0.0


def test_load_rows_drops_kickers_and_maps_dst(tmp_path):
    f = tmp_path / "p.csv"
    f.write_text('"Player","Pos","Team","Opp","DK Proj","DK Ceiling","Slate"\n'
                 '"Josh Allen","QB","BUF","@NE","22.6","34.2","Main"\n'
                 '"Some Kicker","K","BUF","@NE","8.0","14.0","Main"\n'
                 '"BUF DST","DST","BUF","@NE","7.0","15.0","Main"\n', encoding="utf-8-sig")
    rows = E.load_etr_rows(str(f))
    assert [(r["name"], r["pos"], r["mean"], r["ceiling"], r["opp"]) for r in rows] == [
        ("Josh Allen", "QB", 22.6, 34.2, "NE"), ("BUF DST", "DST", 7.0, 15.0, "NE")]


def test_build_payload_without_csv(tmp_path):
    assert E.build_payload(13, _pool(), [], etr_dir=str(tmp_path))["available"] is False


def test_optimizer_store_variants_are_separate_and_whitelisted(tmp_path, monkeypatch):
    monkeypatch.setitem(S.VARIANT_BASES, "", str(tmp_path / "sim"))
    monkeypatch.setitem(S.VARIANT_BASES, "etr", str(tmp_path / "etr"))
    S.write_state(2026, 13, {"who": "sim"})
    S.write_state(2026, 13, {"who": "etr"}, variant="etr")
    assert S.read_state(2026, 13)["who"] == "sim"
    assert S.read_state(2026, 13, "etr")["who"] == "etr"
    S.write_build(2026, 13, {"build_id": "B1"}, variant="etr")
    assert S.list_builds(2026, 13) == [] and len(S.list_builds(2026, 13, "etr")) == 1
    with pytest.raises(ValueError):
        S.clean_variant("../x")
