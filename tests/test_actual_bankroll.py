"""Actual (real money) bankroll account -- grading standings files, expected
values, projections and totals. Every name and amount here is made up."""
import json
import os

import numpy as np
import pytest

from src.api import actual_bankroll as ab

ME = {"tester"}
N_ITER = 4
# What each fake player scores in every sim iteration.
SIM = {("ace one", None): 30.0, ("bee two", None): 20.0, ("cee three", None): 10.0, ("dee four", None): 5.0}


@pytest.fixture(autouse=True)
def temp_store(tmp_path, monkeypatch):
    monkeypatch.setattr(ab, "_DIR", str(tmp_path / "actual"))
    monkeypatch.setattr(ab, "_ARCHIVE", str(tmp_path / "archive"))
    monkeypatch.setattr(ab, "_INTERIM", str(tmp_path / "interim"))
    monkeypatch.setattr(ab, "load_my_usernames", lambda: ["tester"])
    monkeypatch.setattr(ab, "_load_sim_scores",
                        lambda week, keys: ({k: np.full(N_ITER, v) for k, v in SIM.items() if k in keys}, N_ITER))
    monkeypatch.setattr(ab, "_etr_payload", lambda *a: None)


def write_contest(tmp_path, rows, stem="fake_2_20max", slate="main_slate", week=13, payouts=True,
                  time_left="0"):
    """A standings CSV (rows: (entry_name, rank, lineup)), the player block DK
    puts beside them, and a payout table: 1st $10, 2nd $4, nothing below.
    Each entry's points are what its players really scored (REAL)."""
    folder = tmp_path / "archive" / "2026" / f"week_{week:02d}" / slate
    folder.mkdir(parents=True, exist_ok=True)
    lines = ["Rank,EntryId,EntryName,TimeRemaining,Points,Lineup,,Player,Roster Position,%Drafted,FPTS"]
    block = [f"{name},WR,0%,{pts}" for name, pts in REAL.items()]
    for i in range(max(len(rows), len(block))):
        left = ",,,,,"
        if i < len(rows):
            name, rank, lineup = rows[i]
            points = sum(pts for player, pts in REAL.items() if player in lineup)
            left = f"{rank},{i + 1},{name},{time_left},{points},{lineup}"
        lines.append(f"{left},,{block[i] if i < len(block) else ',,,'}")
    path = folder / f"{stem}.csv"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8-sig")
    if payouts:
        (folder / "payouts.json").write_text(json.dumps({"contests": [{
            "stem": stem, "max_entries": len(rows),
            "tiers": [{"rank_start": 1, "rank_end": 1, "payout": 10.0},
                      {"rank_start": 2, "rank_end": 2, "payout": 4.0}]}]}))
    return str(path)


# What they "really" scored: the opposite order, so actual and expected differ.
REAL = {"Ace One": 12.0, "Bee Two": 2.0, "Cee Three": 25.0, "Dee Four": 4.0}

BEST = "QB Ace One RB Bee Two"      # 50 in every iteration
MIDDLE = "QB Ace One RB Dee Four"   # 35
WORST = "QB Cee Three RB Dee Four"  # 15


def test_actual_results_split_ties_and_use_dk_rank(tmp_path):
    path = write_contest(tmp_path, [("tester (1/2)", 1, BEST), ("other", 1, BEST),
                                    ("tester (2/2)", 3, WORST), ("other2", 4, WORST)])
    graded = ab.grade_contest(path, 2026, 13, ME)["entries"]
    assert [e["winnings"] for e in graded] == [7.0, 0.0]  # tied for 1st: (10 + 4) / 2
    assert [e["cash"] for e in graded] == [True, False]
    assert [e["top1"] for e in graded] == [True, False]
    assert graded[0]["fee"] == 2.0 and graded[0]["format"] == "classic"


def test_expected_values_come_from_the_sim_against_the_real_field(tmp_path):
    path = write_contest(tmp_path, [("tester", 3, MIDDLE), ("a", 1, BEST), ("b", 2, WORST)])
    (entry,) = ab.grade_contest(path, 2026, 13, ME)["entries"]
    # 35 points is 2nd behind the 50 every time, whatever really happened.
    assert entry["winnings"] == 0.0
    assert entry["exp_return"] == pytest.approx(4.0)
    assert entry["exp_cash"] == 1.0
    assert entry["exp_top1"] == 0.0


def test_missing_payout_table_counts_the_fee_but_grades_nothing(tmp_path):
    path = write_contest(tmp_path, [("tester", 1, BEST), ("a", 2, WORST)], payouts=False)
    result = ab.grade_contest(path, 2026, 13, ME)
    assert result["missing_payout"] and not result["entries"][0]["graded"]
    assert result["entries"][0]["fee"] == 2.0


def test_unfinished_export_has_no_actual_result(tmp_path):
    path = write_contest(tmp_path, [("tester", 1, BEST), ("a", 2, WORST)], time_left="12")
    (entry,) = ab.grade_contest(path, 2026, 13, ME)["entries"]
    assert not entry["graded"] and "winnings" not in entry


def test_contest_without_my_entries_is_ignored(tmp_path):
    path = write_contest(tmp_path, [("a", 1, BEST)])
    assert ab.grade_contest(path, 2026, 13, ME)["entries"] == []


def pool(*players):
    return [{"name": n, "team": t, "pos": p, "salary": "5000"} for n, t, p in players]


def test_etr_rescales_zeroes_and_never_zeroes_unlisted_kickers():
    keys = {("ace one", None), ("bee two", None), ("kick er", None), ("no body", None), ("__dst__", "LA")}
    players = pool(("Ace One", "LAR", "WR"), ("Bee Two", "LAR", "WR"), ("Kick Er", "LAR", "K"),
                   ("Rams", "LAR", "DST"))
    etr = {"teams": ["LA"], "team_positions": ["LA|WR", "LA|DST"],
           "matches": {"Ace One_LAR": {"mean": 15.0, "ceiling": 30.0},
                       "Rams_LAR": {"mean": 6.0, "ceiling": 12.0}}}
    sim = {("ace one", None): np.array([5.0, 15.0]), ("kick er", None): np.array([8.0, 8.0])}
    draws, unprojected = ab.player_draws(keys, players, etr, sim, 2)
    assert list(draws[("ace one", None)]) == [7.5, 22.5]     # sim mean 10 -> ETR 15
    assert list(draws[("bee two", None)]) == [0.0, 0.0]      # ETR covers the team and omits him
    assert list(draws[("kick er", None)]) == [8.0, 8.0]      # file has no K row for the team
    assert draws[("__dst__", "LA")].mean() > 0               # DST nickname matched across LA/LAR
    assert unprojected == {("no body", None)}


def test_account_totals_skip_battle_royale_and_earlier_weeks(tmp_path):
    ab.save_starting_bankroll(50)
    field = [("tester (1/2)", 1, BEST), ("a", 2, MIDDLE), ("tester (2/2)", 3, WORST)]
    write_contest(tmp_path, field)
    write_contest(tmp_path, field, week=12)
    write_contest(tmp_path, field, stem="BR_fake_1_20max", payouts=False)
    account = ab.load_account()
    assert account["starting_bankroll"] == 50.0 and account["notes"]["battle_royale"] == 2
    (b,) = account["buckets"]
    assert (b["week"], b["format"], b["slate_kind"]) == (13, "classic", "main")
    assert (b["n"], b["cost"], b["winnings"], b["n_cash"]) == (2, 4.0, 10.0, 1)
    assert b["n_exp"] == 2 and b["exp_return"] == pytest.approx(10.0)  # same two places in the sim


def test_cached_grades_are_redone_only_when_a_file_changes(tmp_path, monkeypatch):
    write_contest(tmp_path, [("tester", 1, BEST), ("a", 2, WORST)])
    calls = []
    real = ab.grade_contest
    monkeypatch.setattr(ab, "grade_contest", lambda *a: calls.append(1) or real(*a))
    ab.load_account()
    ab.load_account()
    assert len(calls) == 1
    path = write_contest(tmp_path, [("tester", 2, WORST), ("a", 1, BEST)])
    os.utime(path, (1, 1))
    assert ab.load_account()["buckets"][0]["winnings"] == 4.0 and len(calls) == 2


@pytest.mark.parametrize("value", [-1, float("nan"), "lots"])
def test_starting_bankroll_rejects_nonsense(value):
    with pytest.raises(ValueError):
        ab.save_starting_bankroll(value)


def test_damaged_settings_is_an_error_not_a_default(tmp_path):
    ab.save_starting_bankroll(25)
    (tmp_path / "actual" / "settings.json").write_text("{not json")
    with pytest.raises(json.JSONDecodeError):
        ab.load_account()


def test_contest_detail_splits_the_gap_to_the_field_exactly(tmp_path):
    path = write_contest(tmp_path, [("tester (1/2)", 1, WORST), ("a", 2, MIDDLE), ("b", 3, BEST),
                                    ("tester (2/2)", 4, MIDDLE)])
    detail = ab.grade_contest(path, 2026, 13, ME)["detail"]
    assert detail["my_avg"] == pytest.approx((29 + 16) / 2)
    assert detail["field_avg"] == pytest.approx((29 + 16 + 14 + 16) / 4)
    assert detail["my_avg"] - detail["field_avg"] == pytest.approx(detail["proj_edge"] + detail["result_edge"])
    first, second = detail["lineups"]
    assert (first["number"], first["points"], first["proj"], first["beat"]) == (1, 29.0, 15.0, 1.0)
    assert first["sim_roi"] == pytest.approx(-1.0)           # 15 sim points never cashes
    assert second["dupes"] == 1                               # someone else entered MIDDLE
    players = {p["name"]: p for p in detail["players"]}
    cee = players["Cee Three"]                                # mine 1/2, field 1/4
    assert (cee["mine"], cee["own"], cee["leverage"]) == (0.5, 0.25, 0.25)
    assert cee["flag"] == "hit"                               # overweight and far over projection
    assert players["Bee Two"]["flag"] == "good_fade"          # skipped him and he busted
    assert [s["id"] for s in first["slots"]] == [cee["id"], players["Dee Four"]["id"]]


@pytest.mark.parametrize("pct,leverage,expected", [
    (0.9, 0.2, "hit"), (0.9, -0.2, "missed"), (0.1, 0.2, "miss"), (0.1, -0.2, "good_fade"),
    (0.5, 0.2, None), (0.9, 0.01, None), (None, 0.5, None),
])
def test_play_flags(pct, leverage, expected):
    assert ab._flag(pct, leverage) == expected


def test_week_lists_every_contest_including_battle_royale(tmp_path):
    field = [("tester (1/2)", 1, BEST), ("a", 2, MIDDLE)]
    write_contest(tmp_path, field)
    write_contest(tmp_path, field, stem="BR_fake_1_20max", payouts=False)
    contests = ab.load_week(13)["contests"]
    assert [c["format"] for c in contests] == ["classic", "battle_royale"]
    assert contests[1]["winnings"] is None and contests[1]["my_avg"] is None
    json.dumps(contests, allow_nan=False)
    assert ab.load_week(14)["contests"] == []
