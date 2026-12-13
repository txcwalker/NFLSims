"""Post Mortem player leaderboard + season history (src/api/player_leaderboard.py).

All data here is made up: a six-entry contest with a tie, and a second
"millionaire" contest, written into a temp archive."""
import json
import os

import numpy as np
import pytest

from src.api import player_leaderboard as pl

HEADER = "Rank,EntryId,EntryName,TimeRemaining,Points,Lineup\n"


def _write_contest(folder, stem, rows, tiers, name_stem, fee, max_entries, extra_contests=()):
    """rows: [(rank, entry name)]; tiers: [(start, end, payout)]."""
    os.makedirs(folder, exist_ok=True)
    with open(os.path.join(folder, stem + ".csv"), "w", encoding="utf-8") as f:
        f.write(HEADER)
        for i, (rank, name) in enumerate(rows):
            f.write(f"{rank},{1000 + i},{name},0,{100 - rank},lineup\n")
    path = os.path.join(folder, "payouts.json")
    saved = json.load(open(path))["contests"] if os.path.exists(path) else []
    saved.append({"contest_id": len(saved) + 1, "name": name_stem, "stem": stem, "entry_fee": fee,
                  "prize_pool": sum((e - s + 1) * p for s, e, p in tiers), "max_entries": max_entries,
                  "tiers": [{"rank_start": s, "rank_end": e, "payout": p} for s, e, p in tiers]})
    with open(path, "w", encoding="utf-8") as f:
        json.dump({"contests": saved}, f)


@pytest.fixture()
def archive(tmp_path, monkeypatch):
    root = tmp_path / "dfs_ownership"
    folder = str(root / "2026" / "week_01" / "main_slate")
    # Ranks 2 and 2 tie for places 2-3: (50 + 25) / 2 each.
    six = [(1, "alice (1/2)"), (2, "bob"), (2, "carol"), (4, "alice (2/2)"), (5, "dave"), (6, "erin")]
    _write_contest(folder, "spy_10_2max", six, [(1, 1, 100.0), (2, 2, 50.0), (3, 3, 25.0)], "spy", 10.0, 2)
    # A Millionaire-style contest where dave takes the huge prize.
    mm = [(1, "dave"), (2, "alice"), (3, "bob"), (4, "carol"), (5, "erin"), (6, "frank")]
    _write_contest(folder, "millionaire_5_1max", mm, [(1, 1, 1000.0), (2, 2, 5.0)], "millionaire", 5.0, 1)
    monkeypatch.setattr(pl, "_ARCHIVE", str(root))
    monkeypatch.setattr(pl, "_LB_DIR", str(tmp_path / "pm" / "leaderboard"))
    monkeypatch.setattr(pl, "_TRACKED", str(tmp_path / "pm" / "tracked.json"))
    pl._MEM.update(stamp=None, season=None, table=None, contests=None)
    pl._PAYOUT_VECTORS.clear()
    pl._scan_all(2026)  # synchronously, so no background thread starts later
    assert pl._SCAN["state"] == "done", pl._SCAN
    return root


def test_ties_split_the_pooled_prizes():
    tiers = [{"rank_start": 1, "rank_end": 1, "payout": 100.0}, {"rank_start": 2, "rank_end": 2, "payout": 50.0},
             {"rank_start": 3, "rank_end": 3, "payout": 25.0}]
    got = pl.entry_winnings(np.array([1, 2, 2, 4, 5, 6]), tiers)
    assert got.tolist() == [100.0, 37.5, 37.5, 0.0, 0.0, 0.0]
    assert got.sum() == 175.0  # the whole prize pool is paid out, nothing created


def test_scan_totals_per_user_and_multi_entry_names(archive):
    contests, table = pl._frames(2026)
    spy = contests[contests["stem"] == "spy_10_2max"].iloc[0]
    rows = table[table["c"] == spy["c"]].set_index("user")
    assert rows.loc["alice", "n"] == 2 and rows.loc["alice", "won"] == 100.0 and rows.loc["alice", "best"] == 100.0
    assert rows.loc["alice", "n_cash"] == 1 and rows.loc["alice", "best_place"] == 1
    assert rows.loc["bob", "won"] == 37.5 and rows.loc["erin", "won"] == 0.0
    assert spy["has_payout"] and spy["final"] and spy["field"] == 6


def test_money_needs_a_payout_table(archive):
    folder = str(archive / "2026" / "week_02" / "main_slate")
    os.makedirs(folder)
    with open(os.path.join(folder, "huddle_5_1max.csv"), "w", encoding="utf-8") as f:
        f.write(HEADER + "1,1,alice,0,90,x\n2,2,bob,0,80,x\n")
    pl._scan_all(2026)
    contests, _table = pl._frames(2026)
    assert int(contests["has_payout"].sum()) == 2  # the new contest has none
    kept = pl.select_contests(contests)
    assert "huddle_5_1max" not in set(kept["stem"])


def test_leaderboard_net_roi_and_filters(archive):
    got = pl.leaderboard(min_contests=1, min_spent=0, limit=50)
    rows = {r["user"]: r for r in got["rows"]}
    # alice: 2 entries at $10 + 1 at $5 = $25 spent; won 100 + 5.
    assert rows["alice"]["spent"] == 25.0 and rows["alice"]["won"] == 105.0 and rows["alice"]["net"] == 80.0
    assert rows["alice"]["entries"] == 3 and rows["alice"]["weeks_profit"] == 1
    assert got["rows"][0]["user"] == "dave"  # $1000 prize: best net

    no_mm = pl.leaderboard(min_contests=1, min_spent=0, exclude_millionaire=True)
    assert "frank" not in {r["user"] for r in no_mm["rows"]}  # only played the Millionaire
    # Without the Millionaire alice has only the two $10 spy entries: $100 won on $20.
    assert no_mm["rows"][0]["user"] == "alice" and no_mm["rows"][0]["net"] == 80.0
    assert {r["user"]: r["spent"] for r in no_mm["rows"]}["alice"] == 20.0

    dropped = pl.leaderboard(min_contests=1, min_spent=0, drop_best=True)
    d = {r["user"]: r for r in dropped["rows"]}
    assert d["dave"]["won_counted"] == 0.0 and d["dave"]["net"] == -15.0  # the $1000 ignored
    assert d["alice"]["won_counted"] == 5.0  # her $100 ignored, the $5 stays

    strict = pl.leaderboard(min_contests=2, min_spent=0)
    assert {r["user"] for r in strict["rows"]} == {"alice", "bob", "carol", "dave", "erin"}  # frank played once
    assert pl.leaderboard(min_contests=1, min_spent=0, query="ali")["rows"][0]["user"] == "alice"


def test_random_entry_draws_average_to_the_field_average(archive):
    contests, _table = pl._frames(2026)
    spy = contests[contests["stem"] == "spy_10_2max"].iloc[0]
    draws, weeks, biggest = pl.random_entry_draws([(1, spy, 2)], 6000, "x")
    assert weeks == [1]
    assert draws.sum(axis=1).mean() == pytest.approx(2 * 175.0 / 6, rel=0.05)  # prize pool / field, per entry
    assert (biggest <= 100.0).all() and biggest.max() == 100.0


def test_luck_percentile_is_high_for_a_huge_win(archive):
    got = pl.leaderboard(min_contests=1, min_spent=0)
    rows = {r["user"]: r for r in got["rows"]}
    assert rows["dave"]["luck_pct"] > 0.8  # won the only big prize
    assert 0.0 <= rows["erin"]["luck_pct"] <= 1.0
    assert pl.verdict(0.995) == "Top of the luck range" and pl.verdict(0.5) == "About average"


def test_player_history_weeks_contests_and_band(archive):
    h = pl.player_history("Alice")
    assert h["found"] and h["label"] == "alice"
    assert h["weeks"][0]["week"] == 1 and h["weeks"][0]["spent"] == 25.0 and h["weeks"][0]["net"] == 80.0
    assert {c["stem"] for c in h["contests"]} == {"spy_10_2max", "millionaire_5_1max"}
    assert h["summary"]["best_cash"] == 100.0 and h["summary"]["net_without_best"] == -20.0
    assert h["band"]["weeks"] == [1] and h["band"]["p10"][0] <= h["band"]["p50"][0] <= h["band"]["p90"][0]
    only_spy = pl.player_history("alice", exclude_millionaire=True)
    assert [c["stem"] for c in only_spy["contests"]] == ["spy_10_2max"]
    assert pl.player_history("nobody")["found"] is False


def test_tracking_a_player_is_saved_and_deduplicated(archive):
    assert pl.tracked_extra() == []
    pl.set_tracked("Bob", True)
    pl.set_tracked("bob", True)
    assert pl.tracked_extra() == ["bob"]
    assert pl.set_tracked("BOB", False) == []


def test_unchanged_files_are_not_read_again(archive):
    assert pl.pending(2026) == []
    path = os.path.join(str(archive), "2026", "week_01", "main_slate", "spy_10_2max.csv")
    os.utime(path, (os.path.getmtime(path) + 5, os.path.getmtime(path) + 5))
    assert [os.path.basename(p) for p in pl.pending(2026)] == ["spy_10_2max.csv"]


def test_weekly_beat_t_needs_weeks_and_spread():
    assert pl.weekly_beat_t([0.6, 0.6]) is None            # two weeks: too few
    assert pl.weekly_beat_t([0.6, 0.6, 0.6]) is None       # no spread: no standard error
    steady = pl.weekly_beat_t([0.58, 0.62, 0.60, 0.59, 0.61])
    noisy = pl.weekly_beat_t([0.9, 0.2, 0.8, 0.3, 0.8])    # same ballpark mean, huge spread
    assert steady > 5 and abs(noisy) < 1.5


def test_read_separates_lucky_from_good():
    # Won big but scoring at the field's level: lucky.
    assert pl.read(0.999, 50_000, 0.50, 0.3, 10) == "Likely lucky"
    # Won big and scores well every week: good.
    assert pl.read(0.999, 50_000, 0.60, 4.0, 10) == "Playing well"
    # Scores well but the money has not come: results behind.
    assert pl.read(0.40, -2_000, 0.58, 3.0, 10) == "Playing well, results behind"
    # Loses money with no scoring edge.
    assert pl.read(0.10, -2_000, 0.49, 0.1, 10) == "No edge showing"
    assert pl.read(0.999, 50_000, 0.60, 4.0, 3) == "Too few weeks"
    assert pl.read(None, None, None, None, 10) == "Too few weeks"


def test_leaderboard_rows_carry_the_read(archive):
    got = pl.leaderboard(min_contests=1, min_spent=0)
    assert all("read" in r and "beat_t" in r for r in got["rows"])
    assert pl.player_history("alice")["summary"]["read"] == "Too few weeks"  # one week of data


def test_history_is_plain_json(archive):
    """FastAPI cannot encode numpy numbers: the whole payload must dump as is."""
    json.dumps(pl.player_history("alice"))
    json.dumps(pl.leaderboard(min_contests=1, min_spent=0))
