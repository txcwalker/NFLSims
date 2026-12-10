"""Bankroll charts: the numbers behind the luck range, the ROI groups, the
finish spread and the player-range check. Every name and amount is made up."""
import json

import numpy as np
import pytest

from src.api import actual_bankroll as ab
from src.api import actual_bankroll_charts as charts
from src.api.lineup_stats import compute_lineup_field_stats_batch
# `temp_store` points the account at a temp folder with a fake sim (30/20/10/5).
from tests.test_actual_bankroll import BEST, MIDDLE, WORST, temp_store, write_contest  # noqa: F401

TIERS = [{"rank_start": 1, "rank_end": 1, "payout": 10.0}, {"rank_start": 2, "rank_end": 2, "payout": 4.0}]


def test_payout_per_iteration_follows_each_simulated_finish():
    field = np.array([[40.0, 10.0], [30.0, 10.0], [20.0, 10.0]]).reshape(3, 2)
    own = [1, 2]
    _, payouts = compute_lineup_field_stats_batch(
        [field[1], field[2]], field, TIERS, 2.0, 3, 2, own_rows=own, return_payouts=True)
    # Iteration 0: places 2 and 3. Iteration 1: all three tie, splitting $14.
    assert payouts[0].tolist() == pytest.approx([4.0, 14 / 3])
    assert payouts[1].tolist() == pytest.approx([0.0, 14 / 3])


def test_sampled_field_payouts_average_to_the_expected_value():
    rng = np.random.default_rng(1)
    field = rng.normal(100, 20, (400, 4000))
    mine = rng.normal(110, 20, 4000)
    tiers = [{"rank_start": 1, "rank_end": 100, "payout": 8.0},
             {"rank_start": 101, "rank_end": 1000, "payout": 3.0}]
    (stats,), payouts = compute_lineup_field_stats_batch(
        [mine], field, tiers, 2.0, 5000, 1000, return_payouts=True, draw_seed=7)
    assert payouts[0].mean() == pytest.approx(2.0 * (1 + stats["ev_pct"] / 100), rel=0.05)


def test_charts_for_one_contest(tmp_path):
    write_contest(tmp_path, [("tester (1/2)", 1, BEST), ("a", 2, MIDDLE), ("tester (2/2)", 3, WORST)])
    data = charts.load_charts()
    # Sim: my lineups finish 1st ($10) and 3rd ($0) every time, on $4 of fees.
    (point,) = data["timeline"]
    assert point["cum_exp"] == pytest.approx(6.0)
    assert (point["low"], point["median"], point["high"]) == (6.0, 6.0, 6.0)
    # Actual, from the places in the file: 1st ($10) and 3rd ($0).
    assert point["cum_net"] == pytest.approx(6.0)
    assert data["luck"]["beat"] == 0.5          # exactly the only simulated result
    assert data["groups"]["format"] == [
        {"label": "Classic", "n": 2, "cost": 4.0, "roi": 1.5, "exp_roi": 1.5}]
    assert data["groups"]["buy_in"][0]["label"] == "$2"
    assert data["finishes"]["n"] == 2
    assert sum(data["finishes"]["actual"]) == pytest.approx(1)
    assert sum(data["finishes"]["expected"]) == pytest.approx(1)
    assert data["ranges"]["n"] > 0 and sum(data["ranges"]["shares"]) == pytest.approx(1)
    json.dumps(data, allow_nan=False)


def test_charts_follow_the_week_and_format_selection(tmp_path):
    field = [("tester", 1, BEST), ("a", 2, WORST)]
    write_contest(tmp_path, field, week=13)
    write_contest(tmp_path, field, week=14)
    write_contest(tmp_path, field, stem="BR_fake_1_20max", payouts=False)
    everything = charts.load_charts()
    assert [p["week"] for p in everything["timeline"]] == [13, 14]
    assert everything["timeline"][-1]["cum_net"] == pytest.approx(16.0)  # +8 each week
    assert [p["week"] for p in charts.load_charts("all", [14])["timeline"]] == [14]
    empty = charts.load_charts("showdown")
    assert empty["timeline"] == [] and empty["finishes"] is None and empty["luck"] is None


def test_lost_sim_file_is_rebuilt(tmp_path):
    write_contest(tmp_path, [("tester", 1, BEST), ("a", 2, WORST)])
    charts.load_charts()
    (saved,) = (tmp_path / "actual" / "sim_won").iterdir()
    saved.unlink()
    assert charts.load_charts()["timeline"][0]["week"] == 13 and saved.exists()


def test_player_is_counted_once_a_week_across_contests(tmp_path):
    field = [("tester", 1, BEST), ("a", 2, WORST)]
    write_contest(tmp_path, field)
    one = charts.load_charts()["ranges"]["n"]
    write_contest(tmp_path, field, slate="classic_short")
    assert charts.load_charts()["ranges"]["n"] == one
