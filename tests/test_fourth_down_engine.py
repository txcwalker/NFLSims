"""
Tests for the 4th-down decision engine (src/live/decision_engine.py) and the ESPN game-context
annotator (src/live/espn_adapter.annotate_game_context).

Added 2026-11-07 with the 4th-down audit (docs/audit/fourth_down_audit/README.md). Each test pins
a behaviour that was a real bug or a deliberate policy:

  * 0 timeouts must stay 0 (old `x or 3` turned them into 3)
  * suppressed options are None, never 0
  * goal-to-go: distance can never exceed the yards to the end zone after a play
  * missed FG hands the opponent the ball 7 yards behind the line (or their own 20)
  * receive_2h_ko: ignored in the 2nd half, flipped on a possession change in the 1st
  * ESPN score/timeout context is read PRE-snap, with alias abbreviations (HST = HOU)

The ESPN fixtures are small hand-built dicts shaped like the real feed (not a saved payload; no
real payload is kept in the repo). Run: python -m pytest tests/test_fourth_down_engine.py -v
"""
import os
import sys

import numpy as np

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from src.live import decision_engine as de
from src.live.espn_adapter import annotate_game_context


def _state(**kw):
    s = {
        "down": 4, "yardline_100": 45, "ydstogo": 4, "game_seconds_remaining": 600,
        "score_differential": 0, "posteam_timeouts_remaining": 3, "defteam_timeouts_remaining": 3,
        "receive_2h_ko": 0.0,
    }
    s.update(kw)
    return s


# ---------------------------------------------------------------- engine helpers

def test_zero_timeouts_are_honoured():
    b = de._base_state(_state(posteam_timeouts_remaining=0, defteam_timeouts_remaining=0))
    assert b["posteam_timeouts_remaining"] == 0 and b["defteam_timeouts_remaining"] == 0


def test_missing_timeouts_default_to_three():
    s = _state()
    s.pop("posteam_timeouts_remaining")
    s["defteam_timeouts_remaining"] = None
    b = de._base_state(s)
    assert b["posteam_timeouts_remaining"] == 3 and b["defteam_timeouts_remaining"] == 3


def test_flip_negates_score_and_swaps_timeouts():
    b = de._base_state(_state(score_differential=-4, posteam_timeouts_remaining=1, defteam_timeouts_remaining=2))
    f = de._flip(b)
    assert f["score_differential"] == 4
    assert (f["posteam_timeouts_remaining"], f["defteam_timeouts_remaining"]) == (2, 1)


def test_receive_2h_ko_flips_in_first_half_and_zeroes_in_second():
    first = de._base_state(_state(game_seconds_remaining=2400, receive_2h_ko=1.0))
    assert de._flip(first)["receive_2h_ko"] == 0.0
    second = de._base_state(_state(game_seconds_remaining=1200, receive_2h_ko=1.0))
    assert second["receive_2h_ko"] == 0.0           # forced to 0 once the 2nd half has started
    unknown = de._base_state(_state(game_seconds_remaining=2400, receive_2h_ko=None))
    assert de._flip(unknown)["receive_2h_ko"] is None


def test_goal_to_go_cap():
    base = de._base_state(_state())
    assert de._next_state(base, flip=False, yardline_100=6, seconds=8)["ydstogo"] == 6.0
    assert de._next_state(base, flip=False, yardline_100=1, seconds=8)["ydstogo"] == 1.0
    assert de._next_state(base, flip=False, yardline_100=35, seconds=8)["ydstogo"] == 10.0
    assert de._next_state(base, flip=False, yardline_100=35, seconds=8)["down"] == 1


def test_next_state_clock_never_negative():
    base = de._base_state(_state(game_seconds_remaining=3))
    assert de._next_state(base, flip=True, yardline_100=70, seconds=10)["game_seconds_remaining"] == 0.0


def test_dist_key_buckets():
    assert [de._dist_key(x) for x in (1, 5, 6, 7, 8, 10, 11, 25)] == ["1", "5", "6-7", "6-7", "8-10", "8-10", "11+", "11+"]


# ---------------------------------------------------------------- engine outputs

def test_punt_suppressed_inside_threshold_returns_none():
    r = de.evaluate_fourth_down(_state(yardline_100=int(de.NO_PUNT_INSIDE)))
    assert r["punt_suppressed"] is True and r["punt_wp"] is None and r["delta_punt"] is None
    assert r["recommendation"]["action"] in ("go", "fg")


def test_punt_modeled_just_outside_threshold():
    r = de.evaluate_fourth_down(_state(yardline_100=int(de.NO_PUNT_INSIDE) + 1))
    assert r["punt_suppressed"] is False and 0.0 < r["punt_wp"] < 1.0


def test_fg_suppressed_beyond_max_distance_returns_none():
    # kick distance = yardline_100 + 17, so yl 49 -> 66 yards (suppressed), yl 48 -> 65 (modeled)
    over = de.evaluate_fourth_down(_state(yardline_100=int(de.NO_FG_MAXDIST) - 16))
    assert over["fg_suppressed"] is True and over["field_goal_ev"] is None and over["fg_prob"] is not None
    at = de.evaluate_fourth_down(_state(yardline_100=int(de.NO_FG_MAXDIST) - 17))
    assert at["fg_suppressed"] is False and 0.0 < at["field_goal_ev"] < 1.0


def test_probabilities_in_range_and_ev_is_a_mixture():
    r = de.evaluate_fourth_down(_state(yardline_100=30, ydstogo=3))
    for k in ("base_wp", "field_goal_ev", "go_for_it_ev", "go_for_it_success_wp", "go_for_it_failure_wp", "fd_prob", "fg_prob"):
        assert 0.0 <= r[k] <= 1.0, k
    expected = r["fd_prob"] * r["go_for_it_success_wp"] + (1 - r["fd_prob"]) * r["go_for_it_failure_wp"]
    assert abs(r["go_for_it_ev"] - expected) < 1e-9
    assert r["go_for_it_success_wp"] > r["go_for_it_failure_wp"]


def test_go_td_prob_high_at_the_goal_line_and_zero_far_out():
    near = de.evaluate_fourth_down(_state(yardline_100=1, ydstogo=1))
    far = de.evaluate_fourth_down(_state(yardline_100=60, ydstogo=3))
    assert near["go_td_prob"] == 1.0
    assert far["go_td_prob"] == 0.0


def test_unknown_rk_is_the_average_of_both():
    base = _state(game_seconds_remaining=2400, yardline_100=70, ydstogo=8)
    both = [de.evaluate_fourth_down({**base, "receive_2h_ko": v})["base_wp"] for v in (0.0, 1.0)]
    unknown = de.evaluate_fourth_down({**base, "receive_2h_ko": None})["base_wp"]
    assert abs(unknown - np.mean(both)) < 1e-9
    assert both[1] != both[0]       # the flag actually moves the model


def test_rk_ignored_in_second_half():
    base = _state(game_seconds_remaining=1200, yardline_100=70, ydstogo=8)
    a = de.evaluate_fourth_down({**base, "receive_2h_ko": 0.0})
    b = de.evaluate_fourth_down({**base, "receive_2h_ko": 1.0})
    assert a["base_wp"] == b["base_wp"] and a["go_for_it_ev"] == b["go_for_it_ev"]


def test_timeouts_change_the_late_game_answer():
    # trailing late: having timeouts vs not must matter for at least one option (was constant 3/3)
    st = _state(game_seconds_remaining=150, score_differential=-3, yardline_100=40, ydstogo=4)
    with_to = de.evaluate_fourth_down({**st, "posteam_timeouts_remaining": 3})
    no_to = de.evaluate_fourth_down({**st, "posteam_timeouts_remaining": 0})
    assert with_to["go_for_it_ev"] != no_to["go_for_it_ev"]


def test_missed_fg_spot_is_seven_yards_behind_line_or_own_20(monkeypatch):
    """Capture the states sent to the WP model and check the fg_miss receiver yardline."""
    seen = {}
    real = de._wp_many

    def spy(states):
        seen["states"] = states
        return real(states)

    monkeypatch.setattr(de, "_wp_many", spy)
    de.evaluate_fourth_down(_state(yardline_100=30, ydstogo=3))
    # the fg_miss state is the one after fg_make; find it by (flip, 1st down) with yardline = 100-(30+7) = 63
    assert any(abs(s["yardline_100"] - 63.0) < 1e-9 for s in seen["states"])
    de.evaluate_fourth_down(_state(yardline_100=10, ydstogo=3))
    # inside the 20-ish: 100-(10+7)=83 -> capped at the opponent's own 20 (yardline_100 = 80)
    assert any(abs(s["yardline_100"] - 80.0) < 1e-9 for s in seen["states"])


def test_conversion_gain_table_shape():
    buckets = de._GAINS["buckets"]
    assert set(buckets) == {"1", "2", "3", "4", "5", "6-7", "8-10", "11+"}
    for name, entry in buckets.items():
        assert len(entry["open"]) == 20 and min(entry["open"]) >= 0, name
        assert entry["fail_gain_mean"] >= 0


# ---------------------------------------------------------------- ESPN context

def _play(text, ptype, period, hs, as_, seq):
    return {"text": text, "type": {"text": ptype}, "period": {"number": period},
            "homeScore": hs, "awayScore": as_, "sequenceNumber": str(seq)}


def test_context_score_is_pre_play_and_timeouts_use_aliases():
    plays = [
        _play("Brandon Aubrey kicks 65 yards from DAL 35 to end zone, Touchback.", "Kickoff", 1, 0, 0, 1),
        _play("Timeout #1 by HST at 10:00.", "Timeout", 1, 0, 0, 2),
        _play("Ka'imi Fairbairn 40 yard field goal is GOOD.", "Field Goal Good", 1, 3, 0, 3),
        _play("(4th down snap)", "Rush", 1, 3, 0, 4),
    ]
    ctx = annotate_game_context(plays, home_abbr="HOU", away_abbr="DAL")
    assert (ctx[3]["home_score"], ctx[3]["away_score"]) == (3, 0)     # score BEFORE the 4th entry
    assert (ctx[2]["home_score"], ctx[2]["away_score"]) == (0, 0)     # FG entry itself shows pre-FG score
    assert ctx[3]["timeouts_used_home"] == 1 and ctx[3]["timeouts_used_away"] == 0   # HST -> HOU
    assert ctx[3]["opening_kicker"] == "DAL"


def test_context_ignores_bogus_zero_score_on_administrative_entry():
    """LV@SF 2026 wk9: an 'Official Timeout' row carried 0-0 in a 38-17 game; the next snap's
    pre-play score showed 0-0. Scores never decrease, so a lower pair must be ignored."""
    plays = [
        _play("Touchdown", "Passing Touchdown", 4, 38, 17, 1),
        _play("Official Timeout at 03:57.", "Official Timeout", 4, 0, 0, 2),
        _play("(Shotgun) pass intended for T.Tucker INTERCEPTED", "Pass Interception Return", 4, 38, 17, 3),
    ]
    ctx = annotate_game_context(plays, home_abbr="SF", away_abbr="LV")
    assert (ctx[2]["home_score"], ctx[2]["away_score"]) == (38, 17)


def test_context_timeouts_reset_each_half():
    plays = [
        _play("Timeout #1 by DAL at 05:00.", "Timeout", 2, 0, 0, 1),
        _play("next play", "Rush", 2, 0, 0, 2),
        _play("next play", "Rush", 3, 0, 0, 3),
    ]
    ctx = annotate_game_context(plays, home_abbr="HOU", away_abbr="DAL")
    assert ctx[1]["timeouts_used_away"] == 1
    assert ctx[2]["timeouts_used_away"] == 0       # new half


def test_context_official_timeout_is_not_charged():
    plays = [
        _play("Official TV timeout.", "Official Timeout", 1, 0, 0, 1),
        _play("next play", "Rush", 1, 0, 0, 2),
    ]
    ctx = annotate_game_context(plays, home_abbr="HOU", away_abbr="DAL")
    assert ctx[1]["timeouts_used_home"] == 0 and ctx[1]["timeouts_used_away"] == 0


def test_context_sorts_by_sequence_number():
    from src.live.espn_adapter import _sort_plays_chronologically
    plays = [_play("b", "Rush", 1, 0, 0, 2), _play("a", "Rush", 1, 0, 0, 1)]
    assert [p["text"] for p in _sort_plays_chronologically(plays)] == ["a", "b"]


# ---------------------------------------------------------------- verdict bands + break-even (2026-11-09)

def test_grade_clear_best():
    g = de.grade_options({"go": 0.50, "punt": 0.44, "fg": None})
    assert g["go"] == {"regret": 0.0, "grade": "best"}
    assert g["punt"]["grade"] == "wrong" and abs(g["punt"]["regret"] - 6.0) < 1e-6   # 6 pts > the 5-pt acceptable band
    assert "fg" not in g


def test_grade_toss_up_marks_every_option_inside_band():
    g = de.grade_options({"go": 0.500, "punt": 0.490, "fg": 0.470})
    assert g["go"]["grade"] == "toss_up" and g["punt"]["grade"] == "toss_up"
    assert g["fg"]["grade"] == "acceptable"          # 3 pts behind: not a tie, but defensible


def test_grade_95_to_90_is_acceptable_and_big_gap_is_wrong():
    g = de.grade_options({"go": 0.95, "punt": 0.90})
    assert g["go"]["grade"] == "best" and g["punt"]["grade"] == "acceptable"
    g2 = de.grade_options({"go": 0.60, "punt": 0.50})
    assert g2["punt"]["grade"] == "wrong"


def test_grade_exact_tie_is_toss_up():
    g = de.grade_options({"go": 0.4, "punt": 0.4})
    assert g["go"]["grade"] == g["punt"]["grade"] == "toss_up"


def test_grade_single_option_is_best():
    assert de.grade_options({"go": 0.3, "punt": None, "fg": None})["go"]["grade"] == "best"
    assert de.grade_options({"go": None}) == {}


def test_break_even_makes_go_equal_the_alternative():
    s, f, alt = 0.58, 0.35, 0.464
    be = de.break_even(s, f, alt, fd_prob=0.5)
    p = be["break_even"]
    assert abs(p * s + (1 - p) * f - alt) < 1e-9
    assert be["band_low"] < p < be["band_high"]
    assert abs(be["cushion_pts"] - (0.5 - p) * 100) < 1e-9


def test_break_even_none_without_alternative():
    assert de.break_even(0.6, 0.3, None, 0.5) is None
    assert de.break_even(0.4, 0.4, 0.45, 0.5) is None     # success no better than failure


def test_evaluate_returns_grades_and_break_even_consistent_with_ev():
    r = de.evaluate_fourth_down(_state(yardline_100=70, ydstogo=5, game_seconds_remaining=1350, receive_2h_ko=0.0))
    assert set(r["grades"]) == {"go", "punt"}          # FG not modeled from 87 yds
    assert sum(1 for g in r["grades"].values() if g["grade"] in ("best", "toss_up")) >= 1
    be = r["break_even"]
    alt = r["punt_wp"]
    s, f = r["go_for_it_success_wp"], r["go_for_it_failure_wp"]
    assert abs(be["break_even"] * s + (1 - be["break_even"]) * f - alt) < 1e-9
    # Go is ahead of the punt exactly when the model's conversion rate clears the break-even
    assert (r["go_for_it_ev"] > alt) == (be["cushion_pts"] > 0)


def test_infer_called_action_covers_rushes():
    from src.live.espn_adapter import infer_called_action
    assert infer_called_action("Rush") == "go"
    assert infer_called_action("Rushing Touchdown") == "go"
    assert infer_called_action("Pass Incompletion") == "go"
    assert infer_called_action("Punt") == "punt"
    assert infer_called_action("Field Goal Good") == "fg"
    assert infer_called_action("Two-Minute Warning") is None
