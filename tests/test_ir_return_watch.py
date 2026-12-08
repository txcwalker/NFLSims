"""IR return watch rules. Headlines are paraphrases of the DK/RotoWire wording seen
on 2026-11-24, including the negated and future-tense traps. Pure functions only."""
import pytest

from src.data_pipeline.ir_return_watch import build_watch, eligible_week, reserve_stint, scan_news


def _b(date, text):
    return {"date": f"{date}T12:00:00.0000000Z", "summary": text}


@pytest.mark.parametrize("text,signal", [
    ("The Browns designated Smith (hip) for return from injured reserve Tuesday.", "window"),
    ("The Broncos opened Smith's (lower body) 21-day practice window Wednesday.", "window"),
    ("Smith (foot) was listed as a full participant in Tuesday's walkthrough practice.", "window"),
    ("Smith (thumb) was downgraded to out for Monday's game.", "window"),
    ("The Cardinals activated Smith (foot) from injured reserve Saturday.", "activated"),
    ("Smith (knee) was reinstated from injured reserve Saturday.", "activated"),
    ("Smith could be reinstated from injured reserve when first eligible.", None),
    ("Smith (foot) is not expected to be activated from injured reserve for Sunday.", None),
    ("The Dolphins hope Smith will return but haven't ruled out season-ending surgery.", None),
    ("Smith won't be activated from injured reserve this season.", "season"),
    ("Coach said Smith (ankle) is out for the rest of the season.", "season"),
    ("Coach said Smith may be cleared to return to practice later in the week.", None),
    ("Coach said Smith (hamstring) isn't expected to practice this weekend.", None),
])
def test_headline_signals(text, signal):
    assert scan_news([_b("2026-11-23", text)])["signal"] == signal


def test_news_before_the_ir_placement_is_ignored():
    blurbs = [_b("2026-11-21", "The Titans placed Smith (knee) on injured reserve Saturday."),
              _b("2026-11-19", "Smith (knee) was limited in practice Thursday.")]
    assert scan_news(blurbs)["signal"] is None


def test_newest_signal_wins():
    blurbs = [_b("2026-11-10", "The team opened Smith's 21-day practice window."),
              _b("2026-11-23", "Smith won't be activated from injured reserve this season.")]
    assert scan_news(blurbs)["signal"] == "season"


def test_stint_and_eligibility_skip_the_bye():
    codes = [(7, "ACT", "A01"), (8, "RES", "R01"), (9, "RES", "R01"), (11, "RES", "R48")]
    assert reserve_stint(codes) == (8, 11)
    assert reserve_stint([(7, "RES", "R48"), (8, "RES", "R48")]) == (7, None)
    team_weeks = [w for w in range(1, 19) if w != 10]       # week 10 bye
    assert eligible_week(8, team_weeks) == 13               # misses 8, 9, 11, 12
    assert eligible_week(16, team_weeks) is None


def test_build_watch_states_and_deadline():
    weeks = range(1, 19)
    waiting = build_watch([], [(10, "RES", "R01"), (11, "RES", "R01")], weeks, 12)
    assert (waiting["state"], waiting["games_missed"], waiting["eligible_week"]) == ("waiting", 2, 14)
    assert build_watch([], [(5, "RES", "R01")], weeks, 12)["state"] == "eligible"
    just_placed = build_watch([], [(11, "ACT", "A01")], weeks, 12)
    assert (just_placed["state"], just_placed["eligible_week"]) == ("waiting", 16)
    opened = build_watch([_b("2026-11-24", "The Browns designated Smith for return from injured reserve.")],
                         [(5, "RES", "R01")], weeks, 12)
    assert (opened["state"], opened["window_deadline"]) == ("window", "2026-12-15")
    assert build_watch([], [], weeks, 12)["eligible_week"] is None
