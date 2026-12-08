"""Tests for the DraftKings injury report: classifier rules + scraper plumbing.

Real data: tests/fixtures/dk_robinson_news.json is Brian Robinson Jr.'s actual
RotoWire blurb history as DraftKings served it on 2026-11-05 (hamstring: out
Wk 7-8, limited Wed/Thu before the Wk 9 Madrid game). The same fixture is
replayed "as of" different moments to check each rule against what really
happened. No network is used anywhere here.
"""

import json
import os
import re
from datetime import datetime, timedelta, timezone

import pytest

from src.scrapers import dk_injury_report as rep
from src.scrapers.dk_injury_classifier import (
    IN, OUT, Q_IN, Q_OUT, REVIEW, S_DNP, S_DOUBTFUL, S_FULL, S_LIMITED, S_OUT, S_PLAY,
    S_QUESTIONABLE, classify_headline, classify_player, parse_blurb_date,
)

FIXTURE = os.path.join(os.path.dirname(__file__), "fixtures", "dk_robinson_news.json")


def _utc(y, m, d, h=0, mi=0):
    return datetime(y, m, d, h, mi, tzinfo=timezone.utc)


@pytest.fixture(scope="module")
def robinson():
    with open(FIXTURE, encoding="utf-8") as f:
        return json.load(f)


def _as_of(blurbs, when):
    """Only the blurbs that existed at `when` -- replays the past."""
    return [b for b in blurbs if parse_blurb_date(b["date"]) <= when]


# ---- headline states -----------------------------------------------------------------

@pytest.mark.parametrize("headline,expected", [
    ("Robinson (hamstring) was a limited participant in Thursday's practice, X reports.", S_LIMITED),
    ("Robinson (hamstring) has been ruled out for Sunday's game at Tampa Bay.", S_OUT),
    ("Robinson (hamstring) remained sidelined for Friday's practice.", S_DNP),
    ("Robinson (hamstring) did not practice Thursday for the second day in a row.", S_DNP),
    ("Robinson (hamstring) officially didn't practice Wednesday.", S_DNP),
    ("Robinson (hamstring) wasn't spotted during the open portion of Wednesday's practice.", S_DNP),
    ("Smith (ankle) was a full participant in Friday's practice.", S_FULL),
    ("Smith (ankle) is listed as doubtful for Sunday.", S_DOUBTFUL),
    ("Smith (ankle) is expected to play Sunday.", S_PLAY),
    ("Smith (ankle) is questionable for Sunday.", S_QUESTIONABLE),
    ("Robinson rushed once for one yard during Sunday's 31-23 loss.", None),
    # The earliest phrase wins: the headline states the CURRENT fact first.
    ("Smith (knee) was a full participant Friday after being limited Wednesday.", S_FULL),
    ("Smith (knee) was limited Thursday after sitting out Wednesday.", S_LIMITED),
])
def test_headline_states(headline, expected):
    assert classify_headline(headline) == expected


def test_parse_blurb_date_handles_seven_digit_fraction():
    got = parse_blurb_date("2026-11-05T16:27:18.0000000Z")
    assert got == datetime(2026, 11, 5, 16, 27, 18, tzinfo=timezone.utc)
    assert parse_blurb_date("garbage") is None
    assert parse_blurb_date("") is None


# ---- Robinson, replayed through the week ---------------------------------------------

def test_robinson_thursday_limited_is_q_in(robinson):
    now = _utc(2026, 11, 5, 20)
    res = classify_player("Q", robinson, now=now)
    assert res["designation"] == Q_IN
    assert res["label"] == "Questionable - trending In"
    assert res["low_confidence"] is False
    assert "Hamstring" in res["summary"]
    assert "Limited Wed -> Limited Thu" in res["summary"]
    assert "last ruled out Oct 30" in res["summary"]
    assert res["evidence"]["state"] == S_LIMITED
    assert res["evidence"]["date"].startswith("2026-11-05")


def test_robinson_stale_blurb_flags_low_confidence(robinson):
    res = classify_player("Q", robinson, now=_utc(2026, 11, 15))
    assert res["designation"] == Q_IN          # still keyed off the newest blurb
    assert res["low_confidence"] is True
    assert any("days old" in f for f in res["flags"])


def test_robinson_after_friday_report_ruled_out_is_out(robinson):
    when = _utc(2026, 10, 30, 18)
    res = classify_player("OUT", _as_of(robinson, when), now=when)
    assert res["designation"] == OUT
    assert res["low_confidence"] is False


def test_robinson_two_dnps_is_q_out_with_chain(robinson):
    when = _utc(2026, 10, 29, 21)
    res = classify_player("Q", _as_of(robinson, when), now=when)
    assert res["designation"] == Q_OUT
    assert "DNP Wed -> DNP Thu" in res["summary"]


# ---- tag rules -----------------------------------------------------------------------

def test_ir_tag_is_out_without_blurbs():
    res = classify_player("IR", [], now=_utc(2026, 11, 5))
    assert res["designation"] == OUT
    assert res["low_confidence"] is False
    assert "on IR (DK)" in res["summary"]


def test_out_tag_beats_a_positive_blurb_but_flags_it():
    blurbs = [{"date": "2026-11-05T12:00:00.0000000Z",
               "summary": "Smith (ankle) is expected to play Sunday.", "detail": ""}]
    res = classify_player("OUT", blurbs, now=_utc(2026, 11, 5, 18))
    assert res["designation"] == OUT
    assert res["low_confidence"] is True
    assert any("official report" in f for f in res["flags"])


def test_q_tag_without_blurbs_needs_review():
    res = classify_player("Q", [], now=_utc(2026, 11, 5))
    assert res["designation"] == REVIEW
    assert res["low_confidence"] is True
    assert "no news blurbs found" in res["flags"]


def test_doubtful_headline_is_q_out():
    blurbs = [{"date": "2026-11-06T15:00:00.0000000Z",
               "summary": "Smith (hamstring) is listed as doubtful for Sunday.", "detail": ""}]
    assert classify_player("D", blurbs, now=_utc(2026, 11, 6, 20))["designation"] == Q_OUT


def test_full_participant_is_in():
    blurbs = [{"date": "2026-11-06T15:00:00.0000000Z",
               "summary": "Smith (ankle) was a full participant in Friday's practice.", "detail": ""}]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 6, 20))
    assert res["designation"] == IN
    assert res["low_confidence"] is False


# ---- bare "questionable" resolves from the practice chain -----------------------------

def _b(date, summary):
    return {"date": date, "summary": summary, "detail": ""}


def test_bare_questionable_inherits_direction_from_practice():
    for practice, expected in (("was a limited participant in Thursday's practice", Q_IN),
                               ("did not practice Thursday", Q_OUT)):
        blurbs = [
            _b("2026-11-06T20:00:00.0000000Z", "Smith (knee) is questionable for Sunday."),
            _b("2026-11-05T16:00:00.0000000Z", f"Smith (knee) {practice}."),
        ]
        assert classify_player("Q", blurbs, now=_utc(2026, 11, 6, 22))["designation"] == expected


def test_bare_questionable_without_practice_info_needs_review():
    blurbs = [_b("2026-11-06T20:00:00.0000000Z", "Smith (knee) is questionable for Sunday.")]
    assert classify_player("Q", blurbs, now=_utc(2026, 11, 6, 22))["designation"] == REVIEW


def test_unparsed_newest_blurb_falls_back_to_recent_older_one_with_flag():
    blurbs = [
        _b("2026-11-06T20:00:00.0000000Z", "Smith rushed twice for five yards in Sunday's win."),
        _b("2026-11-06T09:00:00.0000000Z", "Smith (knee) was a limited participant in Thursday's practice."),
    ]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 6, 22))
    assert res["designation"] == Q_IN
    assert "newest blurb not classified; used the previous one" in res["flags"]


def test_unparsed_newest_blurb_does_not_reach_back_a_week():
    blurbs = [
        _b("2026-11-12T20:00:00.0000000Z", "Smith rushed twice for five yards in Sunday's win."),
        _b("2026-11-05T09:00:00.0000000Z", "Smith (knee) was a limited participant in Thursday's practice."),
    ]
    assert classify_player("Q", blurbs, now=_utc(2026, 11, 12, 22))["designation"] == REVIEW


# ---- real headlines that the first live run (2026-11-05) got wrong ---------------------

@pytest.mark.parametrize("headline,expected", [
    ("Evans (Achilles) isn't expected to play Sunday against the Raiders, GM John Lynch said.", S_DOUBTFUL),
    ("Knight (concussion) wasn't present for Thursday's practice, X of The Arizona Republic reports.", S_DNP),
    ("McCaffrey (hamstring) will not participate in Wednesday's practice, X reports.", S_DNP),
    ("Evans (Achilles) didn't participate in the portion of Thursday's practice open to the media.", S_DNP),
    ("Wilson (ribs) remained in a yellow non-contact jersey at Thursday's practice, X reports.", S_LIMITED),
    ("Thompson (quadriceps/hamstring) is not expected to practice this week, X reports.", S_DNP),
    ("Tuten (ankle/foot) 'should be' available for Thursday night's game, X reports.", S_PLAY),
    ("Jordan (foot) does not have any injury designation ahead of Sunday's game, X reports.", S_PLAY),
    ("Schoomaker (groin) is inactive for Sunday's game against the Cardinals.", S_OUT),
])
def test_headlines_missed_by_first_live_run(headline, expected):
    assert classify_headline(headline) == expected


# ---- game-week window -----------------------------------------------------------------

def test_window_start_is_monday_midnight_et_of_the_game_week():
    from src.scrapers.dk_injury_classifier import _window_start
    monday_utc = _utc(2026, 11, 2, 5)                     # Mon Nov 2 00:00 EST
    assert _window_start(_utc(2026, 11, 8, 18)) == monday_utc       # Sunday 1pm ET game
    assert _window_start(_utc(2026, 11, 6, 1, 15)) == monday_utc    # Thursday night game
    assert _window_start(_utc(2026, 11, 10, 1, 15)) == monday_utc   # Monday night game, ET Mon Nov 9
    assert _window_start(None) is None


def test_last_weeks_ruled_out_does_not_decide_this_weeks_call():
    """Real shape: Q-tagged player whose newest 'ruled out' blurb is about LAST Sunday's game."""
    blurbs = [_b("2026-11-01T20:44:00.0000000Z", "Saylors (neck) has been ruled out for the rest of Sunday's game against the Vikings.")]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 5, 12), game_start=_utc(2026, 11, 8, 18))
    assert res["designation"] == REVIEW
    assert res["low_confidence"] is True
    assert any("before this game week" in f for f in res["flags"])
    assert "nothing this game week" in res["summary"]


def test_monday_night_report_still_counts_for_sunday_game():
    blurbs = [
        _b("2026-11-03T01:13:00.0000000Z", "Saylors (neck) is not expected to practice Wednesday, X reports."),
        _b("2026-11-01T20:44:00.0000000Z", "Saylors (neck) has been ruled out for the rest of Sunday's game against the Vikings."),
    ]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 5, 12), game_start=_utc(2026, 11, 8, 18))
    assert res["designation"] == Q_OUT
    assert "last ruled out Nov 1" in res["summary"]          # older context still shown


def test_dk_tag_lagging_behind_a_ruled_out_blurb_is_flagged():
    blurbs = [_b("2026-11-05T15:00:00.0000000Z", "Murray (hamstring) has been ruled out for Sunday's game.")]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 5, 20), game_start=_utc(2026, 11, 8, 18))
    assert res["designation"] == OUT
    assert any("DK may lag" in f for f in res["flags"])


def test_non_injury_parenthetical_is_not_reported_as_the_injury():
    blurbs = [_b("2026-11-05T15:00:00.0000000Z", "Lloyd (on two targets) was a limited participant in Thursday's practice.")]
    res = classify_player("Q", blurbs, now=_utc(2026, 11, 5, 20))
    assert res["designation"] == Q_IN
    assert "On two" not in res["summary"]


# ---- scraper plumbing -----------------------------------------------------------------

def test_extract_news_skips_decoys_and_filters_player():
    arr = [{"playerDkId": 7, "date": "2026-11-05T16:27:18.0000000Z", "summary": "a", "detail": "b"},
           {"playerDkId": 8, "date": "2026-11-05T16:27:18.0000000Z", "summary": "other", "detail": ""}]
    html = '<script>{"news":[],"x":{"news":[1,2]},"data":{"news":' + json.dumps(arr) + '}}</script>'
    got = rep.extract_news(html, 7)
    assert [b["summary"] for b in got] == ["a"]


def test_extract_news_distinguishes_empty_from_missing():
    assert rep.extract_news('{"news":[]}', 1) == []
    assert rep.extract_news("<html>layout changed</html>", 1) is None


def test_extract_news_on_real_robinson_page_shape(robinson):
    html = "<html>" + "x" * 5000 + '"news":' + json.dumps(robinson) + "</html>"
    got = rep.extract_news(html, 640926)
    assert len(got) == len(robinson) == 12


def _draftable(name, team, status, pid, slot=512, comp="CIN @ ATL", comp_id=6175645, news="Recent", pos="RB"):
    return {"displayName": name, "teamAbbreviation": team, "status": status, "playerDkId": pid,
            "position": pos, "rosterSlotId": slot, "newsStatus": news,
            "competition": {"competitionId": comp_id, "name": comp, "startTime": "2026-11-08T14:30:00.0000000Z"}}


def test_collect_tagged_players_dedupes_showdown_and_maps_teams(monkeypatch):
    feeds = {
        100: {"draftables": [
            _draftable("Brian Robinson Jr.", "ATL", "Q", 640926, slot=511),
            _draftable("Brian Robinson Jr.", "ATL", "Q", 640926, slot=512),   # CPT/FLEX twin
            _draftable("Healthy Guy", "ATL", "None", 1),
            _draftable("Puka Nacua", "LAR", "Q", 2, comp="SF @ LAR"),
        ]},
        200: {"draftables": [_draftable("Brian Robinson Jr.", "ATL", "Q", 640926)]},
    }
    monkeypatch.setattr(rep.dk_scraper, "_fetch_json",
                        lambda url: feeds[int(re.search(r"draftgroups/(\d+)/draftables", url).group(1))])
    slates = [{"draft_group_id": 100, "game_type": "Showdown Captain Mode", "label": "Showdown - Sun 9:30AM"},
              {"draft_group_id": 200, "game_type": "Classic", "label": "Main Slate (Classic)"}]
    errors = []
    players = rep.collect_tagged_players(slates, errors)
    assert set(players) == {640926, 2}
    assert players[640926]["slates"] == ["Showdown CIN @ ATL", "Main Slate (Classic)"]
    assert players[2]["team"] == "LA"                      # LAR -> LA
    assert errors == []


def test_collect_records_failed_slate(monkeypatch):
    monkeypatch.setattr(rep.dk_scraper, "_fetch_json", lambda url: None)
    errors = []
    assert rep.collect_tagged_players([{"draft_group_id": 9, "game_type": "Classic", "label": "x"}], errors) == {}
    assert len(errors) == 1


def test_needs_news_rules():
    ctx = (1, 2, 512)
    assert rep._needs_news({"dk_status": "Q", "news_status": "None", "_fetch_ctx": ctx}) is True
    assert rep._needs_news({"dk_status": "IR", "news_status": "Recent", "_fetch_ctx": ctx}) is True   # return watch
    assert rep._needs_news({"dk_status": "IR", "news_status": "None", "_fetch_ctx": ctx}) is False
    assert rep._needs_news({"dk_status": "OUT", "news_status": "None", "_fetch_ctx": ctx}) is False
    assert rep._needs_news({"dk_status": "OUT", "news_status": "Recent", "_fetch_ctx": ctx}) is True
    assert rep._needs_news({"dk_status": "Q", "news_status": "Recent", "_fetch_ctx": (None, 2, 512)}) is False


def test_failed_run_never_overwrites_the_last_good_report(monkeypatch, tmp_path):
    """Regression: a DNS blip on the lobby call used to write an EMPTY latest.json over a good one."""
    good = {"generated_at": "2026-11-05T20:00:00+00:00", "slates": [{"draft_group_id": 1}], "players": [{"name": "x"}]}
    path = rep.write_report(good, str(tmp_path))
    monkeypatch.setattr(rep.dk_scraper, "get_dk_slates", lambda force_refresh=False: {"is_live": False, "slates": []})
    monkeypatch.setattr(rep.time, "sleep", lambda *_: None)
    failed = rep.build_report(log=lambda *_: None)
    assert failed["slates"] == [] and failed["errors"]
    assert rep.write_report(failed, str(tmp_path)) is None
    with open(path, encoding="utf-8") as f:
        assert json.load(f)["players"] == [{"name": "x"}]       # untouched


def test_build_report_end_to_end_with_fakes(monkeypatch, tmp_path, robinson):
    monkeypatch.setattr(rep.dk_scraper, "get_dk_slates", lambda force_refresh=False: {
        "is_live": True,
        "slates": [{"draft_group_id": 100, "game_type": "Classic", "label": "Main Slate (Classic)"}]})
    monkeypatch.setattr(rep.dk_scraper, "_fetch_json", lambda url: {"draftables": [
        _draftable("Brian Robinson Jr.", "ATL", "Q", 640926),
        _draftable("Injured Guy", "ATL", "IR", 11, news="Recent"),
        _draftable("Doubt Guy", "CIN", "Q", 12),
    ]})
    calls = []

    def fake_fetch(session, pid, comp, dg, slot):
        calls.append(pid)
        return (robinson, None) if pid == 640926 else (None, "boom")

    monkeypatch.setattr(rep, "fetch_player_news", fake_fetch)
    monkeypatch.setattr(rep, "load_ir_context", lambda: ({}, {"ATL": list(range(1, 19))}, 9))   # no network
    report = rep.build_report(pause_seconds=0, now=_utc(2026, 11, 5, 20), log=lambda *_: None)
    by_name = {r["name"]: r for r in report["players"]}
    assert sorted(calls) == [11, 12, 640926]
    assert by_name["Injured Guy"]["designation"] == OUT     # IR is Out whatever the fetch returns ...
    assert by_name["Injured Guy"]["low_confidence"] is False   # ... and never skipped by the ledger sync
    assert by_name["Injured Guy"]["ir_watch"]["state"] == "waiting"
    assert by_name["Brian Robinson Jr."]["designation"] == Q_IN
    assert by_name["Doubt Guy"]["low_confidence"] is True   # fetch failed
    assert any("boom" in e for e in report["errors"])
    assert report["counts"][Q_IN] == 1 and report["counts"][OUT] == 1

    path = rep.write_report(report, str(tmp_path))
    with open(path, encoding="utf-8") as f:
        assert len(json.load(f)["players"]) == 3
    assert len(os.listdir(tmp_path / "history")) == 1
