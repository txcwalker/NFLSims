"""Injury report -> ledger bridge (scripts/roster_management/injury_ledger_sync.py) and the
shared availability reader (src/data_pipeline/week_availability.py). Added 2026-11-12 after
IR/cut players were priced and simmed for WAS @ NYG."""
import os
import sys
from datetime import datetime, timezone

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "scripts", "roster_management"))
import injury_ledger_sync as sync  # noqa: E402
from src.data_pipeline import week_availability as wa  # noqa: E402

NOW = datetime(2026, 11, 12, 20, 0, tzinfo=timezone.utc)
FUTURE, PAST = "2026-11-13T01:15:00Z", "2026-11-12T10:00:00Z"


def _p(name, team="NYG", pos="RB", des="OUT", low=False, start=FUTURE):
    return {"name": name, "team": team, "pos": pos, "designation": des, "low_confidence": low,
            "game_start": start, "dk_status": "IR"}


def _plan(players, ledger=None):
    season = {"NYG": {sync.match_key("Tyrone Tracy"): {"player_name": "Tyrone Tracy"}}}
    return sync.plan({"players": players}, ledger or {}, season, 10, {"NYG"}, NOW)


def test_suffix_matches_and_adds():
    assert [a[1] for a in _plan([_p("Tyrone Tracy Jr.")])["add"]] == ["Tyrone Tracy"]


def test_skips_low_confidence_kicked_off_and_unmodeled():
    r = _plan([_p("Tyrone Tracy", low=True), _p("Tyrone Tracy", start=PAST), _p("Tyrone Tracy", pos="OL"),
               _p("Tyrone Tracy", des="Q_OUT")])
    assert r["add"] == []


def test_manual_entry_wins_and_is_reported():
    led = {"NYG": {sync.match_key("Tyrone Tracy"): {"player_name": "Tyrone Tracy",
                                                    "entries": [{"week": 10, "status": "active"}]}}}
    r = _plan([_p("Tyrone Tracy")], led)
    assert r["add"] == [] and len(r["conflicts"]) == 1


def test_apply_writes_out_then_auto_revert_and_clears():
    led = {}
    r = _plan([_p("Tyrone Tracy")], led)
    sync.apply_plan(led, r, 10)
    ents = led["NYG"][sync.match_key("Tyrone Tracy")]["entries"]
    assert [(e["week"], e["status"]) for e in ents] == [(10, "out"), (11, "active")]
    r2 = _plan([], led)                       # report no longer lists him
    assert r2["remove"] == [("NYG", sync.match_key("Tyrone Tracy"))]
    sync.apply_plan(led, r2, 10)
    assert led["NYG"][sync.match_key("Tyrone Tracy")]["entries"] == []


def test_availability_reads_sheet_statuses(tmp_path):
    d = tmp_path / "data" / "overrides" / "2026" / "week_10"
    d.mkdir(parents=True)
    (d / "NYG.csv").write_text(
        "player_name,roster_slot,return_week,dfs_status\n"
        "Tyrone Tracy,active,,out\nOdell Beckham,left_team,,active\nBo Melton,ir,12,active\n"
        "Cam Skattebo,active,,active\nIR Back,ir,9,active\nForced,ir,99,force_active\nJos\xe9 \xc9,active,,out\n",
        encoding="latin-1")
    got = wa.unavailable_players(10, ["NYG"], str(tmp_path))
    assert {k for k, _ in got} == {"tyronetracy", "odellbeckham", "bomelton", "josé" if False else wa.name_key("Jos\xe9 \xc9")}
