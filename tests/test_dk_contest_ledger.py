"""Filled/locked contests stay offered by get_dk_contests via the on-disk ledger."""
import time

from src.scrapers import dk_scraper as d


def _c(cid, entries=10):
    return {"contest_id": cid, "name": f"c{cid}", "entry_fee": 1, "prize_pool": 100,
            "max_entries": 50, "current_entries": entries, "max_entries_per_user": 3,
            "payout_summary": None, "start_time": None, "guaranteed": True}


def test_contest_survives_leaving_lobby(tmp_path, monkeypatch):
    monkeypatch.setattr(d, "CONTEST_LEDGER_PATH", str(tmp_path / "ledger.json"))
    monkeypatch.setattr(d, "_maybe_refresh_lobby", lambda force=False: None)
    monkeypatch.setattr(d, "_lobby_cache", {"fetched_at": 1.0, "contests_by_dg": {}, "slates": [],
                                            "default_draft_group_id": 7})
    d._update_contest_ledger({7: [_c(1, 50), _c(2, 5)]})
    # contest 1 fills and leaves the lobby; 3 is new
    live = [_c(2, 6), _c(3)]
    d._update_contest_ledger({7: live})
    d._lobby_cache["contests_by_dg"] = {7: live}
    got = d.get_dk_contests(7)["contests"]
    assert [c["contest_id"] for c in got] == [2, 3, 1]
    assert [bool(c.get("closed")) for c in got] == [False, False, True]
    assert "last_seen" not in got[2]


def test_ledger_prunes_old_and_other_groups(tmp_path, monkeypatch):
    monkeypatch.setattr(d, "CONTEST_LEDGER_PATH", str(tmp_path / "ledger.json"))
    d._update_contest_ledger({7: [_c(1)], 8: [_c(9)]})
    led = d._load_contest_ledger()
    led["7"]["1"]["last_seen"] = time.time() - 40 * 86400
    import json
    json.dump(led, open(d.CONTEST_LEDGER_PATH, "w"))
    d._update_contest_ledger({8: [_c(9)]})
    led = d._load_contest_ledger()
    assert "7" not in led and "9" in led["8"]
    assert d._closed_contests(8, [_c(9)]) == []


def test_missing_ledger_is_empty(tmp_path, monkeypatch):
    monkeypatch.setattr(d, "CONTEST_LEDGER_PATH", str(tmp_path / "nope.json"))
    assert d._closed_contests(7, []) == []


def test_lookup_remembers_a_full_contest(tmp_path, monkeypatch):
    monkeypatch.setattr(d, "CONTEST_LEDGER_PATH", str(tmp_path / "ledger.json"))
    monkeypatch.setattr(d, "_fetch_json", lambda url: {"contestDetail": {
        "name": "Full one", "draftGroupId": 7, "entries": 50, "maximumEntries": 50,
        "entryFee": 4, "totalPayouts": 200.0, "payoutSummary": []}})
    got = d.lookup_dk_contest(11)
    assert got["error"] is None and got["draft_group_id"] == 7
    assert got["contest"]["closed"] and got["contest"]["max_entries"] == 50
    assert [c["contest_id"] for c in d._closed_contests(7, [])] == [11]


def test_lookup_unknown_contest_writes_nothing(tmp_path, monkeypatch):
    monkeypatch.setattr(d, "CONTEST_LEDGER_PATH", str(tmp_path / "ledger.json"))
    monkeypatch.setattr(d, "_fetch_json", lambda url: None)
    got = d.lookup_dk_contest(11)
    assert got["contest"] is None and got["error"]
    assert d._load_contest_ledger() == {}
