"""Contest watch rules, safe writes, and the standings importer (offline)."""
import io
import json
import os
import zipfile

import pytest

from scripts.dfs_ownership import contest_filing as cf
from scripts.dfs_ownership import import_downloads as imp
from src.scrapers import contest_watch as cw


# ---- rules ---------------------------------------------------------------
@pytest.mark.parametrize("name,fee,want", [
    ("NFL $3K mini-MAX [150 Entry Max]", 0.5, True),                      # bottom of the range
    ("NFL $2.5K First Down", 1, True),
    ("NFL $350K Game Changer [$100K to 1st, Single Entry]", 1500, True),  # top of the range
    ("NFL $200K Whale [Single Entry]", 1501, False),                      # above, no special name
    ("NFL $134K Luxury Box [$50K to 1st]", 2120, True),                   # any fee
    ("NFL $25.5K Luxury Box [Single Entry]", 1500, True),
    ("NFL $1M Thunderdome [Single Entry]", 5300, True),
    ("NFL $1K Quarter Jukebox [Just $0.25!]", 0.25, False),               # under 50 cents
    ("NFL $1 Double Up", 1, False),
    ("NFL $5 50-50", 5, False),
    ("NFL $10 Head-to-Head", 10, False),
    ("NFL Satellite to $25 NFL Fan Appreciation", 3, False),
    ("NFL $25 Ticket SUPERSatellite [3x]", 25, False),
    ("NFL Showdown $1 3-Player (BUF @ GB)", 1, False),
    ("NFL Best Ball $5 12-Player", 5, False),
    ("NFL Snake Showdown $5 4-Player", 5, False),
    ("NFL Battle Royale $4K First Down", 3, False),
    ("$3M NFL King of the Desert Qualifier #97 (PIT @ JAX)", 400, True),  # event, any fee
    ("$3M NFL King of the Desert Qualifier #94", 4650, True),
    ("$500K NFL Pocket Cup Qualifier #366", 0.1, True),
    ("NFL $12M Ultimate Main Event Millionaire", 4000, True),
])
def test_is_watched(name, fee, want):
    assert cw.is_watched(name, fee) is want


def test_dk_date_and_derived_start():
    assert cw.parse_dk_date("/Date(1797297300000)/") == 1797297300000
    # seen Saturday night, 'Sun 1:00PM' -> next day 1pm ET (2026-12-13 18:00 UTC)
    from datetime import datetime
    sat = datetime(2026, 12, 12, 23, 0, tzinfo=cw._ET).timestamp()
    ms = cw.derive_start_ms("Sun 1:00PM", sat)
    assert datetime.fromtimestamp(ms / 1000, cw._ET).strftime("%a %H:%M %d") == "Sun 13:00 13"
    assert cw.derive_start_ms("garbage", sat) is None


# ---- safe writes ------------------------------------------------------------
def test_lenient_load_keeps_first_document(tmp_path):
    p = tmp_path / "x.json"
    p.write_text('{"a":1}{"b":2', encoding="utf-8")            # what an interleaved write left behind
    assert cw.load_json_lenient(str(p)) == {"a": 1}
    assert cw.load_json_lenient(str(tmp_path / "missing.json"), {}) == {}
    p.write_text("not json", encoding="utf-8")
    assert cw.load_json_lenient(str(p), "dflt") == "dflt"


def test_atomic_write_leaves_no_temp_files(tmp_path):
    p = str(tmp_path / "sub" / "f.json")
    cw.atomic_write_json(p, {"k": [1, 2]})
    cw.atomic_write_json(p, {"k": [3]})
    assert json.load(open(p)) == {"k": [3]}
    assert os.listdir(tmp_path / "sub") == ["f.json"]


def test_merge_records_filters_and_keeps_real_start(tmp_path):
    p = str(tmp_path / "w.json")
    big = {"contest_id": 1, "name": "NFL $5K First Down", "entry_fee": 1, "start_ms": 1000, "start_approx": False}
    cash = {"contest_id": 2, "name": "NFL $1 Double Up", "entry_fee": 1, "start_ms": 1000}
    assert cw.merge_records([big, cash], p, now=100) == 1                 # the cash game is not kept
    again = {**big, "start_ms": 5000, "start_approx": True}               # approximate must not replace real
    assert cw.merge_records([again], p, now=200) == 0
    rec = cw.load_watchlist(p)["1"]
    assert rec["start_ms"] == 1000 and rec["first_seen"] == 100 and rec["last_seen"] == 200


def test_days_left():
    from datetime import datetime
    ms = int(datetime(2026, 12, 13, 13, 0, tzinfo=cw._ET).timestamp() * 1000)
    now = datetime(2026, 12, 14, 9, 0, tzinfo=cw._ET)
    assert cw.days_left({"start_ms": ms}, now) == 9                       # window ends Dec 23
    assert cw.days_left({}, now) is None


# ---- the importer ---------------------------------------------------------------
def _zip(path, cid, ranks):
    csv = "Rank,EntryId,EntryName,TimeRemaining,Points,Lineup\n" + "\n".join(
        f"{r},{i},user{i} (1/1),0,{200 - r},QB x" for i, r in enumerate(ranks, 1))
    with zipfile.ZipFile(path, "w") as z:
        z.writestr(f"contest-standings-{cid}.csv", csv)


def _detail(name, fee=5, mepu=1, pool=100000.0, dg=157848):
    return {"contestDetail": {"name": name, "sport": "NFL", "entryFee": fee, "maximumEntries": 5,
                              "maximumEntriesPerUser": mepu, "totalPayouts": pool, "isGuaranteed": True,
                              "contestStartTime": "2026-12-13T18:00:00.0000000Z", "draftGroupId": dg}}


@pytest.fixture
def arch(tmp_path):
    wk = tmp_path / "arch" / "2026" / "week_14" / "main_slate"
    wk.mkdir(parents=True)
    (wk / "manifest.json").write_text(json.dumps({"dk_draft_group_id": 157848}))
    return str(tmp_path / "arch")


def _run(tmp_path, arch, files, details):
    dl = tmp_path / "dl"
    dl.mkdir(exist_ok=True)
    for cid, ranks in files.items():
        _zip(dl / f"contest-standings-{cid}.zip", cid, ranks)
    return imp.run(str(dl), 2026, 30, False, False, archive=arch, pause=0,
                   fetch_detail=lambda cid: details[cid],
                   fetch_payout=lambda cid: {"tiers": [{"rank_start": 1, "rank_end": 2, "payout": 50.0}], "error": None})


def test_imports_names_and_records_payouts(tmp_path, arch):
    res = _run(tmp_path, arch, {111: [1, 2, 3, 4, 5]}, {111: _detail("NFL $100K First Down [20 Entry Max]", 1, 20)})
    assert res[0]["status"] == "imported"
    folder = os.path.join(arch, "2026", "week_14", "main_slate")
    assert os.path.exists(os.path.join(folder, "firstdown_1_20max.csv"))
    doc = json.load(open(os.path.join(folder, "payouts.json")))
    assert doc["contests"][0]["contest_id"] == 111 and doc["contests"][0]["stem"] == "firstdown_1_20max"


def test_rerun_is_have_and_same_stem_different_field_gets_prize_tag(tmp_path, arch):
    d = {111: _detail("NFL $100K Power Sweep", 150, 3, 100000.0), 222: _detail("NFL $200K Power Sweep", 150, 3, 200000.0)}
    _run(tmp_path, arch, {111: [1, 2, 3, 4, 5]}, d)
    res = _run(tmp_path, arch, {111: [1, 2, 3, 4, 5], 222: [1, 2, 3]}, d)
    status = {r["id"]: r for r in res}
    assert status[111]["status"] == "have"                                # same field size: already filed
    assert status[222]["status"] == "imported"
    assert status[222]["file"].endswith("powersweep200_150_3max.csv")     # prize tag, no overwrite


def test_qualifier_showdown_and_skips(tmp_path, arch):
    d = {333: _detail("$3M NFL King of the Desert Qualifier #97 (PIT @ JAX)", 400, 1, 22800.0, dg=157868),
         444: _detail("NFL Best Ball $5 12-Player", 5),
         555: {"contestDetail": {**_detail("NFL $1 First Down")["contestDetail"], "sport": "NBA"}}}
    res = {r["id"]: r for r in _run(tmp_path, arch, {333: [1, 2], 444: [1], 555: [1]}, d)}
    assert res[333]["status"] == "imported" and res[333]["slate"] == "showdown_PIT_JAX"
    assert res[333]["file"].endswith("kingofthedesertqualifier97_400_1max.csv")
    assert res[444]["status"] == "skipped" and res[555]["status"] == "skipped"


def test_hand_named_file_with_same_field_counts_as_have(tmp_path, arch):
    folder = os.path.join(arch, "2026", "week_14", "main_slate")
    _zip(os.path.join(folder, "millionaire_4444_19max.csv").replace(".csv", ".zip"), 9, [1, 2, 3])  # unused zip
    with open(os.path.join(folder, "millionaire_4444_19max.csv"), "wb") as f:
        f.write(cf.read_standings(os.path.join(folder, "millionaire_4444_19max.zip")))
    d = {666: _detail("NFL $2.5M MEGA Millionaire [$1M to 1st]", 4444, 19, 2536000.0)}
    res = _run(tmp_path, arch, {666: [1, 2, 3]}, d)
    assert res[0]["status"] == "have" and res[0]["file"].endswith("millionaire_4444_19max.csv")


# --- the export shortlist (Cam's picks, 2026-12-14) ---------------------------------
@pytest.mark.parametrize("name,fee,prize,want", [
    ("NFL $130K Thunderdome [Single Entry]", 5300, 130000, True),
    ("NFL $350K Game Changer [$100K to 1st, Single Entry]", 1500, 350000, True),
    ("NFL Showdown $300K Luxury Box [$100K to 1st] (BUF @ GB)", 3180, 300000, True),
    ("NFL $2.5M Fantasy Football Millionaire [$1M to 1st]", 25, 2500000, True),
    ("NFL $12M Ultimate Main Event Millionaire [$2.5M to 1st]", 4000, 12003000, True),
    ("NFL $200K Double Spy", 200, 200000, True),
    ("NFL $5K Mini Flea Flicker", 5, 5000, False),            # under the $20K floor
    ("NFL $3M King of the Desert Qualifier #97", 5, 1700, True),  # qualifiers keep any prize
    ("NFL Pocket Cup Qualifier #12", 1, 900, True),
    ("NFL Satellite to 1-3 Ultimate Main Event", 10, 900, True),
    ("NFL Satellite to 1-3 Ultimate Main Event", 55, 2000, False),  # over $15
    ("NFL Satellite to 12-27 Ultimate Main Event MEGAsat", 3, 300, False),
    ("NFL $4K Winner Take All [$2K to 1st]", 100, 4000, False),
    ("NFL $60K Super Booster", 50, 60000, False),
    ("NFL $1K Contest", 10, 1000, False),
    ("NFL $400K Unlisted Brand", 100, 400000, False),
])
def test_is_wanted(name, fee, prize, want):
    assert cw.is_wanted(name, fee, prize) is want


def test_contest_brand_strips_prize_size_and_game():
    assert cw.contest_brand("NFL Showdown $300K Wildcat [$100K to 1st] (BUF @ GB)") == "wildcat"


def test_showdown_rule_only_primetime_and_isolated():
    from datetime import datetime
    et = cw._ET
    name = "NFL Showdown $300K Wildcat [$100K to 1st] (KC @ CIN)"
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 12, 13, 13, 0, tzinfo=et)) is False   # Sunday 1pm main slate
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 12, 13, 16, 25, tzinfo=et)) is False  # Sunday 4:25pm main slate
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 12, 13, 20, 20, tzinfo=et)) is True   # SNF
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 12, 14, 20, 15, tzinfo=et)) is True   # MNF
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 12, 10, 20, 15, tzinfo=et)) is True   # TNF
    assert cw.is_wanted(name, 333, 300000, datetime(2026, 10, 4, 9, 30, tzinfo=et)) is True     # Europe, Sunday 9:30am
    # the same contest name on a classic slate is not affected
    assert cw.is_wanted("NFL $300K Wildcat", 333, 300000, datetime(2026, 12, 13, 13, 0, tzinfo=et)) is True


def test_primetime_night_showdowns_are_wanted():
    assert cw.is_wanted("NFL Showdown $1M Sunday Night Showdown [$250K to 1st] (BUF @ GB)", 25, 1000000) is True


# --- id scan (recovers contests the lobby never recorded) ---------------------------
def test_scan_finds_siblings_and_widens(tmp_path, monkeypatch):
    from scripts.dfs_ownership import scan_contest_ids as sc
    monkeypatch.setattr(cw, "WATCHLIST_PATH", str(tmp_path / "wl.json"))
    nfl = set(range(1000, 1090))            # one slate's block of contests, wider than the +-5 band

    def fake(cid):
        if cid in nfl:
            return "ok", {"sport": "NFL", "contestKey": str(cid), "name": f"NFL $50K Spy [{cid}]", "entryFee": 100,
                          "totalPayouts": 50000, "maximumEntries": 500, "entries": 500, "maximumEntriesPerUser": 1,
                          "draftGroupId": 7, "contestStartTime": "2026-12-06T18:00:00.0000000Z"}
        return ("ok", {"sport": "NBA"}) if cid % 2 else ("none", None)

    res = sc.scan([1040], band=5, step=10, tail=10, max_requests=500, delay=0, fetcher=fake,
                  cache_path=str(tmp_path / "cache.json"), log=lambda *_: None)
    assert res["nfl_found"] == 90 and res["new_watched"] == 90      # widened out to both ends of the block
    assert res["requests"] < 200
    wl = cw.load_watchlist()
    assert wl["1000"]["start_approx"] is False and wl["1000"]["start_ms"] == 1796580000000
    # a rerun costs nothing: everything is cached
    again = sc.scan([1040], band=5, step=10, tail=10, max_requests=500, delay=0, fetcher=lambda c: 1 / 0,
                    cache_path=str(tmp_path / "cache.json"), log=lambda *_: None)
    assert again["requests"] == 0


def test_scan_stops_after_repeated_failures(tmp_path, monkeypatch):
    from scripts.dfs_ownership import scan_contest_ids as sc
    monkeypatch.setattr(cw, "WATCHLIST_PATH", str(tmp_path / "wl.json"))
    res = sc.scan([500], band=100, step=10, tail=10, max_requests=500, delay=0, fetcher=lambda c: ("fail", None),
                  cache_path=str(tmp_path / "cache.json"), log=lambda *_: None)
    assert res["requests"] == sc.MAX_FAILS and "failures" in res["stopped"]


def test_scan_widens_only_on_relevant_hits(tmp_path, monkeypatch):
    from scripts.dfs_ownership import scan_contest_ids as sc
    monkeypatch.setattr(cw, "WATCHLIST_PATH", str(tmp_path / "wl.json"))

    def fake(cid):   # every id is NFL, but only 1000-1030 is the target slate; the rest is Best-Ball-like noise
        return "ok", {"sport": "NFL", "contestKey": str(cid), "name": "NFL $50K Spy" if 1000 <= cid <= 1030 else "NFL Best Ball $1",
                      "entryFee": 100, "totalPayouts": 5e4, "maximumEntries": 5, "entries": 5, "maximumEntriesPerUser": 1,
                      "draftGroupId": 7, "contestStartTime": "2026-12-06T18:00:00.0000000Z"}

    res = sc.scan([1015], band=5, step=10, tail=10, max_requests=2000, delay=0, fetcher=fake,
                  cache_path=str(tmp_path / "c.json"), log=lambda *_: None,
                  relevant=lambda rec: "Spy" in (rec.get("name") or ""))
    assert res["requests"] < 80          # stopped at the block's edges, did not wander into the noise


# --- download check and double-download cleanup ------------------------------------
def _standings(path, ranks=(1, 2), remaining=0):
    body = "Rank,EntryId,EntryName,TimeRemaining,Points,Lineup\n" + "".join(
        f"{r},{r},u{r},{remaining},100,x\n" for r in ranks)
    if str(path).endswith(".zip"):
        with zipfile.ZipFile(path, "w") as z:
            z.writestr("s.csv", body)
    else:
        path.write_bytes(body.encode())


def test_dedupe_deletes_only_identical_copies_and_keeps_the_complete_one(tmp_path):
    from scripts.dfs_ownership import check_downloads as cd
    _standings(tmp_path / "contest-standings-111111.zip")
    _standings(tmp_path / "contest-standings-111111.csv")                 # extracted copy: identical
    _standings(tmp_path / "contest-standings-222222.zip", remaining=30)   # mid-game export
    _standings(tmp_path / "contest-standings-222222 (1).zip")             # final one
    found = cd.scan(str(tmp_path), 14)
    deleted, moved = cd.dedupe(found, str(tmp_path))
    assert [os.path.basename(p) for p in deleted] == ["contest-standings-111111.csv"]
    assert [os.path.basename(p) for p in moved] == ["contest-standings-222222.zip"]
    assert os.path.basename(found[222222][0]["path"]) == "contest-standings-222222 (1).zip"
    assert (tmp_path / "contest-standings-111111.zip").exists()


def test_compare_flags_missing_bad_and_cancelled(tmp_path):
    from scripts.dfs_ownership import check_downloads as cd
    _standings(tmp_path / "contest-standings-111111.zip")
    _standings(tmp_path / "contest-standings-222222.zip", remaining=5)
    (tmp_path / "contest-standings-333333.zip").write_bytes(b"half a download")
    rows = [{"contest_id": i} for i in (111111, 222222, 333333, 444444, 555555)]
    rows += [{"contest_id": 666666, "name": "NFL $20K Thunderdome [Must Fill]"}, {"contest_id": 777777}]
    states = {444444: "Cancelled", 555555: "Completed", 666666: "Completed", 777777: "Live"}
    res = cd.compare(rows, cd.scan(str(tmp_path), 14), lambda c: {"contestDetail": {
        "contestState": states[c], "entries": 3, "maximumEntries": 4}})
    assert [r["contest_id"] for r in res["unfilled"]] == [666666]
    assert [r["contest_id"] for r in res["live"]] == [777777]
    assert [r["contest_id"] for r in res["ok"]] == [111111]
    assert [r["contest_id"] for r in res["bad"]] == [222222, 333333]
    assert [r["contest_id"] for r in res["cancelled"]] == [444444]
    assert [r["contest_id"] for r in res["missing"]] == [555555]


def test_check_report_links_missing_and_says_ready(tmp_path):
    from scripts.dfs_ownership import check_downloads as cd
    base = {"ok": [], "bad": [], "missing": [], "cancelled": [], "unfilled": [], "live": []}
    miss = {**base, "missing": [{"contest_id": 5, "name": "A <Spy>", "week": 14, "slate": "main_slate", "left": 3}]}
    page = cd.render(miss, miss["missing"])
    assert "NOT READY" in page and "contest/gamecenter/5" in page and "A &lt;Spy&gt;" in page
    assert "READY to import" in cd.render({**base, "unfilled": miss["missing"]}, [])
    assert cd.add_skips([5], str(tmp_path / "s.json")) == {5} == cd.load_skips(str(tmp_path / "s.json"))
