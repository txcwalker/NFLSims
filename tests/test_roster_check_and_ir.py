"""IR tracker, DK-vs-us roster check, stale-sim detection and the standing QB starter
(added 2026-11-24 after a killed injury apply left Drake Maye in the live sims).
All file writes go to tmp_path; no network, no sims."""
import csv
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "scripts", "roster_management"))
import build_week_overrides_v_0_1_0 as bwo  # noqa: E402
import dfs_status_ledger as ledger_mod  # noqa: E402
import injury_apply as ia  # noqa: E402
import injury_ledger_sync as sync  # noqa: E402
import ir_tracker  # noqa: E402
from src.data_pipeline import dk_roster_check as rc  # noqa: E402
from src.data_pipeline.player_match import alias_key, find_name  # noqa: E402

COLS = ["player_name", "team", "pos", "roster_slot", "return_week", "note", "target_share", "carry_share"]


def _row(name, pos="RB", slot="active", rw="", note=""):
    return {"player_name": name, "team": "NE", "pos": pos, "roster_slot": slot, "return_week": rw, "note": note,
            "target_share": "0.1", "carry_share": "0.1"}


def _season(tmp_path, rows):
    d = tmp_path / "data" / "overrides" / "2026" / "season_long"
    d.mkdir(parents=True, exist_ok=True)
    with open(d / "NE.csv", "w", newline="", encoding="latin-1") as f:
        w = csv.DictWriter(f, fieldnames=COLS)
        w.writeheader()
        w.writerows(rows)


def _read(tmp_path):
    with open(tmp_path / "data" / "overrides" / "2026" / "season_long" / "NE.csv", encoding="latin-1") as f:
        return {r["player_name"]: r for r in csv.DictReader(f)}


def _report(**statuses):
    return {"generated_at": "2026-11-24T20:00:00+00:00",
            "dk_rosters": {"NE": [{"name": n.replace("_", " "), "pos": "RB", "status": s} for n, s in statuses.items()]}}


def test_nickname_match_is_explicit_only():
    assert find_name("Joshua Palmer", ["Josh Palmer"]) == "Josh Palmer"
    assert alias_key("Kenny Gainwell") == alias_key("Kenneth Gainwell")
    assert find_name("J. Palmer", ["Josh Palmer"]) is None


def test_ir_hold_is_written_kept_when_tag_drops_and_released_by_hand(tmp_path):
    _season(tmp_path, [_row("Josh Palmer"), _row("Back Soon", slot="ir", rw="14")])
    res = ir_tracker.sync_ir(12, _report(Joshua_Palmer="IR", Back_Soon="IR"), root=str(tmp_path))
    rows = _read(tmp_path)
    assert [h["name"] for h in res["hold"]] == ["Josh Palmer"]          # hand-set return week left alone
    assert (rows["Josh Palmer"]["roster_slot"], rows["Josh Palmer"]["return_week"]) == ("ir", "99")
    assert rows["Back Soon"]["return_week"] == "14"

    res = ir_tracker.sync_ir(13, _report(Joshua_Palmer="None"), root=str(tmp_path))
    assert [p["name"] for p in res["possible_returns"]] == ["Josh Palmer"]
    assert _read(tmp_path)["Josh Palmer"]["roster_slot"] == "ir"        # never auto-released

    ir_tracker.release("NE", "Josh Palmer", root=str(tmp_path))
    row = _read(tmp_path)["Josh Palmer"]
    assert (row["roster_slot"], row["return_week"], row["note"]) == ("active", "", "")


def test_ir_respects_manual_force_active():
    led = {"NE": {sync.match_key("Josh Palmer"): {"entries": [{"week": 12, "status": "active"}]}}}
    res = ir_tracker.plan_ir({"NE": {"Josh Palmer": "IR"}}, {"NE": [_row("Josh Palmer")]}, {}, led, 12)
    assert res["hold"] == [] and len(res["conflicts"]) == 1


def test_manual_out_survives_auto_pair():
    key = sync.match_key("Drake Maye")
    led = {"NE": {key: {"player_name": "Drake Maye", "entries": [
        {"week": 12, "status": "out", "auto": "injury_report"},
        {"week": 13, "status": "active", "auto": "injury_report"}]}}}
    ledger_mod.record_toggle(led, "NE", "Drake Maye", 12, "out")
    assert led["NE"][key]["entries"] == [{"week": 12, "status": "out"}]
    # next week's report still says OUT: the sync must not stack an auto "active" on top
    player = {"name": "Drake Maye", "team": "NE", "pos": "QB", "designation": "OUT", "game_start": "2027-01-01T00:00:00Z"}
    season = {"NE": {key: {"player_name": "Drake Maye"}}}
    from datetime import datetime, timezone
    plan = sync.plan({"players": [player]}, led, season, 13, {"NE"}, datetime(2026, 11, 30, tzinfo=timezone.utc))
    assert plan["add"] == [] and plan["remove"] == []


def test_standing_starter(tmp_path):
    path = tmp_path / "qb.csv"
    path.write_text("team,player_name,start_week,end_week,note\nNE,Tommy DeVito,12,,x\n")
    rows = [{"player_name": "Drake Maye", "pos": "QB", "starter_override": "TRUE"},
            {"player_name": "Tommy DeVito", "pos": "QB"}]
    assert bwo.apply_standing_starter(rows, "NE", 11, str(path)) is None
    assert bwo.apply_standing_starter(rows, "NE", 15, str(path)) == "Tommy DeVito"
    assert [r["starter_override"] for r in rows] == ["", "TRUE"]
    rows[1]["dfs_status"] = "out"
    assert bwo.apply_standing_starter(rows, "NE", 15, str(path)) is None


def _dk(name, pos="QB", salary=5000, status="None"):
    return alias_key(name), {"name": name, "pos": pos, "salary": salary, "status": status}


def test_dk_starter_skips_out_and_refuses_ties():
    team = dict([_dk("Drake Maye", salary=7000, status="OUT"), _dk("Tommy DeVito", salary=4600),
                 _dk("Behren Morton", salary=4000)])
    assert rc.dk_starting_qb(team)["name"] == "Tommy DeVito"
    assert rc.dk_starting_qb(dict([_dk("A B", salary=4000), _dk("C D", salary=4000)]))["name"] is None


def test_qb_notice_ignores_practice_squad_and_names_the_empty_tag():
    dk = dict([_dk("Daniel Jones", salary=4900), _dk("Andy Dalton", salary=4400)])
    rows = [_row("Daniel Jones", "QB", "practice_squad"), _row("Andy Dalton", "QB")]
    assert rc.compare_team("ATL", dk, rows, 14, "Andy Dalton", {"ATL": dk})["qb"] == []
    rows[0]["roster_slot"] = "active"
    res = rc.compare_team("ATL", dk, rows, 14, "Andy Dalton", {"ATL": dk})
    assert res["qb"][0]["dk"] == "Daniel Jones" and res["qb"][0]["ours_dk_status"] == "no injury tag"


def test_compare_team_flags_each_kind():
    dk = dict([_dk("Tommy DeVito", salary=4600), _dk("Hurt Guy", "RB", status="IR"), _dk("Healthy Guy", "WR"),
               _dk("New Guy", "WR", salary=3600)])
    rows = [_row("Daniel Jones", "QB"), _row("Hurt Guy"), _row("Healthy Guy", "WR", "ir", "99"),
            _row("Moved Guy", "RB"), _row("Squad Guy", "RB", "practice_squad")]
    other = {"HOU": dict([_dk("Moved Guy", "RB")])}
    res = rc.compare_team("NE", dk, rows, 12, "Daniel Jones", {"NE": dk, **other})
    assert res["qb"][0]["dk"] == "Tommy DeVito" and res["qb"][0]["ours_dk_status"] == "not listed"
    assert [x["name"] for x in res["should_be_out"]] == ["Hurt Guy"]
    assert [x["name"] for x in res["held_out"]] == ["Healthy Guy"]
    assert {(x["name"], x["dk_team"]) for x in res["not_on_dk"]} == {("Daniel Jones", None), ("Moved Guy", "HOU")}
    assert {x["name"] for x in res["dk_only"]} == {"Tommy DeVito", "New Guy"}


def test_find_stale_catches_ghost_and_wrong_qb():
    usage = {"g1": {("NE", "Drake Maye"): {"pAtt": 30.0, "opps": 4.0},
                    ("NE", "Tiny Role"): {"pAtt": 0.0, "opps": 0.4}},
             "g2": {("KC", "Bench Guy"): {"pAtt": 0.0, "opps": 0.4}}}
    out = {("drakemaye", "NE"), ("tinyrole", "NE"), ("benchguy", "KC")}
    res = {s["game_id"]: s for s in rc.find_stale(usage, out, {"NE": "Tommy DeVito"})}
    assert res["g1"]["material"] and res["g1"]["qb"][0]["roster"] == "Tommy DeVito"
    assert [g["name"] for g in res["g1"]["ghosts"]] == ["Drake Maye", "Tiny Role"]
    assert not res["g2"]["material"]


def test_small_ghosts_add_up_per_team():
    usage = {"g": {("CIN", n): {"pAtt": 0.0, "opps": 1.6} for n in ("A B", "C D")}}
    assert rc.find_stale(usage, {("ab", "CIN"), ("cd", "CIN")}, {})[0]["material"]


def test_stale_game_is_resimmed_even_when_sheets_did_not_change():
    stale = [{"away": "NE", "home": "LAC", "ghosts": [{"name": "Drake Maye"}], "qb": []}]
    games = ia.add_stale_games([], stale)
    assert games == [{"game": "NE@LAC", "away": "NE", "home": "LAC", "added": [], "removed": [],
                      "material": True, "stale": ["Drake Maye is out but simmed"]}]
    minor = [{"game": "NE@LAC", "away": "NE", "home": "LAC", "added": ["X"], "removed": [], "material": False}]
    merged = ia.add_stale_games(minor, stale)
    assert len(merged) == 1 and merged[0]["material"] and merged[0]["added"] == ["X"]


def test_dropping_this_weeks_auto_out_keeps_last_weeks_release():
    led = {"PIT": {"romanwilson": {"player_name": "Roman Wilson", "entries": [
        {"week": 10, "status": "out", "auto": "injury_report"},
        {"week": 11, "status": "active", "auto": "injury_report"}]}}}
    add = {"add": [("PIT", "Roman Wilson", "romanwilson", "Q")], "remove": []}
    sync.apply_plan(led, add, 11)                                    # listed out again in week 11 ...
    sync.apply_plan(led, {"add": [], "remove": [("PIT", "romanwilson")]}, 11)   # ... then cleared
    assert [(e["week"], e["status"]) for e in led["PIT"]["romanwilson"]["entries"]] == [(10, "out"), (11, "active")]
