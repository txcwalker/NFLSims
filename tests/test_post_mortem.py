"""Post Mortem page -- paper matching, grading other people and paper lineups,
construction figures, takeaways and the report. Every name and amount here is
made up."""
import json

import numpy as np
import pytest

from src.api import actual_bankroll as ab
from src.api import paper_store
from src.api import post_mortem as pm

N_ITER = 4
SIM = {("ace one", None): 30.0, ("bee two", None): 20.0, ("cee three", None): 10.0, ("dee four", None): 5.0}
# What they "really" scored: the opposite order, so actual and expected differ.
REAL = {"Ace One": 12.0, "Bee Two": 2.0, "Cee Three": 25.0, "Dee Four": 4.0}

ME_LINEUP = "CPT Ace One FLEX Bee Two"    # 12*1.5 + 2  = 20
PRO_LINEUP = "CPT Cee Three FLEX Ace One"  # 25*1.5 + 12 = 49.5
OTHER = "CPT Bee Two FLEX Dee Four"        # 2*1.5 + 4   = 7


def points(lineup):
    return sum(pts * (1.5 if f"CPT {n}" in lineup else 1) for n, pts in REAL.items() if n in lineup)


@pytest.fixture(autouse=True)
def archive(tmp_path, monkeypatch):
    """A one-slate archive: pro first, me second, a stranger third."""
    root = tmp_path / "archive"
    folder = root / "2026" / "week_13" / "showdown_AAA_BBB"
    folder.mkdir(parents=True)
    rows = [("sharp (1/2)", 1, PRO_LINEUP), ("tester", 2, ME_LINEUP), ("nobody", 3, OTHER)]
    lines = ["Rank,EntryId,EntryName,TimeRemaining,Points,Lineup,,Player,Roster Position,%Drafted,FPTS"]
    block = [f"{name},FLEX,0%,{pts}" for name, pts in REAL.items()]
    for i, extra in enumerate(block):
        left = ",,,,,"
        if i < len(rows):
            name, rank, lineup = rows[i]
            left = f"{rank},{i + 1},{name},0,{points(lineup)},{lineup}"
        lines.append(f"{left},,{extra}")
    (folder / "fake_100_20max.csv").write_text("\n".join(lines) + "\n", encoding="utf-8-sig")
    (folder / "payouts.json").write_text(json.dumps({"contests": [{
        "stem": "fake_100_20max", "max_entries": 3,
        "tiers": [{"rank_start": 1, "rank_end": 1, "payout": 300.0},
                  {"rank_start": 2, "rank_end": 2, "payout": 100.0}]}]}))
    (folder / "salaries_prelock.csv").write_text(
        "name,team,pos,salary,cpt_salary\nAce One,AAA,QB,10000,15000\nBee Two,AAA,WR,8000,12000\n"
        "Cee Three,BBB,RB,6000,9000\nDee Four,BBB,WR,4000,6000\n", encoding="utf-8")
    config = root / "config.json"
    config.write_text(json.dumps({"my_usernames": ["tester"], "tracked_users": ["Sharp"]}))

    monkeypatch.setattr(ab, "_ARCHIVE", str(root))
    monkeypatch.setattr(ab, "_INTERIM", str(tmp_path / "interim"))
    monkeypatch.setattr(ab, "_SCHEDULE", str(tmp_path / "schedule_{season}.csv"))
    monkeypatch.setattr(ab, "_load_sim_scores",
                        lambda week, keys: ({k: np.full(N_ITER, v) for k, v in SIM.items() if k in keys}, N_ITER))
    monkeypatch.setattr(ab, "_etr_payload", lambda *a: None)
    monkeypatch.setattr(pm, "_ARCHIVE", str(root))
    monkeypatch.setattr(pm, "_DIR", str(tmp_path / "postmortem"))
    monkeypatch.setattr(pm, "_CONFIG", str(config))
    monkeypatch.setattr(paper_store, "_ARCHIVE", str(root))
    return folder


def add_paper(lineup=("Cee Three", "Ace One"), contest="Fake", fee=100):
    team = {"Ace One": "AAA", "Bee Two": "AAA", "Cee Three": "BBB", "Dee Four": "BBB"}
    pos = {"Ace One": "QB", "Bee Two": "WR", "Cee Three": "RB", "Dee Four": "WR"}
    paper_store.add_entry(2026, 13, "showdown_AAA_BBB", {
        "contest_name": contest, "entry_fee": fee,
        "players": [{"slot": slot, "name": n, "team": team[n], "pos": pos[n]}
                    for slot, n in zip(("CPT", "FLEX"), lineup)]})


def file(name, fee):
    return {"path": f"{name}.csv", "stem": f"{name}_{fee}_1max", "name": name, "fee": float(fee)}


def test_paper_contest_names_find_their_files():
    files = [file("millionaire", 20), file("hardcount", 20), file("fieldgeneral", 444), file("minimax", 5)]
    entries = [{"contest_name": "Millionaire", "entry_fee": 20},
               {"contest_name": "Field General", "entry_fee": 444},
               {"contest_name": "NFL Showdown $80K mini-MAX [150 Entry Max]", "entry_fee": 5},
               {"contest_name": "20260101T000000Z", "entry_fee": 20}]  # two $20 files: can't tell
    matched, unmatched = pm.match_paper(entries, files)
    assert sorted(matched) == ["fieldgeneral_444_1max", "millionaire_20_1max", "minimax_5_1max"]
    assert [e["contest_name"] for e in unmatched] == ["20260101T000000Z"]


def test_paper_lineup_is_placed_in_the_field_it_never_entered():
    add_paper()  # same lineup as the pro: ties for 1st, splits the top two prizes
    report = pm.report(13, "showdown_AAA_BBB", view="paper", bench_fee=0)
    contest = report["contests"][0]
    lineup = contest["lineups"][0]
    assert lineup["points"] == 49.5 and lineup["place"] == 1
    assert lineup["winnings"] == 200.0          # (300 + 100) / 2
    assert lineup["dupes"] == 1                 # the pro's copy
    assert contest["field_size"] == 3           # the paper row is not part of the field
    ace = next(p for p in contest["players"] if p["name"] == "Ace One")
    assert ace["own"] == pytest.approx(2 / 3)   # nor of ownership


def test_report_grades_me_and_the_tracked_player():
    report = pm.report(13, "showdown_AAA_BBB", bench_fee=0)
    by_key = {c["key"]: c for c in report["compare"]}
    assert by_key["me"]["won"] == 100.0 and by_key["sharp"]["won"] == 300.0
    assert by_key["me"]["avg_points"] == 20.0
    # Sim: Ace*1.5 + Bee = 65 points in every iteration, the best of the three.
    assert by_key["me"]["avg_proj"] == 65.0
    assert by_key["me"]["captain_pos"] == {"QB": 1.0} and by_key["me"]["split"] == {"2-0": 1.0}
    assert by_key["me"]["captain_stacked"] == 1.0
    assert report["head_to_head"][0]["rows"][1]["label"] == "Sharp"
    assert by_key["paper"]["n_lineups"] == 0
    # A second call reads the cache and says the same.
    assert pm.report(13, "showdown_AAA_BBB", bench_fee=0)["compare"] == report["compare"]


def test_pro_contests_below_the_buy_in_are_left_out():
    report = pm.report(13, "showdown_AAA_BBB", bench_fee=500)
    by_key = {c["key"]: c for c in report["compare"]}
    assert by_key["sharp"]["n_lineups"] == 0 and by_key["me"]["n_lineups"] == 1
    assert report["head_to_head"]  # head to head ignores the filter


def test_season_habits_need_no_projections():
    habits = pm.habits("showdown", min_fee=100)
    me = next(p for p in habits["people"] if p["key"] == "me")
    assert me["n_slates"] == 1 and me["avg_proj"] is None and me["roi"] == 0.0


def contest(lineups, players, fmt="showdown"):
    """The part of a graded contest construction() reads."""
    return {"detail": {"id": "x", "format": fmt, "field_size": 10, "players": players,
                       "lineups": [{"salary": 49000, "total_own": 1.0, "dupes": 0,
                                    "slots": [{"slot": s, "id": i} for s, i in slots]} for slots in lineups]}}


def test_repeats_and_unknown_players():
    players = [{"id": 0, "name": "A", "team": "AAA", "pos": "QB"}, {"id": 1, "name": "B", "team": "AAA", "pos": "WR"},
               {"id": 2, "name": "C", "team": None, "pos": None}]
    same = [("CPT", 0), ("FLEX", 1)]
    out = pm.construction([contest([same, same, [("CPT", 2), ("FLEX", 1)]], players)])
    assert out["own_repeats"] == 1 and out["repeat_share"] == pytest.approx(1 / 3)
    # The lineup with an unidentified player stays out of position figures.
    assert out["n_identified"] == 2 and out["captain_pos"] == {"QB": 1.0}


def shared(mine_n, mine_dupes, theirs_dupes):
    return [{"rows": [{"key": "me", "n_lineups": mine_n, "dupe_share": mine_dupes},
                      {"key": "sharp", "n_lineups": 1, "dupe_share": theirs_dupes}]}]


def test_duplicates_are_only_compared_with_enough_lineups():
    assert pm._shared_dupes(shared(2, 0.0, 1.0), "me") is None
    assert pm._shared_dupes(shared(20, 0.5, 0.1), "me") == (0.5, 0.1)


def test_a_player_projected_at_nothing_is_called_out():
    players = [{"name": "Gone", "proj": 0.0, "swing": None}]
    results = [{"detail": {"players": players, "lineups": [{"slots": [{"slot": "CPT", "id": 0}]}]}}]
    out = pm.takeaways({"n_lineups": 1}, [], results, [], "me", [])
    assert out["fix"] == ["1 lineup slot(s) went to Gone, projected under 1 point before lock."]


def test_luck_is_the_share_of_outcomes_that_won_less():
    entry = {"graded": True, "winnings": 5.0, "fee": 1, "cash": True, "top1": False, "exp_return": 1.0,
             "beat": 0.5}
    result = {"entries": [entry], "sim_won": [0.0, 0.0, 5.0, 10.0], "detail": {"lineups": []}}
    assert pm.money_and_luck([result])["money_pctile"] == pytest.approx(0.625)  # two below, half a tie


def test_defense_gets_its_team_without_a_salary_file():
    graded = {"detail": {"players": [{"name": "Texans", "team": None, "pos": None}]}}
    assert pm.fill_players(graded, 2026, 13)["detail"]["players"][0] == {"name": "Texans", "team": "HOU", "pos": "DST"}


def test_notes_are_kept_and_a_damaged_file_is_not_read_as_empty(tmp_path):
    pm.save_notes(13, "showdown_AAA_BBB", "stack the passing game")
    assert pm.load_notes() == {"13/showdown_AAA_BBB": "stack the passing game"}
    (tmp_path / "postmortem" / "notes.json").write_text("{broken")
    with pytest.raises(ValueError):
        pm.load_notes()
