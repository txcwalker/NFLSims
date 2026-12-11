"""Tests for src/api/etr_projections.py (ETR mode name matching) and the
optimizer_store `variant` namespace. Pure/synthetic -- no ETR file needed."""
import os

import pytest

from src.api import etr_projections as E
from src.api import optimizer_store as S


def _pool():
    return [
        {"name": "Amon-Ra St. Brown", "team": "DET", "pos": "WR", "salary": 8000, "dk_score": 17.0},
        {"name": "JMichael Sturdivant", "team": "GB", "pos": "WR", "salary": 3000, "dk_score": 6.0},
        {"name": "Kenneth Walker III", "team": "SEA", "pos": "RB", "salary": 7000, "dk_score": 15.0},
        {"name": "Defense", "team": "DEN", "pos": "DST", "salary": 3000, "dk_score": 8.0},
        {"name": "Zach Wilson", "team": "NO", "pos": "QB", "salary": 4500, "dk_score": 9.7},
    ]


def _etr(name, pos, team, mean=10.0, ceil=20.0, opp="ATL"):
    return {"name": name, "pos": pos, "team": team, "opp": opp, "mean": mean, "ceiling": ceil, "slate": "Main"}


def test_norm_name_strips_punctuation_accents_suffixes():
    assert E.norm_name("Amon-Ra St Brown") == E.norm_name("Amon-Ra St. Brown")
    assert E.norm_name("Kenneth Walker III") == E.norm_name("Kenneth Walker")
    assert E.norm_name("Ke'Shawn Williams") == "keshawn williams"


def test_exact_fuzzy_dst_and_unmatched():
    rows = [
        _etr("Amon-Ra St Brown", "WR", "DET"),       # punctuation only -> exact
        _etr("J Michael Sturdivant", "WR", "GB"),    # spacing drift -> fuzzy
        _etr("Kenneth Walker", "RB", "SEA"),          # suffix -> exact
        _etr("DEN DST", "DST", "DEN"),                # DST by team
        _etr("Spencer Rattler", "QB", "NO"),          # different starter than the pool -> unmatched
    ]
    m = E.match_to_pool(rows, _pool())
    assert set(m["matches"]) == {"Amon-Ra St. Brown_DET", "JMichael Sturdivant_GB",
                                 "Kenneth Walker III_SEA", "Defense_DEN"}
    assert [f["how"] for f in m["fuzzy"]] == ["fuzzy"]
    assert [u["name"] for u in m["unmatched"]] == ["Spencer Rattler"]


def test_name_on_wrong_team_is_not_applied():
    m = E.match_to_pool([_etr("Zach Wilson", "QB", "NYJ")], _pool())
    # NYJ isn't a pool team at all -> skipped, not reported as a miss
    assert m["matches"] == {} and m["unmatched"] == []
    pool = _pool() + [{"name": "Someone", "team": "NYJ", "pos": "QB", "salary": 1, "dk_score": 1}]
    m = E.match_to_pool([_etr("Zach Wilson", "QB", "NYJ")], pool)
    assert m["matches"] == {} and len(m["unmatched"]) == 1


def test_week_check_flags_stale_file():
    rows = [_etr("A", "WR", "DET", opp="ATL"), _etr("B", "WR", "SEA", opp="DAL")]
    assert E.week_check(rows, [("DET", "ATL"), ("DAL", "SEA")])["share"] == 1.0
    assert E.week_check(rows, [("KC", "LA")])["share"] == 0.0


def test_load_rows_drops_kickers_and_maps_dst(tmp_path):
    f = tmp_path / "p.csv"
    f.write_text('"Player","Pos","Team","Opp","DK Proj","DK Ceiling","Slate"\n'
                 '"Josh Allen","QB","BUF","@NE","22.6","34.2","Main"\n'
                 '"Some Kicker","K","BUF","@NE","8.0","14.0","Main"\n'
                 '"BUF DST","DST","BUF","@NE","7.0","15.0","Main"\n', encoding="utf-8-sig")
    rows = E.load_etr_rows(str(f))
    assert [(r["name"], r["pos"], r["mean"], r["ceiling"], r["opp"]) for r in rows] == [
        ("Josh Allen", "QB", 22.6, 34.2, "NE"), ("BUF DST", "DST", 7.0, 15.0, "NE")]


def test_dk_pos_column_and_teams_list(tmp_path):
    """The 2026-12-06 export names the column 'DK Pos' (not 'Pos'); payload lists
    the teams ETR covers so the frontend can zero players ETR omits."""
    f = tmp_path / "p.csv"
    f.write_text('"Player","DK Pos","Team","Opp","DK Proj","DK Ceiling"\n'
                 '"Josh Allen","QB","BUF","@NE","22.6","34.2"\n', encoding="utf-8-sig")
    assert [r["pos"] for r in E.load_etr_rows(str(f))] == ["QB"]
    payload = E.build_payload(13, _pool(), [("NE", "BUF")], etr_dir=str(tmp_path))
    assert payload["teams"] == ["BUF"]


def test_etr_only_players_carry_salary_game_and_ownership(tmp_path):
    """ETR rows with no pool player (salary + mean >= 3) come back in `etr_only`,
    with the game label oriented by the '@' on Opp (road team first)."""
    f = tmp_path / "p.csv"
    f.write_text('"Player","DK Pos","Team","Opp","DK Salary","DK Proj","Large Field","DK Ceiling"\n'
                 '"Brand New QB","QB","DET","@GB","$4,500","15.5","6.0%","30.1"\n'
                 '"Brand New QB2","QB","GB","DET","$4,000","14.0","2.0%","28.0"\n'
                 '"Tiny Guy","WR","DET","@GB","$3,000","0.4","0.0%","2.0"\n', encoding="utf-8-sig")
    got = E.build_payload(13, _pool(), [("GB", "DET")], etr_dir=str(tmp_path))["etr_only"]
    assert [(r["name"], r["game"], r["salary"], r["own"]) for r in got] == [
        ("Brand New QB", "DET@GB", 4500, 6.0), ("Brand New QB2", "DET@GB", 4000, 2.0)]


def test_build_payload_without_csv(tmp_path):
    assert E.build_payload(13, _pool(), [], etr_dir=str(tmp_path))["available"] is False


def test_optimizer_store_variants_are_separate_and_whitelisted(tmp_path, monkeypatch):
    monkeypatch.setitem(S.VARIANT_BASES, "", str(tmp_path / "sim"))
    monkeypatch.setitem(S.VARIANT_BASES, "etr", str(tmp_path / "etr"))
    S.write_state(2026, 13, {"who": "sim"})
    S.write_state(2026, 13, {"who": "etr"}, variant="etr")
    assert S.read_state(2026, 13)["who"] == "sim"
    assert S.read_state(2026, 13, "etr")["who"] == "etr"
    S.write_build(2026, 13, {"build_id": "B1"}, variant="etr")
    assert S.list_builds(2026, 13) == [] and len(S.list_builds(2026, 13, "etr")) == 1
    with pytest.raises(ValueError):
        S.clean_variant("../x")


def _write(path, lines, mtime):
    """Write a synthetic ETR export and pin its modified time."""
    path.write_text("\n".join(['"Player","DK Pos","Team","Opp","DK Salary","DK Proj","DK Ceiling"'] + lines) + "\n",
                    encoding="utf-8-sig")
    os.utime(path, (mtime, mtime))


def test_showdown_file_needs_this_matchup_and_includes_kickers(tmp_path):
    _write(tmp_path / "old.csv", ['"Josh Allen","QB","BUF","@MIA","","20","30"',
                                  '"Tua T","QB","MIA","BUF","","15","25"'], 3000)
    _write(tmp_path / "game.csv", ['"Josh Allen","QB","BUF","@NE","","22","34"',
                                   '"Drake Maye","QB","NE","BUF","","19","31"',
                                   '"Some Kicker","K","BUF","@NE","","8","14"'], 1000)
    pool = [{"name": "Josh Allen", "team": "BUF", "pos": "QB"},
            {"name": "Some Kicker", "team": "BUF", "pos": "K"}]
    got = E.build_showdown_payload("BUF", "NE", pool, etr_dir=str(tmp_path))
    assert got["file"] == "game.csv"  # the newer file is a different matchup
    assert set(got["matches"]) == {"Josh Allen_BUF", "Some Kicker_BUF"}
    assert "BUF|K" in got["team_positions"] and "NE|K" not in got["team_positions"]
    assert E.build_showdown_payload("GB", "DET", pool, etr_dir=str(tmp_path))["available"] is False


def test_classic_ignores_a_newer_one_game_export(tmp_path):
    games = [("NE", "BUF"), ("GB", "DET")]
    _write(tmp_path / "main.csv", ['"Josh Allen","QB","BUF","@NE","$8,000","22","34"',
                                   '"Amon-Ra St Brown","WR","DET","GB","$8,000","18","30"'], 1000)
    _write(tmp_path / "showdown.csv", ['"Amon-Ra St Brown","WR","DET","GB","$11,000","19","31"'], 3000)
    assert os.path.basename(E.select_csv(str(tmp_path), games, {"BUF", "DET"})) == "main.csv"


def test_week_folders_are_searched_and_other_weeks_hidden(tmp_path):
    for wk, name, mean in (("week 12", "old.csv", "9"), ("week 13", "new.csv", "22")):
        folder = tmp_path / wk / "main_slate"
        folder.mkdir(parents=True)
        _write(folder / name, [f'"Josh Allen","QB","BUF","@NE","$8,000","{mean}","30"',
                               '"Drake Maye","QB","NE","BUF","$7,000","19","31"'], 3000 if wk == "week 12" else 1000)
    got = E.build_showdown_payload("BUF", "NE", [{"name": "Josh Allen", "team": "BUF", "pos": "QB"}],
                                   etr_dir=str(tmp_path), week=13)
    assert got["file"] == "week 13/main_slate/new.csv"  # the newer week-12 file is hidden
    assert E.build_showdown_payload("BUF", "NE", [], etr_dir=str(tmp_path), week=14)["available"] is False


def test_showdown_export_format_ownership_and_classic_skips_it(tmp_path):
    """ETR's Showdown export: no DK prefix, no Opp, carries Total/CPT ownership."""
    sd = tmp_path / "week 13" / "showdown_BUF_NE"
    sd.mkdir(parents=True)
    (sd / "sd.csv").write_text(
        '"Player","Pos","Team","Salary","Proj","Ceiling","Total Own","CPT Own","CPT Salary","CPT Proj","Site","Slate"\n'
        '"Josh Allen","QB","BUF","$11,000","22.5","34.0","70.0%","25.0%","$16,500","33.8","DK","Monday"\n'
        '"Patriots","DST","NE","$3,000","6.0","11.0","10.0%","1.0%","$4,500","9.0","DK","Monday"\n', encoding="utf-8-sig")
    pool = [{"name": "Josh Allen", "team": "BUF", "pos": "QB"}, {"name": "Defense", "team": "NE", "pos": "DST"}]
    got = E.build_showdown_payload("BUF", "NE", pool, etr_dir=str(tmp_path), week=13)
    assert got["file"] == "week 13/showdown_BUF_NE/sd.csv" and got["has_ownership"] is True
    m = got["matches"]["Josh Allen_BUF"]
    assert (m["mean"], m["ceiling"], m["own_total"], m["own_cpt"]) == (22.5, 34.0, 70.0, 25.0)
    assert "Defense_NE" in got["matches"]
    assert E.build_showdown_payload("BUF", "MIA", pool, etr_dir=str(tmp_path), week=13)["available"] is False
    assert E.select_csv(str(tmp_path), [("BUF", "NE")], {"BUF", "NE"}, 13) is None


def test_snapshot_script_creates_etr_week_folders(tmp_path):
    """The weekly snapshot command makes the ETR drop folders and never touches
    what is already in them."""
    import importlib.util
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    spec = importlib.util.spec_from_file_location(
        "snapshot_slate_salaries", os.path.join(root, "scripts", "dfs_ownership", "snapshot_slate_salaries.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    kept = tmp_path / "week 15" / "TNF" / "sd.csv"
    kept.parent.mkdir(parents=True)
    kept.write_text("x", encoding="utf-8")

    assert mod.create_etr_folders(15, str(tmp_path)) == ["main_slate", "SNF", "MNF"]
    assert kept.read_text(encoding="utf-8") == "x"
    assert mod.create_etr_folders(15, str(tmp_path)) == []
    assert sorted(os.listdir(tmp_path / "week 15")) == ["MNF", "SNF", "TNF", "main_slate"]


def test_classic_ownership_is_large_field_and_flagged(tmp_path):
    header = ('"Player","DK Pos","Team","Opp","DK Salary","DK Proj","Small Field",'
              '"Large Field","DK Ceiling"')
    (tmp_path / "own.csv").write_text(
        header + "\n" + '"Amon-Ra St. Brown","WR","DET","GB","$8,000","18","30.0%","24.5%","30"\n',
        encoding="utf-8")
    pool = [{"name": "Amon-Ra St. Brown", "team": "DET", "pos": "WR", "salary": 8000, "dk_score": 17.0}]
    got = E.build_payload(1, pool, [("GB", "DET")], etr_dir=str(tmp_path))
    assert got["has_ownership"] is True
    assert got["matches"]["Amon-Ra St. Brown_DET"]["own"] == 24.5


def test_matched_field_reproduces_target_ownership_under_the_cap():
    from src.nfl_sim.field_simulator import build_field_sample_matched

    counts = {"QB": 6, "RB": 10, "WR": 14, "TE": 6, "DST": 6}
    slots = {"QB": 100.0, "RB": 250.0, "WR": 350.0, "TE": 100.0, "DST": 100.0}
    salary = {"QB": 6000, "RB": 6200, "WR": 5800, "TE": 4500, "DST": 3000}
    pool, target = [], {}
    for pos, n in counts.items():
        total = n * (n + 1) / 2
        for i in range(n):  # uneven: player i gets i+1 parts of the position's slots
            team = f"T{i % 6}"
            pool.append({"name": f"{pos}{i}", "team": team, "pos": pos,
                         "salary": salary[pos] + 100 * (i - n // 2), "projection": 10.0})
            target[(f"{pos}{i}", team)] = slots[pos] * (i + 1) / total
    pool.append({"name": "unowned", "team": "T0", "pos": "WR", "salary": 3000, "projection": 10.0})

    field = build_field_sample_matched(pool, target, salary_cap=50000, K=1500, seed=1)

    assert field["k_built"] >= 1400
    assert field["ownership_error"] < 2.5
    assert ("unowned", "T0") not in field["ownership_pct"]
    for lineup in field["lineups"]:
        assert len({p["name"] for p in lineup}) == 9
        assert 48000 <= sum(p["salary"] for p in lineup) <= 50000
    stacked = sum(any(p["team"] == lu[0]["team"] and p["pos"] in ("WR", "TE") for p in lu)
                  for lu in field["lineups"])
    assert stacked / field["k_built"] > 0.7

