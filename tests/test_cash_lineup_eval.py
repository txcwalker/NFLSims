"""Tests for src/evaluation/cash_lineup_eval.py -- Cash Lineups grading.

Pure functions against synthetic inputs (no real sims / network): the
latest-download staleness rule for DK standings CSVs, per-lineup grading
(projection sources, actual-score fallbacks, sim percentile) and the
benchmark comparison summary.
"""
import json
import os

import numpy as np
import pytest

from src.api import cash_pool_store, etr_projections
from src.evaluation import cash_lineup_eval as ce

KEY = lambda name: (name, None)  # noqa: E731 -- player_key for an already-normalized skill name
DST = lambda team: ("__dst__", team)  # noqa: E731


def _write_standings(folder, fname, rows, mtime):
    """A minimal DK standings export: lineup columns blank, Player/FPTS summary rows."""
    os.makedirs(folder, exist_ok=True)
    path = os.path.join(folder, fname)
    with open(path, "w", encoding="utf-8") as f:
        f.write("Rank,EntryId,EntryName,Points,Lineup,,Player,Roster Position,%Drafted,FPTS\n")
        for name, pos, fpts in rows:
            f.write(f",,,,,,{name},{pos},1.00%,{fpts}\n")
    os.utime(path, (mtime, mtime))
    return path


def test_load_dk_actuals_latest_download_wins(tmp_path):
    folder = ce.main_slate_dir(2026, 1, str(tmp_path))
    # Early (mid-slate) file has stale scores; a later file has the finals.
    _write_standings(folder, "slant_9_150max.csv", [("Justin Jefferson", "WR", "12.0"), ("Jets", "DST", "3")], 1000)
    _write_standings(folder, "screenpass_15_5max.csv", [("Justin Jefferson", "WR", "31.2")], 2000)
    # salaries_prelock.csv is not a standings file and must be ignored
    with open(os.path.join(folder, "salaries_prelock.csv"), "w") as f:
        f.write("name,team,pos,salary\njustin jefferson,MIN,WR,8000\n")
    got = ce.load_dk_actuals(2026, 1, str(tmp_path))
    assert got[KEY("justin jefferson")] == 31.2      # later download wins
    assert got[DST("NYJ")] == 3.0                    # only-in-older-file player kept
    assert ce.load_dk_actuals(2026, 2, str(tmp_path)) == {}   # no archive -> not gradable


def _players():
    return [
        {"slot": "QB", "name": "Jared Goff", "team": "DET", "pos": "QB", "projection": 20.0, "salary": 6000},
        {"slot": "WR", "name": "Devaughn Vele", "team": "NO", "pos": "WR", "salary": 3500},   # no own projection
        {"slot": "DST", "name": "Jets", "team": "NYJ", "pos": "DST", "projection": 5.0, "salary": 2500},
    ]


def test_grade_lineup_sources_totals_and_percentile():
    proj_lookup = {KEY("devaughn vele"): 7.0}
    actuals = {KEY("jared goff"): 16.0, DST("NYJ"): 9.0}
    fallback = {KEY("devaughn vele"): 19.9}
    sims = {KEY("jared goff"): np.array([10.0, 20.0, 30.0, 40.0]),
            KEY("devaughn vele"): np.array([0.0, 5.0, 10.0, 15.0]),
            DST("NYJ"): np.array([0.0, 5.0, 10.0, 15.0])}
    g = ce.grade_lineup(_players(), proj_lookup, actuals, fallback, sims, 4)

    by = {p["name"]: p for p in g["players"]}
    assert by["Jared Goff"]["source"] == "dk" and by["Jared Goff"]["diff"] == -4.0
    assert by["Devaughn Vele"]["projection"] == 7.0 and by["Devaughn Vele"]["source"] == "nflverse"
    assert g["projected"] == 32.0 and g["actual"] == 44.9 and g["diff"] == 12.9
    assert g["salary"] == 12000 and g["n_beat"] == 2 and g["missing"] == []
    # lineup sims per iteration: 10, 30, 50, 70 -> 44.9 beats 2 of 4
    assert g["sim"]["actual_percentile"] == 50.0
    assert g["sim"]["p50"] == 40.0


def test_grade_lineup_missing_player_counts_zero_and_no_sims():
    g = ce.grade_lineup(_players(), {}, {KEY("jared goff"): 16.0}, {}, {}, 0)
    assert g["actual"] == 16.0
    assert set(g["missing"]) == {"Devaughn Vele", "NYJ DST"}
    assert g["sim"] is None
    assert next(p for p in g["players"] if p["name"] == "Devaughn Vele")["projection"] is None


def _graded(label, actual, players):
    return {"label": label, "projected": 150.0, "actual": actual, "diff": actual - 150.0,
            "players": [{"name": n, "team": t, "pos": pos, "actual": a} for n, t, pos, a in players]}


def test_summarize_counts_and_overlap():
    ours = [
        _graded("Build 1", 140.0, [("Jahmyr Gibbs", "DET", "RB", 37.6), ("Jared Goff", "DET", "QB", 16.4),
                                   ("Defense", "NYJ", "DST", 9.0)]),
        _graded("Build 2", 170.0, []),
    ]
    bench = [_graded("Adam Levitan", 160.0, [("jahmyr gibbs", "DET", "RB", 37.6), ("Jonathan Taylor", "IND", "RB", 26.1),
                                            ("Jets", "NYJ", "DST", 9.0)])]
    s = ce.summarize(ours, bench)
    assert s["avg_actual"] == 155.0 and s["n_beat_projection"] == 1 and s["best_actual"] == 170.0
    b = s["benchmarks"][0]
    assert b["n_ours_beat_it"] == 1 and b["top_build_minus_benchmark"] == -20.0
    # case-insensitive name match; DST matched on team regardless of display name
    assert [p["name"] for p in b["shared"]] == ["Jahmyr Gibbs", "Defense"]
    assert [p["name"] for p in b["only_ours"]] == ["Jared Goff"]
    assert [p["name"] for p in b["only_theirs"]] == ["Jonathan Taylor"]


def test_load_benchmarks_filters_week(tmp_path):
    p = ce.benchmark_path(2026, str(tmp_path))
    os.makedirs(os.path.dirname(p))
    with open(p, "w") as f:
        json.dump({"lineups": [{"week": 1, "label": "A", "players": []}, {"week": 2, "label": "B", "players": []}]}, f)
    assert [b["label"] for b in ce.load_benchmarks(2026, 2, str(tmp_path))] == ["B"]
    assert ce.load_benchmarks(2027, 1, str(tmp_path)) == []


def test_build_cash_eval_not_gradable_without_standings(tmp_path):
    assert ce.build_cash_eval(2026, 9, [], [], str(tmp_path)) == {
        "gradable": False, "ours": [], "benchmarks": [], "summary": {}}


def test_rescale_draws_moves_mean_and_keeps_shape():
    draws = {KEY("a"): np.array([5.0, 10.0, 15.0]), KEY("b"): np.array([0.0, 1.0]), KEY("c"): np.array([2.0, 4.0])}
    out = ce.rescale_draws(draws, {KEY("a"): 20.0, KEY("b"): 9.0})
    assert list(out[KEY("a")]) == [10.0, 20.0, 30.0]
    assert list(out[KEY("b")]) == [0.0, 1.0]      # draw mean <= 1 point: left alone
    assert list(out[KEY("c")]) == [2.0, 4.0]      # no target: left alone
    assert list(draws[KEY("a")]) == [5.0, 10.0, 15.0]   # input untouched


def test_no_percentile_when_a_player_has_no_sim_draws():
    sims = {KEY("jared goff"): np.array([10.0, 20.0])}
    g = ce.grade_lineup(_players(), {}, {KEY("jared goff"): 16.0}, {}, sims, 2)
    assert g["sim"] is None


def test_cash_line_round_trip_and_unreadable_file(tmp_path):
    base = str(tmp_path)
    assert ce.load_cash_line(2026, 13, base) is None
    assert ce.save_cash_line(2026, 13, 128.456, base) == 128.46
    ce.save_cash_line(2026, 12, 119, base)
    assert ce.load_cash_line(2026, 13, base) == 128.46
    assert ce.save_cash_line(2026, 13, None, base) is None
    assert ce.load_cash_line(2026, 12, base) == 119.0
    with open(ce.cash_line_path(2026, base), "w") as f:
        f.write("{broken")
    with pytest.raises(ValueError):
        ce.save_cash_line(2026, 13, 100, base)    # never overwrite what couldn't be read


def test_summarize_cash_line_counts_ties_as_cashed():
    ours = [_graded("Build 1", 120.0, []), _graded("Build 2", 119.9, [])]
    bench = [_graded("Adam Levitan", 130.0, [])]
    s = ce.summarize(ours, bench, cash_line=120.0)
    assert s["n_cashed"] == 1 and s["benchmarks"][0]["cashed"] is True
    s = ce.summarize(ours, bench)
    assert s["n_cashed"] is None and s["benchmarks"][0]["cashed"] is None


def test_cash_pools_are_kept_per_source(tmp_path, monkeypatch):
    monkeypatch.setattr(cash_pool_store, "_BASE", str(tmp_path))
    cash_pool_store.write_pool(2026, 13, [{"name": "A", "team": "X"}], [], "etr")
    assert cash_pool_store.read_pool(2026, 13) == {"excluded": [], "locked": []}
    assert cash_pool_store.read_pool(2026, 13, "etr")["excluded"] == [{"name": "A", "team": "X"}]
    with pytest.raises(ValueError):
        cash_pool_store.read_pool(2026, 13, "../x")


def test_etr_cash_pool_matches_the_optimizer_rules():
    def row(name, team, salary=5000, mean=10.0, is_main=True, pos="WR"):
        return {"name": name, "team": team, "pos": pos, "salary": salary, "dk_score": mean,
                "is_main": is_main, "opponent": "vs OPP"}
    pool_rows = [row("Matched", "DET"), row("Omitted", "DET"), row("Uncovered", "CHI"),
                 row("OffSlate", "DET", is_main=False), row("Unpriced", "DET", salary=None)]
    extra = {"name": "Added", "team": "DET", "pos": "QB", "salary": 4800, "mean": 15.5}
    payload = {"matches": {"Matched_DET": {"mean": 18.0}}, "teams": ["DET", "SEA"],
               "etr_only": [extra, {**extra, "name": "OtherSlate", "team": "SEA"},
                            {**extra, "name": "Matched"}]}
    got = {p["name"]: p for p in etr_projections.build_cash_pool(payload, pool_rows)}
    assert set(got) == {"Matched", "Omitted", "Uncovered", "Added"}
    assert got["Matched"]["projection"] == 18.0 and got["Matched"]["sim_mean"] == 10.0
    assert got["Omitted"]["etr_omitted"] and got["Omitted"]["projection"] == 0.0
    assert not got["Uncovered"]["etr"] and got["Uncovered"]["projection"] == 10.0
    assert got["Added"]["etr_only"] and got["Added"]["salary"] == 4800 and got["Added"]["opponent"] == "vs OPP"


def test_season_row_and_totals(tmp_path):
    base = str(tmp_path)
    _write_standings(ce.main_slate_dir(2026, 1, base), "a.csv",
                     [("Jared Goff", "QB", "20.0"), ("Devaughn Vele", "WR", "10.0"), ("Jets", "DST", "5")], 1000)
    p = ce.benchmark_path(2026, base)
    os.makedirs(os.path.dirname(p))
    with open(p, "w") as f:
        json.dump({"lineups": [{"week": 1, "label": "Adam Levitan", "h2h_win_pct": 60.0,
                                "players": _players()[:2]}]}, f)
    ours = [{"slots": _players()}, {"slots": _players()[1:]}]      # 35.0 and 15.0 real points
    row = ce.season_row(2026, 1, ours, base)
    assert (row["top"], row["avg"], row["best"], row["bench"]) == (35.0, 25.0, 35.0, 30.0)
    assert row["n_beat_bench"] == 1 and row["shared"] == 2 and row["h2h_win_pct"] == 60.0
    assert ce.season_row(2026, 2, ours, base) is None            # no standings archived
    no_bench = {**row, "week": 10, "bench": None, "top": 500.0}
    totals = ce.season_totals([row, no_bench])                   # unmatched week excluded
    assert totals["weeks"] == 1 and totals["top"] == 35.0 and totals["top_beat_weeks"] == 1
    assert (totals["n_beat_bench"], totals["n_builds"]) == (1, 2)
    assert ce.season_totals([no_bench]) is None
