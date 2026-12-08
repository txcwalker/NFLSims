"""Smaller Classic slates (Thanksgiving, Afternoon, ...) in the Classic optimizer.

Covers: which slates reach the DK Slate dropdown, main-slate detection on a
holiday week, DK's 2-game rule in both solvers, and the guarantees that a
smaller slate never writes main-slate records. No network.
"""
import os

import numpy as np
import pytest

from src.api import app as api
from src.evaluation import tournament_pool_eval
from src.scrapers import dk_classic_slates as classic
from src.scrapers import dk_scraper


def _contests(counts, game_type="Classic"):
    return [{"dg": dg, "gameType": game_type, "n": "NFL"} for dg, n in counts.items() for _ in range(n)]


def _group(day, suffix=None):
    return {"StartDateEst": f"{day}T13:00:00.0000000", "ContestStartTimeSuffix": suffix}


# -- main-slate detection -----------------------------------------------------

def test_holiday_slate_with_more_contests_does_not_become_main():
    contests = _contests({1: 5, 2: 9, 3: 1})
    groups = {1: _group("2026-11-29"), 2: _group("2026-11-26", " (Thu)"), 3: _group("2027-01-03")}
    assert dk_scraper._find_main_slate_draft_group_id(contests, groups) == 1


def test_far_future_unsuffixed_slate_is_not_main():
    contests = _contests({2: 4, 3: 1})
    groups = {2: _group("2026-11-30", " (Mon)"), 3: _group("2027-01-03")}
    assert dk_scraper._find_main_slate_draft_group_id(contests, groups) == 2


def test_without_draft_group_rows_most_contests_wins():
    assert dk_scraper._find_main_slate_draft_group_id(_contests({1: 2, 2: 7})) == 2


# -- dropdown -----------------------------------------------------------------

def _lobby(dg, game_type, day, suffix, games=2):
    return {"draft_group_id": dg, "game_type": game_type, "suffix": suffix, "game_count": games,
            "start_est": f"{day}T16:30:00.0000000", "contest_count": 3, "total_entries": 10}


@pytest.fixture
def registry(tmp_path, monkeypatch):
    monkeypatch.setattr(classic, "REGISTRY_PATH", str(tmp_path / "slates.json"))
    monkeypatch.setattr(classic, "week_dates", lambda year, week: ("2026-11-25", "2026-11-30"))
    monkeypatch.setattr(dk_scraper, "get_main_slate_pin", lambda year, week: {"draft_group_id": 100})
    return tmp_path


def test_only_this_weeks_smaller_classic_slates_are_listed(registry):
    lobby = [
        _lobby(100, "Classic", "2026-11-29", ""),
        _lobby(101, "Classic", "2026-11-26", "(Afternoon)"),
        _lobby(102, "Showdown Captain Mode", "2026-11-26", "(DET vs CHI)"),
        _lobby(103, "Madden Classic", "2026-11-26", ""),
        _lobby(104, "Single Stat - Touchdowns", "2026-11-26", ""),
        _lobby(105, "Classic", "2027-01-03", ""),
        _lobby(106, "Snake", "2026-11-26", ""),
    ]
    rows = classic.list_for_week(2026, 12, lobby, 100)
    assert [r["draft_group_id"] for r in rows] == [101]
    assert rows[0]["label"] == "Afternoon · 2 games · Thu 4:30PM"
    assert rows[0]["locked"] is False


def test_slate_stays_listed_after_leaving_the_lobby(registry):
    classic.list_for_week(2026, 12, [_lobby(101, "Classic", "2026-11-26", "(Thu)")], 100)
    rows = classic.list_for_week(2026, 12, [], 100)
    assert rows[0]["draft_group_id"] == 101 and rows[0]["locked"]
    assert rows[0]["label"].endswith("(locked)")
    assert classic.get_secondary(2026, 12, 101) is not None
    assert classic.get_secondary(2026, 13, 101) is None
    assert classic.is_registered(2026, 101)
    assert classic.get_secondary(2026, 12, 100) is None


def test_repointed_draft_group_is_rejected(registry, monkeypatch):
    classic.list_for_week(2026, 12, [_lobby(101, "Classic", "2026-11-26", "(Thu)")], 100)
    teams = {"CHI", "DET"}

    def fake(draft_group_id=None):
        return {"draft_group_id": draft_group_id, "is_live": True, "players": {("a", "CHI"): 5000},
                "defense": {}, "main_slate_teams": set(teams)}

    monkeypatch.setattr(dk_scraper, "get_dk_salaries", fake)
    assert classic.slate_salaries(2026, 12, 101)["is_live"]
    teams = {"BUF", "MIA"}
    bad = classic.slate_salaries(2026, 12, 101)
    assert not bad["is_live"] and not bad["players"] and not bad["main_slate_teams"]


# -- readable folder names ----------------------------------------------------

@pytest.mark.parametrize("dk_name, start, slug", [
    ("Thu", "2026-11-26", "thursday"),
    ("Afternoon", "2026-11-26", "thursday_afternoon"),   # holiday: day added
    ("Thu-Fri", "2026-11-26", "thursday_friday"),
    ("Wed-Mon", "2026-11-25", "wednesday_monday"),
    ("Early Only", "2026-11-29", "early_only"),          # Sunday: no day needed
    ("Primetime", "2026-11-29", "primetime"),
    ("", "2026-12-19", "saturday"),                      # unnamed slate
    ("", "2026-12-20", "short_slate"),
    ("Afternoon", None, "afternoon"),
])
def test_slate_slug(dk_name, start, slug):
    assert classic.slate_slug(dk_name, start) == slug


def test_folder_name_is_kept_and_never_shared(registry):
    thu = _lobby(101, "Classic", "2026-11-26", "(Thu)")
    classic.list_for_week(2026, 12, [thu, _lobby(102, "Classic", "2026-11-26", "(Thu)", games=3)], 100)
    assert classic.folder_name(2026, 12, 101) == "classic_thursday"
    assert classic.folder_name(2026, 12, 102) == "classic_thursday_2"
    # DK renames the slate: the saved folder must not move
    classic.list_for_week(2026, 12, [{**thu, "suffix": "(Turbo)"}], 100)
    assert classic.folder_name(2026, 12, 101) == "classic_thursday"
    assert classic.folder_name(2026, 12, 555) == "classic_555"  # not in the registry


# -- DK's 2-game rule ---------------------------------------------------------

def _pool(with_game):
    """9-man core in game A that beats everything, plus weak fillers in game B."""
    rows = []
    for pos, n in (("QB", 1), ("RB", 3), ("WR", 3), ("TE", 1), ("DST", 1)):
        rows += [("A", pos, 20.0)] * n
    rows += [("B", pos, 1.0) for pos in ("QB", "RB", "WR", "TE", "DST")]
    players = []
    for i, (game, pos, pts) in enumerate(rows):
        p = {"name": f"p{i}", "team": game, "pos": pos, "salary": 4000, "projection": pts}
        if with_game:
            p["game"] = game
        players.append(p)
    return players, np.array([r[2] for r in rows])


@pytest.mark.parametrize("solver", [api._solve_lineup_milp, api._solve_lineup_ilp])
def test_lineup_needs_two_games_only_when_pool_has_games(solver):
    for with_game, expected in ((False, 1), (True, 2)):
        players, scores = _pool(with_game)
        picked = solver(players, scores, 50000, [], 1, True, 1.0, 1, set(), set())
        assert len(picked) == 9
        assert len({players[i]["team"] for i in picked}) == expected


def test_single_game_field_lineups_are_dropped_and_ownership_recounted():
    a = {"name": "a", "team": "X", "game": "g1"}
    b = {"name": "b", "team": "Y", "game": "g2"}
    field = {"lineups": [[a, a], [a, b]], "ownership_pct": {}, "k_built": 2}
    out = api._drop_single_game_lineups(field)
    assert out["k_built"] == 1
    assert out["ownership_pct"] == {("a", "X"): 100.0, ("b", "Y"): 100.0}


# -- main-slate records stay main-slate ---------------------------------------

def test_smaller_slate_projections_never_go_through_the_week_freeze(monkeypatch):
    seen = []
    monkeypatch.setattr(api.dk_classic_slates, "get_secondary", lambda y, w, dg: {} if dg == 101 else None)
    monkeypatch.setattr(api.dk_classic_slates, "is_registered", lambda y, dg: dg in (101, 999))
    monkeypatch.setattr(api, "_get_secondary_week_projections", lambda w, y, dg: "smaller")
    monkeypatch.setattr(api.week_freeze, "serve", lambda *a, **k: seen.append(k["draft_group_id"]) or "main")
    assert api.get_week_projections(week=12, year=2026, draft_group_id=101) == "smaller"
    assert seen == []
    # another week's smaller slate is a stale id: serve this week's main slate
    assert api.get_week_projections(week=12, year=2026, draft_group_id=999) == "main"
    assert seen == [None]


def test_smaller_slate_ignores_main_prelock_snapshot(monkeypatch):
    import pandas as pd
    monkeypatch.setattr(api.dk_classic_slates, "get_secondary", lambda y, w, dg: {})
    monkeypatch.setattr(api.dk_classic_slates, "slate_salaries", lambda y, w, dg: {"from": dg})
    monkeypatch.setattr(api, "load_prelock_salary_snapshot",
                        lambda y, w, folder="main_slate": {"from": "main"} if folder == "main_slate" else None)
    assert api._resolve_dk_pool(pd.DataFrame({"week": [12]}), 2026, 101) == {"from": 101}


def test_smaller_slate_prefers_its_own_prelock_snapshot(registry, monkeypatch):
    import pandas as pd
    monkeypatch.setattr(api.dk_classic_slates, "get_secondary", lambda y, w, dg: {})
    monkeypatch.setattr(api.dk_classic_slates, "slate_salaries", lambda y, w, dg: {"from": "live"})
    monkeypatch.setattr(api, "load_prelock_salary_snapshot",
                        lambda y, w, folder="main_slate": {"from": folder})
    assert api._resolve_dk_pool(pd.DataFrame({"week": [12]}), 2026, 101) == {"from": "classic_101"}


def test_saved_build_is_tagged_only_for_a_smaller_slate(monkeypatch):
    monkeypatch.setattr(api.dk_classic_slates, "get_secondary",
                        lambda y, w, dg: {"label": "Thu · 3 games"} if dg == 101 else None)
    monkeypatch.setattr(api.optimizer_store, "write_build", lambda season, week, build, variant="": build)
    small = api.create_optimizer_build({"slate": {"draft_group_id": 101}}, week=12, season=2026)
    assert small["slate"] == {"draft_group_id": 101, "secondary": True, "label": "Thu · 3 games"}
    main = {"slate": {"draft_group_id": 100, "platform": "DK"}}
    assert api.create_optimizer_build(main, week=12, season=2026) == main


@pytest.mark.parametrize("slate, folder", [
    ({"draft_group_id": 101, "secondary": True}, "classic_101"),
    ({"draft_group_id": 100}, "main_slate"),
])
def test_paper_entries_go_to_the_builds_own_slate(registry, monkeypatch, slate, folder):
    folders = []
    monkeypatch.setattr(api.paper_store, "add_entry", lambda s, w, slate_id, e: folders.append(slate_id))
    api._bulk_register_paper_entries({"week": 12, "slate": slate, "lineups": [{"players": []}]}, "acct")
    assert folders == [folder]


def test_main_slate_grading_skips_smaller_slate_builds(monkeypatch):
    builds = {
        "small": {"build_id": "small", "slate": {"secondary": True}, "lineups": []},
        "main": {"build_id": "main", "slate": {"draft_group_id": 100}, "lineups": []},
    }
    store = tournament_pool_eval.optimizer_store
    monkeypatch.setattr(store, "list_builds", lambda s, w: [{"build_id": k, "created_at": ""} for k in builds])
    monkeypatch.setattr(store, "read_build", lambda s, w, bid: builds[bid])
    _, graded, _, _ = tournament_pool_eval.collect_pool(2026, 12)
    assert [b["build_id"] for b in graded] == ["main"]


# -- pre-lock salary snapshot -------------------------------------------------

@pytest.fixture
def snap(tmp_path, monkeypatch):
    """The snapshot script, pointed at a temp archive with a fake 4-team week."""
    import importlib.util
    path = os.path.join(dk_scraper.BASE_DIR, "scripts", "dfs_ownership", "snapshot_slate_salaries.py")
    spec = importlib.util.spec_from_file_location("snapshot_slate_salaries", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    archive = tmp_path / "data" / "dfs_ownership"
    monkeypatch.setattr(mod, "ARCHIVE", str(archive))
    monkeypatch.setattr(mod, "_week_teams", lambda week: {"CHI", "DET", "KC", "BUF"})
    monkeypatch.setattr(mod, "resolve_main_slate_draft_group_id", lambda y, w: 100)
    monkeypatch.setattr(mod, "get_dk_slates", lambda: {"slates": []})
    return mod


def _slate_row(dg, start, games=1):
    return {"draft_group_id": dg, "label": f"Slate {dg}", "start_est": start, "game_count": games}


def _dk_pool(teams):
    return {"is_live": True, "draft_group_id": 101, "main_slate_teams": set(teams),
            "players": {("a player", t): 5000 for t in teams},
            "player_pos": {("a player", t): "WR" for t in teams},
            "player_ids": {("a player", t): 7 for t in teams},
            "defense": {t: 3000 for t in teams}, "defense_ids": {t: 8 for t in teams},
            "defense_names": {t: t.title() for t in teams}}


def test_locked_slate_never_overwrites_its_saved_snapshot(snap, tmp_path):
    past, future = 1.0, 4e9
    empty, saved = tmp_path / "empty", tmp_path / "saved"
    saved.mkdir()
    (saved / "salaries_prelock.csv").write_text("x")
    assert not snap._locked_skip("s", str(saved), future, False)      # open: refresh
    assert not snap._locked_skip("s", str(saved), None, False)        # unknown: open
    assert snap._locked_skip("s", str(saved), past, True)             # keep, even on backfill
    assert snap._locked_skip("s", str(empty), past, False)            # missed: ask first
    assert not snap._locked_skip("s", str(empty), past, True)         # missed + backfill


def test_smaller_slates_are_saved_and_readable_by_the_app(snap, registry, tmp_path, monkeypatch):
    classic.list_for_week(2026, 12, [_lobby(101, "Classic", "2026-11-26", "(Thu)")], 100)
    rows = [_slate_row(101, "2099-11-26T13:00:00"), _slate_row(102, "2099-11-26T16:30:00"),
            _slate_row(103, "2000-11-26T13:00:00")]
    monkeypatch.setattr(snap.dk_classic_slates, "list_for_week", lambda *a: rows)
    pools = {101: ["CHI", "DET"], 102: ["MIA", "NYJ"]}  # 102: id reused for other teams
    monkeypatch.setattr(snap.dk_classic_slates, "slate_salaries", lambda y, w, dg: _dk_pool(pools[dg]))
    assert snap.snapshot_small_slates(12, 2026) == 1
    week_dir = tmp_path / "data" / "dfs_ownership" / "2026" / "week_12"
    assert sorted(p.name for p in week_dir.iterdir()) == ["classic_thursday"]

    monkeypatch.setattr(dk_scraper, "BASE_DIR", str(tmp_path))
    got = dk_scraper.load_prelock_salary_snapshot(2026, 12, "classic_thursday")
    assert got["main_slate_teams"] == {"CHI", "DET"}
    assert got["players"] == {("a player", "CHI"): 5000, ("a player", "DET"): 5000}
    assert got["defense"] == {"CHI": 3000, "DET": 3000}
    assert dk_scraper.load_prelock_salary_snapshot(2026, 12) is None  # not the main slate's
