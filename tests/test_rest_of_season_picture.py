"""Tests for the pure aggregation helpers in build_rest_of_season_picture_2026.py (field + draft
construction from per-team odds). The Monte Carlo loop itself is covered by test_standings_tiebreakers."""
import importlib.util
import os

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SPEC = importlib.util.spec_from_file_location(
    "build_rest_of_season_picture_2026",
    os.path.join(ROOT, "scripts", "simulation_runners", "build_rest_of_season_picture_2026.py"))
mod = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(mod)


def fake_summaries():
    out = []
    for i, (team, (conf, div)) in enumerate(sorted(mod.TEAM_DIVISIONS.items())):
        out.append({'team': team, 'conference': conf, 'division': div,
                    'div_pct': 100 - i, 'playoff_pct': 100 - 2 * i if i < 30 else 1,
                    'avg_seed': 1 + i / 4, 'avg_pick': 32 - i, 'bye_pct': 0, 'seed_pct': [0] * 8})
    return out


def test_projected_picture_picks_division_leaders_then_three_wild_cards():
    pic = mod.projected_picture(fake_summaries())
    for conf, rows in pic.items():
        assert len(rows) == 16
        assert [r['seed'] for r in rows] == list(range(1, 17))
        assert sum(r['division_winner'] for r in rows) == 4
        assert all(r['division_winner'] for r in rows[:4])            # seeds 1-4 = division leaders
        assert sum(r['in_playoffs'] for r in rows) == 7
        assert len({r['division'] for r in rows[:4]}) == 4            # one leader per division


def test_projected_draft_orders_by_average_pick_and_flags_field():
    s = fake_summaries()
    pic = mod.projected_picture(s)
    draft = mod.projected_draft(s, pic)
    assert [r['pick'] for r in draft] == list(range(1, 33))
    assert [r['avg_pick'] for r in draft] == sorted(r['avg_pick'] for r in draft)
    assert sum(r['in_playoffs'] for r in draft) == 14
