"""src/evaluation/contest_structure.py -- hand-computed payout-structure stats."""
import json

from src.evaluation import contest_structure as cs

# 10-entry-capacity toy contest: $10 fee, $90 pool.
TIERS = [
    {"rank_start": 1, "rank_end": 1, "payout": 40.0},
    {"rank_start": 2, "rank_end": 3, "payout": 15.0},
    {"rank_start": 4, "rank_end": 6, "payout": 6.666666666666667},
]


def test_view_stats_pre_lock_hand_computed():
    s = cs.view_stats(TIERS, 90.0, 10.0, 10)
    assert s["paying"] == 6 and s["cash_pct"] == 60.0
    assert s["top1_share"] == round(100 * 40 / 90, 2)          # 44.44
    assert s["top10_share"] == 100.0                            # all 6 paid ranks are in the top 10
    assert s["top1pct_entries"] == 1                            # ceil(1% of 10) = 1
    assert s["fees_collected"] == 100.0 and s["rake_usd"] == 10.0 and s["rake_pct"] == 10.0
    assert s["overlay_usd"] == 0.0 and s["min_cash_x"] == 0.67


def test_overlay_is_reported_and_rake_never_negative():
    # only 6 of 10 entries showed up: fees $60 < $90 pool -> $30 overlay = 3 entries' worth
    s = cs.view_stats(TIERS, 90.0, 10.0, 6)
    assert s["rake_pct"] == 0.0 and s["rake_usd"] == 0.0
    assert s["overlay_usd"] == 30.0 and s["overlay_entries"] == 3.0
    assert s["cash_pct"] == 100.0


def test_paid_through_splits_inside_a_tier():
    assert cs.paid_through(TIERS, 2) == 55.0                    # 40 + 15
    assert cs.paid_through(TIERS, 5) == 40 + 30 + 2 * TIERS[2]["payout"]


def test_tier_rows_cumulative_columns():
    rows = cs.tier_rows(TIERS, 90.0, 10, 8)
    assert [r["spots"] for r in rows] == [1, 2, 3]
    assert rows[-1]["cum_pct_pool"] == 100.0
    assert abs(sum(r["pct_pool"] for r in rows) - 100.0) < 0.05
    assert rows[0]["cum_pct_field_pre"] == 10.0 and rows[0]["cum_pct_field_post"] == 12.5


def test_load_week_matches_standings_file(tmp_path):
    slate = tmp_path / "data" / "dfs_ownership" / "2026" / "week_05" / "main_slate"
    slate.mkdir(parents=True)
    contest = {"contest_id": 1, "name": "NFL $90 Toy", "stem": "toy_10_1max", "entry_fee": 10.0,
               "prize_pool": 90.0, "max_entries": 10, "max_entries_per_user": 1, "tiers": TIERS}
    (slate / "payouts.json").write_text(json.dumps({"slate_id": "main_slate", "contests": [contest]}))
    (slate / "toy_10_1max.csv").write_text("Rank,EntryId,EntryName,Points\n1,a,x,10\n2,b,y,9\n3,c,z,8\n")
    out = cs.load_week(2026, 5, base_dir=str(tmp_path))
    c = out["slates"][0]["contests"][0]
    assert c["actual_field"] == 3 and c["post"]["field"] == 3 and c["pre"]["field"] == 10
    assert c["post"]["overlay_usd"] == 60.0                      # $30 collected vs $90 pool
    assert cs.available_weeks(2026, base_dir=str(tmp_path)) == [5]
    # no standings file -> post-lock view is None, pre-lock still there
    (slate / "toy_10_1max.csv").unlink()
    c = cs.load_week(2026, 5, base_dir=str(tmp_path))["slates"][0]["contests"][0]
    assert c["post"] is None and c["pre"] is not None
