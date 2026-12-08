"""
audit_is_it_working.py -- "coaches are going for it more -- is it working?" (Deepthrow piece, part 2).

Inputs : data/interim/_fd_audit_pbp.parquet (all plays, 2015-2025), data/interim/_fd_audit_engine_full.parquet
         (4th downs only, same window, already graded by the live decision engine).
Outputs: stdout tables + CSVs under docs/eda_outputs/fourth_down_trends/is_it_working/.
Purpose: five requested cuts, plus one the request didn't list (the direct one: is the coach's
         CHOICE itself getting better, independent of how often they go for it) and a check on
         whether rising go-rate is landing in good spots or bad ones.

Caveats baked into the method, not just asserted in prose:
  - Margin of victory / parity / scoring-environment stats are CONTEXT, not evidence of decision
    quality -- they move with kickoff rules, the 17th game, rule changes, etc. Reported as such.
  - Win totals aren't comparable 2015-2020 (16 games) vs 2021-2025 (17 games) -- win% is used
    wherever the comparison crosses that boundary.
  - "Decision quality" never uses outcome (did the 4th down succeed) -- it's the EV-based grade
    on the pre-snap choice (grade_options() in src/live/decision_engine.py), so a good call that
    fails to a drop/pick/missed kick already grades as good. No separate exclusion needed for
    physical mistakes -- that's automatic by construction.
"""
import os
import numpy as np
import pandas as pd

pd.set_option("display.width", 220)
pd.set_option("display.max_columns", 40)
OUT = "docs/eda_outputs/fourth_down_trends/is_it_working"
os.makedirs(OUT, exist_ok=True)

pbp = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
eng = pd.read_parquet("data/interim/_fd_audit_engine_full.parquet")
eng = eng[eng.err.isna()].copy() if "err" in eng else eng.copy()

# ---------------------------------------------------------------------------
# Game-level table: one row per game, real final scores (max of the monotonic running total --
# NOT total_home_score/away_score at an arbitrary row, which was last session's bug).
# ---------------------------------------------------------------------------
finals = pbp.groupby(["game_id", "season", "week", "season_type", "home_team", "away_team"]).agg(
    home_final=("total_home_score", "max"), away_final=("total_away_score", "max")).reset_index()
finals["margin"] = (finals.home_final - finals.away_final).abs()
finals["winner"] = np.where(finals.home_final > finals.away_final, finals.home_team,
                     np.where(finals.away_final > finals.home_final, finals.away_team, "TIE"))
finals["loser"] = np.where(finals.winner == finals.home_team, finals.away_team,
                    np.where(finals.winner == finals.away_team, finals.home_team, "TIE"))
reg = finals[finals.season_type == "REG"].copy()

# =============================================================================
# 1. AVERAGE MARGIN OF VICTORY PER YEAR  (context, not direct evidence)
# =============================================================================
print("=" * 100, "\n1. AVERAGE MARGIN OF VICTORY PER SEASON (regular season)\n", "=" * 100)
mov = reg.groupby("season").margin.agg(["mean", "median", "std", "count"]).round(2)
print(mov)
mov.to_csv(f"{OUT}/1_margin_of_victory.csv")

# =============================================================================
# 4. LEAGUE PARITY -- win% distribution per season (win totals aren't comparable across the
#    16-game/17-game boundary in 2021, so win% is the primary cut; raw win total shown alongside).
# =============================================================================
print("\n" + "=" * 100, "\n4. LEAGUE PARITY -- team win% per season (mean is ~.500 by construction; spread is parity)\n", "=" * 100)
home_w = reg[["season", "home_team"]].rename(columns={"home_team": "team"})
away_w = reg[["season", "away_team"]].rename(columns={"away_team": "team"})
games_played = pd.concat([home_w, away_w]).groupby(["season", "team"]).size().rename("games").reset_index()
win_credit = pd.concat([
    reg[["season"]].assign(team=reg.winner, credit=1.0),
    reg[reg.winner == "TIE"][["season"]].assign(team=np.nan, credit=0.0),  # ties handled via the 0.5/0.5 block below
]).dropna(subset=["team"])
# ties: half a win each for both home and away team
ties = reg[reg.winner == "TIE"]
tie_credit = pd.concat([ties[["season"]].assign(team=ties.home_team, credit=0.5),
                         ties[["season"]].assign(team=ties.away_team, credit=0.5)])
win_credit = pd.concat([win_credit, tie_credit])
wins = win_credit.groupby(["season", "team"]).credit.sum().rename("wins").reset_index()
standings = games_played.merge(wins, on=["season", "team"], how="left").fillna({"wins": 0})
standings["win_pct"] = standings.wins / standings.games
parity = standings.groupby("season").agg(mean_win_pct=("win_pct", "mean"), median_win_pct=("win_pct", "median"),
                                          std_win_pct=("win_pct", "std"), mean_wins=("wins", "mean"),
                                          median_wins=("wins", "median"), std_wins=("wins", "std")).round(3)
print(parity)
parity.to_csv(f"{OUT}/4_league_parity.csv")

# =============================================================================
# team-season points scored (for #5) and the decision-quality metric (for #2 and #5)
# =============================================================================
pts_home = reg[["season", "home_team", "home_final"]].rename(columns={"home_team": "team", "home_final": "points"})
pts_away = reg[["season", "away_team", "away_final"]].rename(columns={"away_team": "team", "away_final": "points"})
points = pd.concat([pts_home, pts_away]).groupby(["season", "team"]).points.sum().reset_index()

e = eng.copy()
e["act"] = np.select([e.play_type.isin(["run", "pass"]), e.play_type == "punt", e.play_type == "field_goal"],
                      ["go", "punt", "fg"], default="other")
e = e[e.act != "other"]
grade_col = e.act.map({"go": "go_grade", "punt": "punt_grade", "fg": "fg_grade"})
regret_col = e.act.map({"go": "go_regret", "punt": "punt_regret", "fg": "fg_regret"})
e["coach_grade"] = [e.iloc[i][c] if pd.notna(c) else None for i, c in enumerate(grade_col)]
e["coach_regret"] = [e.iloc[i][c] if pd.notna(c) else np.nan for i, c in enumerate(regret_col)]
e = e[(e.coach_grade.notna()) & (e.season_type == "REG")].copy()
e["is_good"] = e.coach_grade.isin(["best", "toss_up", "acceptable"])

team_quality = e.groupby(["season", "posteam"]).agg(
    n_4th=("coach_regret", "size"), mean_regret=("coach_regret", "mean"), good_pct=("is_good", "mean")
).reset_index().rename(columns={"posteam": "team"})
team_quality = team_quality[team_quality.n_4th >= 8]  # drop tiny samples (partial seasons, abbreviated weeks)

panel = team_quality.merge(standings, on=["season", "team"]).merge(points, on=["season", "team"])
panel.to_csv(f"{OUT}/team_season_panel.csv", index=False)

# =============================================================================
# 2 & 5. Decision quality vs win rate and vs points scored
# =============================================================================
print("\n" + "=" * 100, "\n2/5. TEAM-SEASON DECISION QUALITY vs WIN% AND POINTS SCORED\n", "=" * 100)
print(f"team-seasons in panel: {len(panel)} (teams with <8 graded 4th downs in a season dropped)")


def corr_block(sub, label):
    r1 = sub["mean_regret"].corr(sub["win_pct"])
    r2 = sub["good_pct"].corr(sub["win_pct"])
    r3 = sub["mean_regret"].corr(sub["points"])
    r4 = sub["good_pct"].corr(sub["points"])
    print(f"{label:16s}  n={len(sub):4d}   corr(mean_regret, win%)={r1:+.3f}   corr(good%, win%)={r2:+.3f}   "
          f"corr(mean_regret, points)={r3:+.3f}   corr(good%, points)={r4:+.3f}")


corr_block(panel, "ALL 2015-2025")
corr_block(panel[panel.season <= 2019], "2015-2019")
corr_block(panel[panel.season >= 2020], "2020-2025")

# quartile cut: teams with the best decision-making (lowest mean_regret) vs the worst, win% comparison
panel["regret_quartile"] = panel.groupby("season").mean_regret.transform(lambda s: pd.qcut(s, 4, labels=["Q1 best", "Q2", "Q3", "Q4 worst"]))
by_q = panel.groupby("regret_quartile", observed=True).agg(n=("team", "size"), win_pct=("win_pct", "mean"), points=("points", "mean")).round(3)
print("\nBy decision-quality quartile (within-season, Q1 = best decisions that year):")
print(by_q)
by_q.to_csv(f"{OUT}/2_5_quality_quartiles.csv")

# =============================================================================
# 3. ONE-SCORE GAMES: winner's vs loser's decision quality on 4th downs inside the final 5:00
# =============================================================================
print("\n" + "=" * 100, "\n3. ONE-SCORE GAMES -- winner vs loser decision quality, 4th downs inside the final 5:00\n", "=" * 100)
one_score = finals[(finals.margin >= 1) & (finals.margin <= 8)][["game_id", "season", "winner", "loser"]]
late4 = e[e.game_seconds_remaining <= 300][["game_id", "posteam", "coach_regret", "is_good"]]
w = one_score.merge(late4, left_on=["game_id", "winner"], right_on=["game_id", "posteam"])
l = one_score.merge(late4, left_on=["game_id", "loser"], right_on=["game_id", "posteam"])
w_agg = w.groupby(["game_id", "season"]).agg(winner_regret=("coach_regret", "mean"), winner_good=("is_good", "mean"), winner_n=("coach_regret", "size")).reset_index()
l_agg = l.groupby(["game_id", "season"]).agg(loser_regret=("coach_regret", "mean"), loser_good=("is_good", "mean"), loser_n=("coach_regret", "size")).reset_index()
both = w_agg.merge(l_agg, on=["game_id", "season"], how="outer")
both_complete = both.dropna(subset=["winner_regret", "loser_regret"])  # only games where BOTH teams had a graded 4th down in the window
print(f"one-score games total: {len(one_score)}; with a graded 4th down for the winner: {len(w_agg)}; for the loser: {len(l_agg)}; for both: {len(both_complete)}")
both_complete["winner_better"] = both_complete.winner_regret < both_complete.loser_regret
print("\noverall: winner had the better (lower-regret) 4th-down decisions than the loser in",
      round(both_complete.winner_better.mean() * 100, 1), "% of these games  (50% = decisions in this window don't separate winners from losers)")
by_season_ws = both_complete.groupby("season").agg(n=("winner_better", "size"), winner_better_pct=("winner_better", "mean"),
                                                    winner_mean_regret=("winner_regret", "mean"), loser_mean_regret=("loser_regret", "mean")).round(3)
print("\nby season:")
print(by_season_ws)
both_complete.to_csv(f"{OUT}/3_one_score_games_detail.csv", index=False)
by_season_ws.to_csv(f"{OUT}/3_one_score_games_by_season.csv")

# =============================================================================
# EXTRA: is the rising go-rate landing in good spots? wrong-tag rate on GO calls specifically,
# plus the direct "is the choice itself improving" trend (tag_best% / mean_regret, league-wide).
# =============================================================================
print("\n" + "=" * 100, "\nEXTRA. Is rising aggression landing in good spots? GO-call quality by season\n", "=" * 100)
go_only = e[e.act == "go"]
go_by_season = go_only.groupby("season").coach_grade.value_counts(normalize=True).unstack(fill_value=0).round(3) * 100
go_by_season["mean_regret_on_go"] = go_only.groupby("season").coach_regret.mean().round(2)
print(go_by_season)
go_by_season.to_csv(f"{OUT}/extra_go_call_quality_by_season.csv")

print("\nleague-wide mean regret (all decisions) and tag_best%, for reference against the above:")
headline = e.groupby("season").agg(mean_regret=("coach_regret", "mean"),
                                     best_pct=("coach_grade", lambda s: (s == "best").mean() * 100)).round(3)
print(headline)
headline.to_csv(f"{OUT}/extra_headline_quality_by_season.csv")

print(f"\nAll CSVs written under {OUT}/")
