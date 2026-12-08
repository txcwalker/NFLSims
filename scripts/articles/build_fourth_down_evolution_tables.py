"""
build_fourth_down_evolution_tables.py -- generates the three HTML <table> fragments
(as plain, class-based markup, no inline colors) used by both the email and site
builds of the "Evolution of Going For It" article. Reuses only already-computed
data (by_season.csv, 2_5_quality_quartiles_full.csv, and the same comeback logic
run earlier in the session) -- no new analysis, just re-deriving the same facts
once more in assemblable form so the two HTML builds don't hand-transcribe numbers
independently.
"""
import numpy as np
import pandas as pd

OUT = "docs/articles/fourth_down_evolution"


def ordinal(n):
    return {1: "1st", 2: "2nd", 3: "3rd", 4: "4th"}.get(int(n), f"{int(n)}th")


# ---------------------------------------------------------------------------
# Table 1: the 8 two-score, <=3:00-left comebacks, with field position/QB/score
# ---------------------------------------------------------------------------
df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
d = df[(df.qtr <= 4) & df.game_seconds_remaining.notna() & df.posteam_score.notna() & df.defteam_score.notna()
       & df.posteam.notna() & df.home_team.notna()].copy()
d["home_score_now"] = np.where(d.posteam == d.home_team, d.posteam_score, d.defteam_score)
d["away_score_now"] = np.where(d.posteam == d.home_team, d.defteam_score, d.posteam_score)
late = d[d.game_seconds_remaining <= 180].sort_values(["game_id", "game_seconds_remaining"], ascending=[True, False])
first = late.groupby("game_id", as_index=False).first()
first["deficit"] = (first.home_score_now - first.away_score_now).abs()
first["trailing_team"] = np.where(first.home_score_now < first.away_score_now, first.home_team,
                           np.where(first.away_score_now < first.home_score_now, first.away_team, None))
finals = df.groupby("game_id").agg(home_final=("total_home_score", "max"), away_final=("total_away_score", "max")).reset_index()
q = first[(first.deficit >= 9) & (first.deficit <= 16) & first.trailing_team.notna()].merge(finals, on="game_id")
q["trailing_final"] = np.where(q.trailing_team == q.home_team, q.home_final, q.away_final)
q["other_final"] = np.where(q.trailing_team == q.home_team, q.away_final, q.home_final)
q["outcome"] = np.select([q.trailing_final > q.other_final, q.trailing_final == q.other_final], ["win", "tie"], default="loss")
wins = q[q.outcome == "win"].copy()
wins["opp"] = np.where(wins.trailing_team == wins.home_team, wins.away_team, wins.home_team)
wins["yd"] = np.where(wins.posteam == wins.trailing_team, wins.yardline_100, 100 - wins.yardline_100)
wins["field_pos"] = np.where(wins.yd <= 50, "Opp " + wins.yd.astype(int).astype(str), "Own " + (100 - wins.yd).astype(int).astype(str))
wins["clock"] = wins.game_seconds_remaining.apply(lambda s: f"{int(s // 60)}:{int(s % 60):02d}")
wins["dd"] = wins.down.apply(ordinal) + " & " + wins.ydstogo.astype(int).astype(str)
wins["qb"] = wins.desc.str.extract(r"([A-Z]\.[A-Za-z\x27\.-]+) pass")[0].fillna(
    wins.desc.str.extract(r"([A-Z]\.[A-Za-z\x27\.-]+) (?:up|left|right|scrambles)")[0])
wins = wins.sort_values(["season", "week"])

rows = ""
for _, r in wins.iterrows():
    rows += (f"<tr><td>{int(r.season)}</td><td>Wk {int(r.week)}</td><td>{r.trailing_team}</td><td>{r.opp}</td>"
             f"<td>{int(r.deficit)}</td><td>{r.clock}</td><td>{r.dd}</td><td>{r.field_pos}</td><td>{r.qb}</td>"
             f"<td>{int(r.trailing_final)}&ndash;{int(r.other_final)} W</td></tr>\n")
table1 = f"""<table class="dt-table">
<thead><tr><th>Season</th><th>Week</th><th>Team</th><th>Opp</th><th>Deficit</th><th>Clock</th>
<th>Down &amp; dist.</th><th>Ball on</th><th>QB</th><th>Final</th></tr></thead>
<tbody>
{rows}</tbody></table>"""
open(f"{OUT}/table_comebacks.html", "w").write(table1)

# ---------------------------------------------------------------------------
# Table 2: full season-by-season table, 2015-2026
# ---------------------------------------------------------------------------
bs = pd.read_csv("docs/eda_outputs/fourth_down_trends/by_season.csv")
rows = ""
for _, r in bs.iterrows():
    season_lbl = f"{int(r.season)}" if r.season != 2026 else "2026*"
    rows += (f"<tr><td>{season_lbl}</td><td>{int(r.n)}</td>"
             f"<td>{r['coach_go%']:.1f}%</td><td>{r['coach_punt%']:.1f}%</td><td>{r['coach_fg%']:.1f}%</td>"
             f"<td>{r['tag_best%']:.1f}%</td><td>{r['tag_wrong%']:.1f}%</td><td>{r['mean_regret_pts']:.2f}</td></tr>\n")
table2 = f"""<table class="dt-table">
<thead><tr><th>Season</th><th>4th downs</th><th>Go%</th><th>Punt%</th><th>FG%</th>
<th>Best%</th><th>Wrong%</th><th>Mean regret (pts)</th></tr></thead>
<tbody>
{rows}</tbody></table>
<p class="dt-footnote">*2026 through the sample pulled for this article (roughly week 10, season in progress).</p>"""
open(f"{OUT}/table_full_season.html", "w").write(table2)

# ---------------------------------------------------------------------------
# Table 3: decision-quality quartile table
# ---------------------------------------------------------------------------
qq = pd.read_csv("docs/eda_outputs/fourth_down_trends/is_it_working/2_5_quality_quartiles_full.csv")
rows = ""
for _, r in qq.iterrows():
    rows += (f"<tr><td>{r.regret_quartile}</td><td>{int(r.n)}</td>"
             f"<td>{r.regret_min:.2f}&ndash;{r.regret_max:.2f}</td><td>{r.good_pct_mean:.1f}%</td>"
             f"<td>{r.win_pct_mean:.3f}</td><td>{r.wins_mean:.2f}</td><td>{r.points_mean:.0f}</td><td>{r.ppg_mean:.1f}</td></tr>\n")
table3 = f"""<table class="dt-table">
<thead><tr><th>Quartile</th><th>Team-seasons</th><th>Mean regret range</th><th>Good%</th>
<th>Avg win%</th><th>Avg wins/season</th><th>Avg points/season</th><th>Avg points/game</th></tr></thead>
<tbody>
{rows}</tbody></table>"""
open(f"{OUT}/table_quartiles.html", "w").write(table3)

print("wrote table_comebacks.html, table_full_season.html, table_quartiles.html under", OUT)
print(wins[["season","week","trailing_team","opp","deficit","clock","dd","field_pos","qb"]].to_string(index=False))
