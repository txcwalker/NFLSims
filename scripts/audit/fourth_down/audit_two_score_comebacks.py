"""
audit_two_score_comebacks.py -- "down two scores, 3 minutes or less": how often does the trailing
team tie or win, NFL 2015-2025?

Inputs : data/interim/_fd_audit_pbp.parquet (build_pbp_cache.py; real nflfastR PBP, reg + post).
Outputs: stdout table + docs/eda_outputs/fourth_down_trends/two_score_comebacks.csv (one row per
         qualifying game: the trailing team, deficit, time left at the moment they first crossed
         into "two scores down, <=3:00 left", and the final outcome).
Purpose: context stat for the Deepthrow piece on the Minnesota-UCLA punt (college, not in this PBP
         set) -- of every real NFL team that was down two scores (9-16 pts) with 3:00 or less left
         in regulation, how many at least tied it by the end of the game?

Definition of "two scores down": trailing by 9-16 points -- the standard two-possession-game range
(one score alone, <=8 with a two-point try, can't do it; 17+ needs three scores). "3 minutes or
less" = game_seconds_remaining <= 180, checked only in regulation (qtr <= 4) so an OT row can't
spuriously qualify. For each game we take the FIRST play where the trailing team crosses into that
state (not every play while they're there), since the question is "how many teams found themselves
in this hole", not "how many plays were run inside it".
"""
import numpy as np
import pandas as pd

pd.set_option("display.width", 220)
pd.set_option("display.max_columns", 40)

df = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
d = df[(df.qtr <= 4) & df.game_seconds_remaining.notna() & df.posteam_score.notna() & df.defteam_score.notna()
       & df.posteam.notna() & df.home_team.notna()].copy()

# running home/away score at every row (posteam_score/defteam_score are from the offense's perspective)
d["home_score_now"] = np.where(d.posteam == d.home_team, d.posteam_score, d.defteam_score)
d["away_score_now"] = np.where(d.posteam == d.home_team, d.defteam_score, d.posteam_score)

late = d[d.game_seconds_remaining <= 180].sort_values(["game_id", "game_seconds_remaining"], ascending=[True, False])
first = late.groupby("game_id", as_index=False).first()

first["deficit"] = (first.home_score_now - first.away_score_now).abs()
first["trailing_team"] = np.where(first.home_score_now < first.away_score_now, first.home_team,
                           np.where(first.away_score_now < first.home_score_now, first.away_team, None))
q = first[(first.deficit >= 9) & (first.deficit <= 16) & first.trailing_team.notna()].copy()

q["trailing_final"] = np.where(q.trailing_team == q.home_team, q.total_home_score, q.total_away_score)
q["other_final"] = np.where(q.trailing_team == q.home_team, q.total_away_score, q.total_home_score)
q["outcome"] = np.select([q.trailing_final > q.other_final, q.trailing_final == q.other_final], ["win", "tie_or_better"], default="loss")
q["final_margin"] = q.trailing_final - q.other_final

print("=" * 100)
print(f"Trailing by 9-16 pts with <=3:00 left in regulation, NFL {df.season.min()}-{df.season.max()} (reg + post)")
print("=" * 100)
print("qualifying team-games:", len(q))
print(q.outcome.value_counts())
print("\nrate:", (q.outcome != "loss").mean().round(4), "tied-or-won;  ", (q.outcome == "win").mean().round(4), "won outright")

print("\nby deficit size:")
print(q.groupby("deficit").outcome.value_counts().unstack(fill_value=0))

print("\nThe comeback games:")
cols = ["season", "week", "game_id", "trailing_team", "home_team", "away_team", "deficit",
        "game_seconds_remaining", "qtr", "trailing_final", "other_final", "outcome", "final_margin"]
success = q[q.outcome != "loss"][cols].sort_values(["season", "week"])
print(success.to_string(index=False))

OUT = "docs/eda_outputs/fourth_down_trends/two_score_comebacks.csv"
q[cols].sort_values(["season", "week"]).to_csv(OUT, index=False)
print("\nWritten:", OUT)
