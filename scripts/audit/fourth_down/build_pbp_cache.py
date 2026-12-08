"""
build_pbp_cache.py -- 4th-down audit step 0: cache real nflfastR play-by-play.

Inputs : nfl_data_py.import_pbp_data (network), seasons 2015-2025.
Outputs: data/interim/_fd_audit_pbp.parquet (gitignored; delete freely) with only
         the columns the audit needs, regular + postseason, scrimmage plays and
         kicks.
Purpose: every later audit script reads this one file so they run offline/fast.
"""
import re
import nfl_data_py as nfl
import pandas as pd

COLS = [
    "game_id", "season", "week", "season_type", "play_id", "posteam", "defteam", "home_team", "away_team",
    "qtr", "down", "ydstogo", "yardline_100", "game_seconds_remaining", "half_seconds_remaining",
    "score_differential", "posteam_score", "defteam_score", "posteam_timeouts_remaining",
    "defteam_timeouts_remaining", "play_type", "fourth_down_converted", "fourth_down_failed",
    "field_goal_result", "kick_distance", "punt_blocked", "touchdown", "yards_gained", "wp", "wpa",
    "home_wp", "result", "total_home_score", "total_away_score", "no_play", "penalty", "desc",
    "roof", "wind", "temp", "spread_line", "total_line", "fg_prob", "td_prob", "play_deleted",
    "series_result", "fixed_drive_result", "drive", "receive_2h_ko", "game_half",
]

if __name__ == "__main__":
    # nflfastR column names drift between releases: drop any requested column the
    # parquet schema rejects instead of failing the whole download.
    cols = list(COLS)
    while True:
        try:
            df = nfl.import_pbp_data(list(range(2015, 2026)), columns=cols, downcast=True, cache=False)
            break
        except Exception as e:
            m = re.search(r"FieldRef.Name\((\w+)\)", str(e)) or re.search(r"FieldRef.Name\((\w+)\)", repr(e.__context__))
            if not m or m.group(1) not in cols:
                raise
            print("dropping missing column:", m.group(1)); cols.remove(m.group(1))
    df = df[df["season_type"].isin(["REG", "POST"])]
    out = "data/interim/_fd_audit_pbp.parquet"
    df.to_parquet(out)
    print(out, df.shape)
    print(df.groupby("season").size())
