"""Replacement for ``nfl_data_py.import_schedules`` (2026-12-02).

Why this exists: the installed nfl_data_py (deprecated upstream) hard-codes
``http://www.habitatring.com/games.csv``, which now 301s to a 404. Every caller
of ``nfl.import_schedules`` therefore crashed (first seen in
run_full_season_sim_2026.py via real_results_v_0_1_0.load_real_actuals).
nflverse publishes the identical file (same 46 columns, same rows -- verified
against data/external/schedule_2026.csv) in two places; we try both.

Inputs : years (list/range of int seasons).
Outputs: DataFrame of schedule rows for those seasons (same schema as the old
         nfl_data_py function: game_id, season, week, game_type, scores, lines).
Purpose: one place to fix the source if nflverse moves it again.
"""

import pandas as pd

# Primary: nflverse-data release asset. Fallback: nfldata repo raw file.
SCHEDULE_URLS = (
    "https://github.com/nflverse/nflverse-data/releases/download/schedules/games.csv",
    "https://raw.githubusercontent.com/nflverse/nfldata/master/data/games.csv",
)


def import_schedules(years) -> pd.DataFrame:
    """Drop-in for nfl_data_py.import_schedules(years).

    Inputs: years -- list or range of seasons (e.g. [2026]).
    Output: schedule DataFrame filtered to those seasons.
    Raises: the last network error if every source fails.
    """
    if not isinstance(years, (list, range)):
        raise ValueError("Input must be list or range.")
    last_err = None
    for url in SCHEDULE_URLS:
        try:
            sched = pd.read_csv(url)
            return sched[sched["season"].isin(years)].copy()
        except Exception as e:  # noqa: BLE001 -- try the next mirror
            last_err = e
    raise last_err
