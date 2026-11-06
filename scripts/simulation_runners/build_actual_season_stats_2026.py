"""Builds REAL, actual 2026 season-to-date standings/team-stats/leaders/teams
reports for the analytics site's "Current Season" page -- as opposed to
run_full_season_sim_2026.py's hypothetical/simulated "Rest of Season" report.

Data sources (both real, no simulation):
  - nfl_data_py.import_schedules([2026]) -- real final scores, for standings.
  - nflverse `stats_player` weekly player stats (via
    src/evaluation/player_actuals.py, summed to season totals) -- EVERY counting
    stat: passing, rushing, receiving, fumbles, sacks. Changed 2026-11-06: these
    used to come from NGS, whose season-total rows list only QUALIFYING players
    (rushing: 45 RBs and no QB/WR/TE; receiving: almost no RBs; passing: misses
    backup QBs). That left QB/WR/TE rushing and RB receiving out of the leaders and
    understated team rush yards by about a third. nflverse lists every player.
  - nfl_data_py.import_ngs_data(..., [2026]) -- Next Gen Stats, now ONLY for average
    intended air yards (`adot` / `air_yards_avg`); players without an NGS row get
    None (the site shows "–"). NGS uses 'LAR' for the Rams where the rest of this
    repo uses 'LA'.

Known gaps: DST stats and the "rookies" leader split are not built here (would
need PBP / roster join work) -- Current Season leaders are QB/RB/WR/TE "overall"
only. Fumbles are ALL fumbles (the sim's convention), not just fumbles lost.

Run by hand after each week completes (same manual pattern as
refresh_weekly_dna_v_0_1_0.py -- not scheduled/automated). It re-downloads the
nflverse weekly file first and falls back to the cached copy if offline.

Usage:
    venv\\Scripts\\python.exe scripts/simulation_runners/build_actual_season_stats_2026.py
"""

import sys
import os
import json

sys.path.append(os.getcwd())

import pandas as pd  # noqa: E402

from src.data_pipeline.current_week_v_0_1_0 import get_current_week  # noqa: E402
from src.data_pipeline.real_results_v_0_1_0 import import_real_played_games, import_real_player_ngs  # noqa: E402
from src.evaluation.player_actuals import refresh_player_actuals, load_player_actuals  # noqa: E402
from src.nfl_sim.scoring import calculate_fantasy_points  # noqa: E402

SIM_YEAR = 2026
OUT_DIR = os.path.join("docs", "reports", "season_actuals_2026")

TEAM_DIVISIONS = {
    'BUF': ('AFC', 'East'), 'MIA': ('AFC', 'East'), 'NE': ('AFC', 'East'), 'NYJ': ('AFC', 'East'),
    'BAL': ('AFC', 'North'), 'CIN': ('AFC', 'North'), 'CLE': ('AFC', 'North'), 'PIT': ('AFC', 'North'),
    'HOU': ('AFC', 'South'), 'IND': ('AFC', 'South'), 'JAX': ('AFC', 'South'), 'TEN': ('AFC', 'South'),
    'DEN': ('AFC', 'West'), 'KC': ('AFC', 'West'), 'LV': ('AFC', 'West'), 'LAC': ('AFC', 'West'),
    'DAL': ('NFC', 'East'), 'NYG': ('NFC', 'East'), 'PHI': ('NFC', 'East'), 'WAS': ('NFC', 'East'),
    'CHI': ('NFC', 'North'), 'DET': ('NFC', 'North'), 'GB': ('NFC', 'North'), 'MIN': ('NFC', 'North'),
    'ATL': ('NFC', 'South'), 'CAR': ('NFC', 'South'), 'NO': ('NFC', 'South'), 'TB': ('NFC', 'South'),
    'ARI': ('NFC', 'West'), 'LA': ('NFC', 'West'), 'SF': ('NFC', 'West'), 'SEA': ('NFC', 'West'),
}

def build_standings(played_games):
    stats = {
        team: {'wins': 0.0, 'losses': 0.0, 'ties': 0.0, 'pf': 0.0, 'pa': 0.0,
               'div_wins': 0.0, 'div_losses': 0.0, 'div_ties': 0.0, 'games_played': 0}
        for team in TEAM_DIVISIONS
    }
    for _, g in played_games.iterrows():
        away, home = g['away_team'], g['home_team']
        away_score, home_score = g['away_score'], g['home_score']
        div = bool(g['div_game'])
        stats[away]['pf'] += away_score
        stats[away]['pa'] += home_score
        stats[home]['pf'] += home_score
        stats[home]['pa'] += away_score
        stats[away]['games_played'] += 1
        stats[home]['games_played'] += 1
        if away_score > home_score:
            stats[away]['wins'] += 1
            stats[home]['losses'] += 1
            if div:
                stats[away]['div_wins'] += 1
                stats[home]['div_losses'] += 1
        elif home_score > away_score:
            stats[home]['wins'] += 1
            stats[away]['losses'] += 1
            if div:
                stats[home]['div_wins'] += 1
                stats[away]['div_losses'] += 1
        else:
            stats[away]['ties'] += 1
            stats[home]['ties'] += 1
            stats[away]['wins'] += 0.5
            stats[away]['losses'] += 0.5
            stats[home]['wins'] += 0.5
            stats[home]['losses'] += 0.5
            if div:
                stats[away]['div_wins'] += 0.5
                stats[away]['div_losses'] += 0.5
                stats[home]['div_wins'] += 0.5
                stats[home]['div_losses'] += 0.5

    rows = []
    for team, s in stats.items():
        conf, div = TEAM_DIVISIONS[team]
        rows.append({
            'Team': team, 'Conference': conf, 'Division': div,
            'Wins_Expected': s['wins'], 'Losses_Expected': s['losses'],
            'PF_Avg': s['pf'], 'PA_Avg': s['pa'],
            'Div_Wins_Avg': s['div_wins'], 'Div_Losses_Avg': s['div_losses'],
            # No Playoffs/SB probabilities here -- those are projections
            # and stay on the Rest of Season page. Kept at 0 so any shared
            # frontend component can still call .toFixed() on them safely
            # even when not displayed.
            'Division_%': 0.0, 'Playoffs_%': 0.0, 'Champion_%': 0.0,
            'games_played': s['games_played'],
        })
    return rows


# ---------------------------------------------------------------------------
# Player stats: nflverse weekly stats (complete) + NGS only for air-yards fields
# ---------------------------------------------------------------------------
# NGS "season total" rows only list QUALIFYING players (rushing: 45 RBs, no QB/WR/TE;
# receiving: almost no RBs; passing: misses backup QBs), which understated team rush
# yards by ~1/3 and left QB/WR/TE rushing and RB receiving out of the leaders entirely
# (found 2026-11-06). nflverse's `stats_player` release lists every player, so all
# counting stats come from it; NGS is kept ONLY for average intended air yards (adot),
# which nflverse does not provide in the cached frame.

SKILL_POSITIONS = {'rb': {'RB', 'FB'}, 'wr': {'WR'}, 'te': {'TE'}}
SUM_COLS = ['pAtt', 'pCmp', 'pYds', 'pTD', 'int', 'sacks_taken', 'rAtt', 'rYds', 'rTD',
            'targets', 'rec', 'recYds', 'recTD', 'fumbles']


def load_season_totals(year):
    """Season-to-date totals per player from nflverse's weekly player stats.

    Inputs:  year (int). Tries a fresh download via refresh_player_actuals(); on any
             failure (offline etc.) falls back to the cached parquet and says so.
    Outputs: DataFrame, one row per player_id: player_name, team (latest week's team,
             so a mid-season trade counts toward the current team), position, SUM_COLS.
    Purpose: single complete source for leaders, team stats and team usage boards.
    """
    try:
        info = refresh_player_actuals(year)
        print(f"Refreshed nflverse player stats: weeks {info['weeks']}, {info['rows']} rows")
    except Exception as e:  # noqa: BLE001 -- offline / release hiccup: use the cache, loudly
        print(f"WARNING: nflverse refresh failed ({e}); using cached player_actuals_week.parquet")
    df = load_player_actuals(year, fetch_if_missing=False)
    if df.empty:
        raise SystemExit("No nflverse player stats available (no download, no cache).")
    df = df.sort_values('week')
    agg = {c: 'sum' for c in SUM_COLS}
    agg.update({'player_name': 'last', 'team': 'last', 'position': 'last'})
    return df.groupby('player_id', as_index=False).agg(agg)


def _stat_line(r):
    """calculate_fantasy_points()-compatible stats dict from one season-totals row."""
    return {'pYds': r['pYds'], 'pTD': r['pTD'], 'int': r['int'], 'rYds': r['rYds'], 'rTD': r['rTD'],
            'rec': r['rec'], 'recYds': r['recYds'], 'recTD': r['recTD'], 'fumbles': r['fumbles']}


def _ngs_adot(ngs_df):
    """{gsis_id: average intended air yards} from an NGS passing/receiving frame (NaN dropped)."""
    out = {}
    for _, r in ngs_df.iterrows():
        v = r.get('avg_intended_air_yards')
        if pd.notna(v):
            out[r['player_gsis_id']] = float(v)
    return out


def build_team_stats(totals, standings_rows):
    pass_by_team = totals.groupby('team')['pYds'].sum()
    rush_by_team = totals.groupby('team')['rYds'].sum()
    rows = []
    for r in standings_rows:
        team = r['Team']
        pYds = float(pass_by_team.get(team, 0.0))
        rYds = float(rush_by_team.get(team, 0.0))
        rows.append({
            'Team': team,
            'PF_avg': r['PF_Avg'], 'PA_avg': r['PA_Avg'],
            'PointDiff_avg': r['PF_Avg'] - r['PA_Avg'],
            'pYds_avg': pYds, 'rYds_avg': rYds, 'TotalYds_avg': pYds + rYds,
            'games_played': r['games_played'],
        })
    return rows


def _qb_row(r, adot):
    """One QB leaders row (passing + rushing + real fumbles/sacks). adot None = no NGS value."""
    stats = _stat_line(r)
    return {
        'Player': r['player_name'], 'Team': r['team'],
        'pAtt_avg': float(r['pAtt']), 'pCmp_avg': float(r['pCmp']),
        'cmp_pct': (r['pCmp'] / r['pAtt'] * 100) if r['pAtt'] else 0.0,
        'pYds_avg': float(r['pYds']), 'pTD_avg': float(r['pTD']),
        'rAtt_avg': float(r['rAtt']), 'rYds_avg': float(r['rYds']), 'rTD_avg': float(r['rTD']),
        'fumbles_avg': float(r['fumbles']), 'sacks_taken_avg': float(r['sacks_taken']), 'int_avg': float(r['int']),
        'air_yards_avg': adot * float(r['pAtt']) if adot is not None else None, 'adot': adot,
        'std_score_avg': calculate_fantasy_points(stats, 'STD'),
    }


def _skill_row(r, adot):
    """One RB/WR/TE leaders row (rushing + receiving). adot None = no NGS value."""
    stats = _stat_line(r)
    return {
        'Player': r['player_name'], 'Team': r['team'], 'Slot': '',
        'rAtt_avg': float(r['rAtt']), 'rYds_avg': float(r['rYds']), 'rTD_avg': float(r['rTD']),
        'targets_avg': float(r['targets']), 'rec_avg': float(r['rec']), 'recYds_avg': float(r['recYds']),
        'recTD_avg': float(r['recTD']), 'fumbles_avg': float(r['fumbles']),
        'air_yards_avg': adot * float(r['targets']) if adot is not None else None, 'adot': adot,
        'std_score_avg': calculate_fantasy_points(stats, 'STD'),
    }


def build_leaders(totals, ngs_passing, ngs_receiving):
    """Leaders JSON ({overall, rookies} x {qb, rb, wr, te}) from complete nflverse totals.

    A skill player is listed under his position if he has ANY rushing or receiving
    activity, so a QB/WR/TE who rushes still shows rushing numbers and an RB's receiving
    is complete -- the by-yardage Leaders views pool across these lists.
    """
    pass_adot = _ngs_adot(ngs_passing)
    rec_adot = _ngs_adot(ngs_receiving)

    qbs = totals[(totals['position'] == 'QB') & (totals['pAtt'] > 0)]
    qb_rows = [_qb_row(r, pass_adot.get(r['player_id'])) for _, r in qbs.iterrows()]

    def skill(positions):
        active = totals[totals['position'].isin(positions)
                        & ((totals['rAtt'] > 0) | (totals['targets'] > 0) | (totals['rec'] > 0))]
        return [_skill_row(r, rec_adot.get(r['player_id'])) for _, r in active.iterrows()]

    return {
        'overall': {'qb': qb_rows, 'rb': skill(SKILL_POSITIONS['rb']),
                    'wr': skill(SKILL_POSITIONS['wr']), 'te': skill(SKILL_POSITIONS['te'])},
        # Rookie split needs a roster join this script doesn't do yet -- see module docstring.
        'rookies': {'qb': [], 'rb': [], 'wr': [], 'te': []},
    }


def build_teams_data(totals):
    """Per-team usage boards, same shape TeamsTab already renders. Field
    names deliberately keep the existing '_p50' suffix (originally meaning
    "simulated median") purely so the shared TeamsTab component can render
    real actual totals with zero code changes -- a real total is its own
    single-point distribution.

    Rushing board = non-QB players with carries (QB rushing lives on the QB board, as
    before); targets board = every non-QB with a target.
    """
    teams = {}
    for team in TEAM_DIVISIONS:
        t = totals[totals['team'] == team]
        team_rush = t[(t['position'] != 'QB') & (t['rAtt'] > 0)].sort_values('rYds', ascending=False)
        team_rec = t[(t['position'] != 'QB') & (t['targets'] > 0)].sort_values('targets', ascending=False)
        team_pass = t[(t['position'] == 'QB') & (t['pAtt'] > 0)].sort_values('pYds', ascending=False)

        usage_rushing = [{
            'Player': r['player_name'], 'Pos': r['position'],
            'rAtt_p50': round(float(r['rAtt']), 1), 'rYds_p50': round(float(r['rYds']), 1),
            'rTD_p50': round(float(r['rTD']), 1),
            'std_score_p50': calculate_fantasy_points(_stat_line(r), 'STD'),
        } for _, r in team_rush.iterrows()]

        usage_targets = [{
            'Player': r['player_name'], 'Pos': r['position'],
            'targets_p50': round(float(r['targets']), 1), 'rec_p50': round(float(r['rec']), 1),
            'recYds_p50': round(float(r['recYds']), 1), 'recTD_p50': round(float(r['recTD']), 1),
            'std_score_p50': calculate_fantasy_points(_stat_line(r), 'STD'),
        } for _, r in team_rec.iterrows()]

        usage_qb = []
        for _, p in team_pass.iterrows():
            stats = _stat_line(p)
            usage_qb.append({
                'Player': p['player_name'], 'Slot': '',
                'pAtt_p50': round(float(p['pAtt']), 1), 'pCmp_p50': round(float(p['pCmp']), 1),
                'cmp_pct_p50': round((p['pCmp'] / p['pAtt'] * 100) if p['pAtt'] else 0.0, 1),
                'pYds_p50': round(float(p['pYds']), 1), 'pTD_p50': round(float(p['pTD']), 1),
                'int_p50': round(float(p['int']), 1),
                'rAtt_p50': round(float(p['rAtt']), 1), 'rYds_p50': round(float(p['rYds']), 1),
                'rTD_p50': round(float(p['rTD']), 1),
                'std_score_p50': calculate_fantasy_points(stats, 'STD'),
                'dk_score_p50': calculate_fantasy_points(stats, 'DK'),
            })

        teams[team] = {
            'usage_rushing': usage_rushing,
            'usage_targets': usage_targets,
            'usage_qb': usage_qb,
            # No 'matchups' key here -- Current Season's TeamsTab renders
            # just the current week's single matchup (from the separate
            # /api/season2026/current/matchups endpoint), not a full
            # projected schedule.
        }
    return teams


def build():
    current_week = get_current_week(SIM_YEAR)
    print(f"Current week (auto-detected): {current_week}")

    played = import_real_played_games(SIM_YEAR)
    print(f"Real completed games found: {len(played)}")
    if played.empty:
        print("No completed 2026 games yet -- nothing to build. Run again after Week 1 finishes.")
        return

    standings_rows = build_standings(played)

    totals = load_season_totals(SIM_YEAR)
    print(f"nflverse season totals: {len(totals)} players")
    # NGS is only used for average intended air yards (see the comment above load_season_totals).
    passing, _rushing, receiving = import_real_player_ngs(SIM_YEAR)

    team_stats_rows = build_team_stats(totals, standings_rows)
    leaders = build_leaders(totals, passing, receiving)
    teams_data = build_teams_data(totals)

    os.makedirs(OUT_DIR, exist_ok=True)
    pd.DataFrame(standings_rows).to_csv(os.path.join(OUT_DIR, 'standings.csv'), index=False)
    pd.DataFrame(team_stats_rows).to_csv(os.path.join(OUT_DIR, 'team_stats.csv'), index=False)
    with open(os.path.join(OUT_DIR, 'leaders.json'), 'w', encoding='utf-8') as f:
        json.dump(leaders, f)
    with open(os.path.join(OUT_DIR, 'teams_data.json'), 'w', encoding='utf-8') as f:
        json.dump(teams_data, f)
    print(f"Wrote standings.csv, team_stats.csv, leaders.json, teams_data.json to {OUT_DIR}/")


if __name__ == '__main__':
    build()
