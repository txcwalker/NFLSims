"""Projected final playoff picture + draft order for the "2026 Rest of Season" page.

Inputs:  data/interim/sim_results_2026_games.parquet (1,000 simulated games per matchup, written by
         run_full_season_sim_2026.py) and the REAL final scores played so far
         (import_real_played_games).
Outputs: docs/reports/rest_of_season_picture_2026.json  (served by GET /api/season2026/picture)
Purpose: run N whole-season Monte Carlos. In each one every UNPLAYED game takes the score line of one
         randomly chosen simulated iteration of that matchup (independent draws, so a game's winner is
         drawn at its true simulated win probability -- like the regular-season Monte Carlo in
         run_full_season_sim_2026.py now does; both used to take a majority vote of 11 draws, which exaggerates favorites), and every PLAYED game keeps its real
         score. Each season is then seeded and its draft order set with the SAME NFL.com tiebreaker
         module as the Current Season page (src/standings/tiebreakers.py), using the season's own
         scores for PF/PA, common games, strength of victory/schedule, etc.

         Aggregated over seasons, per team: expected record, seed odds (out, 1..7), division %, playoff %,
         bye %, draft-pick odds (1..32), average pick. A "projected" picture/draft is built from those odds:
         each division's most likely winner takes seeds 1-4 (ordered by average seed), the three most
         likely other playoff teams take 5-7, and the draft is ordered by average pick.

         2026-11-07: every simulated season also PLAYS the postseason (wild card -> divisional -> conference
         -> Super Bowl, one random draw per game from an engine-simulated pool of that exact matchup, see
         playoff_pools_2026.py), so each team also gets divisional-round / conference-game / Super Bowl / champion
         odds. merge_into_summaries() copies these odds and the exact expected record into
         docs/reports/season_summaries_2026.csv so the Rest of Season Standings tab and this page show one set
         of numbers.

Caveats: Net touchdowns are not modeled (see tiebreakers.py), so ties that need them fall to an alphabetical
         stand-in. Playoff clubs' draft slots (19-32) are ordered by regular-season record only. Playoff pools
         use the season-long roster tree (no injuries / QB changes), like every future regular-season game.

Usage:   venv\\Scripts\\python.exe scripts/simulation_runners/build_rest_of_season_picture_2026.py [n_seasons]
"""
import json
import os
import sys
import time

import numpy as np
import pandas as pd

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, ROOT)

from src.data_pipeline.current_week_v_0_1_0 import get_current_week  # noqa: E402
from src.data_pipeline.real_results_v_0_1_0 import import_real_played_games  # noqa: E402
from src.standings.tiebreakers import League, conference_picture, draft_order  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from playoff_pools_2026 import PairPools, play_bracket  # noqa: E402

SIM_YEAR = 2026
SUMMARY_CSV = os.path.join(ROOT, "docs", "reports", f"season_summaries_{SIM_YEAR}.csv")
GAMES_PATH = os.path.join(ROOT, "data", "interim", f"sim_results_{SIM_YEAR}_games.parquet")
OUT_PATH = os.path.join(ROOT, "docs", "reports", f"rest_of_season_picture_{SIM_YEAR}.json")
N_SEASONS_DEFAULT = 3000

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
OUT_SEED = 8   # "average seed" counts a missed playoff as seed 8 (only used for ordering)


def run_seasons(n_seasons, seed=2026):
    """Monte Carlo the rest of the regular season.

    Inputs:  n_seasons (int) -- number of whole seasons to simulate; seed (int) -- RNG seed.
    Outputs: (stats, current_week, n_real, n_sim, seeds_by_season, expected) where stats[team] holds per-team
             tallies: seed_counts[0..7] (0 = missed), div_wins, picks[0..31] (index = pick - 1), w / l / t sums;
             seeds_by_season = [{"AFC": [teams seed 1..7], "NFC": [...]}, ...] for the playoff stage;
             expected[team] = {"w","l","t"} EXACT expected record (real results + the sum of every unplayed
             game's simulated win / loss / tie probability -- no sampling noise).
    Purpose: the heavy loop; every season calls the shared tiebreaker module once per conference
             plus once for the draft.
    """
    sim = pd.read_parquet(GAMES_PATH, columns=['game_id', 'iteration', 'away_team', 'home_team',
                                               'away_score', 'home_score'])
    real = import_real_played_games(SIM_YEAR)
    real_ids = set(real['game_id'])
    real_games = [(r.away_team, r.home_team, int(r.away_score), int(r.home_score)) for r in real.itertuples()]

    # One row per unplayed game, columns = iterations (so a season picks one column per game).
    pending = sim[~sim['game_id'].isin(real_ids)]
    ids, away, home, away_pts, home_pts = [], [], [], [], []
    for gid, grp in pending.groupby('game_id', sort=True):
        grp = grp.sort_values('iteration')
        ids.append(gid)
        away.append(grp['away_team'].iloc[0])
        home.append(grp['home_team'].iloc[0])
        away_pts.append(grp['away_score'].to_numpy(dtype=int))
        home_pts.append(grp['home_score'].to_numpy(dtype=int))
    away_pts, home_pts = np.vstack(away_pts), np.vstack(home_pts)
    n_games, n_iter = away_pts.shape
    rows = np.arange(n_games)
    rng = np.random.default_rng(seed)

    teams = sorted(TEAM_DIVISIONS)
    expected = {t: {'w': 0.0, 'l': 0.0, 't': 0.0} for t in teams}
    for (aw, hm, a_pts, h_pts) in real_games:
        for team, won, lost in ((aw, a_pts > h_pts, a_pts < h_pts), (hm, h_pts > a_pts, h_pts < a_pts)):
            if won:
                expected[team]['w'] += 1
            elif lost:
                expected[team]['l'] += 1
            else:
                expected[team]['t'] += 1
    for i in range(n_games):
        p_a, p_h = float((away_pts[i] > home_pts[i]).mean()), float((home_pts[i] > away_pts[i]).mean())
        p_t = 1.0 - p_a - p_h
        expected[away[i]]['w'] += p_a; expected[away[i]]['l'] += p_h; expected[away[i]]['t'] += p_t
        expected[home[i]]['w'] += p_h; expected[home[i]]['l'] += p_a; expected[home[i]]['t'] += p_t
    seeds_by_season = []
    stats = {t: {'seed_counts': np.zeros(8, dtype=int), 'div_wins': 0, 'picks': np.zeros(32, dtype=int),
                 'w': 0.0, 'l': 0.0, 't': 0.0} for t in teams}
    t0 = time.time()
    for s in range(n_seasons):
        cols = rng.integers(0, n_iter, size=n_games)
        a, h = away_pts[rows, cols], home_pts[rows, cols]
        games = real_games + [(away[i], home[i], int(a[i]), int(h[i])) for i in range(n_games)]
        lg = League(games, TEAM_DIVISIONS)

        playoff_teams = []
        season_seeds = {}
        for conf in ('AFC', 'NFC'):
            pic = conference_picture(lg, conf)
            season_seeds[conf] = [r['team'] for r in sorted(pic['seeds'], key=lambda r: r['seed'])]
            for r in pic['seeds']:
                stats[r['team']]['seed_counts'][r['seed']] += 1
                playoff_teams.append(r['team'])
            for order in pic['division_orders'].values():
                stats[order[0]]['div_wins'] += 1
        seeds_by_season.append(season_seeds)
        for r in draft_order(lg, playoff_teams):
            stats[r['team']]['picks'][r['pick'] - 1] += 1
        for t in teams:
            w, l, tie = lg.record(t)
            stats[t]['w'] += w
            stats[t]['l'] += l
            stats[t]['t'] += tie
        if (s + 1) % 100 == 0:
            print(f"  season {s + 1}/{n_seasons}  ({time.time() - t0:.0f}s)", flush=True)

    for t in teams:   # seed_counts[0] = seasons the team missed the playoffs
        stats[t]['seed_counts'][0] = n_seasons - stats[t]['seed_counts'][1:].sum()
    return stats, int(get_current_week(SIM_YEAR)), len(real_games), n_games, seeds_by_season, expected


def team_summary(team, st, n_seasons, current_record, expected=None, rounds=None, real_ties=0):
    """Per-team odds block (percentages rounded to 0.1) from the raw tallies.

    expected -- exact expected record {"w","l","t"} (replaces the sampled mean when given);
    rounds -- postseason tallies {"div_round","conf_game","super_bowl","champion"} season counts."""
    rounds = rounds or {}
    seed_pct = st['seed_counts'] / n_seasons * 100
    picks = st['picks'] / n_seasons
    pick_pos = np.arange(1, 33)
    avg_seed = (st['seed_counts'][1:] * np.arange(1, 8)).sum() / n_seasons + OUT_SEED * seed_pct[0] / 100
    conf, div = TEAM_DIVISIONS[team]
    return {
        'team': team, 'conference': conf, 'division': div,
        'w': round(expected['w'] if expected else st['w'] / n_seasons, 2),
        'l': round(expected['l'] if expected else st['l'] / n_seasons, 2),
        't': round(expected['t'] if expected else st['t'] / n_seasons, 2),
        'current_record': current_record,
        'real_ties': int(real_ties),     # tie games already played
        # postseason odds (% of simulated seasons): reached the divisional round (won the wild card or had the
        # bye), reached the conference championship game, reached / won the Super Bowl
        'div_round_pct': round(rounds.get('div_round', 0) / n_seasons * 100, 1),
        'conf_game_pct': round(rounds.get('conf_game', 0) / n_seasons * 100, 1),
        'super_bowl_pct': round(rounds.get('super_bowl', 0) / n_seasons * 100, 1),
        'champion_pct': round(rounds.get('champion', 0) / n_seasons * 100, 1),
        'seed_pct': [round(float(x), 1) for x in seed_pct],        # [out, 1, 2, ... 7]
        'div_pct': round(st['div_wins'] / n_seasons * 100, 1),
        'playoff_pct': round(100 - float(seed_pct[0]), 1),
        'bye_pct': round(float(seed_pct[1]), 1),
        'avg_seed': round(float(avg_seed), 2),
        'avg_pick': round(float((picks * pick_pos).sum()), 2),
        'pick_pct': [round(float(x) * 100, 1) for x in picks],     # index 0 = pick 1
        'pick1_pct': round(float(picks[0]) * 100, 1),
        'top5_pct': round(float(picks[:5].sum()) * 100, 1),
        'top10_pct': round(float(picks[:10].sum()) * 100, 1),
    }


def projected_picture(summaries):
    """Most likely field: each division's likeliest winner takes seeds 1-4 (ordered by average
    seed), the three likeliest remaining playoff teams take 5-7 (ordered the same way)."""
    out = {}
    for conf in ('AFC', 'NFC'):
        mine = [s for s in summaries if s['conference'] == conf]
        leaders = []
        for div in ('East', 'North', 'South', 'West'):
            leaders.append(max((s for s in mine if s['division'] == div), key=lambda s: s['div_pct']))
        leaders.sort(key=lambda s: s['avg_seed'])
        rest = sorted((s for s in mine if s not in leaders), key=lambda s: (-s['playoff_pct'], s['avg_seed']))
        wild = sorted(rest[:3], key=lambda s: s['avg_seed'])
        ordered = leaders + wild + rest[3:]
        rows = []
        for i, s in enumerate(ordered, start=1):
            rows.append({**s, 'seed': i, 'division_winner': s in leaders, 'in_playoffs': i <= 7})
        out[conf] = rows
    return out


def projected_draft(summaries, field):
    """Draft order by average pick (ascending); `in_playoffs` flags the projected field."""
    in_field = {r['team'] for rows in field.values() for r in rows if r['in_playoffs']}
    rows = []
    for i, s in enumerate(sorted(summaries, key=lambda s: (s['avg_pick'], s['team'])), start=1):
        rows.append({**s, 'pick': i, 'in_playoffs': s['team'] in in_field})
    return rows


def merge_into_summaries(summaries, real_ties, path=SUMMARY_CSV):
    """Overwrite the odds + expected-record columns of season_summaries_2026.csv with this run's numbers.

    Inputs:  summaries -- list of team_summary() dicts; real_ties -- {team: real tie games played};
             path -- the CSV written by run_full_season_sim_2026.py (the Rest of Season Standings tab reads it).
    Outputs: the CSV rewritten in place (atomic); a new `Ties_Real` column. No-op if the CSV does not exist.
    Purpose: the Standings tab and the Playoff Picture / Draft Order tabs must show identical records and odds
             (Cam, 2026-11-07), and the old 100-season majority-vote Monte Carlo that used to fill these
             columns is retired as their source.
    """
    if not os.path.exists(path):
        print(f"  (no {os.path.relpath(path, ROOT)} yet -- nothing to merge)")
        return
    df = pd.read_csv(path)
    by_team = {s['team']: s for s in summaries}
    for i, row in df.iterrows():
        s = by_team.get(row['Team'])
        if s is None:
            continue
        w_exp = s['w'] + 0.5 * s['t']            # ties count half a win / half a loss, as before
        l_exp = s['l'] + 0.5 * s['t']
        df.at[i, 'Wins_Expected'], df.at[i, 'Losses_Expected'] = w_exp, l_exp
        df.at[i, 'Division_%'], df.at[i, 'Playoffs_%'] = s['div_pct'], s['playoff_pct']
        df.at[i, 'Divional_%'], df.at[i, 'Conference_%'] = s['div_round_pct'], s['conf_game_pct']
        df.at[i, 'SuperBowl_%'], df.at[i, 'Champion_%'] = s['super_bowl_pct'], s['champion_pct']
    df['Ties_Real'] = df['Team'].map(lambda t: int(real_ties.get(t, 0)))
    tmp = path + ".tmp"
    df.to_csv(tmp, index=False)
    os.replace(tmp, path)
    print(f"Merged odds + expected records into {os.path.relpath(path, ROOT)}")


def main(n_seasons=N_SEASONS_DEFAULT, max_new_pairs=None):
    print(f"Simulating {n_seasons} seasons from {os.path.relpath(GAMES_PATH, ROOT)} ...", flush=True)
    stats, current_week, n_real, n_sim, seeds_by_season, expected = run_seasons(n_seasons)

    print("Playing the postseason in every simulated season ...", flush=True)
    pools = PairPools()
    rounds, skipped = play_bracket(seeds_by_season, pools, np.random.default_rng(2027), max_new=max_new_pairs)
    if skipped:
        print(f"WARNING: {len(skipped)} playoff pairs were not simulated (cap reached) and were treated as 50/50: {skipped[:10]}")

    # Current real record for context columns.
    real = import_real_played_games(SIM_YEAR)
    lg = League([(r.away_team, r.home_team, int(r.away_score), int(r.home_score)) for r in real.itertuples()],
                TEAM_DIVISIONS)
    fmt = lambda t: "-".join(str(x) for x in (lg.record(t) if lg.record(t)[2] else lg.record(t)[:2]))  # noqa: E731
    real_ties = {t: lg.record(t)[2] for t in sorted(stats)}
    summaries = [team_summary(t, stats[t], n_seasons, fmt(t), expected[t], rounds.get(t), real_ties[t]) for t in sorted(stats)]
    field = projected_picture(summaries)
    payload = {
        'as_of_week': current_week, 'n_seasons': n_seasons,
        'games_played': n_real, 'games_simulated': n_sim, 'playoff_pairs_unsimulated': len(skipped),
        'teams': summaries,
        'picture': field,
        'draft': projected_draft(summaries, field),
    }
    tmp = OUT_PATH + ".tmp"
    with open(tmp, "w", encoding="utf-8") as f:
        json.dump(payload, f)
    os.replace(tmp, OUT_PATH)   # atomic: the API never reads a half-written file
    print(f"Wrote {os.path.relpath(OUT_PATH, ROOT)}")
    merge_into_summaries(summaries, real_ties)


if __name__ == "__main__":
    main(int(sys.argv[1]) if len(sys.argv) > 1 else N_SEASONS_DEFAULT)
