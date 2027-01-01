"""Run from the repo root. Report: docs/eda_outputs/lineup_conditions/TABLE_VS_CARD.md (section 1).

What the table's synthetic field does to saved lineups' numbers, using the table's own ranking function.

Inputs : saved ETR showdown lineups + contest settings (read only), DFS sim parquet, ETR export, real First Down standings.
Outputs: printed per slate only. Same sim scores, same payout table; ONLY the opponent field changes:
         draw = app._build_showdown_field (the old field, now only the fallback), model = showdown_field_model.sample_field
         (what the table ships with since 2026-12-22), real = actual entries."""
import glob, re, sys, contextlib, io
import numpy as np, pandas as pd
sys.path.insert(0, '.')
from src.api import etr_projections as etr, tipping_points_job as tp, workspace_store as w
from src.api.lineup_stats import compute_lineup_field_stats_batch as rank
from src.nfl_sim import showdown_field_model as sf

NICK = {'SF': '49ers', 'LAC': 'Chargers', 'SEA': 'Seahawks', 'DAL': 'Cowboys', 'MIN': 'Vikings', 'NE': 'Patriots'}
N = 10000


def main():
    """Inputs: the three saved slates listed below. Output: one printed table per slate. Purpose: isolate the field's effect."""
    with contextlib.redirect_stdout(io.StringIO()):
        from src.api import app as A
    for week, away, home, folder in [(15, 'SF', 'LAC', 'showdown_SF_LAC'), (14, 'MIN', 'NE', 'showdown_MIN_NE'), (13, 'DAL', 'SEA', 'showdown_DAL_SEA')]:
        rows = etr.load_etr_rows(tp.find_game_file(away, home, week)['path'], etr.SHOWDOWN_POSITIONS)
        n = len(rows); names = [r['name'] for r in rows]; team = [r['team'] for r in rows]; pos = [r['pos'] for r in rows]
        slot = w._read_json(w._slot_path(2026, week, f'showdown_etr_2026_{week}_{away}_{home}', 1))['data']
        delta = {(k.rsplit('_', 1)[1], etr.norm_name(k.rsplit('_', 1)[0])): v.get('projDelta') or 0.0 for k, v in (slot.get('edits') or {}).items()}
        gid = f'2026_{week}_{away}_{home}'
        players = A._get_dfs_week_by_game_id(week)[gid][1]
        sim = {(t, etr.norm_name(p)): g.sort_values('iteration')['dk_score'].values for (p, t), g in players.groupby(['Player', 'Team'])}
        D = np.zeros((N, n))
        for i, r in enumerate(rows):
            arr = sim.get((team[i], 'defense' if pos[i] == 'DST' else etr.norm_name(names[i])))
            if pos[i] == 'K':
                arr = A._synthesize_kicker_scores(gid, team[i], week=week)
            d = delta.get((team[i], etr.norm_name('defense' if pos[i] == 'DST' else names[i])), 0.0)
            if arr is None or len(arr) < N or np.median(arr) <= 1.0:        # no sim line: independent draw around ETR's mean
                g = np.random.default_rng(i)
                D[:, i] = np.maximum(0.0, g.normal(r['mean'] + d, max(0.5, r['mean'] * 0.35), N)) if r['mean'] > 0 else 0.0
                continue
            curve = np.percentile(arr, np.arange(101)); k = r['mean'] / curve.mean()
            D[:, i] = arr[:N] * ((k * curve[50] + d) / curve[50])

        idx = {etr.norm_name(x): i for i, x in enumerate(names)}
        for i in range(n):
            if pos[i] == 'DST':
                idx[etr.norm_name(NICK[team[i]])] = i
                idx[(team[i], 'dst')] = i

        def resolve(lu):
            ps = sorted(lu['players'], key=lambda p: p['slot'] != 'CPT')
            return [idx[(p['team'], 'dst')] if p['pos'] == 'DST' else idx[etr.norm_name(p['name'])] for p in ps]

        def score(ids_list):
            W = np.zeros((n, len(ids_list)))
            for j, ids in enumerate(ids_list):
                W[ids[0], j] = 1.5
                W[ids[1:], j] = 1.0
            return (D @ W).T

        pl = [dict(name=names[i], pos=pos[i], team=team[i], salary=r['salary'], projection=r['mean'],
                   ownership_pct=max(0.1, (r['own_total'] or 0) - (r['own_cpt'] or 0)), cpt_ownership_pct=max(0.1, r['own_cpt'] or 0))
              for i, r in enumerate(rows)]
        draw = [[f['cpt'], *f['flex']] for f in A._build_showdown_field(pl, 50000, 5000, seed=1)]
        own = [dict(p, ownership_pct=max(0.0, (r['own_total'] or 0) - (r['own_cpt'] or 0)), cpt_ownership_pct=r['own_cpt'] or 0)
               for p, r in zip(pl, rows)]
        size = (slot.get('settings') or {}).get('fieldSize') or 50000
        model = [[f['cpt'], *f['flex']] for f in sf.sample_field(own, size, 5000, seed=33)]
        E = pd.read_csv(glob.glob(f'data/dfs_ownership/2026/week_{week:02d}/{folder}/firstdown_1_20max.csv')[0], low_memory=False).dropna(subset=['Lineup'])
        real = []
        for s in E.sample(min(5000, len(E)), random_state=1).Lineup:
            ids = [idx.get(etr.norm_name(p.strip())) for p in re.split(r'\b(?:CPT|FLEX)\b', s) if p.strip()]
            if len(ids) == 6 and None not in ids:
                real.append(ids)

        mine = list(score([resolve(l) for l in slot['lineups']]))
        c = slot.get('settings') or {}
        pay = c.get('payoutStructure') or slot.get('payoutStructure')
        fee, total, paid = c.get('entryFee'), c.get('fieldSize'), c.get('payingPositions')
        saved = slot['lineups']
        print(f'\n=== week {week} {away}@{home}: {len(saved)} lineups, contest ${fee} / {total:,} entries / {paid:,} paid')
        print(f'{"opponent field":22s} {"avg score":>9s} {"cash":>7s} {"top 1%":>7s} {"EV":>8s}')
        print(f'{"(table, as saved)":22s} {"":>9s} {np.mean([l["itm_pct"] for l in saved]):6.1f}% {np.mean([l["top1_pct"] for l in saved]):6.2f}% {np.mean([l["ev_pct"] for l in saved]):+7.0f}%')
        for label, ids in (('plain ownership draw', draw), ('field model (shipped)', model), ('real entries', real)):
            F = score(ids)
            st = rank(mine, F, pay, fee, total, paid)
            print(f'{label:22s} {F.mean():9.1f} {np.mean([s["itm_pct"] for s in st]):6.1f}% {np.mean([s["top1_pct"] for s in st]):6.2f}% {np.mean([s["ev_pct"] for s in st]):+7.0f}%')
        print(f'your lineups average {np.mean([m.mean() for m in mine]):.1f} points in the sim')


if __name__ == '__main__':
    main()
