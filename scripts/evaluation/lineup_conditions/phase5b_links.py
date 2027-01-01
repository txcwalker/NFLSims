"""Run from the repo root (about 10 minutes). Report: docs/eda_outputs/lineup_conditions/TABLE_VS_CARD.md (section 3).

Do player links make the card more accurate? Weeks 1-8 showdown slates with entry-level data, real outcomes.

Inputs : the phase-4/5 slate loaders (salary-based projections), real entries, each week's DFS sim parquet (links only).
Outputs: printed per-slate and pooled accuracy; nothing written.
Draw sets: C  = the card's independent history draws;  Cc = the same scores re-ordered to the sim's rank correlation;
           S  = the raw sim draws (what the lineup table is built from)."""
import sys, re, contextlib, io
from pathlib import Path
import numpy as np, pandas as pd
ROOT = Path.cwd(); HERE = ROOT / 'scripts' / 'evaluation' / 'lineup_conditions'
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc, lineup_needs as ln
from src.api.etr_projections import norm_name
from src.api.showdown_forced_solver import best_lineup
import phase4_data as P
from phase4_run import make_pool
from phase5_validate import find_contest, lineup_matrix

N = 10000


def sim_matrix(week, d):
    """[N, n] sim dk_score for the pool (NaN column where the sim has no such player), or None without a sim."""
    f = ROOT / f'data/interim/dfs_week_{week}_players.parquet'
    s = pd.read_parquet(f, columns=['game_id', 'Player', 'Team', 'Pos', 'iteration', 'dk_score'])
    teams = {P.norm_team(t) for t in d.team}
    s['tm'] = s.Team.map(P.norm_team)
    s = s[s['tm'].isin(teams)]
    if s.tm.nunique() != 2 or s.game_id.nunique() != 1:
        return None
    by = {(t, norm_name(p)): g.sort_values('iteration').dk_score.values for (p, t), g in s.groupby(['Player', 'tm'])}
    out = np.full((N, len(d)), np.nan)
    for i, (nm, t, pos) in enumerate(zip(d.name, d.team, d.pos)):
        a = by.get((P.norm_team(t), 'defense' if pos == 'DST' else norm_name(nm)))
        if a is not None and len(a) >= N:
            out[:, i] = a[:N]
    return out


def auc(score, y):
    """Inputs: score [float array], y [0/1 array]. Output: chance a hit is rated above a miss (0.5 = coin flip)."""
    o = pd.Series(score).rank().values; n1 = y.sum(); n0 = len(y) - n1
    return (o[y == 1].sum() - n1 * (n1 + 1) / 2) / (n1 * n0) if n1 and n0 else np.nan


def main():
    """Inputs: phase-4 slates, real entries, DFS sim parquets. Output: printed per-slate and pooled accuracy of C, Cc, S."""
    slates = P.salary_projection(P.load_slates())
    en = pd.read_parquet(ROOT / 'data/interim/showdown_field_study/entries.parquet', columns=['contest', 'points', 'cpt', 'flex'])
    counts = en.contest.value_counts()
    marg = lc.Marginals(lc.load_pools())
    rows = []
    for sl in slates:
        d = sl['df']; wk = sl['week']; teams = set(d.team)
        contest = find_contest(counts, wk, teams)
        if contest is None:
            continue
        S = sim_matrix(wk, d)
        if S is None:
            print(f'wk{wk} {sl["folder"]}: no sim for this game, skipped'); continue
        have = ~np.isnan(S).any(0)
        ent = en[en.contest == contest]
        samp = ent.sample(min(6000, len(ent)), random_state=7).reset_index(drop=True)
        keep, cpt, flex = lineup_matrix(samp, {norm_name(x): i for i, x in enumerate(d.name)}, len(d))
        if len(keep) < 200:
            continue
        samp = samp.iloc[keep]
        C = lc.draw_slate(make_pool(d), marg, N, seed=5)
        rng = np.random.default_rng(1)
        Cc = C.copy()
        for i in np.where(have)[0]:
            rank = np.argsort(np.argsort(S[:, i] + rng.random(N) * 1e-9))
            Cc[:, i] = np.sort(C[:, i])[rank]
        Sf = np.where(np.isnan(S), C, S)                        # players the sim lacks keep the card's draws
        sal = d.salary.values.astype(float); tm = list(d.team); act = d.actual.values.astype(float)
        W = np.zeros((len(d), len(cpt))); W[cpt, np.arange(len(cpt))] = 1.5
        for k in range(5):
            W[flex[:, k], np.arange(len(cpt))] += 1.0
        real = (act @ W) / best_lineup(sal, act, tm)[0]
        y = (real >= ln.LINES['top5']).astype(int)
        yf = (samp.points.values >= np.quantile(ent.points.values, 0.99)).astype(int)
        for name, D in (('C', C), ('Cc', Cc), ('S', Sf)):
            opt = ln.optimal_totals(sal, tm, D, workers=8)
            p5 = np.zeros(len(cpt)); p1 = np.zeros(len(cpt))
            for a in range(0, len(cpt), 1000):
                R = (D @ W[:, a:a + 1000]) / np.maximum(opt[:, None], 1e-9)
                p5[a:a + 1000] = (R >= ln.LINES['top5']).mean(0); p1[a:a + 1000] = (R >= ln.LINES['top1']).mean(0)
            rows.append(dict(week=wk, slate=sl['folder'], draws=name, predicted=p5.mean(), real=y.mean(), auc5=auc(p5, y),
                             auc_field1=auc(p1, yf), sim_cover=have.mean(), y=y, p=p5))
        print(f'wk{wk} {sl["folder"]} done (sim covers {have.mean():.0%} of pool)', flush=True)
    r = pd.DataFrame(rows)
    print('\nPER SLATE  auc for real top-5% line')
    print(r.pivot_table(index=['week', 'slate'], columns='draws', values='auc5').round(3).to_string())
    print('\nPOOLED over', r.slate.nunique(), 'slates')
    for name, g in r.groupby('draws', sort=False):
        p = np.concatenate(g.p.values); y = np.concatenate(g.y.values)
        print(f'{name:3s} top-5% line: predicted {g.predicted.mean():.2%} real {g.real.mean():.2%} | mean AUC {g.auc5.mean():.3f} | '
              f'AUC for real field top 1% {g.auc_field1.mean():.3f} | Brier {np.mean((p - y) ** 2):.5f}')
    a = r.pivot_table(index='slate', columns='draws', values='auc5')
    print('slates where linked card beats unlinked:', int((a.Cc > a.C).sum()), 'of', len(a), '| sim beats unlinked card:', int((a.S > a.C).sum()))


if __name__ == '__main__':
    main()
