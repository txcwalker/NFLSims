import { useMemo, useState } from 'react';
import { BracketView } from './PlayoffPictureTab';
import { fmtProjRecord } from './shared';

/**
 * Rest of Season > Playoff Picture
 *
 * Inputs:  data -- ApiService.getSeason2026Picture(): { as_of_week, n_seasons, picture: {AFC|NFC: rows},
 *          teams } built by scripts/simulation_runners/build_rest_of_season_picture_2026.py. Each row:
 *          seed (projected), team, current_record, w/l/t (mean projected record), seed_pct [out, 1..7],
 *          div_pct, playoff_pct, bye_pct, avg_seed, division_winner, in_playoffs.
 * Outputs: Conference (projected seeds + odds heat-map), Wild Card (division race + wild-card race),
 *          Bracket (click-to-advance what-if built from the projected seeds).
 * Purpose: where teams are projected to finish. Real results are locked in; every unplayed game is
 *          drawn from the sim; each simulated season is seeded with the NFL.com tiebreakers. The
 *          "projected" field is each division's most likely winner (seeds 1-4) plus the three most
 *          likely other playoff teams (5-7) -- the odds columns are the honest picture, the single
 *          field is a summary of it.
 */
const VIEWS = ['Conference', 'Wild Card', 'Bracket'];
const CONFS = ['AFC', 'NFC'];
const pct = (v) => (v == null ? '–' : `${Math.round(v)}%`);
// Expected record; a tie that has already happened shows as a tie (see fmtProjRecord).
const rec = (r) => fmtProjRecord(r.w + r.t / 2, r.l + r.t / 2, r.real_ties);

// Cell shading proportional to a probability (0-100), so the seed grid reads like a heat-map.
const heat = (v) => ({ background: v > 0 ? `rgba(0, 242, 254, ${Math.min(0.55, (v / 100) * 0.9)})` : undefined });

function ConferenceTable({ conf, rows }) {
  return (
    <div className="panel" style={{ padding: 0, marginBottom: '14px' }}>
      <div style={{ padding: '8px 12px', borderBottom: '1px solid var(--border-color)', fontWeight: 700, color: 'var(--accent-cyan)', textTransform: 'uppercase', letterSpacing: '0.05em' }}>
        {conf} Conference — projected
      </div>
      <div style={{ overflowX: 'auto' }}>
        <table className="tactical-table standings-table">
          <thead>
            <tr>
              <th>#</th><th>Team</th><th title="Real record so far">Now</th><th title="Mean projected final record">Proj</th>
              <th>Div</th><th>Playoffs</th><th title="Chance of the #1 seed (first-round bye)">Bye</th>
              {[1, 2, 3, 4, 5, 6, 7].map(s => <th key={s} title={`Chance of finishing as the #${s} seed`}>#{s}</th>)}
            </tr>
          </thead>
          <tbody>
            {rows.map(r => (
              <tr key={r.team} style={{
                opacity: r.in_playoffs ? 1 : 0.65,
                borderBottom: r.seed === 7 ? '2px dashed var(--accent-cyan)' : undefined,
              }}>
                <td style={{ fontWeight: 700, color: r.in_playoffs ? 'var(--accent-cyan)' : 'var(--text-secondary)' }}>{r.seed}</td>
                <td style={{ fontWeight: r.in_playoffs ? 700 : 400 }}>
                  {r.team}{' '}
                  {r.division_winner && <span className="badge badge-green" style={{ fontSize: '9px', padding: '0 5px' }} title={`Most likely ${r.division} winner`}>DIV</span>}
                </td>
                <td style={{ color: 'var(--text-secondary)' }}>{r.current_record}</td>
                <td>{rec(r)}</td>
                <td>{pct(r.div_pct)}</td>
                <td style={{ fontWeight: 600 }}>{pct(r.playoff_pct)}</td>
                <td>{pct(r.bye_pct)}</td>
                {r.seed_pct.slice(1).map((v, i) => (
                  <td key={i} style={{ ...heat(v), color: v >= 1 ? 'var(--text-primary)' : 'var(--text-secondary)' }}>{v >= 0.5 ? Math.round(v) : ''}</td>
                ))}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <div style={{ padding: '6px 12px', fontSize: '10px', color: 'var(--text-secondary)' }}>
        Dashed line = projected cutoff. Seed columns = % of simulated seasons ending in that seed.
      </div>
    </div>
  );
}

function WildCardTables({ conf, rows }) {
  const leaders = rows.filter(r => r.division_winner);
  const race = rows.filter(r => !r.division_winner).sort((a, b) => b.playoff_pct - a.playoff_pct);
  const table = (list, title, cols, cutoffAfter) => (
    <div className="panel" style={{ padding: 0 }}>
      <div style={{ padding: '8px 12px', borderBottom: '1px solid var(--border-color)', fontWeight: 700, fontSize: '13px', textTransform: 'uppercase', color: 'var(--text-secondary)' }}>
        {conf} {title}
      </div>
      <div style={{ overflowX: 'auto' }}>
        <table className="tactical-table standings-table">
          <thead><tr><th>Team</th><th>Division</th><th>Now</th><th>Proj</th>{cols.map(c => <th key={c[0]}>{c[0]}</th>)}</tr></thead>
          <tbody>
            {list.map((r, i) => (
              <tr key={r.team} style={{ borderBottom: i === cutoffAfter ? '2px dashed var(--accent-cyan)' : undefined }}>
                <td style={{ fontWeight: 700 }}>{r.team}</td>
                <td style={{ color: 'var(--text-secondary)' }}>{r.division}</td>
                <td style={{ color: 'var(--text-secondary)' }}>{r.current_record}</td>
                <td>{rec(r)}</td>
                {cols.map(c => <td key={c[0]} style={{ fontWeight: c[0] === 'Playoffs' ? 600 : 400 }}>{pct(c[1](r))}</td>)}
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    </div>
  );
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '12px', marginBottom: '14px' }}>
      {table(leaders, 'Projected Division Winners', [['Div', r => r.div_pct], ['Bye', r => r.bye_pct], ['Playoffs', r => r.playoff_pct]], -1)}
      {table(race, 'Wild Card Race (top 3 advance)', [['Div', r => r.div_pct], ['Wild card', r => Math.max(0, r.playoff_pct - r.div_pct)], ['Playoffs', r => r.playoff_pct]], 2)}
    </div>
  );
}

function ProjectedPlayoffTab({ data }) {
  const [view, setView] = useState('Conference');
  const picture = data?.picture || {};
  const seedsByConf = useMemo(() => {
    const out = {};
    CONFS.forEach(c => { out[c] = (picture[c] || []).filter(r => r.in_playoffs).map(r => ({ seed: r.seed, team: r.team })); });
    return out;
  }, [data]); // eslint-disable-line react-hooks/exhaustive-deps

  if (!(picture.AFC || []).length) {
    return <div className="panel" style={{ padding: '20px', color: 'var(--text-secondary)' }}>
      No projected picture yet — run scripts/simulation_runners/refresh_rest_of_season_2026.py (or build_rest_of_season_picture_2026.py).
    </div>;
  }
  return (
    <div>
      <div style={{ display: 'flex', gap: '8px', alignItems: 'center', marginBottom: '12px', flexWrap: 'wrap' }}>
        {VIEWS.map(v => <button key={v} className={`tab-btn ${view === v ? 'active' : ''}`} onClick={() => setView(v)}>{v}</button>)}
        <span style={{ fontSize: '12px', color: 'var(--text-secondary)', marginLeft: '8px' }}>
          Projected finish · {data.n_seasons?.toLocaleString()} simulated seasons · {data.games_played} real + {data.games_simulated} simulated games · NFL.com tiebreakers
        </span>
      </div>
      {view === 'Bracket' && <>
        <div style={{ fontSize: '12px', color: 'var(--text-secondary)', marginBottom: '8px' }}>Built from the projected seeds (most likely field), not from any one simulated season.</div>
        <BracketView seedsByConf={seedsByConf} />
      </>}
      {view === 'Conference' && CONFS.map(c => <ConferenceTable key={c} conf={c} rows={picture[c] || []} />)}
      {view === 'Wild Card' && CONFS.map(c => <WildCardTables key={c} conf={c} rows={picture[c] || []} />)}
    </div>
  );
}

export default ProjectedPlayoffTab;
