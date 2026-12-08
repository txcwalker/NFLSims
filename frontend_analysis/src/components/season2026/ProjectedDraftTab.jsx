import { fmtProjRecord } from './shared';

/**
 * Rest of Season > Draft Order
 *
 * Inputs:  data -- ApiService.getSeason2026Picture(): { draft: rows } from
 *          scripts/simulation_runners/build_rest_of_season_picture_2026.py. Each row: pick (projected
 *          rank by average pick), team, current_record, w/l/t, avg_pick, pick_pct [pick 1..32 %],
 *          pick1_pct, top5_pct, top10_pct, in_playoffs (projected field).
 * Outputs: the #1-pick race (odds for the top contenders) and the full projected 1-32 order.
 * Purpose: every simulated season sets its own draft order (worst record first, NFL.com tiebreakers,
 *          strength of schedule from that season's results); the table ranks teams by their average
 *          pick and shows the spread. Picks 19-32 (playoff clubs) are ordered by regular-season record
 *          only -- real slots depend on the playoffs.
 */
const pct = (v) => (v == null ? '–' : v >= 0.5 ? `${Math.round(v)}%` : v > 0 ? '<1%' : '–');
// Expected record; a tie that has already happened shows as a tie (see fmtProjRecord).
const rec = (r) => fmtProjRecord(r.w + r.t / 2, r.l + r.t / 2, r.real_ties);

function ProjectedDraftTab({ data }) {
  const rows = data?.draft || [];
  if (!rows.length) {
    return <div className="panel" style={{ padding: '20px', color: 'var(--text-secondary)' }}>
      No projected draft order yet — run scripts/simulation_runners/refresh_rest_of_season_2026.py.
    </div>;
  }
  const contenders = [...rows].sort((a, b) => b.pick1_pct - a.pick1_pct).slice(0, 5).filter(r => r.pick1_pct >= 1);
  return (
    <div>
      <div className="panel" style={{ padding: '14px 16px', marginBottom: '14px' }}>
        <div style={{ fontSize: '11px', color: 'var(--text-secondary)', textTransform: 'uppercase', letterSpacing: '0.05em', marginBottom: '8px' }}>
          Race for the #1 pick · {data.n_seasons?.toLocaleString()} simulated seasons
        </div>
        <div style={{ display: 'flex', gap: '28px', flexWrap: 'wrap' }}>
          {contenders.map(r => (
            <div key={r.team}>
              <div style={{ fontSize: '24px', fontWeight: 800, color: r.pick === 1 ? 'var(--accent-orange)' : 'var(--accent-cyan)' }}>{r.team}</div>
              <div style={{ fontSize: '14px', fontWeight: 700 }}>{pct(r.pick1_pct)} <span style={{ fontSize: '11px', fontWeight: 400, color: 'var(--text-secondary)' }}>for #1</span></div>
              <div style={{ fontSize: '11px', color: 'var(--text-secondary)' }}>now {r.current_record} · proj {rec(r)}</div>
            </div>
          ))}
        </div>
      </div>

      <div className="panel" style={{ padding: 0 }}>
        <div style={{ overflowX: 'auto' }}>
          <table className="tactical-table standings-table">
            <thead>
              <tr>
                <th>Pick</th><th>Team</th><th title="Real record so far">Now</th><th title="Mean projected final record">Proj</th>
                <th title="Average draft position across simulated seasons">Avg pick</th>
                <th title="Chance of making the playoffs (a playoff club picks 19th or later)">Playoffs</th>
                <th>#1</th><th>Top 5</th><th>Top 10</th><th>Status</th>
              </tr>
            </thead>
            <tbody>
              {rows.map(r => {
                return (
                  <tr key={r.team} style={{ opacity: r.in_playoffs ? 0.6 : 1 }}>
                    <td style={{ fontWeight: 700, color: r.pick === 1 ? 'var(--accent-orange)' : 'var(--accent-cyan)' }}>{r.pick}</td>
                    <td style={{ fontWeight: 600 }}>{r.team}</td>
                    <td style={{ color: 'var(--text-secondary)' }}>{r.current_record}</td>
                    <td>{rec(r)}</td>
                    <td>{r.avg_pick.toFixed(1)}</td>
                    <td style={{ color: 'var(--text-secondary)' }}>{pct(r.playoff_pct)}</td>
                    <td>{pct(r.pick1_pct)}</td><td>{pct(r.top5_pct)}</td><td>{pct(r.top10_pct)}</td>
                    <td>{r.in_playoffs ? <span className="badge badge-green" style={{ fontSize: '9px', padding: '0 5px' }}>PROJ. PLAYOFFS</span> : ''}</td>
                  </tr>
                );
              })}
            </tbody>
          </table>
        </div>
        <div style={{ padding: '6px 12px', fontSize: '10px', color: 'var(--text-secondary)' }}>
          Ordered by average pick across the simulated seasons. A club that makes the playoffs picks 19th or later, ordered here by regular-season record only (its real slot depends on the playoffs), so borderline teams average toward the middle. Faded rows are in the projected playoff field.
        </div>
      </div>
    </div>
  );
}

export default ProjectedDraftTab;
