import { useState } from 'react';

// Hand-typed sample rows so the layout can be seen. No WAR model exists yet:
// none of these numbers is computed. Replace with an API call once it does.
// Moved here from the DFS site's InDevelopment.jsx (2026-12-08).
const SAMPLE_ROWS = [
  { name: 'Patrick Mahomes', team: 'KC', pos: 'QB', war: 4.82, salary: 45.0, valueRatio: 1.07 },
  { name: 'Lamar Jackson', team: 'BAL', pos: 'QB', war: 4.65, salary: 42.5, valueRatio: 1.09 },
  { name: 'Christian McCaffrey', team: 'SF', pos: 'RB', war: 2.84, salary: 16.0, valueRatio: 1.77 },
  { name: 'Justin Jefferson', team: 'MIN', pos: 'WR', war: 2.45, salary: 35.0, valueRatio: 0.70 },
  { name: 'CeeDee Lamb', team: 'DAL', pos: 'WR', war: 2.32, salary: 34.0, valueRatio: 0.68 },
  { name: 'Travis Kelce', team: 'KC', pos: 'TE', war: 1.88, salary: 14.2, valueRatio: 1.32 },
];

const POSITIONS = [['ALL', 'All Positions'], ['QB', 'Quarterbacks'], ['RB', 'Running Backs'], ['WR', 'Receivers'], ['TE', 'Tight Ends']];

/**
 * WAR (wins above replacement) page -- layout preview only.
 * Inputs: none (SAMPLE_ROWS above). Outputs: JSX; position filter is local state.
 * Purpose: holds the planned table (WAR against salary cap hit) until the metric
 * is built, with a banner so the sample numbers can't be read as real.
 */
export default function War() {
  const [pos, setPos] = useState('ALL');
  const rows = SAMPLE_ROWS.filter(p => pos === 'ALL' || p.pos === pos);

  return (
    <div>
      <div className="panel">
        <div className="panel-header">
          <div className="panel-title">WAR Metric <span className="badge badge-orange">DEV</span></div>
          <select className="form-select" style={{ width: 'auto' }} value={pos} onChange={e => setPos(e.target.value)}>
            {POSITIONS.map(([v, label]) => <option key={v} value={v}>{label}</option>)}
          </select>
        </div>
        <p role="note" style={{ color: 'var(--accent-orange)', fontSize: '13px', marginBottom: '12px' }}>
          Layout preview. These are hand-typed sample numbers, not model output. Target: start of the 2027 season.
        </p>
        <div style={{ overflowX: 'auto' }}>
          <table className="tactical-table">
            <thead>
              <tr>
                <th>Player</th><th>Team</th><th>Position</th>
                <th title="Simulated wins above a replacement-level player">Simulated WAR</th>
                <th>Salary Cap Hit</th>
                <th>Cap Value Rating</th>
              </tr>
            </thead>
            <tbody>
              {rows.map(p => (
                <tr key={p.name}>
                  <td style={{ fontWeight: 700 }}>{p.name}</td>
                  <td>{p.team}</td>
                  <td>{p.pos}</td>
                  <td style={{ color: 'var(--accent-cyan)' }}>+{p.war.toFixed(2)}</td>
                  <td>${p.salary.toFixed(1)}M</td>
                  <td style={{ color: p.valueRatio >= 1 ? 'var(--accent-green)' : 'var(--accent-red)' }}>
                    {p.valueRatio.toFixed(2)}
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </div>
    </div>
  );
}
