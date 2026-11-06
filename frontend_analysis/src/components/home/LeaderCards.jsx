import { useState, useEffect, useMemo } from 'react';
import { ApiService } from '../../api';
import { teamColor } from '../../teamColors';
import { ArrowRight } from 'lucide-react';

/**
 * Home-page stat leaders: four position cards (QB / RB / WR / TE), top 5 each.
 *
 * Inputs:  ApiService.getSeason2026CurrentLeaders() -- REAL 2026 totals to date
 *          ApiService.getSeason2026Leaders()        -- PROJECTED full-season (sim) totals
 *          navigateTo(pageId, params) from App.jsx (hash router).
 * Outputs: rendered cards; clicking a card navigates to the existing Leaders tab
 *          (Current Season page for "So far", 2026 Rest of Season for "Projected")
 *          pre-opened on that card's position.
 * Purpose: surface the headline of the full Leaders tables without duplicating them.
 *
 * Note: both JSON files use the `*_avg` field names even though the real file holds
 * totals-to-date and the projected file holds sim means -- the suffix is historical.
 */

// Per-position card spec: [header label, row -> number] for the 4 stat columns.
// The first column is the sort key (the position's headline yardage stat).
const CARD_SPECS = {
  qb: {
    title: 'Quarterbacks',
    cols: [
      ['Yds', r => r.pYds_avg],
      ['Cmp', r => r.pCmp_avg],
      ['Att', r => r.pAtt_avg],
      ['TD', r => (r.pTD_avg || 0) + (r.rTD_avg || 0)],
    ],
  },
  rb: {
    title: 'Running Backs',
    cols: [
      ['Yds', r => r.rYds_avg],
      ['Att', r => r.rAtt_avg],
      // third element = "not available in the REAL (so-far) data": build_actual_season_stats_2026.py
      // joins RB receiving from NGS, which doesn't list most RBs, so every RB shows 0 rec there.
      ['Rec', r => r.rec_avg, true],
      ['TD', r => (r.rTD_avg || 0) + (r.recTD_avg || 0)],
    ],
  },
  wr: {
    title: 'Wide Receivers',
    cols: [
      ['Yds', r => r.recYds_avg],
      ['Tgt', r => r.targets_avg],
      ['Rec', r => r.rec_avg],
      ['TD', r => (r.rTD_avg || 0) + (r.recTD_avg || 0)],
    ],
  },
  te: {
    title: 'Tight Ends',
    cols: [
      ['Yds', r => r.recYds_avg],
      ['Tgt', r => r.targets_avg],
      ['Rec', r => r.rec_avg],
      ['TD', r => (r.rTD_avg || 0) + (r.recTD_avg || 0)],
    ],
  },
};
const POSITIONS = ['qb', 'rb', 'wr', 'te'];

/** Whole numbers for counts; one decimal only when the value is fractional (projected TDs). */
function fmt(n) {
  if (typeof n !== 'number' || Number.isNaN(n)) return '–';
  return Number.isInteger(n) ? String(n) : n.toFixed(Math.abs(n) < 100 ? 1 : 0);
}

function LeaderCard({ pos, rows, onOpen, actualScope }) {
  const spec = CARD_SPECS[pos];
  const top = useMemo(
    () => [...rows].sort((a, b) => (spec.cols[0][1](b) || 0) - (spec.cols[0][1](a) || 0)).slice(0, 5),
    [rows, spec]
  );
  const gridCols = '1.6fr repeat(4, minmax(34px, 0.55fr))';
  return (
    <div className="panel" style={{ cursor: 'pointer', padding: '16px' }} onClick={onOpen}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', marginBottom: '10px' }}>
        <span style={{ fontWeight: 700, fontSize: '14px', letterSpacing: '0.04em', textTransform: 'uppercase' }}>{spec.title}</span>
        <span style={{ fontSize: '11px', color: 'var(--accent-cyan)', display: 'flex', alignItems: 'center', gap: '3px' }}>
          Full list <ArrowRight size={12} />
        </span>
      </div>
      <div style={{ display: 'grid', gridTemplateColumns: gridCols, gap: '4px 8px', fontSize: '12px', alignItems: 'center' }}>
        <div />
        {spec.cols.map(([label]) => (
          <div key={label} style={{ textAlign: 'right', color: 'var(--text-muted)', fontSize: '10px', textTransform: 'uppercase' }}>{label}</div>
        ))}
        {top.length === 0 && <div style={{ gridColumn: '1 / -1', color: 'var(--text-muted)', padding: '8px 0' }}>No data yet.</div>}
        {top.map((r, i) => (
          <div key={r.Player + r.Team + i} style={{ display: 'contents' }}>
            <div style={{ display: 'flex', alignItems: 'center', gap: '6px', minWidth: 0 }}>
              <span style={{ width: '4px', height: '16px', borderRadius: '2px', background: teamColor(r.Team), flexShrink: 0 }} />
              <span style={{ fontWeight: 600, whiteSpace: 'nowrap', overflow: 'hidden', textOverflow: 'ellipsis' }}>{r.Player}</span>
              <span style={{ color: 'var(--text-muted)', fontSize: '10px' }}>{r.Team}</span>
            </div>
            {spec.cols.map(([label, get, noActual], ci) => (
              <div key={label} style={{ textAlign: 'right', fontWeight: ci === 0 ? 700 : 400, color: ci === 0 ? 'var(--text-primary)' : 'var(--text-secondary)' }}>
                {noActual && actualScope ? '–' : fmt(get(r))}
              </div>
            ))}
          </div>
        ))}
      </div>
    </div>
  );
}

function LeaderCards({ navigateTo }) {
  const [scope, setScope] = useState('actual'); // 'actual' | 'projected'
  const [actual, setActual] = useState(null);
  const [projected, setProjected] = useState(null);

  useEffect(() => {
    let alive = true;
    Promise.all([ApiService.getSeason2026CurrentLeaders(), ApiService.getSeason2026Leaders()]).then(([a, p]) => {
      if (!alive) return;
      setActual(a?.overall || {});
      setProjected(p?.overall || {});
    });
    return () => { alive = false; };
  }, []);

  const data = scope === 'actual' ? actual : projected;
  const open = pos => navigateTo(
    scope === 'actual' ? 'standings' : 'season-2026',
    { tab: 'Leaders', pos }
  );

  return (
    <section style={{ marginTop: '32px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', flexWrap: 'wrap', gap: '8px', marginBottom: '16px' }}>
        <h2 style={{ fontSize: '18px', textTransform: 'uppercase', letterSpacing: '0.05em', margin: 0 }}>Stat Leaders</h2>
        <div className="tabs-container" style={{ marginBottom: 0 }}>
          <button className={`tab-btn ${scope === 'actual' ? 'active' : ''}`} onClick={() => setScope('actual')}>So Far</button>
          <button className={`tab-btn ${scope === 'projected' ? 'active' : ''}`} onClick={() => setScope('projected')}>Projected Season</button>
        </div>
      </div>
      {data === null ? (
        <div style={{ color: 'var(--text-muted)', fontSize: '13px' }}>Loading leaders...</div>
      ) : (
        <div className="leaders-grid">
          {POSITIONS.map(pos => (
            <LeaderCard key={pos} pos={pos} rows={data[pos] || []} onOpen={() => open(pos)} actualScope={scope === 'actual'} />
          ))}
        </div>
      )}
      <div style={{ color: 'var(--text-muted)', fontSize: '11px', marginTop: '8px' }}>
        {scope === 'actual'
          ? 'Real 2026 totals through the last completed week. RB receptions are not in the real-data feed yet (shown as –).'
          : 'Full-season simulated means: real results to date plus projected rest of schedule.'}
      </div>
    </section>
  );
}

export default LeaderCards;
