import { useState, useEffect, useMemo } from 'react';
import { ApiService } from '../../api';
import { teamColor } from '../../teamColors';
import { ArrowRight } from 'lucide-react';

/**
 * Home-page stat leaders: top 5 per card, in one of two groupings.
 *   - "By Category": Passing / Rushing / Receiving yards leaders, pooled across positions
 *     (a QB can lead rushing, an RB can lead receiving); each row is tagged with its position.
 *   - "By Position": QB / RB / WR / TE.
 *
 * Inputs:  ApiService.getSeason2026CurrentLeaders() -- REAL 2026 totals to date
 *          ApiService.getSeason2026Leaders()        -- PROJECTED full-season (sim) totals
 *          navigateTo(pageId, params) from App.jsx (hash router).
 * Outputs: rendered cards; clicking a card navigates to the existing Leaders tab
 *          (Current Season for "So Far", 2026 Rest of Season for "Projected")
 *          pre-opened on the matching view: category cards -> By Yardage (that category),
 *          position cards -> By Position (that position).
 * Purpose: surface the headline of the full Leaders tables without duplicating them.
 *
 * Data notes:
 *  - Both JSON files use `*_avg` field names although the real file holds totals-to-date
 *    and the projected file holds sim means -- the suffix is historical.
 *  - Missing numbers render "–". (Until 2026-11-06 the REAL file lacked RB receiving and
 *    QB/WR/TE rushing because it was built from NGS qualifiers; it now comes from nflverse.)
 */

// Card specs. `pools` = which position lists feed the card; `cols` = [label, getter] with the
// FIRST column doubling as the sort key; `showPos` tags each row with its source position.
const POSITION_CARDS = [
  { key: 'qb', title: 'Quarterbacks', pools: ['qb'], linkPos: 'qb', cols: [
    ['Yds', r => r.pYds_avg], ['Cmp', r => r.pCmp_avg], ['Att', r => r.pAtt_avg], ['TD', r => (r.pTD_avg || 0) + (r.rTD_avg || 0)] ] },
  // RB card is rushing only on purpose (Cam, 2026-11-06).
  { key: 'rb', title: 'Running Backs', pools: ['rb'], linkPos: 'rb', cols: [
    ['Yds', r => r.rYds_avg], ['Att', r => r.rAtt_avg], ['TD', r => r.rTD_avg] ] },
  { key: 'wr', title: 'Wide Receivers', pools: ['wr'], linkPos: 'wr', cols: [
    ['Yds', r => r.recYds_avg], ['Tgt', r => r.targets_avg], ['Rec', r => r.rec_avg], ['TD', r => (r.rTD_avg || 0) + (r.recTD_avg || 0)] ] },
  { key: 'te', title: 'Tight Ends', pools: ['te'], linkPos: 'te', cols: [
    ['Yds', r => r.recYds_avg], ['Tgt', r => r.targets_avg], ['Rec', r => r.rec_avg], ['TD', r => (r.rTD_avg || 0) + (r.recTD_avg || 0)] ] },
];
const CATEGORY_CARDS = [
  { key: 'passing', title: 'Passing', pools: ['qb'], linkPos: 'qb', showPos: true, cols: [
    ['Yds', r => r.pYds_avg], ['Cmp', r => r.pCmp_avg], ['Att', r => r.pAtt_avg], ['TD', r => r.pTD_avg] ] },
  { key: 'rushing', title: 'Rushing', pools: ['rb', 'qb', 'wr', 'te'], linkPos: 'rb', showPos: true, cols: [
    ['Yds', r => r.rYds_avg], ['Att', r => r.rAtt_avg], ['TD', r => r.rTD_avg] ] },
  { key: 'receiving', title: 'Receiving', pools: ['wr', 'te', 'rb'], linkPos: 'wr', showPos: true, cols: [
    ['Yds', r => r.recYds_avg], ['Tgt', r => r.targets_avg], ['Rec', r => r.rec_avg], ['TD', r => r.recTD_avg] ] },
];

/** Whole numbers for counts; one decimal only when the value is fractional (projected TDs). */
function fmt(n) {
  if (typeof n !== 'number' || Number.isNaN(n)) return '–';
  return Number.isInteger(n) ? String(n) : n.toFixed(Math.abs(n) < 100 ? 1 : 0);
}

/**
 * Pools the card's position lists into one row list (tagging each row with its position),
 * dropping a player that appears in more than one pooled list, then returns the top 5 by
 * the card's first column.
 */
function topRows(data, spec) {
  const seen = new Set();
  const pooled = [];
  for (const pos of spec.pools) {
    for (const r of data[pos] || []) {
      const id = `${r.Player}|${r.Team}`;
      if (seen.has(id)) continue;
      seen.add(id);
      pooled.push({ ...r, _pos: pos.toUpperCase() });
    }
  }
  const sortGet = spec.cols[0][1];
  return pooled.sort((a, b) => (sortGet(b) || 0) - (sortGet(a) || 0)).slice(0, 5);
}

function LeaderCard({ spec, data, onOpen }) {
  const top = useMemo(() => topRows(data, spec), [data, spec]);
  // Name column + one column per stat.
  const gridCols = `1.6fr repeat(${spec.cols.length}, minmax(34px, 0.55fr))`;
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
              <span style={{ color: 'var(--text-muted)', fontSize: '10px', whiteSpace: 'nowrap' }}>{r.Team}{spec.showPos ? ` · ${r._pos}` : ''}</span>
            </div>
            {spec.cols.map(([label, get], ci) => (
              <div key={label} style={{ textAlign: 'right', fontWeight: ci === 0 ? 700 : 400, color: ci === 0 ? 'var(--text-primary)' : 'var(--text-secondary)' }}>
                {fmt(get(r))}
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
  const [group, setGroup] = useState('category'); // 'category' | 'position'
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
  const cards = group === 'category' ? CATEGORY_CARDS : POSITION_CARDS;
  // Category cards open the Leaders tab's By Yardage view on that category; position cards
  // open its By Position view on that position.
  const open = spec => navigateTo(
    scope === 'actual' ? 'standings' : 'season-2026',
    group === 'category'
      ? { tab: 'Leaders', view: 'yardage', cat: spec.key }
      : { tab: 'Leaders', view: 'position', pos: spec.linkPos }
  );

  return (
    <section style={{ marginTop: '32px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', flexWrap: 'wrap', gap: '8px', marginBottom: '16px' }}>
        <h2 style={{ fontSize: '18px', textTransform: 'uppercase', letterSpacing: '0.05em', margin: 0 }}>Stat Leaders</h2>
        <div style={{ display: 'flex', gap: '12px', flexWrap: 'wrap' }}>
          <div className="tabs-container" style={{ marginBottom: 0 }}>
            <button className={`tab-btn ${group === 'category' ? 'active' : ''}`} onClick={() => setGroup('category')}>By Category</button>
            <button className={`tab-btn ${group === 'position' ? 'active' : ''}`} onClick={() => setGroup('position')}>By Position</button>
          </div>
          <div className="tabs-container" style={{ marginBottom: 0 }}>
            <button className={`tab-btn ${scope === 'actual' ? 'active' : ''}`} onClick={() => setScope('actual')}>So Far</button>
            <button className={`tab-btn ${scope === 'projected' ? 'active' : ''}`} onClick={() => setScope('projected')}>Projected Season</button>
          </div>
        </div>
      </div>
      {data === null ? (
        <div style={{ color: 'var(--text-muted)', fontSize: '13px' }}>Loading leaders...</div>
      ) : (
        <div className={`leaders-grid ${group === 'category' ? 'cols-3' : ''}`}>
          {cards.map(spec => (
            <LeaderCard key={spec.key} spec={spec} data={data} onOpen={() => open(spec)} />
          ))}
        </div>
      )}
      <div style={{ color: 'var(--text-muted)', fontSize: '11px', marginTop: '8px' }}>
        {scope === 'actual'
          ? 'Real 2026 totals through the last completed week.'
          : 'Full-season simulated means: real results to date plus projected rest of schedule.'}
      </div>
    </section>
  );
}

export default LeaderCards;
