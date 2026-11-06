import { useState, useMemo } from 'react';
import { useSortableData, SortableTh } from './shared';

/**
 * Leaders tab, shared by "Current Season" (real stats, isActual=true) and
 * "2026 Rest of Season" (sim projection).
 *
 * Inputs:  `leaders` -- { overall: {qb,rb,wr,te: rows[]}, rookies: {...} } from the
 *          season leaders JSON (field names end in `_avg` even for real totals).
 *          `initialView` ('yardage' | 'position'), `initialCat` ('passing' | 'rushing' |
 *          'receiving'), `initialPos` ('qb'|'rb'|'wr'|'te') -- deep links from the home page.
 * Outputs: a sortable table. Two views, switchable:
 *          - By Yardage: Passing / Rushing / Receiving, players pooled across positions
 *            (a QB can appear under Rushing, an RB under Receiving), with a Pos column.
 *          - By Position: the original QB / RB / WR / TE tables.
 * Purpose: let Cam read leaders by the stat that matters (yards type) without losing the
 *          per-position view.
 *
 * Pooled views drop rows with no activity in the category, and missing numbers render "–"
 * (e.g. ADOT for players with no Next Gen Stats row). Real stats come from nflverse via
 * build_actual_season_stats_2026.py, which since 2026-11-06 includes QB/WR/TE rushing and
 * RB receiving (NGS used to omit them).
 */

const QB_COLS = [
  ['Player', 'Player'], ['Team', 'Team'], ['pAtt_avg', 'Att'], ['pCmp_avg', 'Cmp'], ['cmp_pct', 'Cmp %'], ['pYds_avg', 'Pass Yds'],
  ['pTD_avg', 'Pass TD'], ['rYds_avg', 'Rush Yds'], ['rTD_avg', 'Rush TD'], ['totalTD', 'Total TD'], ['fumbles_avg', 'Fum'],
  ['sacks_taken_avg', 'Sacks'], ['int_avg', 'INT'], ['air_yards_avg', 'Air Yds'], ['adot', 'ADOT'],
  ['std_score_avg', 'Std'],
];
const WR_TE_COLS = [
  ['Player', 'Player'], ['Team', 'Team'], ['Slot', 'Slot'], ['rAtt_avg', 'Rush Att'], ['rYds_avg', 'Rush Yds'],
  ['rTD_avg', 'Rush TD'], ['targets_avg', 'Targets'], ['rec_avg', 'Rec'], ['recYds_avg', 'Rec Yds'],
  ['recTD_avg', 'Rec TD'], ['totalTD', 'Total TD'], ['fumbles_avg', 'Fum'], ['air_yards_avg', 'Air Yds'], ['adot', 'ADOT'],
  ['std_score_avg', 'Std'],
];
const RB_COLS = WR_TE_COLS.filter(([key]) => key !== 'air_yards_avg' && key !== 'adot');

// By-yardage categories. `pools` = position lists merged into the table; `active` = keeps only
// rows with activity in the category (otherwise every WR would show up in Rushing with zeros).
const CATEGORIES = {
  passing: {
    label: 'Passing', sort: 'pYds_avg', pools: ['qb'],
    active: r => (r.pAtt_avg || 0) > 0 || (r.pYds_avg || 0) > 0,
    cols: [
      ['Player', 'Player'], ['Team', 'Team'], ['Pos', 'Pos'], ['pAtt_avg', 'Att'], ['pCmp_avg', 'Cmp'], ['cmp_pct', 'Cmp %'],
      ['pYds_avg', 'Pass Yds'], ['pTD_avg', 'Pass TD'], ['int_avg', 'INT'], ['sacks_taken_avg', 'Sacks'],
      ['air_yards_avg', 'Air Yds'], ['adot', 'ADOT'], ['std_score_avg', 'Std'],
    ],
  },
  rushing: {
    label: 'Rushing', sort: 'rYds_avg', pools: ['rb', 'qb', 'wr', 'te'],
    active: r => (r.rAtt_avg || 0) > 0 || (r.rYds_avg || 0) > 0,
    cols: [
      ['Player', 'Player'], ['Team', 'Team'], ['Pos', 'Pos'], ['rAtt_avg', 'Rush Att'], ['rYds_avg', 'Rush Yds'],
      ['ypc', 'YPC'], ['rTD_avg', 'Rush TD'], ['fumbles_avg', 'Fum'], ['std_score_avg', 'Std'],
    ],
  },
  receiving: {
    label: 'Receiving', sort: 'recYds_avg', pools: ['wr', 'te', 'rb'],
    active: r => (r.targets_avg || 0) > 0 || (r.rec_avg || 0) > 0 || (r.recYds_avg || 0) > 0,
    cols: [
      ['Player', 'Player'], ['Team', 'Team'], ['Pos', 'Pos'], ['targets_avg', 'Targets'], ['rec_avg', 'Rec'],
      ['recYds_avg', 'Rec Yds'], ['ypr', 'Yds/Rec'], ['recTD_avg', 'Rec TD'], ['air_yards_avg', 'Air Yds'],
      ['adot', 'ADOT'], ['std_score_avg', 'Std'],
    ],
  },
};
const POSITIONS = [['qb', 'QB'], ['rb', 'RB'], ['wr', 'WR'], ['te', 'TE']];

function LeadersTable({ rows, cols, defaultSort }) {
  const { sorted, sortKey, sortDir, toggleSort } = useSortableData(rows, defaultSort);
  if (!rows || rows.length === 0) return <div style={{ padding: '20px', color: 'var(--text-muted)' }}>No players in this category.</div>;
  return (
    <div style={{ overflowX: 'auto' }}>
      <table className="tactical-table">
        <thead><tr>{cols.map(([key, label]) => <SortableTh key={key} label={label} sortKeyName={key} activeKey={sortKey} dir={sortDir} onClick={toggleSort} />)}</tr></thead>
        <tbody>
          {sorted.map((r, i) => (
            <tr key={r.Player + r.Team + i}>
              {cols.map(([key]) => (
                <td key={key} style={{ fontWeight: key === 'Player' ? 600 : 400 }}>
                  {typeof r[key] === 'number' ? r[key].toFixed(1) : (r[key] ?? '–')}
                </td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/** Merges a category's position lists into one deduped row list, adding Pos / YPC / Yds-per-Rec. */
function pooledRows(source, cat) {
  const spec = CATEGORIES[cat];
  const seen = new Set();
  const out = [];
  for (const pos of spec.pools) {
    for (const r of source?.[pos] || []) {
      const id = `${r.Player}|${r.Team}`;
      if (seen.has(id)) continue;
      const row = {
        ...r,
        Pos: pos.toUpperCase(),
        ypc: (r.rAtt_avg || 0) > 0 ? (r.rYds_avg || 0) / r.rAtt_avg : null,
        ypr: (r.rec_avg || 0) > 0 ? (r.recYds_avg || 0) / r.rec_avg : null,
      };
      if (!spec.active(row)) continue;
      seen.add(id);
      out.push(row);
    }
  }
  return out;
}

function LeadersTab({ leaders, initialPos, initialView, initialCat }) {
  // A deep link with only a position (old links) opens the position view; otherwise default to yardage.
  const [view, setView] = useState(
    ['yardage', 'position'].includes(initialView) ? initialView : (initialPos ? 'position' : 'yardage')
  );
  const [cat, setCat] = useState(CATEGORIES[initialCat] ? initialCat : 'passing');
  const [pos, setPos] = useState(POSITIONS.some(([id]) => id === initialPos) ? initialPos : 'qb');
  const [scope, setScope] = useState('overall');

  const source = leaders?.[scope === 'overall' ? 'overall' : 'rookies'];

  const { rows, cols, defaultSort } = useMemo(() => {
    if (view === 'yardage') {
      const spec = CATEGORIES[cat];
      return { rows: pooledRows(source, cat), cols: spec.cols, defaultSort: spec.sort };
    }
    const raw = source?.[pos] || [];
    return {
      rows: raw.map(r => ({
        ...r,
        totalTD: pos === 'qb' ? (r.pTD_avg || 0) + (r.rTD_avg || 0) : (r.rTD_avg || 0) + (r.recTD_avg || 0),
      })),
      cols: pos === 'qb' ? QB_COLS : (pos === 'rb' ? RB_COLS : WR_TE_COLS),
      defaultSort: pos === 'qb' ? 'pYds_avg' : (pos === 'rb' ? 'rYds_avg' : 'recYds_avg'),
    };
  }, [view, cat, pos, source]);

  return (
    <div>
      <div style={{ display: 'flex', gap: '12px', marginBottom: '16px', flexWrap: 'wrap' }}>
        <div className="tabs-container" style={{ marginBottom: 0 }}>
          <button className={`tab-btn ${view === 'yardage' ? 'active' : ''}`} onClick={() => setView('yardage')}>By Yardage</button>
          <button className={`tab-btn ${view === 'position' ? 'active' : ''}`} onClick={() => setView('position')}>By Position</button>
        </div>
        <div className="tabs-container" style={{ marginBottom: 0 }}>
          {view === 'yardage'
            ? Object.entries(CATEGORIES).map(([id, c]) => (
                <button key={id} className={`tab-btn ${cat === id ? 'active' : ''}`} onClick={() => setCat(id)}>{c.label}</button>
              ))
            : POSITIONS.map(([id, label]) => (
                <button key={id} className={`tab-btn ${pos === id ? 'active' : ''}`} onClick={() => setPos(id)}>{label}</button>
              ))}
        </div>
        <div className="tabs-container" style={{ marginBottom: 0 }}>
          <button className={`tab-btn ${scope === 'overall' ? 'active' : ''}`} onClick={() => setScope('overall')}>Overall</button>
          <button className={`tab-btn ${scope === 'rookies' ? 'active' : ''}`} onClick={() => setScope('rookies')}>Rookies</button>
        </div>
      </div>
      {/* key remounts the table when the view/category/position changes so the sort resets to that table's default */}
      <LeadersTable key={`${view}-${view === 'yardage' ? cat : pos}`} rows={rows} cols={cols} defaultSort={defaultSort} />
    </div>
  );
}

export default LeadersTab;
