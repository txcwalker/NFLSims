// BrowseFourthDowns.jsx
// Inputs : flagStore (useFourthDownFlags()); data comes from GET /api/fourth-down-index (cached,
//          graded 4th downs of every completed game this season).
// Outputs: the Explorer's "Browse all" tab: a sortable, filterable table of every 4th down, with the
//          shared verdict card for the selected row (flag it from there).
// Purpose: find the interesting decisions across games and weeks -- sort by week, team, what the
//          coach did, what we suggest, our verdict on the coach's choice, how far behind the best
//          option it was, and how decisive the call was (margin between best and runner-up).
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { Flag, RefreshCw, Table2 } from 'lucide-react';
import { ApiService } from '../api';
import FourthDownCard, { GradeChip } from './FourthDownCard';
import { actionWord } from '../fourthDownHelpers';

const MAX_ROWS = 500;                                   // render cap; filters narrow the set
const GRADE_ORDER = { best: 0, toss_up: 1, acceptable: 2, wrong: 3 };
const rowKey = (r) => `${r.game_id}:${r.play_id}`;

// Seconds elapsed in the game (for "game order" sorts): quarters are 15:00.
function elapsed(r) {
  const [m, s] = String(r.clock || '0:00').split(':').map(Number);
  return (Math.min(r.qtr || 1, 5) - 1) * 900 + (900 - ((m || 0) * 60 + (s || 0)));
}

// Column definitions: label, sort accessor (null = sorts last whichever direction), cell renderer.
const COLUMNS = [
  { id: 'week', label: 'Wk', get: r => r.week },
  { id: 'team', label: 'Team', get: r => r.possession },
  { id: 'game', label: 'Game', get: r => `${r.away_team}@${r.home_team}` },
  { id: 'when', label: 'Situation', get: r => (r.week || 0) * 100000 + elapsed(r) },
  { id: 'diff', label: 'Score', get: r => r.score_diff },
  { id: 'coach', label: 'Coach did', get: r => r.called_action },
  { id: 'engine', label: 'We suggest', get: r => r.recommendation },
  { id: 'grade', label: 'Our tag', get: r => (r.coach_grade ? GRADE_ORDER[r.coach_grade] : null) },
  { id: 'behind', label: 'Behind best', get: r => r.coach_regret },
  { id: 'margin', label: 'Margin', get: r => r.margin },
];

const SELECT = { fontSize: '12px', width: 'auto', minWidth: '96px' };

function BrowseFourthDowns({ flagStore }) {
  const [data, setData] = useState(null);                // {summary, job, rows}
  const [job, setJob] = useState(null);
  const [error, setError] = useState('');
  const [sort, setSort] = useState({ id: 'behind', dir: 'desc' });
  const [f, setF] = useState({ week: 'all', team: 'all', coach: 'all', engine: 'all', grade: 'all', minBehind: '', q: '', differ: false, flaggedOnly: false });
  const [selectedKey, setSelectedKey] = useState(null);
  const wasRunning = useRef(false);

  const load = useCallback(async () => {
    try {
      const d = await ApiService.getFourthDownIndex();
      setData(d); setJob(d.job); setError('');
    } catch (e) { setError(e.message); }
  }, []);

  useEffect(() => { load(); }, [load]);                  // eslint-disable-line react-hooks/exhaustive-deps

  // While a build runs, poll the light status endpoint; reload the rows when it finishes.
  useEffect(() => {
    if (!job?.running) {
      if (wasRunning.current) { wasRunning.current = false; load(); }
      return undefined;
    }
    wasRunning.current = true;
    const t = setInterval(async () => {
      try { setJob((await ApiService.getFourthDownIndexStatus()).job); } catch (e) { setError(e.message); }
    }, 2500);
    return () => clearInterval(t);
  }, [job?.running, load]);

  const startBuild = async (rebuild) => {
    try { setJob(await ApiService.refreshFourthDownIndex(2026, rebuild)); setError(''); }
    catch (e) { setError(e.message); }
  };

  const rows = data?.rows || [];
  const teams = useMemo(() => [...new Set(rows.map(r => r.possession))].sort(), [rows]);
  const weeks = useMemo(() => [...new Set(rows.map(r => r.week))].sort((a, b) => a - b), [rows]);

  const shown = useMemo(() => {
    const q = f.q.trim().toLowerCase();
    const minB = f.minBehind === '' ? null : Number(f.minBehind);
    const out = rows.filter(r => {
      if (f.week !== 'all' && String(r.week) !== f.week) return false;
      if (f.team !== 'all' && r.possession !== f.team) return false;
      if (f.coach !== 'all' && r.called_action !== f.coach) return false;
      if (f.engine !== 'all' && r.recommendation !== f.engine) return false;
      if (f.grade === 'ungraded' ? !!r.coach_grade : (f.grade !== 'all' && r.coach_grade !== f.grade)) return false;
      if (minB !== null && !(r.coach_regret >= minB)) return false;
      if (f.differ && !(r.coach_grade === 'acceptable' || r.coach_grade === 'wrong')) return false;
      if (f.flaggedOnly && !flagStore.flagged(r.game_id, r.play_id)) return false;
      if (q && !`${r.desc} ${r.actual} ${r.away_team} ${r.home_team}`.toLowerCase().includes(q)) return false;
      return true;
    });
    const col = COLUMNS.find(c => c.id === sort.id) || COLUMNS[0];
    const sign = sort.dir === 'asc' ? 1 : -1;
    // nulls sort last in either direction; ties keep game order
    return out.sort((a, b) => {
      const va = col.get(a), vb = col.get(b);
      if (va == null && vb == null) return 0;
      if (va == null) return 1;
      if (vb == null) return -1;
      const c = typeof va === 'string' ? va.localeCompare(vb) : va - vb;
      return c !== 0 ? sign * c : (a.week - b.week) || (elapsed(a) - elapsed(b));
    });
  }, [rows, f, sort, flagStore]);

  const selected = shown.find(r => rowKey(r) === selectedKey) || null;
  const toggleSort = (id) => setSort(s => (s.id === id ? { id, dir: s.dir === 'asc' ? 'desc' : 'asc' } : { id, dir: 'desc' }));
  const set = (patch) => setF(prev => ({ ...prev, ...patch }));

  const nWrong = shown.filter(r => r.coach_grade === 'wrong').length;
  const nAcc = shown.filter(r => r.coach_grade === 'acceptable').length;
  const summary = data?.summary;

  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '14px' }}>
      {/* Index status + update controls */}
      <div className="panel" style={{ display: 'flex', flexWrap: 'wrap', gap: '12px', alignItems: 'center', justifyContent: 'space-between' }}>
        <div style={{ fontSize: '13px', color: 'var(--text-secondary)' }}>
          <Table2 size={14} style={{ display: 'inline', marginRight: '6px' }} />
          {summary
            ? <>{summary.plays} fourth downs · {summary.games} games · weeks {summary.weeks.length ? `${Math.min(...summary.weeks)}–${Math.max(...summary.weeks)}` : '—'}
                {summary.built_at && <> · updated {new Date(summary.built_at).toLocaleString()}</>}</>
            : 'Loading…'}
        </div>
        <div style={{ display: 'flex', gap: '8px', alignItems: 'center' }}>
          {job?.running && (
            <span style={{ fontSize: '12px', color: 'var(--accent-cyan)' }}>
              {job.rebuild ? 'Rebuilding' : 'Updating'} {job.done}/{job.total || '…'} {job.game ? `· ${job.game}` : ''}
            </span>
          )}
          <button type="button" className="btn" disabled={!!job?.running} onClick={() => startBuild(false)} title="Fetch games completed since the last update">
            <RefreshCw size={13} style={{ marginRight: '6px', display: 'inline' }} /> Update new games
          </button>
          <button type="button" className="btn" disabled={!!job?.running} onClick={() => startBuild(true)} title="Re-evaluate every game (after an engine change)">
            Rebuild all
          </button>
        </div>
      </div>
      {summary?.stale && (
        <div className="panel" style={{ borderColor: '#f5b301', color: '#f5b301', fontSize: '13px' }}>
          The engine changed since this index was built, so its grades are out of date. Use “Rebuild all” (about 2–4 minutes).
        </div>
      )}
      {(error || job?.error) && <div style={{ color: 'var(--accent-red)', fontSize: '13px' }}>{error || job.error}</div>}
      {summary && summary.games === 0 && !job?.running && (
        <div className="panel" style={{ textAlign: 'center', color: 'var(--text-muted)', padding: '28px' }}>
          Nothing indexed yet. Click “Update new games” to fetch every completed game of the season from ESPN.
        </div>
      )}

      {/* Filters */}
      <div className="panel" style={{ display: 'flex', flexWrap: 'wrap', gap: '10px', alignItems: 'center' }}>
        <select className="form-select" style={SELECT} value={f.week} onChange={e => set({ week: e.target.value })}>
          <option value="all">All weeks</option>
          {weeks.map(w => <option key={w} value={String(w)}>Week {w}</option>)}
        </select>
        <select className="form-select" style={SELECT} value={f.team} onChange={e => set({ team: e.target.value })}>
          <option value="all">All teams (offense)</option>
          {teams.map(t => <option key={t} value={t}>{t}</option>)}
        </select>
        <select className="form-select" style={SELECT} value={f.coach} onChange={e => set({ coach: e.target.value })}>
          <option value="all">Coach did: any</option>
          {['GO', 'PUNT', 'FG'].map(a => <option key={a} value={a}>{actionWord(a)}</option>)}
        </select>
        <select className="form-select" style={SELECT} value={f.engine} onChange={e => set({ engine: e.target.value })}>
          <option value="all">We suggest: any</option>
          {['GO', 'PUNT', 'FG'].map(a => <option key={a} value={a}>{actionWord(a)}</option>)}
        </select>
        <select className="form-select" style={SELECT} value={f.grade} onChange={e => set({ grade: e.target.value })}>
          <option value="all">Our tag: any</option>
          <option value="best">Best</option>
          <option value="toss_up">Toss-up</option>
          <option value="acceptable">Acceptable</option>
          <option value="wrong">Wrong</option>
          <option value="ungraded">Not rated</option>
        </select>
        <input
          className="form-input" type="number" min={0} step={0.5} placeholder="Behind ≥ pts"
          style={{ ...SELECT, width: '110px' }} value={f.minBehind} onChange={e => set({ minBehind: e.target.value })}
        />
        <input
          className="form-input" type="text" placeholder="Search play text…"
          style={{ ...SELECT, width: '160px' }} value={f.q} onChange={e => set({ q: e.target.value })}
        />
        <label style={{ fontSize: '12px', display: 'flex', gap: '5px', alignItems: 'center' }}>
          <input type="checkbox" checked={f.differ} onChange={e => set({ differ: e.target.checked })} /> Coach differed from us
        </label>
        <label style={{ fontSize: '12px', display: 'flex', gap: '5px', alignItems: 'center' }}>
          <input type="checkbox" checked={f.flaggedOnly} onChange={e => set({ flaggedOnly: e.target.checked })} /> Flagged only
        </label>
        <span style={{ marginLeft: 'auto', fontSize: '12px', color: 'var(--text-muted)' }}>
          {shown.length} plays · {nWrong} wrong · {nAcc} acceptable
        </span>
      </div>

      {/* Table + selected card */}
      <div className="fd-browse-grid">
        <div className="panel" style={{ padding: 0, overflow: 'auto', maxHeight: '70vh' }}>
          <table className="tactical-table" style={{ width: '100%', fontSize: '12px' }}>
            <thead style={{ position: 'sticky', top: 0, background: 'var(--bg-secondary)', zIndex: 1 }}>
              <tr>
                {COLUMNS.map(c => (
                  <th key={c.id} onClick={() => toggleSort(c.id)} style={{ cursor: 'pointer', whiteSpace: 'nowrap', userSelect: 'none' }}>
                    {c.label}{sort.id === c.id ? (sort.dir === 'asc' ? ' ▲' : ' ▼') : ''}
                  </th>
                ))}
                <th title="Flagged for review"><Flag size={12} /></th>
              </tr>
            </thead>
            <tbody>
              {shown.slice(0, MAX_ROWS).map(r => {
                const key = rowKey(r);
                const tossUp = r.verdict === 'toss_up';
                const differs = r.called_action && r.recommendation && r.called_action !== r.recommendation && !tossUp;
                return (
                  <tr
                    key={key}
                    onClick={() => setSelectedKey(key)}
                    style={{ cursor: 'pointer', background: key === selectedKey ? 'var(--accent-cyan-bg)' : undefined }}
                  >
                    <td>{r.week}</td>
                    <td style={{ fontWeight: 700 }}>{r.possession}</td>
                    <td style={{ color: 'var(--text-muted)', whiteSpace: 'nowrap' }}>{r.away_team} @ {r.home_team}</td>
                    <td style={{ whiteSpace: 'nowrap' }}>Q{r.qtr} {r.clock} · 4th &amp; {r.ydstogo}, {r.desc.split(' at ')[1]?.split(' |')[0]}</td>
                    <td>{r.score_diff > 0 ? `+${r.score_diff}` : r.score_diff}</td>
                    <td>{r.called_action ? actionWord(r.called_action) : '—'}</td>
                    <td>{tossUp ? r.toss_up_options.map(actionWord).join(' / ') : actionWord(r.recommendation)}</td>
                    <td style={{ whiteSpace: 'nowrap' }}>
                      {r.coach_grade ? <GradeChip grade={r.coach_grade} /> : <span style={{ color: 'var(--text-muted)' }}>—</span>}
                      {differs && <span title="Coach chose differently from our top option" style={{ marginLeft: '6px', color: 'var(--text-muted)' }}>≠</span>}
                    </td>
                    <td>{r.coach_regret == null ? '—' : r.coach_regret > 0 ? `−${r.coach_regret.toFixed(1)}` : '0.0'}</td>
                    <td>{r.margin == null ? '—' : r.margin.toFixed(1)}</td>
                    <td>{flagStore.flagged(r.game_id, r.play_id) && <Flag size={12} fill="currentColor" style={{ color: 'var(--accent-orange)' }} />}</td>
                  </tr>
                );
              })}
              {shown.length === 0 && (
                <tr><td colSpan={COLUMNS.length + 1} style={{ textAlign: 'center', color: 'var(--text-muted)', padding: '24px' }}>No plays match these filters.</td></tr>
              )}
            </tbody>
          </table>
          {shown.length > MAX_ROWS && (
            <div style={{ padding: '10px', fontSize: '12px', color: 'var(--text-muted)', textAlign: 'center' }}>
              Showing the first {MAX_ROWS} of {shown.length}. Narrow the filters or change the sort to see the rest.
            </div>
          )}
        </div>

        <div>
          {selected ? (
            <FourthDownCard
              play={selected}
              flagged={flagStore.flagged(selected.game_id, selected.play_id)}
              onToggleFlag={flagStore.toggle}
              title={`Week ${selected.week} · ${selected.away_team} @ ${selected.home_team}`}
              scoreLine={`${selected.possession} ball · ${selected.away_team} ${selected.away_score} — ${selected.home_team} ${selected.home_score} · Actual: ${selected.actual}`}
            />
          ) : (
            <div className="panel" style={{ textAlign: 'center', padding: '40px', color: 'var(--text-muted)' }}>
              Select a play to see its full breakdown.
            </div>
          )}
        </div>
      </div>
      <div style={{ fontSize: '11px', color: 'var(--text-muted)' }}>
        Behind best = win-probability points the coach&apos;s choice trails our top option. Margin = how far our best option leads the runner-up (small = a toss-up call).
        “≠” marks plays where the coach chose differently from our top option.
      </div>
    </div>
  );
}

export default BrowseFourthDowns;
