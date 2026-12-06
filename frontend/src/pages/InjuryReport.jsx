import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { ApiService } from '../api';
import RosterCheckPanel from '../components/RosterCheckPanel';

/**
 * Injury Report -- every player DraftKings tags Q / D / OUT / IR, boiled down to
 * one of four calls from the newest RotoWire blurbs (2026-11-05).
 *
 * Data: GET /api/injury_report -> {report, run}; the Run button POSTs
 * /api/injury_report/refresh (a ~2 minute background job) and this page polls
 * for progress. Rules and design notes: docs/injury_report/README.md.
 * No mock data: if the API fails the page says so and shows nothing.
 *
 * Research aid only. The official team injury reports stay the source of truth
 * (teams are sometimes deliberately vague) -- every row carries its evidence so
 * a call can be checked in seconds. Rows flagged "check" are the ones to read.
 *
 * IR players are Out whatever their news says, so they sit behind their own two
 * chips: "IR" (all of them) and "IR return watch" (could play soon). The return
 * state comes from report rows' ir_watch (src/data_pipeline/ir_return_watch.py).
 *
 * Inputs (props): none.
 */

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '16px' };
const selStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px',
  color: 'var(--text-white)', padding: '5px 8px', fontSize: '0.8rem' };
const th = { padding: '8px 8px', textAlign: 'left', whiteSpace: 'nowrap', fontWeight: 600, fontSize: '0.74rem',
  textTransform: 'uppercase', letterSpacing: '0.04em', color: 'var(--text-muted)', cursor: 'pointer', userSelect: 'none' };
const td = { padding: '7px 8px', verticalAlign: 'top' };

// designation -> label, colour, sort rank. The label is always printed, colour only reinforces it.
const CALLS = {
  OUT:    { label: 'Out',                          color: '#f87171', rank: 0 },
  Q_OUT:  { label: 'Questionable - trending Out',  color: '#fb923c', rank: 1 },
  Q_IN:   { label: 'Questionable - trending In',   color: '#a3e635', rank: 2 },
  REVIEW: { label: 'Needs review',                 color: '#a5b4fc', rank: 3 },
  IN:     { label: 'In',                           color: '#4ade80', rank: 4 },
};
const CALL_ORDER = ['OUT', 'Q_OUT', 'Q_IN', 'REVIEW', 'IN'];

const WATCH_COLORS = { activated: '#4ade80', window: '#fbbf24', eligible: '#a5b4fc', waiting: '#94a3b8', season: '#f87171' };
const isIR = (p) => p.dk_status === 'IR';
/** Could return soon: activated, practising in an open window, or eligible with recent news. */
const onWatch = (p) => isIR(p) && !!p.ir_watch
  && (['activated', 'window'].includes(p.ir_watch.state) || (p.ir_watch.state === 'eligible' && !!p.ir_watch.headline));
const fmtDay = (s) => (s ? new Date(`${s}T12:00:00Z`).toLocaleDateString('en-US', { month: 'short', day: 'numeric', timeZone: 'UTC' }) : '');

/** One line of IR timing: games missed, first eligible week, activation deadline. */
function watchTiming(w) {
  const parts = [];
  if (w.window_deadline) parts.push(`activate by ${fmtDay(w.window_deadline)} or done for season`);
  if (w.games_missed != null) parts.push(`${w.games_missed} game${w.games_missed === 1 ? '' : 's'} missed`);
  if (w.state === 'waiting' && w.eligible_week) parts.push(`first eligible week ${w.eligible_week}`);
  return parts.join(' · ');
}

/** DK's timestamps carry 7 fractional digits, which not every JS engine parses. */
const parseTs = (s) => (s ? new Date(String(s).replace(/(\.\d{3})\d+/, '$1')) : null);
const etFmt = (d, opts) => (d && !Number.isNaN(d.getTime()) ? d.toLocaleString('en-US', { timeZone: 'America/New_York', ...opts }) : '—');
const fmtKick = (s) => etFmt(parseTs(s), { weekday: 'short', hour: 'numeric', minute: '2-digit' });
const fmtBlurb = (s) => etFmt(parseTs(s), { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit' });
const ago = (iso) => {
  const d = parseTs(iso);
  if (!d) return '—';
  const s = Math.max(0, (Date.now() - d.getTime()) / 1000);
  if (s < 90) return `${Math.round(s)}s ago`;
  if (s < 5400) return `${Math.round(s / 60)}m ago`;
  if (s < 172800) return `${Math.round(s / 3600)}h ago`;
  return `${Math.round(s / 86400)}d ago`;
};

/** Slate dropdown order: Main slate, other Classic slates, then Showdowns by matchup. */
const slateRank = (l) => (l.startsWith('Main Slate') ? 0 : l.startsWith('Showdown') ? 2 : 1);

function Badge({ color, children, title }) {
  return (
    <span title={title} style={{ display: 'inline-block', padding: '2px 8px', borderRadius: '999px', fontSize: '0.74rem', fontWeight: 600,
      whiteSpace: 'nowrap', color, border: `1px solid ${color}`, background: 'rgba(0,0,0,0.25)' }}>
      {children}
    </span>
  );
}

export default function InjuryReport() {
  const [data, setData] = useState(null);          // {report, run}
  const [loadError, setLoadError] = useState('');
  const [startError, setStartError] = useState('');
  const [search, setSearch] = useState('');
  const [slate, setSlate] = useState('all');
  const [game, setGame] = useState('all');
  const [callFilter, setCallFilter] = useState('all');
  const [checkOnly, setCheckOnly] = useState(false);
  const [groupBy, setGroupBy] = useState('game');   // none | game | team
  const [sort, setSort] = useState({ key: 'call', dir: 1 });
  const [open, setOpen] = useState(() => new Set());
  const timer = useRef(null);

  const load = useCallback(async () => {
    try {
      const d = await ApiService.getInjuryReport();
      setData(d);
      setLoadError('');
      return d;
    } catch (e) {
      setLoadError(e.message || 'Could not reach the API');
      return null;
    }
  }, []);

  useEffect(() => { load(); }, [load]);

  const running = data?.run?.state === 'running';
  // Poll every 2 s while a run is in progress (including one started in another tab).
  useEffect(() => {
    if (running) {
      timer.current = setInterval(load, 2000);
      return () => clearInterval(timer.current);
    }
    return undefined;
  }, [running, load]);

  const startRun = async () => {
    setStartError('');
    try {
      await ApiService.runInjuryReport();
      await load();
    } catch (e) {
      setStartError(e.message || 'Could not start the run');
    }
  };

  const report = data?.report;
  const run = data?.run || {};
  const players = report?.players || [];

  const slateOptions = useMemo(() => {
    const set = new Set();
    players.forEach((p) => (p.slates || []).forEach((s) => set.add(s)));
    return [...set].sort((a, b) => slateRank(a) - slateRank(b) || a.localeCompare(b));
  }, [players]);

  const gameOptions = useMemo(() => {
    const m = new Map();
    players.forEach((p) => { if (p.game && !m.has(p.game)) m.set(p.game, p.game_start || ''); });
    return [...m.entries()].sort((a, b) => String(a[1]).localeCompare(String(b[1])) || a[0].localeCompare(b[0])).map(([g]) => g);
  }, [players]);

  const irCount = players.filter(isIR).length;
  const watchCount = players.filter(onWatch).length;

  const visible = useMemo(() => {
    const q = search.trim().toLowerCase();
    const rows = players.filter((p) => {
      if (callFilter === 'ir') { if (!isIR(p)) return false; }
      else if (callFilter === 'irwatch') { if (!onWatch(p)) return false; }
      else if (isIR(p) || (callFilter !== 'all' && p.designation !== callFilter)) return false;
      if (slate !== 'all' && !(p.slates || []).includes(slate)) return false;
      if (game !== 'all' && p.game !== game) return false;
      if (checkOnly && !(p.low_confidence || p.designation === 'REVIEW')) return false;
      if (q && !`${p.name} ${p.team} ${p.pos}`.toLowerCase().includes(q)) return false;
      return true;
    });
    const keyFns = {
      // IR rows are all "Out", so within them the call sort is by how close they are to returning
      call: (p) => (CALLS[p.designation]?.rank ?? 9) * 10 + (p.ir_watch?.rank ?? 9),
      team: (p) => p.team || '',
      game: (p) => p.game_start || '',
      pos: (p) => p.pos || '',
      name: (p) => p.name || '',
      tag: (p) => p.dk_status || '',
    };
    const primary = keyFns[sort.key];
    const cmp = (a, b) => {
      const x = primary(a), y = primary(b);
      if (x < y) return -sort.dir;
      if (x > y) return sort.dir;
      // stable tie-breakers: kickoff, then how likely he is to miss, then name
      return String(a.game_start || '').localeCompare(String(b.game_start || ''))
        || (CALLS[a.designation]?.rank ?? 9) - (CALLS[b.designation]?.rank ?? 9)
        || (a.name || '').localeCompare(b.name || '');
    };
    return rows.sort(cmp);
  }, [players, callFilter, slate, game, checkOnly, search, sort]);

  const groups = useMemo(() => {
    if (groupBy === 'none') return [{ key: 'all', title: null, rows: visible }];
    const m = new Map();
    visible.forEach((p) => {
      const k = groupBy === 'game' ? (p.game || 'Unknown game') : (p.team || '?');
      if (!m.has(k)) m.set(k, { key: k, title: k, start: p.game_start, rows: [] });
      m.get(k).rows.push(p);
    });
    const arr = [...m.values()];
    if (groupBy === 'game') arr.sort((a, b) => String(a.start || '').localeCompare(String(b.start || '')) || a.key.localeCompare(b.key));
    else arr.sort((a, b) => a.key.localeCompare(b.key));
    return arr;
  }, [visible, groupBy]);

  const counts = useMemo(() => {
    const c = {};
    players.filter((p) => !isIR(p)).forEach((p) => { c[p.designation] = (c[p.designation] || 0) + 1; });
    return c;
  }, [players]);

  const toggleSort = (key) => setSort((s) => (s.key === key ? { key, dir: -s.dir } : { key, dir: 1 }));
  const arrow = (key) => (sort.key === key ? (sort.dir === 1 ? ' ▲' : ' ▼') : '');
  const toggleOpen = (id) => setOpen((s) => { const n = new Set(s); if (n.has(id)) n.delete(id); else n.add(id); return n; });

  const progressPct = run.total > 0 ? Math.min(100, Math.round((run.done / run.total) * 100)) : 0;
  const stale = report && (Date.now() - (parseTs(report.generated_at)?.getTime() || 0)) > 3 * 3600 * 1000;

  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '14px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'flex-start', gap: '16px', flexWrap: 'wrap' }}>
        <div style={{ maxWidth: '720px' }}>
          <h2 style={{ margin: '0 0 4px 0' }}>Injury Report</h2>
          <div style={{ color: 'var(--text-muted)', fontSize: '0.85rem', lineHeight: 1.5 }}>
            Every player DraftKings tags Q, D, OUT or IR, with the newest RotoWire blurbs read into one call.
            A research starting point -- <b>the official team injury reports are still the source of truth</b>.
            Rows marked <b>check</b> are the ones to read yourself.
          </div>
        </div>
        <div style={{ display: 'flex', flexDirection: 'column', alignItems: 'flex-end', gap: '6px' }}>
          <button onClick={startRun} disabled={running}
            title="Re-scan every live DraftKings slate and re-read the blurbs (about 2 minutes)"
            style={{ background: 'rgba(15,163,177,0.18)', border: '1px solid #0fa3b1', borderRadius: '8px', padding: '8px 16px',
              color: 'var(--text-white)', fontWeight: 600, fontSize: '0.85rem', cursor: running ? 'default' : 'pointer', opacity: running ? 0.7 : 1 }}>
            <span style={{ display: 'inline-block', marginRight: 6, animation: running ? 'spin 0.8s linear infinite' : 'none' }}>🔄</span>
            {running ? 'Running...' : 'Run injury report'}
          </button>
          <div style={{ fontSize: '0.75rem', color: stale ? '#fbbf24' : 'var(--text-muted)' }}>
            {report ? <>Last run {ago(report.generated_at)}{stale ? ' -- stale, run again before lock' : ''} · {report.players.length} players</> : 'No report yet'}
          </div>
        </div>
      </div>

      {running && (
        <div style={cardStyle} role="status" aria-live="polite">
          <div style={{ fontSize: '0.85rem', marginBottom: '8px' }}>
            {run.phase === 'news' ? `Reading blurbs: ${run.done} of ${run.total} players`
              : run.phase === 'applying' ? 'Updating rosters from the report and resimming games whose lineups changed...'
              : 'Finding tagged players on every live slate...'}
          </div>
          <div style={{ height: '8px', background: 'rgba(255,255,255,0.08)', borderRadius: '4px', overflow: 'hidden' }}>
            <div style={{ width: `${run.phase === 'news' ? progressPct : run.phase === 'applying' ? 100 : 5}%`, height: '100%', background: '#0fa3b1', transition: 'width 0.4s' }} />
          </div>
        </div>
      )}
      {data?.apply && !running && (
        <div style={{ ...cardStyle, fontSize: '0.85rem', lineHeight: 1.6 }} data-testid="apply-panel">
          <b>Applied to the sims</b>
          <span style={{ color: 'var(--text-muted)' }}> · week {data.apply.week ?? '?'} · {ago(new Date(data.apply.at * 1000).toISOString())}</span>
          {data.apply.error && <div style={{ color: '#fca5a5' }}>Failed: {data.apply.error}</div>}
          {!data.apply.error && (data.apply.games || []).length === 0 && (
            <div style={{ color: 'var(--text-muted)' }}>No game's lineup changed, so nothing was resimmed.</div>
          )}
          {(data.apply.games || []).map((g) => (
            <div key={g.game}>
              <b>{g.game.replace('@', ' @ ')}</b>
              {g.added.length > 0 && <> -- now out: {g.added.join(', ')}</>}
              {g.removed.length > 0 && <> -- back in: {g.removed.join(', ')}</>}
              {' '}
              <span style={{ color: g.error ? '#fca5a5' : g.resimmed ? '#4ade80' : 'var(--text-muted)' }}>
                {g.error ? `resim failed (${g.error})` : g.resimmed ? '→ resimmed' : g.material ? '→ not resimmed' : '→ minor change, not resimmed'}
              </span>
            </div>
          ))}
          {(data.apply.conflicts || []).map((c, i) => (
            <div key={`c${i}`} style={{ color: '#fbbf24' }}>Conflict: {c[0]} {c[1]} -- {c[2]}</div>
          ))}
          {(data.apply.unmatched || []).length > 0 && (
            <div style={{ color: '#fbbf24' }}>Not in the roster sheets (handle by hand): {data.apply.unmatched.map((u) => `${u[1]} (${u[0]})`).join(', ')}</div>
          )}
        </div>
      )}
      {data?.apply?.ir && !running && (data.apply.ir.newly_held.length > 0 || data.apply.ir.possible_returns.length > 0) && (
        <div style={{ ...cardStyle, fontSize: '0.84rem', lineHeight: 1.6 }}>
          <b>IR tracker</b>
          {data.apply.ir.newly_held.length > 0 && <div>Newly held out (DK IR): {data.apply.ir.newly_held.join(', ')}</div>}
          {data.apply.ir.possible_returns.length > 0 && (
            <div style={{ color: '#fbbf24' }}>
              DK no longer tags these IR. Still held until you release them (scripts/roster_management/ir_tracker.py release):{' '}
              {data.apply.ir.possible_returns.map((p) => `${p.name} (${p.team})`).join(', ')}
            </div>
          )}
        </div>
      )}
      {report && !running && <RosterCheckPanel refreshKey={`${report.generated_at}|${data?.apply?.at}`} />}
      {(startError || loadError) && (
        <div style={{ ...cardStyle, borderColor: '#f87171', color: '#fca5a5', fontSize: '0.85rem' }}>
          {startError || `Could not load the report: ${loadError}`}
        </div>
      )}
      {run.state === 'error' && (
        <div style={{ ...cardStyle, borderColor: '#f87171', color: '#fca5a5', fontSize: '0.85rem' }}>
          The last run failed{run.error ? `: ${run.error}` : ''}. {report ? 'The report below is the previous good one -- nothing was overwritten.' : ''}
        </div>
      )}
      {report?.errors?.length > 0 && !running && (
        <details style={{ ...cardStyle, fontSize: '0.8rem', color: 'var(--text-muted)' }}>
          <summary style={{ cursor: 'pointer' }}>{report.errors.length} problem{report.errors.length === 1 ? '' : 's'} during the last run (some slates or players may be missing)</summary>
          <ul style={{ margin: '8px 0 0 18px' }}>{report.errors.map((e, i) => <li key={i}>{e}</li>)}</ul>
        </details>
      )}

      {!report && !running && !loadError && (
        <div style={{ ...cardStyle, textAlign: 'center', padding: '40px', color: 'var(--text-muted)' }}>
          No injury report has been run yet. Press <b>Run injury report</b> -- it takes about 2 minutes.
        </div>
      )}

      {report && (
        <>
          {/* call counts double as filters */}
          <div style={{ display: 'flex', gap: '8px', flexWrap: 'wrap', alignItems: 'center' }}>
            <button onClick={() => setCallFilter('all')} aria-pressed={callFilter === 'all'}
              style={{ ...selStyle, cursor: 'pointer', borderColor: callFilter === 'all' ? '#0fa3b1' : 'rgba(255,255,255,0.14)' }}>
              All ({Object.values(counts).reduce((a, b) => a + b, 0)})
            </button>
            {CALL_ORDER.map((k) => (
              <button key={k} onClick={() => setCallFilter(callFilter === k ? 'all' : k)} aria-pressed={callFilter === k}
                style={{ ...selStyle, cursor: 'pointer', color: CALLS[k].color, borderColor: callFilter === k ? CALLS[k].color : 'rgba(255,255,255,0.14)' }}>
                {CALLS[k].label} ({counts[k] || 0})
              </button>
            ))}
            {[['ir', 'IR', irCount, '#f87171', 'Every player DraftKings lists on IR'],
              ['irwatch', 'IR return watch', watchCount, '#fbbf24', 'IR players who are activated, practising, or eligible with recent news']]
              .map(([key, label, n, color, title]) => (
                <button key={key} onClick={() => setCallFilter(callFilter === key ? 'all' : key)} aria-pressed={callFilter === key} title={title}
                  style={{ ...selStyle, cursor: 'pointer', color, borderColor: callFilter === key ? color : 'rgba(255,255,255,0.14)' }}>
                  {label} ({n})
                </button>
              ))}
          </div>

          <div style={{ ...cardStyle, display: 'flex', gap: '12px', flexWrap: 'wrap', alignItems: 'center', padding: '10px 14px' }}>
            <input value={search} onChange={(e) => setSearch(e.target.value)} placeholder="Search player / team / pos"
              aria-label="Search players" style={{ ...selStyle, width: '200px' }} />
            <label style={{ fontSize: '0.78rem', color: 'var(--text-muted)' }}>Slate{' '}
              <select value={slate} onChange={(e) => setSlate(e.target.value)} style={selStyle}>
                <option value="all">All slates</option>
                {slateOptions.map((s) => <option key={s} value={s}>{s}</option>)}
              </select>
            </label>
            <label style={{ fontSize: '0.78rem', color: 'var(--text-muted)' }}>Game{' '}
              <select value={game} onChange={(e) => setGame(e.target.value)} style={selStyle}>
                <option value="all">All games</option>
                {gameOptions.map((g) => <option key={g} value={g}>{g}</option>)}
              </select>
            </label>
            <label style={{ fontSize: '0.78rem', color: 'var(--text-muted)' }}>Group by{' '}
              <select value={groupBy} onChange={(e) => setGroupBy(e.target.value)} style={selStyle}>
                <option value="game">Game</option>
                <option value="team">Team</option>
                <option value="none">None</option>
              </select>
            </label>
            <label style={{ fontSize: '0.78rem', color: 'var(--text-muted)', display: 'flex', alignItems: 'center', gap: '5px', cursor: 'pointer' }}>
              <input type="checkbox" checked={checkOnly} onChange={(e) => setCheckOnly(e.target.checked)} />
              Only rows to check
            </label>
            <span style={{ marginLeft: 'auto', fontSize: '0.78rem', color: 'var(--text-muted)' }}>{visible.length} shown</span>
          </div>

          <div style={{ ...cardStyle, padding: 0, overflowX: 'auto' }}>
            <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.84rem' }}>
              <thead>
                <tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
                  <th style={th} onClick={() => toggleSort('team')}>Team{arrow('team')}</th>
                  <th style={th} onClick={() => toggleSort('pos')}>Pos{arrow('pos')}</th>
                  <th style={th} onClick={() => toggleSort('name')}>Player{arrow('name')}</th>
                  <th style={th} onClick={() => toggleSort('tag')} title="DraftKings' own injury badge">DK tag{arrow('tag')}</th>
                  <th style={th} onClick={() => toggleSort('call')}>Call{arrow('call')}</th>
                  <th style={{ ...th, cursor: 'default' }}>What the blurbs say</th>
                  <th style={th} onClick={() => toggleSort('game')}>Game{arrow('game')}</th>
                  <th style={{ ...th, cursor: 'default' }}>Check</th>
                </tr>
              </thead>
              <tbody>
                {visible.length === 0 && (
                  <tr><td colSpan={8} style={{ ...td, textAlign: 'center', color: 'var(--text-muted)', padding: '28px' }}>
                    No players match these filters.{!callFilter.startsWith('ir') && irCount > 0 ? ` (IR players are under the IR chip.)` : ''}
                  </td></tr>
                )}
                {groups.map((g) => (
                  <GroupRows key={g.key} group={g} open={open} toggleOpen={toggleOpen} />
                ))}
              </tbody>
            </table>
          </div>
        </>
      )}
    </div>
  );
}

/** One group header (optional) plus its player rows and their expandable evidence. */
function GroupRows({ group, open, toggleOpen }) {
  return (
    <>
      {group.title && (
        <tr>
          <td colSpan={8} style={{ padding: '10px 8px 6px', fontWeight: 700, background: 'rgba(255,255,255,0.03)',
            borderTop: '1px solid var(--border-glass)' }}>
            {group.title}
            {group.start && <span style={{ fontWeight: 400, color: 'var(--text-muted)', marginLeft: 10, fontSize: '0.78rem' }}>{fmtKick(group.start)} ET</span>}
            <span style={{ fontWeight: 400, color: 'var(--text-muted)', marginLeft: 10, fontSize: '0.78rem' }}>{group.rows.length} player{group.rows.length === 1 ? '' : 's'}</span>
          </td>
        </tr>
      )}
      {group.rows.map((p) => {
        const call = CALLS[p.designation] || CALLS.REVIEW;
        const isOpen = open.has(p.player_dk_id);
        const nFlags = (p.flags || []).length;
        return (
          <PlayerRow key={p.player_dk_id} p={p} call={call} isOpen={isOpen} nFlags={nFlags} onToggle={() => toggleOpen(p.player_dk_id)} />
        );
      })}
    </>
  );
}

function PlayerRow({ p, call, isOpen, nFlags, onToggle }) {
  return (
    <>
      <tr onClick={onToggle} style={{ borderTop: '1px solid rgba(255,255,255,0.05)', cursor: 'pointer', background: isOpen ? 'rgba(255,255,255,0.03)' : 'transparent' }}>
        <td style={td}>{p.team}</td>
        <td style={td}>{p.pos}</td>
        <td style={{ ...td, fontWeight: 600 }}>
          <span aria-hidden="true" style={{ color: 'var(--text-muted)', marginRight: 6 }}>{isOpen ? '▾' : '▸'}</span>
          {p.name}
        </td>
        <td style={td}><Badge color={p.dk_status === 'IR' || p.dk_status === 'OUT' ? '#f87171' : '#fbbf24'}>{p.dk_status}</Badge></td>
        <td style={td}>
          <Badge color={call.color}>{call.label}</Badge>
          {p.ir_watch && <div style={{ marginTop: 4 }}><Badge color={WATCH_COLORS[p.ir_watch.state]}>{p.ir_watch.label}</Badge></div>}
        </td>
        <td style={{ ...td, color: 'var(--text-muted)', minWidth: '260px' }}>
          {p.ir_watch ? (
            <>
              <div style={{ color: 'var(--text-white)' }}>{watchTiming(p.ir_watch) || p.summary}</div>
              {p.ir_watch.headline && <div style={{ fontSize: '0.78rem' }}>{fmtDay(p.ir_watch.headline_date)}: {p.ir_watch.headline}</div>}
            </>
          ) : (p.summary || '—')}
        </td>
        <td style={{ ...td, whiteSpace: 'nowrap' }}>{p.game || '—'}<div style={{ fontSize: '0.72rem', color: 'var(--text-muted)' }}>{fmtKick(p.game_start)}</div></td>
        <td style={td}>
          {nFlags > 0
            ? <span title={p.flags.join('\n')} style={{ color: '#fbbf24', whiteSpace: 'nowrap' }}>⚑ {nFlags === 1 ? 'check' : `check (${nFlags})`}</span>
            : <span style={{ color: 'var(--text-muted)' }}>—</span>}
        </td>
      </tr>
      {isOpen && (
        <tr style={{ background: 'rgba(255,255,255,0.02)' }}>
          <td colSpan={8} style={{ padding: '10px 16px 16px 34px' }}>
            {nFlags > 0 && (
              <ul style={{ margin: '0 0 10px 0', paddingLeft: '18px', color: '#fbbf24', fontSize: '0.8rem' }}>
                {p.flags.map((f, i) => <li key={i}>{f}</li>)}
              </ul>
            )}
            <div style={{ fontSize: '0.75rem', color: 'var(--text-muted)', marginBottom: '8px' }}>
              On: {(p.slates || []).join(' · ') || '—'}
            </div>
            {(p.blurbs || []).length === 0 && (
              <div style={{ color: 'var(--text-muted)', fontSize: '0.82rem' }}>
                {p.dk_status === 'IR' ? 'On IR per DraftKings with no recent news, so no blurbs were fetched.' : 'No blurbs were fetched for this player.'}
              </div>
            )}
            {(p.blurbs || []).map((b, i) => (
              <div key={i} style={{ marginBottom: '10px', paddingBottom: '8px', borderBottom: '1px solid rgba(255,255,255,0.05)', maxWidth: '980px' }}>
                <div style={{ fontSize: '0.72rem', color: 'var(--text-muted)' }}>
                  {fmtBlurb(b.date)} ET{p.evidence && p.evidence.date === b.date ? ' · the blurb this call is based on' : ''}
                </div>
                <div style={{ fontWeight: 600, fontSize: '0.84rem' }}>{b.headline}</div>
                {b.detail && <div style={{ fontSize: '0.78rem', color: 'var(--text-muted)', lineHeight: 1.45 }}>{b.detail}</div>}
              </div>
            ))}
          </td>
        </tr>
      )}
    </>
  );
}
