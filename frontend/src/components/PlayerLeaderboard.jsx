import { useEffect, useMemo, useState } from 'react';
import { ApiService } from '../api';

// Post Mortem > Players: a season history for any one player (the pros first) and
// a leaderboard of everyone in the downloaded contests, from
// GET /api/postmortem/player and /leaderboard (src/api/player_leaderboard.py).
// Local only: it shows money figures.

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '18px' };
const inputStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: 'var(--text-white)', padding: '5px 8px', fontSize: '0.82rem' };
const mutedText = { color: 'var(--text-muted)', fontSize: '0.78rem' };
const cell = { padding: '5px 8px', textAlign: 'right', fontVariantNumeric: 'tabular-nums', whiteSpace: 'nowrap' };
const textCell = { ...cell, textAlign: 'left' };
const table = { width: '100%', fontSize: '0.8rem', borderCollapse: 'collapse' };
const rowBorder = { borderTop: '1px solid var(--border-glass)' };
const GOOD = 'var(--accent-green, #22c55e)';
const BAD = '#ef4444';
const AMBER = '#f59e0b';
const ACTUAL = '#338ced';
const BAND = '#e76624';
const h3 = { fontSize: '0.95rem', margin: '0 0 8px' };

const pct = (v, digits = 0) => (v == null ? '—' : `${(100 * v).toFixed(digits)}%`);
const money = (v) => (v == null ? '—' : `${v < 0 ? '-' : ''}$${Math.abs(v).toLocaleString(undefined, { maximumFractionDigits: 0 })}`);
const signedPct = (v) => (v == null ? '—' : `${v > 0.005 ? '+' : ''}${Math.round(100 * v) || 0}%`);
const signColor = (v) => (v == null || Math.abs(v) < 0.5 ? 'var(--text-white)' : v > 0 ? GOOD : BAD);
const luckText = (p) => (p == null ? '—' : p >= 0.999 ? '>99.9%' : pct(p));
const readColor = (r) => (!r ? undefined : r.startsWith('Playing well') ? GOOD : r.startsWith('Likely lucky') ? AMBER : r.startsWith('No edge') ? BAD : undefined);
const luckColor = (p) => (p == null ? undefined : p >= 0.95 ? GOOD : p <= 0.2 ? BAD : p >= 0.8 ? AMBER : undefined);

const FEES = [[0, 'All buy-ins'], [5, '$5+'], [20, '$20+'], [100, '$100+'], [500, '$500+']];
const SCORING_HELP = 'How far the average lineup beats the field in points, and how consistent that is week to week (t = standard errors above 50%; about 2 or more is a steady edge). Points are far steadier than prizes.';
const READ_HELP = 'Heuristic combining the two signals: a profit that sits above the random-entry range AND a steady scoring edge reads as playing well; a big profit with no scoring edge reads as likely lucky. A starting point, not a ruling.';
const LUCK_HELP = 'Share of random-entry outcomes this result beat. A random entrant playing the same number of entries in the same contests beats about 50%. '
  + 'High means the result is hard to explain by chance; it does not prove skill, and with hundreds of players some always sit near the top.';

function Stat({ label, value, color, note, title }) {
  return (
    <div style={{ minWidth: '120px' }} title={title}>
      <div style={{ ...mutedText, fontSize: '0.68rem', textTransform: 'uppercase' }}>{label}</div>
      <div style={{ fontSize: '1.25rem', fontWeight: 700, color: color || 'var(--text-white)' }}>{value}</div>
      {note && <div style={{ ...mutedText, fontSize: '0.72rem' }}>{note}</div>}
    </div>
  );
}

/** Round tick values covering lo..hi. */
function ticks(lo, hi, count = 5) {
  const span = hi - lo || 1;
  const raw = span / count;
  const mag = 10 ** Math.floor(Math.log10(raw));
  const step = [1, 2, 2.5, 5, 10].map(m => m * mag).find(s => s >= raw) || raw;
  const out = [];
  for (let v = Math.ceil(lo / step) * step; v <= hi + 1e-9; v += step) out.push(v);
  return out;
}

/** Cumulative net after each week, with the range a random entrant would land in. */
function NetChart({ weeks, band }) {
  if (!band || !band.weeks?.length || !band.p10 || !band.p90) return <div style={mutedText}>No settled contests with a payout table yet.</div>;
  const byWeek = Object.fromEntries(weeks.map(w => [w.week, w.net]));
  const actual = band.weeks.map((_w, i) => band.weeks.slice(0, i + 1).reduce((sum, k) => sum + (byWeek[k] || 0), 0));
  const W = 760, H = 260, L = 64, R = 16, T = 12, B = 30;
  const all = [...actual, ...band.p10, ...band.p90, 0];
  const lo = Math.min(...all), hi = Math.max(...all);
  const pad = (hi - lo) * 0.06 || 1;
  const yTicks = ticks(lo - pad, hi + pad);
  const yMin = Math.min(lo - pad, yTicks[0]), yMax = Math.max(hi + pad, yTicks[yTicks.length - 1]);
  const n = band.weeks.length;
  const x = (i) => L + (n === 1 ? (W - L - R) / 2 : (i * (W - L - R)) / (n - 1));
  const y = (v) => T + ((yMax - v) / (yMax - yMin)) * (H - T - B);
  const line = (vals) => vals.map((v, i) => `${i ? 'L' : 'M'}${x(i).toFixed(1)},${y(v).toFixed(1)}`).join(' ');
  const area = `${line(band.p90)} ${band.p10.map((v, i) => `L${x(n - 1 - i).toFixed(1)},${y(band.p10[n - 1 - i]).toFixed(1)}`).join(' ')} Z`;
  return (
    <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', maxWidth: '900px', height: 'auto' }} role="img"
      aria-label="Cumulative net winnings by week against the range of a random entrant">
      {yTicks.map(v => (
        <g key={v}>
          <line x1={L} x2={W - R} y1={y(v)} y2={y(v)} stroke="rgba(255,255,255,0.08)" />
          <text x={L - 6} y={y(v) + 4} textAnchor="end" fontSize="10" fill="var(--text-muted)">{money(v)}</text>
        </g>
      ))}
      <line x1={L} x2={W - R} y1={y(0)} y2={y(0)} stroke="rgba(255,255,255,0.3)" />
      <path d={area} fill={BAND} opacity="0.2" />
      <path d={line(band.p50)} fill="none" stroke={BAND} strokeWidth="1.5" strokeDasharray="5 4" />
      <path d={line(actual)} fill="none" stroke={ACTUAL} strokeWidth="2.5" />
      {actual.map((v, i) => (
        <g key={band.weeks[i]}>
          <circle cx={x(i)} cy={y(v)} r="3.5" fill={ACTUAL}><title>{`Week ${band.weeks[i]}: ${money(v)} so far`}</title></circle>
          <text x={x(i)} y={H - 10} textAnchor="middle" fontSize="10" fill="var(--text-muted)">{band.weeks[i]}</text>
        </g>
      ))}
      <text x={(L + W - R) / 2} y={H - 0} textAnchor="middle" fontSize="9" fill="var(--text-muted)">Week</text>
    </svg>
  );
}

function History({ data, dropBest, onTrack, known }) {
  const [open, setOpen] = useState(null);
  if (!data) return <div style={mutedText}>Loading this player’s season…</div>;
  if (data.loadError) return <div style={{ color: BAD }}>Could not load: {data.loadError}</div>;
  if (!data.found) return <div style={mutedText}>No entries found for that username in the downloaded contests.</div>;
  const s = data.summary || {};
  const contestsOf = (week) => data.contests.filter(c => c.week === week);
  const badge = known === 'me' ? 'you' : known === 'pro' ? 'tracked' : null;
  return (
    <>
      <div style={{ display: 'flex', alignItems: 'center', gap: '12px', flexWrap: 'wrap', marginBottom: '10px' }}>
        <h3 style={{ ...h3, margin: 0, fontSize: '1.1rem' }}>{data.label}</h3>
        {badge ? <span style={{ ...mutedText, border: '1px solid var(--border-glass)', borderRadius: '10px', padding: '1px 8px' }}>{badge}</span>
          : <button type="button" onClick={() => onTrack(data.label)} style={{ ...inputStyle, cursor: 'pointer' }}>Track this player</button>}
      </div>
      {s.entries == null ? (
        <div style={mutedText}>None of this player’s contests has a saved payout table for these filters, so there is no money to show.</div>
      ) : (
        <>
          <div style={{ display: 'flex', flexWrap: 'wrap', gap: '28px', marginBottom: '14px' }}>
            <Stat label={dropBest ? 'Net (biggest cash ignored)' : 'Net'} value={money(s.net)} color={signColor(s.net)} note={`${money(s.won)} won on ${money(s.spent)}`} />
            <Stat label="ROI" value={signedPct(s.roi)} color={signColor(s.roi)} note={`${s.entries.toLocaleString()} entries`} />
            <Stat label="Weeks in profit" value={`${s.weeks_profit} of ${s.weeks_played}`} />
            <Stat label="Biggest cash" value={money(s.best_cash)} note={s.best_share != null ? `${pct(s.best_share)} of winnings` : null} />
            <Stat label="Net without it" value={money(s.net_without_best)} color={signColor(s.net_without_best)} />
            <Stat label="Beat random entry" value={luckText(s.luck_pct)} color={luckColor(s.luck_pct)} note={s.verdict} title={LUCK_HELP} />
            <Stat label="Scoring edge" value={pct(s.avg_beat)} note={s.beat_t != null ? `t ${s.beat_t.toFixed(1)} across weeks` : 'too few weeks'} title={SCORING_HELP} />
            <Stat label="Read" value={s.read} color={readColor(s.read)} title={READ_HELP} />
            <Stat label="Random entrant’s net" value={money(s.random_net)} title="What the average random-entry draw would have made from these same entries" />
          </div>
          <NetChart weeks={data.weeks} band={data.band} />
          <div style={{ ...mutedText, margin: '4px 0 12px' }}>
            Blue: cumulative net after each week. Orange: where a random entrant playing the same entries would be (middle, and the 10th to 90th percentile).
            Above the band means beyond what chance alone usually gives.
          </div>
        </>
      )}
      <div style={{ overflowX: 'auto' }}>
        <table style={table}>
          <thead>
            <tr style={{ color: 'var(--text-muted)' }}>
              {['Week', 'Contests', 'Entries', 'Spent', 'Won', 'Net', 'ROI', 'Avg beat', 'Top 1%', 'Biggest cash'].map((label, i) => (
                <th key={label} style={i === 0 ? textCell : cell}>{label}</th>
              ))}
            </tr>
          </thead>
          <tbody>
            {data.weeks.map(w => (
              <WeekRows key={w.week} w={w} contests={contestsOf(w.week)} open={open === w.week} onToggle={() => setOpen(open === w.week ? null : w.week)} />
            ))}
          </tbody>
        </table>
      </div>
      <div style={{ ...mutedText, marginTop: '8px' }}>Click a week for its contests. Contests with no saved payout table show entries and finishes but no money.</div>
    </>
  );
}

function WeekRows({ w, contests, open, onToggle }) {
  return (
    <>
      <tr style={{ ...rowBorder, cursor: 'pointer' }} onClick={onToggle} aria-expanded={open}>
        <td style={textCell}>{open ? '▾' : '▸'} Week {w.week}</td>
        <td style={cell}>{w.contests}{w.counted < w.contests ? ` (${w.counted} paid)` : ''}</td>
        <td style={cell}>{w.entries}</td>
        <td style={cell}>{money(w.spent)}</td>
        <td style={cell}>{money(w.won)}</td>
        <td style={{ ...cell, color: signColor(w.net) }}>{money(w.net)}</td>
        <td style={{ ...cell, color: signColor(w.roi == null ? null : w.roi * 100) }}>{signedPct(w.roi)}</td>
        <td style={cell}>{pct(w.avg_beat)}</td>
        <td style={cell}>{w.top1}</td>
        <td style={cell}>{money(w.best_cash)}</td>
      </tr>
      {open && contests.map(c => (
        <tr key={`${c.slate}|${c.stem}`} style={{ background: 'rgba(255,255,255,0.03)', color: c.counted ? undefined : 'var(--text-muted)' }}>
          <td style={{ ...textCell, paddingLeft: '28px', whiteSpace: 'normal' }}>
            {c.name} <span style={mutedText}>${c.fee} · {c.field.toLocaleString()} entries · {c.slate.replace(/^showdown_/, '').replace(/_/g, ' @ ').replace('classic @ ', '')}</span>
          </td>
          <td style={cell}>{c.millionaire ? 'Millionaire' : ''}</td>
          <td style={cell}>{c.entries}</td>
          <td style={cell}>{money(c.spent)}</td>
          <td style={cell}>{c.counted ? money(c.won) : 'no table'}</td>
          <td style={{ ...cell, color: c.counted ? signColor(c.won - c.spent) : undefined }}>{c.counted ? money(c.won - c.spent) : '—'}</td>
          <td style={cell}>{c.counted ? signedPct((c.won - c.spent) / c.spent) : '—'}</td>
          <td style={cell}>{pct(c.avg_beat)}</td>
          <td style={cell}>{c.top1}</td>
          <td style={cell}>best place {c.best_place.toLocaleString()}</td>
        </tr>
      ))}
    </>
  );
}

const COLUMNS = [
  // [server sort key | null, label, tooltip, value]
  ['contests', 'Contests', null, r => r.contests],
  ['entries', 'Entries', null, r => r.entries.toLocaleString()],
  ['spent', 'Spent', null, r => money(r.spent)],
  ['won_counted', 'Won', null, r => money(r.won_counted)],
  ['net', 'Net', null, r => <span style={{ color: signColor(r.net) }}>{money(r.net)}</span>],
  ['roi', 'ROI', null, r => <span style={{ color: signColor(r.roi == null ? null : r.roi * 100) }}>{signedPct(r.roi)}</span>],
  ['weeks_profit', 'Weeks in profit', 'Weeks with a profit, out of weeks played', r => `${r.weeks_profit} of ${r.weeks}`],
  ['avg_beat', 'Scoring edge', SCORING_HELP, r => `${pct(r.avg_beat)}${r.beat_t != null ? ` (t ${r.beat_t.toFixed(1)})` : ''}`],
  ['best_share', 'Biggest cash', 'Biggest single cash, and its share of all winnings', r => `${money(r.best_cash)} (${pct(r.best_share)})`],
  [null, 'Beat random entry', LUCK_HELP, r => <span style={{ color: luckColor(r.luck_pct) }} title={r.verdict}>{luckText(r.luck_pct)}</span>],
  [null, 'Read', READ_HELP, r => <span style={{ color: readColor(r.read) }}>{r.read}</span>],
];

function Leaderboard({ data, filters, setFilters, onPick, picked, onTrack }) {
  if (!data) return <div style={mutedText}>Loading…</div>;
  if (data.loadError) return <div style={{ color: BAD }}>Could not load: {data.loadError}</div>;
  const sort = (key) => key && setFilters({ ...filters, sort: key, desc: filters.sort === key ? !filters.desc : true });
  return (
    <div style={{ overflow: 'auto', maxHeight: '640px' }}>
      <table style={table}>
        <thead>
          <tr style={{ color: 'var(--text-muted)' }}>
            <th style={{ ...cell, position: 'sticky', top: 0, background: '#111827' }}>#</th>
            <th style={{ ...textCell, position: 'sticky', top: 0, background: '#111827' }}>Player</th>
            {COLUMNS.map(([key, label, help]) => (
              <th key={label} title={help || undefined} aria-sort={filters.sort === key ? (filters.desc ? 'descending' : 'ascending') : undefined}
                style={{ ...cell, position: 'sticky', top: 0, background: '#111827', cursor: key ? 'pointer' : 'help' }} onClick={() => sort(key)}>
                {label}{filters.sort === key ? (filters.desc ? ' ▼' : ' ▲') : ''}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {data.rows.map((r, i) => (
            <tr key={r.user} style={{ ...rowBorder, cursor: 'pointer', background: picked === r.user ? 'rgba(255,255,255,0.06)' : undefined }} onClick={() => onPick(r.user)}>
              <td style={cell}>{i + 1}</td>
              <td style={textCell}>
                {r.label}
                {r.who && <span style={{ ...mutedText, marginLeft: '6px' }}>{r.who === 'me' ? 'you' : 'tracked'}</span>}
                {!r.who && (
                  <button type="button" title="Add to the Post Mortem’s people" onClick={e => { e.stopPropagation(); onTrack(r.label); }}
                    style={{ ...inputStyle, marginLeft: '8px', padding: '0 6px', fontSize: '0.7rem', cursor: 'pointer' }}>Track</button>
                )}
              </td>
              {COLUMNS.map(([, label, , value]) => <td key={label} style={cell}>{value(r)}</td>)}
            </tr>
          ))}
        </tbody>
      </table>
      {!data.rows.length && <div style={{ ...mutedText, padding: '10px' }}>Nobody meets these filters. Lower the minimums.</div>}
    </div>
  );
}

const DEFAULTS = {
  format: 'all', minFee: 0, exclude: [], minContests: 5, minSpent: 100, sort: 'net', desc: true, query: '',
  // The leaderboard leaves Millionaire contests out by default (one $1M prize tops the list otherwise);
  // a player's own history shows everything unless asked.
  boardNoMillionaire: true, boardDropBest: false,
};

function Toggle({ checked, onChange, children, title }) {
  return (
    <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }} title={title}>
      <input type="checkbox" checked={checked} onChange={e => onChange(e.target.checked)} />
      {children}
    </label>
  );
}
const MILLIONAIRE_HELP = 'Millionaire, Mini-Millionaire and Mega-Millionaire: one huge top prize can make anyone look like a winner';
const BEST_HELP = 'Remove each player’s single biggest cash from their winnings, whatever the contest';

export default function PlayerLeaderboard({ people, onPeopleChange }) {
  const pros = useMemo(() => people.filter(p => p.kind === 'pro'), [people]);
  const [filters, setFilters] = useState(DEFAULTS);
  const [histOpts, setHistOpts] = useState({ noMillionaire: false, dropBest: false });
  const [user, setUser] = useState(null); // lowercase username shown in the history
  const [search, setSearch] = useState('');
  const [board, setBoard] = useState(null);
  const [history, setHistory] = useState(null);
  const [tick, setTick] = useState(0);
  const [showTypes, setShowTypes] = useState(false);
  const picked = user || pros[0]?.key || null;
  const known = Object.fromEntries(people.filter(p => p.kind !== 'paper').map(p => [p.key, p.kind === 'real' ? 'me' : 'pro']));

  const base = useMemo(() => ({ format: filters.format, min_fee: filters.minFee, exclude: filters.exclude.join(',') }),
    [filters.format, filters.minFee, filters.exclude]);
  const boardParams = { ...base, exclude_millionaire: filters.boardNoMillionaire, drop_best: filters.boardDropBest,
    min_contests: filters.minContests, min_spent: filters.minSpent, sort: filters.sort, desc: filters.desc, q: filters.query, limit: 100 };
  const historyParams = { user: picked, ...base, exclude_millionaire: histOpts.noMillionaire, drop_best: histOpts.dropBest };
  const boardKey = JSON.stringify([boardParams, tick]);
  const historyKey = JSON.stringify([historyParams, tick]);

  useEffect(() => {
    let stale = false;
    ApiService.getPostMortemLeaderboard(boardParams).then(d => { if (!stale) setBoard({ key: boardKey, data: d }); });
    return () => { stale = true; };
  }, [boardKey]); // eslint-disable-line react-hooks/exhaustive-deps

  useEffect(() => {
    if (!picked) return undefined;
    let stale = false;
    ApiService.getPostMortemPlayer(historyParams).then(d => { if (!stale) setHistory({ key: historyKey, data: d }); });
    return () => { stale = true; };
  }, [historyKey]); // eslint-disable-line react-hooks/exhaustive-deps

  // While the standings are being read, ask again every few seconds.
  const scanning = board?.data?.status && (board.data.status.scan.state === 'running' || board.data.status.pending > 0);
  useEffect(() => {
    if (!scanning) return undefined;
    const id = setTimeout(() => setTick(t => t + 1), 4000);
    return () => clearTimeout(id);
  }, [scanning, tick]);

  const track = async (name) => {
    const res = await ApiService.trackPostMortemPlayer(name, true);
    if (!res.loadError) onPeopleChange();
  };
  const set = (patch) => setFilters(f => ({ ...f, ...patch }));
  const data = board?.key === boardKey ? board.data : null;
  const status = (board?.data || {}).status;
  const hist = history?.key === historyKey ? history.data : null;

  return (
    <>
      <section style={{ ...cardStyle, display: 'flex', gap: '14px', alignItems: 'center', flexWrap: 'wrap' }}>
        <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }}>
          <span style={{ color: 'var(--text-muted)' }}>Format</span>
          <select value={filters.format} onChange={e => set({ format: e.target.value })} style={inputStyle}>
            <option value="all">All</option><option value="classic">Classic</option><option value="showdown">Showdown</option>
          </select>
        </label>
        <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }}>
          <span style={{ color: 'var(--text-muted)' }}>Contest buy-in</span>
          <select value={filters.minFee} onChange={e => set({ minFee: Number(e.target.value) })} style={inputStyle}>
            {FEES.map(([fee, name]) => <option key={fee} value={fee}>{name}</option>)}
          </select>
        </label>
        <button type="button" style={{ ...inputStyle, cursor: 'pointer' }} onClick={() => setShowTypes(v => !v)}>
          Contest types{filters.exclude.length ? ` (${filters.exclude.length} left out)` : ''}
        </button>
        <span style={mutedText}>Format, buy-in and contest types apply to the history and the leaderboard.</span>
        {showTypes && data && (
          <div style={{ flexBasis: '100%', display: 'flex', gap: '6px 14px', flexWrap: 'wrap', fontSize: '0.78rem' }}>
            {data.families.map(f => (
              <label key={f.family} style={{ display: 'flex', gap: '4px', alignItems: 'center' }}>
                <input type="checkbox" checked={!filters.exclude.includes(f.family)}
                  onChange={e => set({ exclude: e.target.checked ? filters.exclude.filter(x => x !== f.family) : [...filters.exclude, f.family] })} />
                {f.name} <span style={mutedText}>({f.contests})</span>
              </label>
            ))}
          </div>
        )}
      </section>

      {status && (
        <div style={{ ...mutedText, padding: '0 4px' }}>
          {scanning
            ? `Reading standings files: ${status.scan.done} of ${status.scan.total || status.pending}. The first read takes a few minutes; this refreshes by itself.`
            : status.scan.state === 'error' ? `The scan failed: ${status.scan.error}`
              : `${status.files_with_money} of ${status.files} downloaded contests have a saved payout table and final results; the other ${status.files - status.files_with_money} are left out of every money figure here.`}
        </div>
      )}

      <section style={cardStyle}>
        <div style={{ display: 'flex', gap: '10px', alignItems: 'center', flexWrap: 'wrap', marginBottom: '12px' }}>
          <span style={{ ...mutedText, textTransform: 'uppercase', fontSize: '0.68rem' }}>Season history</span>
          {people.filter(p => p.kind !== 'paper').map(p => (
            <button key={p.key} type="button" onClick={() => setUser(p.key)} aria-pressed={picked === p.key}
              style={{ ...inputStyle, cursor: 'pointer', fontWeight: picked === p.key ? 700 : 400, borderColor: picked === p.key ? 'var(--text-white)' : 'rgba(255,255,255,0.14)' }}>{p.label}</button>
          ))}
          <form onSubmit={e => { e.preventDefault(); if (search.trim()) setUser(search.trim().toLowerCase()); }} style={{ display: 'flex', gap: '6px' }}>
            <input value={search} onChange={e => setSearch(e.target.value)} placeholder="Any username" style={{ ...inputStyle, width: '150px' }} />
            <button type="submit" style={{ ...inputStyle, cursor: 'pointer' }}>Show</button>
          </form>
          <Toggle checked={histOpts.noMillionaire} onChange={v => setHistOpts(o => ({ ...o, noMillionaire: v }))} title={MILLIONAIRE_HELP}>Leave out Millionaire contests</Toggle>
          <Toggle checked={histOpts.dropBest} onChange={v => setHistOpts(o => ({ ...o, dropBest: v }))} title={BEST_HELP}>Ignore biggest cash</Toggle>
        </div>
        {picked ? <History data={hist} dropBest={histOpts.dropBest} onTrack={track} known={known[picked]} />
          : <div style={mutedText}>Pick a player.</div>}
      </section>

      <section style={cardStyle}>
        <div style={{ display: 'flex', gap: '12px', alignItems: 'center', flexWrap: 'wrap', marginBottom: '8px' }}>
          <h3 style={{ ...h3, margin: 0 }}>Leaderboard</h3>
          <Toggle checked={filters.boardNoMillionaire} onChange={v => set({ boardNoMillionaire: v })} title={MILLIONAIRE_HELP}>Leave out Millionaire contests</Toggle>
          <Toggle checked={filters.boardDropBest} onChange={v => set({ boardDropBest: v })} title={BEST_HELP}>Ignore each player’s biggest cash</Toggle>
          <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }}>
            <span style={{ color: 'var(--text-muted)' }}>At least</span>
            <input type="number" min="1" value={filters.minContests} onChange={e => set({ minContests: Math.max(1, Number(e.target.value) || 1) })} style={{ ...inputStyle, width: '56px' }} />
            <span style={{ color: 'var(--text-muted)' }}>contests and $</span>
            <input type="number" min="0" step="50" value={filters.minSpent} onChange={e => set({ minSpent: Math.max(0, Number(e.target.value) || 0) })} style={{ ...inputStyle, width: '76px' }} />
            <span style={{ color: 'var(--text-muted)' }}>entered</span>
          </label>
          <input value={filters.query} onChange={e => set({ query: e.target.value })} placeholder="Find a username" style={{ ...inputStyle, width: '150px' }} />
          {data && <span style={mutedText}>{data.n_players.toLocaleString()} players meet these filters, top {data.rows.length} shown</span>}
        </div>
        <Leaderboard data={data} filters={filters} setFilters={setFilters} onPick={setUser} picked={picked} onTrack={track} />
        <div style={{ ...mutedText, marginTop: '8px' }}>
          Only contests we downloaded count, so a player’s figures are a sample of their play, not their whole season. Click a row for their history, a column to sort.
          “Beat random entry” compares the result with a random entrant in the same contests; with this many players a few always land on top by chance, so read it with “Scoring edge”
          (points, week after week), which luck moves far less than prizes.
        </div>
      </section>
    </>
  );
}
