import { useEffect, useState } from 'react';
import { ApiService } from '../api';
import BankrollCharts from '../components/BankrollCharts';
import BankrollContests from '../components/BankrollContests';

// ─── Shared visual language (matches Optimizer.jsx / SimReplays.jsx) ──
const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '18px' };
const buttonStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: 'var(--text-white)', padding: '6px 12px', fontSize: '0.82rem', cursor: 'pointer' };
const activeButton = { ...buttonStyle, background: 'rgba(59,130,246,0.25)', border: '1px solid rgba(59,130,246,0.7)' };
const mutedText = { color: 'var(--text-muted)', fontSize: '0.78rem' };
const cell = { padding: '6px 8px', textAlign: 'right', fontVariantNumeric: 'tabular-nums', whiteSpace: 'nowrap' };
const firstCell = { ...cell, textAlign: 'left' };
const pnlColor = (v) => (v == null || v === 0 ? 'var(--text-white)' : v > 0 ? 'var(--accent-green, #22c55e)' : '#ef4444');

function money(v, signed = false) {
  if (v == null) return '—';
  const sign = v < -0.004 ? '-' : signed && v > 0.004 ? '+' : '';
  return `${sign}$${Math.abs(v).toLocaleString(undefined, { minimumFractionDigits: 2, maximumFractionDigits: 2 })}`;
}
const roi = (v) => (v == null ? '—' : `${v > 0 ? '+' : ''}${v.toFixed(1)}%`);
// Two decimals: top 0.1% rates live well under 1%.
const rate = (v) => (v == null ? '—' : `${v.toFixed(2)}%`);
const pts = (a, b) => (a == null || b == null ? '—' : `${a - b > 0 ? '+' : ''}${(a - b).toFixed(2)} pts`);

const FORMATS = [
  { id: 'all', label: 'All' },
  { id: 'classic', label: 'Classic' },
  { id: 'showdown', label: 'Showdown' },
  { id: 'battle_royale', label: 'Battle Royale' },
];

/**
 * Add up the backend's (week, format) buckets and turn the sums into the figures
 * shown on screen. Input: bucket list. Output: totals plus rates (null when there
 * is nothing to divide by). Expected figures cover entries with an expectation.
 */
function summarize(buckets) {
  const t = {};
  const keys = ['n', 'cost', 'n_graded', 'cost_graded', 'winnings', 'n_cash', 'n_top1', 'n_top01',
    'n_exp', 'exp_cost', 'exp_return', 'exp_cash', 'exp_top1', 'exp_top01'];
  keys.forEach(k => { t[k] = buckets.reduce((sum, b) => sum + b[k], 0); });
  const pct = (a, b) => (b ? (100 * a) / b : null);
  return {
    ...t,
    netPnl: t.winnings - t.cost_graded,
    roiPct: pct(t.winnings - t.cost_graded, t.cost_graded),
    cashRate: pct(t.n_cash, t.n_graded),
    top1Rate: pct(t.n_top1, t.n_graded),
    top01Rate: pct(t.n_top01, t.n_graded),
    expPnl: t.n_exp ? t.exp_return - t.exp_cost : null,
    expRoiPct: pct(t.exp_return - t.exp_cost, t.exp_cost),
    expTop1Rate: pct(t.exp_top1, t.n_exp),
    expTop01Rate: pct(t.exp_top01, t.n_exp),
  };
}

const weeksOf = (buckets) => [...new Set(buckets.map(b => b.week))].sort((a, b) => a - b);

/**
 * How much of the bankroll each week put into entries, measured against what it
 * stood at going into that week. Input: all buckets, starting bankroll.
 * Output: {week: {cost, bankroll, share (percent, null if the bankroll was 0)}}.
 */
function atRisk(buckets, starting) {
  const out = {};
  let bankroll = starting;
  weeksOf(buckets).forEach(week => {
    const w = summarize(buckets.filter(b => b.week === week));
    out[week] = { cost: w.cost, bankroll, share: bankroll > 0 ? (100 * w.cost) / bankroll : null };
    bankroll += w.winnings - w.cost;
  });
  return out;
}

function Tile({ label, value, sub, color }) {
  return (
    <div style={{ minWidth: 0 }}>
      <div style={{ ...mutedText, fontSize: '0.7rem', textTransform: 'uppercase', letterSpacing: '0.04em' }}>{label}</div>
      <div style={{ fontSize: '1.35rem', fontWeight: 600, color: color || 'var(--text-white)', marginTop: '2px' }}>{value}</div>
      {sub && <div style={{ ...mutedText, fontSize: '0.7rem' }}>{sub}</div>}
    </div>
  );
}

/** Starting bankroll tile; click the number to edit it. */
function StartingTile({ value, onSave }) {
  const [editing, setEditing] = useState(false);
  const commit = (text) => {
    setEditing(false);
    const n = parseFloat(text);
    if (Number.isFinite(n) && n >= 0 && n !== value) onSave(n);
  };
  return (
    <Tile label="Starting bankroll" value={editing ? (
      <input autoFocus defaultValue={value} aria-label="Starting bankroll"
        onBlur={e => commit(e.target.value)}
        onKeyDown={e => { if (e.key === 'Enter') e.target.blur(); if (e.key === 'Escape') setEditing(false); }}
        style={{ ...buttonStyle, width: '110px', cursor: 'text' }} />
    ) : (
      <button type="button" title="Click to edit" onClick={() => setEditing(true)}
        style={{ background: 'none', border: 'none', padding: 0, font: 'inherit', color: 'inherit', cursor: 'pointer', textDecoration: 'underline dotted' }}>
        {money(value)}
      </button>
    )} />
  );
}

/** The summary card: bankroll, results to date and one row per week. */
function AccountCard({ title, account, onOpen, onSaveStarting }) {
  const s = summarize(account.buckets);
  const of = (n) => (s.n_graded ? `${n} of ${s.n_graded}` : null);
  const open = s.cost - s.cost_graded;
  const risk = atRisk(account.buckets, account.starting_bankroll);
  const latest = weeksOf(account.buckets).at(-1);
  return (
    <div style={cardStyle}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', gap: '10px', marginBottom: '14px' }}>
        <h2 style={{ fontSize: '1.05rem', margin: 0 }}>{title}</h2>
        <button onClick={onOpen} style={buttonStyle}>View details →</button>
      </div>
      <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fit, minmax(130px, 1fr))', gap: '16px' }}>
        <StartingTile value={account.starting_bankroll} onSave={onSaveStarting} />
        <Tile label="Current bankroll" value={money(account.starting_bankroll + s.winnings - s.cost)} />
        <Tile label="Net P&L" value={money(s.netPnl, true)} color={pnlColor(s.netPnl)}
          sub={open > 0.004 ? `${money(open)} still open` : null} />
        <Tile label="ROI" value={roi(s.roiPct)} color={pnlColor(s.roiPct)} />
        <Tile label="Cash rate" value={rate(s.cashRate)} sub={of(s.n_cash)} />
        <Tile label="Top 1% rate" value={rate(s.top1Rate)} sub={of(s.n_top1)} />
        <Tile label="Top 0.1% rate" value={rate(s.top01Rate)} sub={of(s.n_top01)} />
        {latest != null && (
          <Tile label={`At risk, week ${latest}`} value={risk[latest].share == null ? '—' : `${risk[latest].share.toFixed(0)}%`}
            sub={`${money(risk[latest].cost)} entered on ${money(risk[latest].bankroll)}`} />
        )}
      </div>
      <div style={{ overflowX: 'auto', marginTop: '16px' }}>
        <table style={{ width: '100%', fontSize: '0.8rem', borderCollapse: 'collapse' }}>
          <thead>
            <tr style={{ color: 'var(--text-muted)' }}>
              <th style={firstCell}>Week</th>
              {['Lineups', 'Cost', 'Of bankroll', 'Winnings', 'Top 1%', 'Top 0.1%'].map(h => <th key={h} style={cell}>{h}</th>)}
            </tr>
          </thead>
          <tbody>
            {weeksOf(account.buckets).map(week => {
              const w = summarize(account.buckets.filter(b => b.week === week));
              return (
                <tr key={week} style={{ borderTop: '1px solid var(--border-glass)' }}>
                  <td style={firstCell}>{week}</td>
                  <td style={cell}>{w.n}</td>
                  <td style={cell}>{money(w.cost)}</td>
                  <td style={cell}>{risk[week].share == null ? '—' : `${risk[week].share.toFixed(0)}%`}</td>
                  <td style={cell}>{money(w.winnings)}</td>
                  <td style={cell} title={`${w.n_top1} of ${w.n_graded}`}>{rate(w.top1Rate)}</td>
                  <td style={cell} title={`${w.n_top01} of ${w.n_graded}`}>{rate(w.top01Rate)}</td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>
    </div>
  );
}

/** Expected vs actual for the current selection. Input: a summarize() result. */
function ExpectedVsActual({ s }) {
  const count = (n, digits) => `${n.toFixed(digits)} lineups`;
  const rows = [
    {
      label: 'Net P&L',
      expected: money(s.expPnl, true), actual: money(s.netPnl, true),
      diff: s.expPnl == null ? '—' : money(s.netPnl - s.expPnl, true),
      color: pnlColor(s.netPnl),
    },
    {
      label: 'ROI',
      expected: roi(s.expRoiPct), actual: roi(s.roiPct), diff: pts(s.roiPct, s.expRoiPct),
      color: pnlColor(s.roiPct),
    },
    {
      label: 'Top 1%',
      expected: rate(s.expTop1Rate), expectedSub: count(s.exp_top1, 2),
      actual: rate(s.top1Rate), actualSub: count(s.n_top1, 0), diff: pts(s.top1Rate, s.expTop1Rate),
    },
    {
      label: 'Top 0.1%',
      expected: rate(s.expTop01Rate), expectedSub: count(s.exp_top01, 2),
      actual: rate(s.top01Rate), actualSub: count(s.n_top01, 0), diff: pts(s.top01Rate, s.expTop01Rate),
    },
  ];
  const value = { ...cell, fontSize: '1.15rem', fontWeight: 600 };
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={{ width: '100%', maxWidth: '640px', borderCollapse: 'collapse' }}>
        <thead>
          <tr style={{ ...mutedText, textTransform: 'uppercase' }}>
            <th style={firstCell} aria-label="Measure" />
            <th style={cell}>Expected</th>
            <th style={cell}>Actual</th>
            <th style={cell}>Difference</th>
          </tr>
        </thead>
        <tbody>
          {rows.map(r => (
            <tr key={r.label} style={{ borderTop: '1px solid var(--border-glass)', verticalAlign: 'top' }}>
              <th scope="row" style={{ ...firstCell, fontSize: '0.85rem' }}>{r.label}</th>
              <td style={value}>{r.expected}{r.expectedSub && <div style={mutedText}>{r.expectedSub}</div>}</td>
              <td style={{ ...value, color: r.color || 'var(--text-white)' }}>{r.actual}{r.actualSub && <div style={mutedText}>{r.actualSub}</div>}</td>
              <td style={{ ...cell, fontSize: '0.85rem' }}>{r.diff}</td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/**
 * One row per week; clicking rows picks which weeks the figures above cover.
 * Nothing picked = full history. Shift-click picks every week back to the last
 * one clicked.
 */
function WeekPicker({ buckets, picked, onPick }) {
  const [anchor, setAnchor] = useState(null);
  const weeks = weeksOf(buckets);
  const click = (week, shift) => {
    const next = new Set(picked);
    if (shift && anchor != null) {
      weeks.filter(w => w >= Math.min(anchor, week) && w <= Math.max(anchor, week)).forEach(w => next.add(w));
    } else if (next.has(week)) {
      next.delete(week);
    } else {
      next.add(week);
    }
    setAnchor(week);
    onPick(next);
  };
  const headers = ['Lineups', 'Cost', 'Winnings', 'Net P&L', 'Exp. ROI', 'ROI', 'Exp. top 1%', 'Top 1%', 'Exp. top 0.1%', 'Top 0.1%'];
  return (
    <div>
      <div style={{ display: 'flex', alignItems: 'center', gap: '10px', marginBottom: '8px', flexWrap: 'wrap' }}>
        <span style={mutedText}>
          {picked.size ? `Showing week${picked.size > 1 ? 's' : ''} ${[...picked].sort((a, b) => a - b).join(', ')}.` : 'Showing full history.'}
          {' '}Click a week to see its contests; shift-click for a range.
        </span>
        {picked.size > 0 && <button onClick={() => onPick(new Set())} style={buttonStyle}>Show full history</button>}
      </div>
      <div style={{ overflowX: 'auto' }}>
        <table style={{ width: '100%', fontSize: '0.8rem', borderCollapse: 'collapse' }}>
          <thead>
            <tr style={{ color: 'var(--text-muted)' }}>
              <th style={firstCell}>Week</th>
              {headers.map(h => <th key={h} style={cell}>{h}</th>)}
            </tr>
          </thead>
          <tbody>
            {weeks.map(week => {
              const w = summarize(buckets.filter(b => b.week === week));
              const on = picked.has(week);
              return (
                <tr key={week} onClick={e => click(week, e.shiftKey)}
                  style={{ borderTop: '1px solid var(--border-glass)', cursor: 'pointer', userSelect: 'none', background: on ? 'rgba(59,130,246,0.18)' : 'transparent' }}>
                  <td style={firstCell}>
                    <button type="button" aria-pressed={on} style={on ? activeButton : buttonStyle}>Week {week}</button>
                  </td>
                  <td style={cell}>{w.n}</td>
                  <td style={cell}>{money(w.cost)}</td>
                  <td style={cell}>{money(w.winnings)}</td>
                  <td style={{ ...cell, color: pnlColor(w.netPnl) }}>{money(w.netPnl, true)}</td>
                  <td style={cell}>{roi(w.expRoiPct)}</td>
                  <td style={{ ...cell, color: pnlColor(w.roiPct) }}>{roi(w.roiPct)}</td>
                  <td style={cell}>{rate(w.expTop1Rate)}</td>
                  <td style={cell}>{rate(w.top1Rate)}</td>
                  <td style={cell}>{rate(w.expTop01Rate)}</td>
                  <td style={cell}>{rate(w.top01Rate)}</td>
                </tr>
              );
            })}
          </tbody>
        </table>
      </div>
    </div>
  );
}

function AccountDetail({ title, account, onBack }) {
  const [format, setFormat] = useState('all');
  const [picked, setPicked] = useState(() => new Set());
  const [view, setView] = useState('charts');
  // Picking a week is a request to see its contests; clearing goes back.
  const pick = (next) => { setPicked(next); setView(next.size ? 'contests' : 'charts'); };
  const inFormat = account.buckets.filter(b => format === 'all' || b.format === format);
  const selected = inFormat.filter(b => !picked.size || picked.has(b.week));
  const s = summarize(selected);
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '16px' }}>
      <div style={{ display: 'flex', alignItems: 'center', gap: '12px', flexWrap: 'wrap' }}>
        <button onClick={onBack} style={buttonStyle}>← Back</button>
        <h1 style={{ fontSize: '1.2rem', margin: 0 }}>{title}</h1>
        <div role="group" aria-label="Contest format" style={{ display: 'flex', gap: '6px', flexWrap: 'wrap' }}>
          {FORMATS.map(f => (
            <button key={f.id} onClick={() => setFormat(f.id)} aria-pressed={format === f.id}
              style={format === f.id ? activeButton : buttonStyle}>{f.label}</button>
          ))}
        </div>
      </div>

      {!inFormat.length ? (
        <>
          <section style={cardStyle}>
            <div style={mutedText}>
              {format === 'battle_royale' && account.notes.battle_royale
                ? `${account.notes.battle_royale} Battle Royale entries are not graded yet, so there are no results or expected figures; the lineups are below.`
                : 'No entries yet.'}
            </div>
          </section>
          {format === 'battle_royale' && <BankrollContests weeks={account.notes.battle_royale_weeks} format={format} />}
        </>
      ) : (
        <>
          <section style={cardStyle}>
            <div style={{ ...mutedText, marginBottom: '10px' }}>
              {s.n} lineups · {money(s.cost)} entered · {money(s.winnings)} won
              {s.n_exp < s.n_graded && ` · expected figures cover only ${s.n_exp} of ${s.n_graded} lineups`}
            </div>
            <ExpectedVsActual s={s} />
            <div style={{ ...mutedText, marginTop: '10px' }}>
              Expected: each lineup played through the week&apos;s simulations against that contest&apos;s real field and payout table.
              {account.notes.projections.includes('etr') && ' Player means are ETR’s where an ETR file covered the slate; the spread and correlation are ours.'}
            </div>
          </section>
          <section style={cardStyle}>
            <WeekPicker buckets={inFormat} picked={picked} onPick={pick} />
          </section>
          <div role="group" aria-label="Detail view" style={{ display: 'flex', gap: '6px' }}>
            {[['charts', 'Charts'], ['contests', 'Contests']].map(([id, label]) => (
              <button key={id} onClick={() => setView(id)} aria-pressed={view === id} style={view === id ? activeButton : buttonStyle}>{label}</button>
            ))}
          </div>
          {view === 'charts' && <BankrollCharts format={format} weeks={weeksOf(inFormat).filter(w => picked.has(w))} />}
          {view === 'contests' && (picked.size
            ? <BankrollContests weeks={weeksOf(inFormat).filter(w => picked.has(w))} format={format} />
            : <div style={mutedText}>Click a week above to see its contests and lineups.</div>)}
        </>
      )}
    </div>
  );
}

/** Things that make the totals incomplete, said out loud. */
function Warnings({ notes }) {
  const lines = [];
  if (notes.battle_royale) lines.push(`${notes.battle_royale} Battle Royale entries are not graded yet, so their fees and winnings are not in these totals.`);
  if (notes.missing_payout.length) lines.push(`No payout table for ${notes.missing_payout.join(', ')}: those entries count as cost only (scripts/dfs_ownership/snapshot_contest_payouts.py).`);
  if (notes.unfinished) lines.push(`${notes.unfinished} entries are in standings exported before their games finished; download those files again.`);
  if (notes.unprojected) lines.push(`${notes.unprojected} rostered players had no projection and count as 0 in the expected figures.`);
  return lines.map(l => <div key={l} style={{ ...mutedText, color: '#f59e0b' }}>{l}</div>);
}

/**
 * Bankroll: the real-money account, graded from DraftKings standings files
 * (src/api/actual_bankroll.py). AccountCard / AccountDetail take any payload of
 * that shape, so the planned "goal" account can reuse them.
 */
export default function Bankroll() {
  const [account, setAccount] = useState(null); // null = loading
  const [viewing, setViewing] = useState(false);
  const [saveError, setSaveError] = useState(false);

  const reload = () => ApiService.getActualBankroll().then(setAccount);
  useEffect(() => { reload(); }, []);

  const saveStarting = async (value) => {
    const ok = await ApiService.setActualStartingBankroll(value);
    setSaveError(!ok);
    if (ok) reload();
  };

  if (!account) return <div style={mutedText}>Grading entries… the first load after new standings files can take a minute.</div>;
  if (account.loadError) {
    return <div style={{ color: '#ef4444' }}>Could not load the bankroll: {account.loadError}</div>;
  }
  if (viewing) return <AccountDetail title="Actual account" account={account} onBack={() => setViewing(false)} />;

  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '12px' }}>
      <h1 style={{ fontSize: '1.4rem', margin: 0 }}>🏦 Bankroll</h1>
      <div style={mutedText}>
        From week {account.start_week}, read from your DraftKings standings files in data/dfs_ownership.
      </div>
      {saveError && <div style={{ ...mutedText, color: '#ef4444' }}>Could not save the starting bankroll.</div>}
      <Warnings notes={account.notes} />
      <AccountCard title="Actual account" account={account} onOpen={() => setViewing(true)} onSaveStarting={saveStarting} />
    </div>
  );
}
