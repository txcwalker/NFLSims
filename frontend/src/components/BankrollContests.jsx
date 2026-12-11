import { useEffect, useState } from 'react';
import { ApiService } from '../api';

// One week of the Bankroll page, contest by contest: my lineups, then the players,
// from GET /api/bankroll/actual/week/{week} (src/api/actual_bankroll.py).

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '18px' };
const buttonStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: 'var(--text-white)', padding: '4px 10px', fontSize: '0.78rem', cursor: 'pointer' };
const mutedText = { color: 'var(--text-muted)', fontSize: '0.78rem' };
const cell = { padding: '5px 8px', textAlign: 'right', fontVariantNumeric: 'tabular-nums', whiteSpace: 'nowrap' };
const textCell = { ...cell, textAlign: 'left' };
const table = { width: '100%', fontSize: '0.8rem', borderCollapse: 'collapse' };
const rowBorder = { borderTop: '1px solid var(--border-glass)' };
const GOOD = 'var(--accent-green, #22c55e)';
const BAD = '#ef4444';

const signColor = (v) => (v == null || Math.abs(v) < 0.005 ? 'var(--text-white)' : v > 0 ? GOOD : BAD);
const num = (v, digits = 1) => (v == null ? '—' : v.toFixed(digits));
const signed = (v, digits = 1) => (v == null ? '—' : `${v > 0.0001 ? '+' : ''}${v.toFixed(digits)}`);
// Shares and rates arrive as fractions.
const pct = (v, digits = 0) => (v == null ? '—' : `${(100 * v).toFixed(digits)}%`);
// Rounded first, so a hair under zero shows as 0%, not -0%.
const signedPct = (v, digits = 0) => {
  if (v == null) return '—';
  const shown = Number((100 * v).toFixed(digits));
  return `${shown > 0 ? '+' : ''}${(shown || 0).toFixed(digits)}%`;
};
const money = (v) => (v == null ? '—' : `$${v.toFixed(2)}`);

const FLAGS = {
  hit: { label: 'Hit', color: GOOD, help: 'More of him than the field, and he boomed' },
  good_fade: { label: 'Good fade', color: GOOD, help: 'Less of him than the field, and he busted' },
  miss: { label: 'Miss', color: BAD, help: 'More of him than the field, and he busted' },
  missed: { label: 'Missed out', color: '#f59e0b', help: 'Less of him than the field, and he boomed' },
};

function Flag({ flag }) {
  const f = FLAGS[flag];
  if (!f) return null;
  return <span title={f.help} style={{ color: f.color, border: `1px solid ${f.color}`, borderRadius: '4px', padding: '0 5px', fontSize: '0.7rem', whiteSpace: 'nowrap' }}>{f.label}</span>;
}

function Headers({ columns }) {
  return (
    <tr style={{ color: 'var(--text-muted)' }}>
      {columns.map(([label, help, left]) => <th key={label} title={help} style={left ? textCell : cell}>{label}</th>)}
    </tr>
  );
}

// DraftKings lists classic lineups with DST first; show them in roster order.
const SLOT_ORDER = ['CPT', 'QB', 'RB', 'WR', 'TE', 'FLEX', 'DST', 'BENCH'];

/** The players in one lineup. `shares` shows field ownership of that slot. */
function LineupPlayers({ lineup, players, format }) {
  return (
    <table style={{ ...table, fontSize: '0.76rem', background: 'rgba(0,0,0,0.2)' }}>
      <thead>
        <Headers columns={[['Slot', null, true], ['Player', null, true], ['Salary'], ['Proj'], ['Actual'], ['Field own'], ['Leverage', 'Share of these lineups minus the field’s'], ['', null, true]]} />
      </thead>
      <tbody>
        {[...lineup.slots].sort((a, b) => SLOT_ORDER.indexOf(a.slot) - SLOT_ORDER.indexOf(b.slot)).map(({ slot, id }, index) => {
          const p = players[id];
          const captain = slot === 'CPT';
          const mult = captain ? 1.5 : 1;
          const slotOwn = format === 'showdown' ? (captain ? p.own_cpt : p.own - p.own_cpt) : p.own;
          return (
            <tr key={index} style={rowBorder}>
              <td style={textCell}>{slot}</td>
              <td style={textCell}>{p.name} <span style={mutedText}>{p.team}</span></td>
              <td style={cell}>{p.salary == null || format === 'battle_royale' ? '—' : `$${(p.salary * mult).toLocaleString()}`}</td>
              <td style={cell}>{num(p.proj == null ? null : p.proj * mult)}</td>
              <td style={cell}>{num(p.actual == null ? null : p.actual * mult)}</td>
              <td style={cell}>{pct(slotOwn)}</td>
              <td style={cell}>{signedPct(p.leverage)}</td>
              <td style={textCell}><Flag flag={p.flag} /></td>
            </tr>
          );
        })}
      </tbody>
    </table>
  );
}

function Lineups({ contest }) {
  const [open, setOpen] = useState(null);
  const columns = [
    ['Lineup', null, true], ['Place', `Finishing place of ${contest.field_size.toLocaleString()}`], ['Beat', 'Share of the field you finished ahead of'],
    ['Actual'], ['Proj', 'Projected points before lock'], ['Won'], ['Sim ROI', 'Expected return before the games'],
    ['Sim cash', 'Chance to cash'], ['Sim top 1%'], ['Total own', 'Field ownership of the lineup’s players, added up'],
    ['Salary'], ['Dupes', 'Other entries with this exact lineup'],
  ];
  const rows = [...contest.lineups].sort((a, b) => b.points - a.points);
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={table}>
        <thead><Headers columns={columns} /></thead>
        <tbody>
          {rows.map(l => {
            const isOpen = open === l.entry_id;
            return [
              <tr key={l.entry_id} onClick={() => setOpen(isOpen ? null : l.entry_id)} style={{ ...rowBorder, cursor: 'pointer' }}>
                <td style={textCell}>
                  <button type="button" aria-expanded={isOpen} style={buttonStyle}>{isOpen ? '▾' : '▸'} #{l.number}</button>
                  {!l.slots.length && <span style={{ ...mutedText, marginLeft: '6px' }}>no lineup recorded</span>}
                </td>
                <td style={cell}>{l.place == null ? '—' : l.place.toLocaleString()}</td>
                <td style={cell}>{pct(l.beat)}</td>
                <td style={cell} title={l.sim_pct == null ? undefined : `Better than ${pct(l.sim_pct)} of this lineup's simulated scores`}>{num(l.points, 2)}</td>
                <td style={cell}>{num(l.proj)}</td>
                <td style={{ ...cell, color: l.winnings ? GOOD : undefined }}>{money(l.winnings)}</td>
                <td style={{ ...cell, color: signColor(l.sim_roi) }}>{signedPct(l.sim_roi)}</td>
                <td style={cell}>{pct(l.sim_cash)}</td>
                <td style={cell}>{pct(l.sim_top1, 1)}</td>
                <td style={cell}>{l.slots.length ? pct(l.total_own) : '—'}</td>
                <td style={cell}>{l.salary == null ? '—' : `$${l.salary.toLocaleString()}`}</td>
                <td style={cell}>{l.dupes == null || !l.slots.length ? '—' : l.dupes}</td>
              </tr>,
              isOpen && l.slots.length > 0 && (
                <tr key={`${l.entry_id}-players`}>
                  <td colSpan={columns.length} style={{ padding: '0 0 8px 24px' }}>
                    <LineupPlayers lineup={l} players={contest.players} format={contest.format} />
                  </td>
                </tr>
              ),
            ];
          })}
        </tbody>
      </table>
    </div>
  );
}

// [key on the player record, header, tooltip, formatter, colour by sign?]
const PLAYER_COLUMNS = [
  ['name', 'Player', null, null],
  ['salary', 'Salary', null, v => (v == null ? '—' : `$${v.toLocaleString()}`)],
  ['proj', 'Proj', 'Projected points before lock', v => num(v)],
  ['actual', 'Actual', null, v => num(v)],
  ['pct', 'Outcome', 'Where his real score landed in his own pre-lock range (100% = best case)', v => pct(v)],
  ['own', 'Field own', 'Share of the contest that rostered him', v => pct(v, 1)],
  ['mine', 'Yours', 'Share of these lineups', v => pct(v)],
  ['leverage', 'Leverage', 'Lineup share minus the field’s', v => signedPct(v), true],
  ['swing', 'Swing', 'Points per lineup gained or lost on the field because he beat or missed his projection', v => signed(v), true],
  ['flag', 'Flag', null, null],
];

function Players({ contest, owner }) {
  const [sort, setSort] = useState({ key: 'swing', dir: -1 });
  const columns = PLAYER_COLUMNS.filter(([key]) => contest.format !== 'battle_royale' || !['salary', 'proj', 'pct', 'swing', 'flag'].includes(key));
  const key = columns.some(c => c[0] === sort.key) ? sort.key : 'mine';
  const rows = [...contest.players].sort((a, b) => {
    const x = a[key], y = b[key];
    if (x == null) return y == null ? 0 : 1;  // blanks always last
    if (y == null) return -1;
    return sort.dir * (typeof x === 'string' ? x.localeCompare(y) : x - y);
  });
  const captainText = (p, total, captain) => (contest.format === 'showdown' && p[total] > 0 ? `Captain ${pct(p[captain], 1)}` : undefined);
  return (
    <div style={{ overflow: 'auto', maxHeight: '460px' }}>
      <table style={table}>
        <thead>
          <tr style={{ color: 'var(--text-muted)' }}>
            {columns.map(([k, label, help]) => (
              <th key={k} title={help || undefined} style={{ ...(k === 'name' || k === 'flag' ? textCell : cell), position: 'sticky', top: 0, background: '#111827', cursor: 'pointer' }}
                aria-sort={key === k ? (sort.dir > 0 ? 'ascending' : 'descending') : undefined}
                onClick={() => setSort({ key: k, dir: key === k ? -sort.dir : (k === 'name' || k === 'flag' ? 1 : -1) })}>
                {k === 'mine' && owner ? 'Theirs' : label}{key === k ? (sort.dir > 0 ? ' ▲' : ' ▼') : ''}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map(p => (
            <tr key={p.id} style={{ ...rowBorder, opacity: p.mine ? 1 : 0.65 }}>
              {columns.map(([k, , , format, colored]) => {
                if (k === 'name') return <td key={k} style={textCell}>{p.name} <span style={mutedText}>{[p.pos, p.team].filter(Boolean).join(' · ')}</span></td>;
                if (k === 'flag') return <td key={k} style={textCell}><Flag flag={p.flag} /></td>;
                const title = k === 'own' ? captainText(p, 'own', 'own_cpt') : k === 'mine' ? captainText(p, 'mine', 'mine_cpt') : undefined;
                return <td key={k} title={title} style={{ ...cell, color: colored ? signColor(p[k]) : undefined }}>{format(p[k])}</td>;
              })}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

function Stat({ label, value, color, help }) {
  return (
    <div title={help}>
      <div style={{ ...mutedText, fontSize: '0.68rem', textTransform: 'uppercase' }}>{label}</div>
      <div style={{ fontSize: '1rem', fontWeight: 600, color: color || 'var(--text-white)' }}>{value}</div>
    </div>
  );
}

// `owner` names someone else's entries; leave it out for your own.
export function ContestCard({ contest, owner = null }) {
  const [open, setOpen] = useState(false);
  const whose = owner ? `${owner}’s` : 'Your';
  const net = contest.winnings == null ? null : contest.winnings - contest.cost;
  const roi = net == null || !contest.cost ? null : net / contest.cost;
  const gap = contest.my_avg == null ? null : contest.my_avg - contest.field_avg;
  const where = contest.format === 'battle_royale' ? 'Battle Royale'
    : contest.format === 'showdown' ? contest.slate.replace('showdown_', '').replace('_', ' @ ')
      : contest.slate.replace('classic_', '').replace(/_/g, ' ');
  const standouts = (flag) => contest.players.filter(p => p.flag === flag)
    .sort((a, b) => Math.abs(b.swing ?? 0) - Math.abs(a.swing ?? 0)).slice(0, 4);
  return (
    <section style={cardStyle}>
      <button type="button" onClick={() => setOpen(!open)} aria-expanded={open}
        style={{ display: 'block', width: '100%', textAlign: 'left', background: 'none', border: 'none', padding: 0, color: 'inherit', font: 'inherit', cursor: 'pointer' }}>
        <div style={{ display: 'flex', alignItems: 'baseline', gap: '10px', flexWrap: 'wrap', marginBottom: '10px' }}>
          <span style={{ fontSize: '0.98rem', fontWeight: 600 }}>{open ? '▾' : '▸'} {contest.title}</span>
          <span style={mutedText}>{where} · {contest.lineups.length} lineup{contest.lineups.length === 1 ? '' : 's'} · {contest.field_size.toLocaleString()} entries</span>
        </div>
        <div style={{ display: 'flex', flexWrap: 'wrap', gap: '24px' }}>
          <Stat label="Cost" value={money(contest.cost)} />
          <Stat label="Won" value={money(contest.winnings)} />
          <Stat label="ROI" value={signedPct(roi)} color={signColor(roi)} />
          <Stat label="Sim ROI" value={signedPct(contest.sim_roi)} color={signColor(contest.sim_roi)} help="Expected return of these lineups before the games" />
          <Stat label="Best lineup" value={num(Math.max(...contest.lineups.map(l => l.points)), 2)} />
          <Stat label="Cash line" value={num(contest.cash_line, 2)} />
          <Stat label="Winning score" value={num(contest.top_score, 2)} />
          {gap != null && <Stat label={`${whose} avg vs field`} value={signed(gap)} color={signColor(gap)} help={`${whose} lineups averaged ${num(contest.my_avg)}, the field ${num(contest.field_avg)}`} />}
        </div>
      </button>
      {open && (
        <div style={{ marginTop: '16px', display: 'flex', flexDirection: 'column', gap: '16px' }}>
          {gap != null && contest.proj_edge != null && (
            <div style={mutedText}>
              {whose} lineups averaged <b>{num(contest.my_avg)}</b> against the field&apos;s <b>{num(contest.field_avg)}</b>.{' '}
              <span style={{ color: signColor(contest.proj_edge) }}>{signed(contest.proj_edge)}</span> came from what was leaned into before lock (projection),{' '}
              <span style={{ color: signColor(contest.result_edge) }}>{signed(contest.result_edge)}</span> from how players did against that projection.
            </div>
          )}
          {contest.format !== 'battle_royale' && (
            <div style={{ display: 'flex', flexDirection: 'column', gap: '6px', fontSize: '0.8rem' }}>
              {Object.keys(FLAGS).map(flag => {
                const list = standouts(flag);
                return list.length > 0 && (
                  <div key={flag} style={{ display: 'flex', gap: '8px', flexWrap: 'wrap', alignItems: 'baseline' }}>
                    <span style={{ minWidth: '84px' }}><Flag flag={flag} /></span>
                    <span>{list.map(p => `${p.name} (${num(p.actual)} vs ${num(p.proj)} proj, ${signedPct(p.leverage)})`).join(' · ')}</span>
                  </div>
                );
              })}
            </div>
          )}
          <div>
            <h3 style={{ fontSize: '0.88rem', margin: '0 0 6px' }}>{whose} lineups</h3>
            <Lineups contest={contest} />
          </div>
          <div>
            <h3 style={{ fontSize: '0.88rem', margin: '0 0 6px' }}>Players</h3>
            <div style={{ ...mutedText, marginBottom: '6px' }}>Everyone used here, plus anyone 10%+ of the field used (faded rows are skipped players). Click a column to sort.</div>
            <Players contest={contest} owner={owner} />
          </div>
        </div>
      )}
    </section>
  );
}

/** Every contest of one week in the chosen format ('all' shows every format). */
function WeekContests({ week, format }) {
  const [data, setData] = useState(null); // null = loading
  useEffect(() => { ApiService.getActualBankrollWeek(week).then(setData); }, [week]);
  if (!data) return <div style={mutedText}>Loading week {week}…</div>;
  if (data.loadError) return <div style={{ color: BAD }}>Could not load week {week}: {data.loadError}</div>;
  const contests = data.contests.filter(c => format === 'all' || c.format === format);
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '10px' }}>
      <h2 style={{ fontSize: '1.05rem', margin: 0 }}>Week {week} contests</h2>
      {!contests.length && <div style={mutedText}>No contests in this format.</div>}
      {contests.map(c => <ContestCard key={c.id} contest={c} />)}
    </div>
  );
}

/** Contest detail for each picked week, newest first. Input: week numbers. */
export default function BankrollContests({ weeks = [], format }) {
  return (
    <>
      {[...weeks].sort((a, b) => b - a).map(week => <WeekContests key={week} week={week} format={format} />)}
      {weeks.length > 0 && (
        <div style={mutedText}>
          Flags need two things: you were at least 5 points of exposure above or below the field, and his score landed in the top or bottom fifth of his own range.
          They describe how a call turned out, not whether it was a good decision; one week can&apos;t show that.
        </div>
      )}
    </>
  );
}
