import { useEffect, useState } from 'react';
import { ApiService } from '../api';
import { ContestCard } from '../components/BankrollContests';
import PlayerLeaderboard from '../components/PlayerLeaderboard';

// Evaluation > Post Mortem: how one slate went for me, my paper lineups and the
// players in config.json's tracked_users (src/api/post_mortem.py). Local only:
// it shows money and ETR-derived figures.

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '18px' };
const inputStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: 'var(--text-white)', padding: '5px 8px', fontSize: '0.82rem' };
const mutedText = { color: 'var(--text-muted)', fontSize: '0.78rem' };
const cell = { padding: '5px 8px', textAlign: 'right', fontVariantNumeric: 'tabular-nums', whiteSpace: 'nowrap' };
const textCell = { ...cell, textAlign: 'left' };
const table = { width: '100%', fontSize: '0.8rem', borderCollapse: 'collapse' };
const rowBorder = { borderTop: '1px solid var(--border-glass)' };
const GOOD = 'var(--accent-green, #22c55e)';
const BAD = '#ef4444';
const h3 = { fontSize: '0.95rem', margin: '0 0 8px' };

const num = (v, digits = 1) => (v == null ? '—' : v.toFixed(digits));
const pct = (v, digits = 0) => (v == null ? '—' : `${(100 * v).toFixed(digits)}%`);
const money = (v) => (v == null ? '—' : `${v < 0 ? '-' : ''}$${Math.abs(v).toLocaleString(undefined, { maximumFractionDigits: 0 })}`);
const signedPct = (v) => (v == null ? '—' : `${v > 0.005 ? '+' : ''}${Math.round(100 * v) || 0}%`);
const signColor = (v) => (v == null || Math.abs(v) < 0.005 ? 'var(--text-white)' : v > 0 ? GOOD : BAD);
// A share table ({'4-2': 0.6, ...}) as "4-2 60% · 5-1 30%", biggest first.
const shares = (o) => (o ? Object.entries(o).sort((a, b) => b[1] - a[1]).filter(([, v]) => v >= 0.005).map(([k, v]) => `${k} ${pct(v)}`).join(' · ') : '—');

const FEES = [[100, '$100+'], [20, '$20+'], [0, 'All']];

// [label, tooltip, value from one person's summary]
const RESULT_ROWS = [
  ['Contests', null, p => p.n_contests],
  ['Lineups', null, p => p.n_lineups],
  ['Spent', null, p => money(p.cost)],
  ['Won', null, p => money(p.won)],
  ['ROI', null, p => signedPct(p.roi)],
  ['Sim ROI', 'Expected return before the games. The sim runs optimistic: compare people, don’t bank it.', p => signedPct(p.sim_roi)],
  ['Winnings luck', 'Share of simulated outcomes of these same lineups that won less', p => pct(p.money_pctile)],
  ['Avg projected', 'Points per lineup before lock', p => num(p.avg_proj)],
  ['Avg scored', null, p => num(p.avg_points)],
  ['Avg beat', 'Share of the field the average lineup finished ahead of', p => pct(p.avg_beat)],
  ['Best lineup beat', null, p => pct(p.best_beat, 1)],
];
const BUILD_ROWS = [
  ['Salary left', 'Average dollars unspent', p => money(p.salary_left)],
  ['Total ownership', 'Field ownership of a lineup’s players, added up', p => pct(p.total_own)],
  ['Lineups duplicated', 'Share someone else also entered. Bigger fields duplicate more.', p => pct(p.dupe_share)],
  ['Own repeats', 'Share of lineups that copy another of the same person’s lineups in that contest', p => pct(p.repeat_share)],
  ['Players used', null, p => p.unique_players ?? '—'],
];
const SHOWDOWN_ROWS = [
  ['Captain position', null, p => shares(p.captain_pos)],
  ['Team split', null, p => shares(p.split)],
  ['QBs per lineup', null, p => shares(p.qbs)],
  ['K + DST per lineup', null, p => num(p.kdst, 2)],
  ['Captain stacked', 'QB captain with a pass catcher, or pass-catcher captain with his QB', p => pct(p.captain_stacked)],
  ['Most used', null, p => (p.top_exposure || []).slice(0, 4).map(([n, v]) => `${n} ${pct(v)}`).join(' · ') || '—'],
];
const CLASSIC_ROWS = [
  ['QB stack', 'Teammate WR/TE alongside the QB', p => shares(p.qb_stack)],
  ['Bring-back', 'Stacked QB’s opponent also in the lineup', p => pct(p.bring_back)],
  ['FLEX position', null, p => shares(p.flex_pos)],
  ['Most used', null, p => (p.top_exposure || []).slice(0, 4).map(([n, v]) => `${n} ${pct(v)}`).join(' · ') || '—'],
];

/** Metrics down the side, one column per person who has lineups. */
function Compare({ people, rows, highlight }) {
  const shown = people.filter(p => p.n_lineups);
  if (!shown.length) return <div style={mutedText}>Nothing to compare for these filters.</div>;
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={table}>
        <thead>
          <tr style={{ color: 'var(--text-muted)' }}>
            <th style={textCell} />
            {shown.map(p => <th key={p.key} style={{ ...cell, color: p.key === highlight ? 'var(--text-white)' : undefined }}>{p.label}</th>)}
          </tr>
        </thead>
        <tbody>
          {rows.map(([label, help, value]) => (
            <tr key={label} style={rowBorder}>
              <td style={textCell} title={help || undefined}>{label}</td>
              {shown.map(p => <td key={p.key} style={{ ...cell, whiteSpace: 'normal', background: p.key === highlight ? 'rgba(255,255,255,0.04)' : undefined }}>{value(p)}</td>)}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

function Stat({ label, value, color, note }) {
  return (
    <div style={{ minWidth: '120px' }}>
      <div style={{ ...mutedText, fontSize: '0.68rem', textTransform: 'uppercase' }}>{label}</div>
      <div style={{ fontSize: '1.25rem', fontWeight: 700, color: color || 'var(--text-white)' }}>{value}</div>
      {note && <div style={{ ...mutedText, fontSize: '0.72rem' }}>{note}</div>}
    </div>
  );
}

function TakeawayList({ title, color, items, empty }) {
  return (
    <div style={{ flex: '1 1 260px' }}>
      <h3 style={{ ...h3, color }}>{title}</h3>
      {items.length ? (
        <ul style={{ margin: 0, paddingLeft: '18px', fontSize: '0.82rem', lineHeight: 1.5 }}>
          {items.map(text => <li key={text}>{text}</li>)}
        </ul>
      ) : <div style={mutedText}>{empty}</div>}
    </div>
  );
}

function Players({ players, people, view }) {
  const [sort, setSort] = useState({ key: 'own', dir: -1 });
  const shown = people.filter(p => players.some(row => p.key in row.exposure));
  const value = (row, key) => (key.startsWith('x:') ? row.exposure[key.slice(2)] : row[key]);
  const rows = [...players].sort((a, b) => {
    const x = value(a, sort.key), y = value(b, sort.key);
    if (x == null) return y == null ? 0 : 1; // blanks always last
    if (y == null) return -1;
    return sort.dir * (typeof x === 'string' ? x.localeCompare(y) : x - y);
  });
  const columns = [['name', 'Player'], ['salary', 'Salary'], ['proj', 'Proj'], ['actual', 'Actual'], ['pct', 'Outcome'], ['own', 'Field own'],
    ...shown.map(p => [`x:${p.key}`, p.label])];
  const format = { salary: v => (v == null ? '—' : `$${v.toLocaleString()}`), proj: v => num(v), actual: v => num(v), pct: v => pct(v), own: v => pct(v, 1) };
  return (
    <div style={{ overflow: 'auto', maxHeight: '520px' }}>
      <table style={table}>
        <thead>
          <tr style={{ color: 'var(--text-muted)' }}>
            {columns.map(([key, label]) => (
              <th key={key} title={key === 'pct' ? 'Where the real score landed in the player’s own pre-lock range (100% = best case)' : undefined}
                style={{ ...(key === 'name' ? textCell : cell), position: 'sticky', top: 0, background: '#111827', cursor: 'pointer' }}
                aria-sort={sort.key === key ? (sort.dir > 0 ? 'ascending' : 'descending') : undefined}
                onClick={() => setSort({ key, dir: sort.key === key ? -sort.dir : (key === 'name' ? 1 : -1) })}>
                {label}{sort.key === key ? (sort.dir > 0 ? ' ▲' : ' ▼') : ''}
              </th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map(row => (
            <tr key={`${row.name}|${row.team}`} style={rowBorder}>
              {columns.map(([key]) => {
                if (key === 'name') return <td key={key} style={textCell}>{row.name} <span style={mutedText}>{[row.pos, row.team].filter(Boolean).join(' · ')}</span></td>;
                if (key.startsWith('x:')) {
                  const share = row.exposure[key.slice(2)];
                  return <td key={key} style={{ ...cell, background: key === `x:${view}` ? 'rgba(255,255,255,0.04)' : undefined, opacity: share ? 1 : 0.4 }}>{pct(share)}</td>;
                }
                return <td key={key} style={cell}>{format[key](row[key])}</td>;
              })}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

function HeadToHead({ contests, view }) {
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={table}>
        <thead>
          <tr style={{ color: 'var(--text-muted)' }}>
            {['Contest', 'Who', 'Lineups', 'Avg projected', 'Avg scored', 'Avg beat', 'Duplicated', 'Salary left', 'Spent', 'Won'].map((label, i) => (
              <th key={label} style={i < 2 ? textCell : cell}>{label}</th>
            ))}
          </tr>
        </thead>
        <tbody>
          {contests.map(c => c.rows.map((r, i) => (
            <tr key={`${c.id}|${r.key}`} style={{ ...(i === 0 ? rowBorder : {}), background: r.key === view ? 'rgba(255,255,255,0.04)' : undefined }}>
              {i === 0 && (
                <td rowSpan={c.rows.length} style={{ ...textCell, whiteSpace: 'normal', verticalAlign: 'top', maxWidth: '260px' }}>
                  {c.title}<div style={mutedText}>${c.fee} · {c.field_size.toLocaleString()} entries</div>
                </td>
              )}
              <td style={textCell}>{r.label}</td>
              <td style={cell}>{r.n_lineups}</td>
              <td style={cell}>{num(r.avg_proj)}</td>
              <td style={cell}>{num(r.avg_points)}</td>
              <td style={cell}>{pct(r.avg_beat)}</td>
              <td style={cell}>{pct(r.dupe_share)}</td>
              <td style={cell}>{money(r.salary_left)}</td>
              <td style={cell}>{money(r.cost)}</td>
              <td style={cell}>{money(r.won)}</td>
            </tr>
          )))}
        </tbody>
      </table>
    </div>
  );
}

/** My own words about the slate. `saved` is the stored text. */
function Notes({ week, slate, saved }) {
  const [text, setText] = useState(saved);
  const [status, setStatus] = useState('');
  const save = async () => {
    setStatus('Saving…');
    const res = await ApiService.savePostMortemNotes(week, slate, text);
    setStatus(res.loadError ? `Not saved: ${res.loadError}` : 'Saved');
  };
  return (
    <section style={cardStyle}>
      <h3 style={h3}>Your lessons from this slate</h3>
      <textarea value={text} onChange={e => { setText(e.target.value); setStatus(''); }} rows={5}
        placeholder="What you would do differently next time, and what to keep doing."
        style={{ ...inputStyle, width: '100%', resize: 'vertical', fontFamily: 'inherit' }} />
      <div style={{ display: 'flex', gap: '10px', alignItems: 'center', marginTop: '8px' }}>
        <button type="button" onClick={save} style={{ ...inputStyle, cursor: 'pointer' }}>Save</button>
        <span style={mutedText}>{status}</span>
      </div>
    </section>
  );
}

function SlateView({ data }) {
  const { view, compare, takeaways } = data;
  const me = compare.find(p => p.key === view);
  const them = me.kind === 'pro';
  const formatRows = data.format === 'showdown' ? SHOWDOWN_ROWS : CLASSIC_ROWS;
  if (!me.n_lineups) {
    return <div style={cardStyle}>{me.label} has no lineups on this slate{them ? ' at this buy-in. Try a lower one.' : ' with these filters.'}</div>;
  }
  return (
    <>
      <section style={{ ...cardStyle, display: 'flex', flexWrap: 'wrap', gap: '28px' }}>
        <Stat label="Net" value={money(me.net)} color={signColor(me.net)} note={`${money(me.won)} won on ${money(me.cost)}`} />
        <Stat label="ROI" value={signedPct(me.roi)} color={signColor(me.roi)} note={`sim expected ${signedPct(me.sim_roi)}`} />
        <Stat label="Winnings luck" value={pct(me.money_pctile)}
          color={me.money_pctile == null ? undefined : me.money_pctile >= 0.8 ? GOOD : me.money_pctile <= 0.2 ? BAD : undefined}
          note="of simulated outcomes won less" />
        <Stat label="Avg lineup beat" value={pct(me.beat_graded ?? me.avg_beat)} note={`expected ${pct(me.exp_beat)}`} />
        <Stat label="Points" value={num(me.avg_points)} note={`projected ${num(me.avg_proj)}`} />
        <Stat label="Lineups" value={me.n_lineups} note={`${me.n_contests} contest${me.n_contests === 1 ? '' : 's'}`} />
      </section>

      {takeaways && (
        <section style={cardStyle}>
          <div style={{ display: 'flex', flexWrap: 'wrap', gap: '24px' }}>
            <TakeawayList title="Done well" color={GOOD} items={takeaways.good} empty="Nothing stood out against the pros." />
            <TakeawayList title="To fix" color={BAD} items={takeaways.fix} empty="No clear errors knowable before lock." />
            <TakeawayList title="Different from the pros" color="#f59e0b" items={takeaways.differences} empty="No large differences." />
            <TakeawayList title="Luck" color="var(--text-white)" items={takeaways.luck} empty="No expected values for this slate." />
          </div>
          <div style={{ ...mutedText, marginTop: '10px' }}>
            “Done well” and “To fix” use only what was knowable before lock. A difference is not a mistake by itself, and one slate is far too small to prove anyone right.
          </div>
        </section>
      )}

      <section style={cardStyle}>
        <h3 style={h3}>Side by side</h3>
        <Compare people={compare} rows={[...RESULT_ROWS, ...BUILD_ROWS, ...formatRows]} highlight={view} />
      </section>

      {data.head_to_head.length > 0 && (
        <section style={cardStyle}>
          <h3 style={h3}>Head to head, same contest</h3>
          <div style={{ ...mutedText, marginBottom: '6px' }}>Same field and same payouts, whatever the buy-in filters say.</div>
          <HeadToHead contests={data.head_to_head} view={view} />
        </section>
      )}

      <section style={cardStyle}>
        <h3 style={h3}>Players</h3>
        <div style={{ ...mutedText, marginBottom: '6px' }}>Share of each person’s lineups. Click a column to sort.</div>
        <Players players={data.players} people={data.people} view={view} />
      </section>

      <section>
        <h3 style={h3}>{them ? `${me.label}’s` : 'Your'} contests</h3>
        <div style={{ display: 'flex', flexDirection: 'column', gap: '10px' }}>
          {data.contests.map(c => <ContestCard key={c.id} contest={c} owner={them ? me.label : null} />)}
        </div>
      </section>
    </>
  );
}

function Habits({ proFee }) {
  const [format, setFormat] = useState('showdown');
  const [result, setResult] = useState(null); // {key, data}
  const key = `${format}|${proFee}`;
  useEffect(() => {
    let stale = false;
    ApiService.getPostMortemHabits(format, proFee).then(data => { if (!stale) setResult({ key, data }); });
    return () => { stale = true; };
  }, [format, proFee, key]);
  const data = result?.key === key ? result.data : null;
  const rows = [
    ['Slates', null, p => p.n_slates], ...RESULT_ROWS.filter(([label]) => ['Contests', 'Lineups', 'Spent', 'Won', 'ROI', 'Avg beat'].includes(label)),
    ...BUILD_ROWS, ...(format === 'showdown' ? SHOWDOWN_ROWS : CLASSIC_ROWS.filter(([label]) => label !== 'Bring-back')),
  ];
  return (
    <section style={cardStyle}>
      <div style={{ display: 'flex', gap: '12px', alignItems: 'center', marginBottom: '10px', flexWrap: 'wrap' }}>
        <h3 style={{ ...h3, margin: 0 }}>Habits across every downloaded slate</h3>
        <select value={format} onChange={e => setFormat(e.target.value)} style={inputStyle}>
          <option value="showdown">Showdown</option>
          <option value="classic">Classic</option>
        </select>
      </div>
      <div style={{ ...mutedText, marginBottom: '10px' }}>
        How each person builds. ROI covers only contests with a saved payout table, and a few big prizes move it a lot.
        Salary figures cover only slates whose salaries were saved.
      </div>
      {!data ? <div style={mutedText}>Adding up past slates. The first build can take several minutes; after that it is much faster.</div>
        : data.loadError ? <div style={{ color: BAD }}>Could not load: {data.loadError}</div>
          : <Compare people={data.people} rows={rows} />}
    </section>
  );
}

export default function PostMortem() {
  const [index, setIndex] = useState(null); // {slates, people}
  const [picked, setPicked] = useState(null); // "week/slate"; null = newest
  const [view, setView] = useState('me');
  const [projections, setProjections] = useState('etr');
  const [myFee, setMyFee] = useState(0);
  const [proFee, setProFee] = useState(100);
  const [tab, setTab] = useState('slate');
  const [result, setResult] = useState(null); // {key, data}
  const [reload, setReload] = useState(0);
  const [payoutStatus, setPayoutStatus] = useState('');

  useEffect(() => { ApiService.getPostMortemSlates().then(setIndex); }, [reload]);

  const slates = index?.slates || [];
  const current = slates.find(s => `${s.week}/${s.slate}` === picked) || slates[0];
  const isPro = index?.people?.find(p => p.key === view)?.kind === 'pro';
  const minFee = isPro ? proFee : myFee;
  const key = current ? [current.week, current.slate, view, projections, minFee, proFee, reload].join('|') : null;

  useEffect(() => {
    if (!key) return undefined;
    let stale = false;
    const [week, slate] = key.split('|');
    ApiService.getPostMortemReport({ week, slate, view, projections, min_fee: minFee, bench_fee: proFee })
      .then(data => { if (!stale) setResult({ key, data }); });
    return () => { stale = true; };
  }, [key, view, projections, minFee, proFee]);

  const data = result?.key === key ? result.data : null;

  const fetchPayouts = async () => {
    setPayoutStatus('Asking DraftKings…');
    const res = await ApiService.fetchPostMortemPayouts(current.week);
    setPayoutStatus(res.loadError ? `Failed: ${res.loadError}`
      : res.ids ? `Saved ${res.saved} payout table(s).` : 'No contest-standings zips from the last 10 days in Downloads.');
    if (!res.loadError) setReload(n => n + 1);
  };

  const toggle = (active) => ({ ...inputStyle, cursor: 'pointer', borderColor: active ? 'var(--text-white)' : 'rgba(255,255,255,0.14)', fontWeight: active ? 700 : 400 });
  const feeSelect = (label, value, set) => (
    <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }}>
      <span style={{ color: 'var(--text-muted)' }}>{label}</span>
      <select value={value} onChange={e => set(Number(e.target.value))} style={inputStyle}>
        {FEES.map(([fee, name]) => <option key={fee} value={fee}>{name}</option>)}
      </select>
    </label>
  );

  return (
    <div style={{ flexGrow: 1, width: '100%', paddingBottom: '20px', display: 'flex', flexDirection: 'column', gap: '14px' }}>
      <div className="glass-panel" style={{ padding: '12px 20px', borderRadius: '12px', border: '1px solid var(--border-glass)', display: 'flex', gap: '16px', alignItems: 'center', flexWrap: 'wrap' }}>
        <span style={{ fontWeight: 700, color: 'var(--text-white)' }}>🔬 Post Mortem</span>
        <div style={{ display: 'flex', gap: '4px' }}>
          {[['slate', 'This slate'], ['habits', 'Season habits'], ['players', 'Players']].map(([id, label]) => (
            <button key={id} type="button" aria-pressed={tab === id} onClick={() => setTab(id)} style={toggle(tab === id)}>{label}</button>
          ))}
        </div>
        {tab === 'slate' && current && (
          <>
            <select aria-label="Slate" value={`${current.week}/${current.slate}`} onChange={e => { setPicked(e.target.value); setPayoutStatus(''); }} style={inputStyle}>
              {slates.map(s => <option key={`${s.week}/${s.slate}`} value={`${s.week}/${s.slate}`}>{s.label}</option>)}
            </select>
            <div style={{ display: 'flex', gap: '4px' }}>
              {(index.people || []).map(p => (
                <button key={p.key} type="button" aria-pressed={view === p.key} onClick={() => setView(p.key)} style={toggle(view === p.key)}>{p.label}</button>
              ))}
            </div>
            <label style={{ display: 'flex', alignItems: 'center', gap: '6px', fontSize: '0.82rem' }}>
              <span style={{ color: 'var(--text-muted)' }}>Projections</span>
              <select value={projections} onChange={e => setProjections(e.target.value)} style={inputStyle}>
                <option value="etr">ETR</option>
                <option value="sim">Our sims</option>
              </select>
            </label>
            {!isPro && feeSelect('Your buy-ins', myFee, setMyFee)}
          </>
        )}
        {tab !== 'players' && feeSelect('Pros’ buy-ins', proFee, setProFee)}
      </div>

      {!index ? <div style={mutedText}>Loading slates…</div>
        : index.loadError ? <div style={{ color: BAD }}>Could not load: {index.loadError}</div>
          : tab === 'players' ? <PlayerLeaderboard people={index.people || []} onPeopleChange={() => setReload(n => n + 1)} />
            : tab === 'habits' ? <Habits proFee={proFee} />
            : !current ? <div style={cardStyle}>No contest standings downloaded yet.</div>
              : !data ? <div style={mutedText}>Grading {current.label}. The first look at a slate takes about a minute.</div>
                : data.loadError ? <div style={{ color: BAD }}>Could not load this slate: {data.loadError}</div>
                  : (
                    <>
                      {projections === 'etr' && !data.projections_used.includes('etr') && (
                        <div style={{ ...cardStyle, color: '#f59e0b', fontSize: '0.82rem' }}>No ETR file covers this slate, so these projections are our sims.</div>
                      )}
                      {(data.missing_payout.length > 0 || !current.has_payouts) && (
                        <div style={{ ...cardStyle, display: 'flex', gap: '12px', alignItems: 'center', flexWrap: 'wrap', fontSize: '0.82rem' }}>
                          <span style={{ color: '#f59e0b' }}>Some contests have no payout table, so their money is missing.</span>
                          <button type="button" onClick={fetchPayouts} style={{ ...inputStyle, cursor: 'pointer' }}>Fetch payout tables</button>
                          <span style={mutedText}>{payoutStatus}</span>
                        </div>
                      )}
                      {data.paper_unmatched.length > 0 && (
                        <div style={{ ...cardStyle, color: '#f59e0b', fontSize: '0.82rem' }}>
                          Paper lineups with no standings file, so not graded: {data.paper_unmatched.map(([name, n]) => `${name} (${n})`).join(', ')}.
                        </div>
                      )}
                      <SlateView data={data} />
                      <Notes key={`${data.week}/${data.slate}`} week={data.week} slate={data.slate} saved={data.notes} />
                    </>
                  )}
    </div>
  );
}
