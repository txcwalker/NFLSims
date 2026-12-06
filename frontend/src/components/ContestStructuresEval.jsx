import { useEffect, useMemo, useState } from 'react';
import { ApiService } from '../api';
import { Empty, Tile } from './GameLinesEval';

/**
 * Contest Structures (2026-10-14) -- the payout structure of every contest
 * with a saved DK payout table, before any lineup is scored.
 *
 * Inputs (props): selectedWeek -- the page's week (falls back to the latest
 *   week that has saved tables, since payouts.json only exists for weeks the
 *   snapshot command has run).
 * Data: GET /api/eval/contest_structures (src/evaluation/contest_structure.py),
 *   built from data/dfs_ownership/<year>/week_NN/<slate>/payouts.json.
 *
 * Every stat is shown twice, always labeled:
 *   PRE  = DK's capacity ("max entries"), the contest as listed before lock.
 *   POST = the entries that actually existed (standings CSV rows). A
 *          guaranteed contest that didn't fill keeps its payout table, so cash %,
 *          the top-1% cutoff and rake all move. "—" = no standings file yet.
 * Overlay: when the pool exceeds the fees collected, DK pays the gap itself.
 *   It is reported as $ and as "entries' worth" of missing fees (treated as
 *   unfilled entries paying the rake), and rake % is floored at 0.
 * Click a row for the money-per-payout-window table.
 */

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '16px' };
const th = { padding: '6px 8px', textAlign: 'right', whiteSpace: 'nowrap', fontWeight: 600, color: 'var(--text-muted)', cursor: 'pointer', userSelect: 'none' };
const td = { padding: '5px 8px', textAlign: 'right', whiteSpace: 'nowrap' };
const h3 = { fontSize: '0.85rem', fontWeight: 700, color: 'var(--text-white)', margin: '0 0 8px' };
const sub = { fontSize: '0.74rem', color: 'var(--text-muted)', marginBottom: 8 };
const selStyle = { background: 'rgba(0,0,0,0.25)', border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: 'var(--text-white)', padding: '5px 8px', fontSize: '0.82rem' };
const C_PRE = '#0fa3b1';
const C_POST = '#e8a33d';

const int = (v) => (v == null ? '—' : Number(v).toLocaleString());
const pct = (v, d = 1) => (v == null ? '—' : `${Number(v).toFixed(d)}%`);
const money = (v) => (v == null ? '—' : `$${Number(v).toLocaleString(undefined, { maximumFractionDigits: 2 })}`);
const mult = (v) => (v == null ? '—' : `${Number(v).toFixed(2)}x`);

/** "1" or "7–8" for a tier's rank window. */
const rankLabel = (t) => (t.rank_start === t.rank_end ? `${t.rank_start}` : `${t.rank_start.toLocaleString()}–${t.rank_end.toLocaleString()}`);

/** Cell showing the pre value, and the post value under it (post only when it differs or exists). */
function PrePost({ pre, post, fmt }) {
  return (
    <div style={{ lineHeight: 1.25 }}>
      <div style={{ color: C_PRE }} title="pre-lock (capacity)">{fmt(pre)}</div>
      <div style={{ color: C_POST, fontSize: '0.72rem' }} title="post-lock (real entries)">{post == null ? '—' : fmt(post)}</div>
    </div>
  );
}

/** Payout table with the money-per-window columns for one contest. */
function TierTable({ c }) {
  const hasPost = c.actual_field != null;
  return (
    <div style={{ overflowX: 'auto' }}>
      <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
        <thead>
          <tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
            {['Ranks', 'Payout each', 'Spots', 'Money in window', '% of pool', 'Cumulative % of pool',
              'Cum. % of field (pre)', 'Cum. % of field (post)'].map((h, i) => (
              <th key={h} style={{ ...th, cursor: 'default', textAlign: i === 0 ? 'left' : 'right' }}>{h}</th>))}
          </tr>
        </thead>
        <tbody>
          {c.tiers.map((t, i) => (
            <tr key={i} style={{ borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
              <td style={{ ...td, textAlign: 'left', fontWeight: 600 }}>{rankLabel(t)}</td>
              <td style={td}>{money(t.payout)}</td>
              <td style={td}>{int(t.spots)}</td>
              <td style={td}>{money(t.total)}</td>
              <td style={td}>{pct(t.pct_pool, 2)}</td>
              <td style={td}>{pct(t.cum_pct_pool, 2)}</td>
              <td style={{ ...td, color: C_PRE }}>{pct(t.cum_pct_field_pre, 2)}</td>
              <td style={{ ...td, color: C_POST }}>{hasPost ? pct(t.cum_pct_field_post, 2) : '—'}</td>
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/** Detail card for the clicked contest: tiles for both views + the tier table. */
function ContestDetail({ c }) {
  const { pre, post } = c;
  const tile = (title, key, fmt) => (
    <Tile key={title} title={title} ours={fmt(pre?.[key])} oursLabel="pre-lock"
      theirs={post ? fmt(post[key]) : '—'} theirsLabel="post-lock" />
  );
  return (
    <div style={cardStyle}>
      <h3 style={h3}>{c.name}</h3>
      <div style={sub}>
        {money(c.entry_fee)} entry · {money(c.prize_pool)} pool · capacity {int(c.capacity)} ·{' '}
        {c.actual_field != null ? `${int(c.actual_field)} entries actually played` : 'no standings file downloaded yet (post-lock unavailable)'}
        {c.entries_per_user ? ` · max ${c.entries_per_user} per user` : ''}
        {Math.abs(c.table_total - c.prize_pool) > 1 && ` · table pays ${money(c.table_total)}`}
      </div>
      <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fill, minmax(190px, 1fr))', gap: 10, marginBottom: 14 }}>
        {tile('Cash %', 'cash_pct', pct)}
        {tile('Rake %', 'rake_pct', (v) => pct(v, 2))}
        {tile('Top 1 share of pool', 'top1_share', (v) => pct(v, 2))}
        {tile('Top 10 share of pool', 'top10_share', (v) => pct(v, 2))}
        {tile('Top 1% share of pool', 'top1pct_share', (v) => pct(v, 2))}
        {tile('Min cash', 'min_cash_x', mult)}
        <Tile title="Top 1% = how many entries" ours={int(pre?.top1pct_entries)} oursLabel="pre-lock"
          theirs={post ? int(post.top1pct_entries) : '—'} theirsLabel="post-lock" />
        <Tile title="Overlay (DK pays the gap)" ours={money(pre?.overlay_usd)} oursLabel="pre-lock"
          theirs={post ? money(post.overlay_usd) : '—'} theirsLabel="post-lock"
          note={post?.overlay_entries ? `post-lock: ${int(post.overlay_entries)} entries' worth of fees missing` : undefined}
          noteColor={C_POST} />
      </div>
      <TierTable c={c} />
    </div>
  );
}

const STRICT = 'top_0.1pct';
const LOOSE = 'top_1pct';
const STAKE_TIERS = [
  { label: 'under $1', lo: 0, hi: 1 }, { label: '$1–$4.99', lo: 1, hi: 5 },
  { label: '$5–$19.99', lo: 5, hi: 20 }, { label: '$20–$99.99', lo: 20, hi: 100 },
  { label: '$100+', lo: 100, hi: 1e9 },
];

/** Paired bars: DK's rake vs the sim-based rake-payer share, on one scale. */
function PairBars({ rake, payers, max }) {
  const w = (v) => `${Math.max(1, (Math.min(v ?? 0, max) / max) * 100)}%`;
  return (
    <div style={{ minWidth: 90 }}>
      <div style={{ height: 6, width: w(rake), background: C_PRE, borderRadius: 3 }} title={`DK rake ${pct(rake, 2)}`} />
      <div style={{ height: 2 }} />
      <div style={{ height: 6, width: w(payers), background: C_POST, borderRadius: 3 }} title={`rake payers ${pct(payers, 2)}`} />
    </div>
  );
}

/**
 * Rake payers (Part 2): entries our sims say essentially never reach the top
 * of their own contest's field. Data: GET /api/eval/rake_payers?week=0 (every
 * computed week), from src/evaluation/rake_payers.py.
 *   RAKE PAYER = zero of the week's 10,000 sims in which the entry finishes in
 *   the top 0.1% of the field (strict) -- an average entry gets ~10 of them.
 *   The looser column uses the top 1% (average ~100).
 * Reading it: if the rake-payer share sits ABOVE DK's rake at low stakes and
 * falls toward it as stakes rise, the field really is softer at the bottom.
 * Sim-based (so only as good as the sims), classic main slate, big fields are a
 * seeded sample (marked "sample").
 */
function RakePayers() {
  const [rp, setRp] = useState(null);
  const [wk, setWk] = useState(0);
  useEffect(() => { ApiService.getRakePayers(0).then(setRp); }, []);
  const rows = useMemo(() => (rp?.contests || [])
    .filter((c) => !c.error && c.zones?.[STRICT] && (wk === 0 || c.week === wk))
    .map((c) => ({
      ...c, rake: c.rake_pct_post ?? c.rake_pct_pre,
      strict: c.zones[STRICT].rake_payer_pct, loose: c.zones[LOOSE]?.rake_payer_pct,
      under10: c.zones[LOOSE]?.under_10pct_of_fair_pct, best10: c.zones[STRICT].best_10pct_hold_pct,
    }))
    .sort((a, b) => a.entry_fee - b.entry_fee || a.week - b.week), [rp, wk]);
  const tiers = useMemo(() => STAKE_TIERS.map((t) => {
    const r = rows.filter((c) => c.entry_fee >= t.lo && c.entry_fee < t.hi);
    const avg = (k) => (r.length ? r.reduce((s, c) => s + (c[k] ?? 0), 0) / r.length : null);
    return { ...t, n: r.length, rake: avg('rake'), strict: avg('strict'), loose: avg('loose') };
  }).filter((t) => t.n), [rows]);

  if (!rp) return null;
  if (!rp.computed) {
    return <div style={cardStyle}><h3 style={h3}>Rake payers</h3>
      <div style={sub}>Not computed yet — run <code>scripts/evaluation/run_rake_payers.py --weeks 1 2 3 4 5</code>.</div></div>;
  }
  const max = Math.max(1, ...rows.map((c) => Math.max(c.rake ?? 0, c.strict ?? 0)));
  return (
    <div style={cardStyle}>
      <h3 style={h3}>Rake payers — entries that never compete for the top (by our sims)</h3>
      <div style={sub}>
        A <b>rake payer</b> is an entry that, in none of the week's 10,000 sims, finishes in the top 0.1% of its own contest's
        field (an average entry does that ~10 times). The 1% column is the looser version. Compare it with DK's rake:
        <b style={{ color: C_PRE }}> cyan = DK rake</b>, <b style={{ color: C_POST }}>orange = rake-payer share</b>.
        Sim-based, so only as good as the sims; classic main slate only; entries holding a player the sim lacks are excluded;
        fields over 40,000 are a seeded random sample.
      </div>
      <label style={{ fontSize: '0.82rem', color: 'var(--text-muted)' }}>Weeks{' '}
        <select value={wk} onChange={(e) => setWk(Number(e.target.value))} style={{ ...selStyle, marginBottom: 10 }}>
          <option value={0}>all computed</option>
          {(rp.weeks || []).map((w) => <option key={w} value={w}>{w}</option>)}
        </select>
      </label>

      <div style={{ ...sub, fontWeight: 600, color: 'var(--text-main)' }}>By stake level (average across contests)</div>
      <div style={{ overflowX: 'auto', marginBottom: 14 }}>
        <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
          <thead><tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
            {['Entry fee', 'Contests', 'DK rake', 'Rake payers (top 0.1%)', 'Rake payers (top 1%)', 'Payers − rake', ''].map((h, i) => (
              <th key={i} style={{ ...th, cursor: 'default', textAlign: i === 0 ? 'left' : 'right' }}>{h}</th>))}
          </tr></thead>
          <tbody>
            {tiers.map((t) => (
              <tr key={t.label} style={{ borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
                <td style={{ ...td, textAlign: 'left', fontWeight: 600 }}>{t.label}</td>
                <td style={td}>{t.n}</td>
                <td style={{ ...td, color: C_PRE }}>{pct(t.rake, 1)}</td>
                <td style={{ ...td, color: C_POST }}>{pct(t.strict, 1)}</td>
                <td style={td}>{pct(t.loose, 1)}</td>
                <td style={td}>{t.strict == null ? '—' : `${t.strict - t.rake >= 0 ? '+' : ''}${(t.strict - t.rake).toFixed(1)} pts`}</td>
                <td style={td}><PairBars rake={t.rake} payers={t.strict} max={max} /></td>
              </tr>))}
          </tbody>
        </table>
      </div>

      <div style={{ overflowX: 'auto' }}>
        <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
          <thead><tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
            {['Wk', 'Contest', 'Fee', 'Field', 'DK rake', 'Rake payers (0.1%)', 'Rake payers (1%)', 'Under 10% of fair share (top 1%)',
              'Best 10% hold (of top-0.1% finishes)', ''].map((h, i) => (
              <th key={i} style={{ ...th, cursor: 'default', textAlign: i === 1 ? 'left' : 'right' }}>{h}</th>))}
          </tr></thead>
          <tbody>
            {rows.map((c, i) => (
              <tr key={i} style={{ borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
                <td style={td}>{c.week}</td>
                <td style={{ ...td, textAlign: 'left', whiteSpace: 'normal', minWidth: 200 }}>{c.name}</td>
                <td style={td}>{money(c.entry_fee)}</td>
                <td style={td} title={c.sampled ? `sample of ${int(c.n_sampled)}` : 'full field'}>{int(c.field_entries)}{c.sampled ? ' · sample' : ''}</td>
                <td style={{ ...td, color: C_PRE }}>{pct(c.rake, 2)}</td>
                <td style={{ ...td, color: C_POST, fontWeight: 600 }}>{pct(c.strict, 1)}</td>
                <td style={td}>{pct(c.loose, 1)}</td>
                <td style={td}>{pct(c.under10, 1)}</td>
                <td style={td}>{pct(c.best10, 0)}</td>
                <td style={td}><PairBars rake={c.rake} payers={c.strict} max={max} /></td>
              </tr>))}
          </tbody>
        </table>
      </div>
    </div>
  );
}

const COLS = [
  { key: 'name', label: 'Contest', left: true, sort: (c) => c.name },
  { key: 'fee', label: 'Fee', sort: (c) => c.entry_fee },
  { key: 'pool', label: 'Pool', sort: (c) => c.prize_pool },
  { key: 'field', label: 'Field', sort: (c) => c.capacity },
  { key: 'cash', label: 'Cash %', sort: (c) => c.pre?.cash_pct },
  { key: 'rake', label: 'Rake %', sort: (c) => c.pre?.rake_pct },
  { key: 'top1', label: 'Top 1', sort: (c) => c.pre?.top1_share },
  { key: 'top10', label: 'Top 10', sort: (c) => c.pre?.top10_share },
  { key: 'top1pct', label: 'Top 1%', sort: (c) => c.pre?.top1pct_share },
  { key: 'minx', label: 'Min cash', sort: (c) => c.pre?.min_cash_x },
];

export default function ContestStructuresEval({ selectedWeek }) {
  const [week, setWeek] = useState(selectedWeek);
  const [data, setData] = useState(null);
  const [loading, setLoading] = useState(false);
  const [slateId, setSlateId] = useState('main_slate');
  const [selected, setSelected] = useState(null);       // contest_id
  const [sort, setSort] = useState({ key: 'pool', dir: -1 });
  const [histStem, setHistStem] = useState('');

  // follow the page's week picker, but fall back to the latest week with tables
  useEffect(() => { setWeek(selectedWeek); }, [selectedWeek]);

  useEffect(() => {
    let live = true;
    setLoading(true);
    ApiService.getContestStructures(week).then((d) => {
      if (!live) return;
      setData(d);
      setLoading(false);
      const avail = d?.available_weeks || [];
      if (avail.length && !avail.includes(week)) setWeek(avail[avail.length - 1]);
    });
    return () => { live = false; };
  }, [week]);

  const slate = useMemo(() => (data?.slates || []).find((s) => s.slate_id === slateId) || data?.slates?.[0], [data, slateId]);
  const contests = useMemo(() => {
    const col = COLS.find((c) => c.key === sort.key) || COLS[2];
    return [...(slate?.contests || [])].sort((a, b) => {
      const x = col.sort(a), y = col.sort(b);
      if (x == null) return 1;
      if (y == null) return -1;
      return (x < y ? -1 : x > y ? 1 : 0) * sort.dir;
    });
  }, [slate, sort]);

  const history = data?.history || {};
  const stems = Object.keys(history).sort();
  useEffect(() => { if (!histStem && stems.length) setHistStem(stems.includes('firstdown_1_20max') ? 'firstdown_1_20max' : stems[0]); }, [stems.length]); // eslint-disable-line

  if (loading && !data) return <Empty text="Loading saved payout tables…" />;
  if (!data?.slates?.length) {
    return <Empty text={`No saved payout tables for Week ${week}. Run scripts/dfs_ownership/snapshot_contest_payouts.py (pre-lock: --week N; after the fact: --from-downloads).`} />;
  }
  const detail = contests.find((c) => c.contest_id === selected);

  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: 16 }}>
      <div style={{ ...cardStyle, display: 'flex', gap: 16, flexWrap: 'wrap', alignItems: 'center' }}>
        <label style={{ fontSize: '0.82rem', color: 'var(--text-muted)' }}>Week{' '}
          <select value={week} onChange={(e) => setWeek(Number(e.target.value))} style={selStyle}>
            {(data.available_weeks || []).map((w) => <option key={w} value={w}>{w}</option>)}
          </select>
        </label>
        <label style={{ fontSize: '0.82rem', color: 'var(--text-muted)' }}>Slate{' '}
          <select value={slate?.slate_id} onChange={(e) => { setSlateId(e.target.value); setSelected(null); }} style={selStyle}>
            {data.slates.map((s) => <option key={s.slate_id} value={s.slate_id}>{s.slate_id.replace('showdown_', 'Showdown ').replace('_', ' @ ').replace('main @ slate', 'Main slate')} ({s.n_contests})</option>)}
          </select>
        </label>
        <span style={{ fontSize: '0.78rem' }}>
          <b style={{ color: C_PRE }}>■ pre-lock</b> (capacity) &nbsp; <b style={{ color: C_POST }}>■ post-lock</b> (entries that actually played)
        </span>
      </div>

      <div style={cardStyle}>
        <h3 style={h3}>Contests with a saved payout table — Week {week}</h3>
        <div style={sub}>Click a column to sort, a row for its payout windows. Top 1 / 10 / 1% = share of the whole paid pool. Rake = DK's cut of fees collected (floored at 0; any overlay is shown on the detail card).</div>
        <div style={{ overflowX: 'auto' }}>
          <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
            <thead>
              <tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
                {COLS.map((c) => (
                  <th key={c.key} style={{ ...th, textAlign: c.left ? 'left' : 'right' }}
                    onClick={() => setSort((s) => ({ key: c.key, dir: s.key === c.key ? -s.dir : -1 }))}>
                    {c.label}{sort.key === c.key ? (sort.dir < 0 ? ' ▼' : ' ▲') : ''}
                  </th>))}
              </tr>
            </thead>
            <tbody>
              {contests.map((c) => (
                <tr key={c.contest_id} onClick={() => setSelected(c.contest_id === selected ? null : c.contest_id)}
                  style={{ borderBottom: '1px solid rgba(255,255,255,0.04)', cursor: 'pointer',
                    background: c.contest_id === selected ? 'rgba(15,163,177,0.12)' : 'transparent' }}>
                  <td style={{ ...td, textAlign: 'left', whiteSpace: 'normal', minWidth: 220 }}>{c.name}</td>
                  <td style={td}>{money(c.entry_fee)}</td>
                  <td style={td}>{money(c.prize_pool)}</td>
                  <td style={td}><PrePost pre={c.capacity} post={c.actual_field} fmt={int} /></td>
                  <td style={td}><PrePost pre={c.pre?.cash_pct} post={c.post?.cash_pct} fmt={pct} /></td>
                  <td style={td}><PrePost pre={c.pre?.rake_pct} post={c.post?.rake_pct} fmt={(v) => pct(v, 2)} /></td>
                  <td style={td}><PrePost pre={c.pre?.top1_share} post={c.post?.top1_share} fmt={(v) => pct(v, 2)} /></td>
                  <td style={td}><PrePost pre={c.pre?.top10_share} post={c.post?.top10_share} fmt={(v) => pct(v, 2)} /></td>
                  <td style={td}><PrePost pre={c.pre?.top1pct_share} post={c.post?.top1pct_share} fmt={(v) => pct(v, 2)} /></td>
                  <td style={td}>{mult(c.pre?.min_cash_x)}</td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </div>

      {detail && <ContestDetail c={detail} />}

      <RakePayers />

      {stems.length > 0 && (
        <div style={cardStyle}>
          <h3 style={h3}>Same contest, week to week (main slate, pre-lock)</h3>
          <div style={sub}>How a recurring contest's structure moves as its prize pool and field change.</div>
          <select value={histStem} onChange={(e) => setHistStem(e.target.value)} style={{ ...selStyle, marginBottom: 10 }}>
            {stems.map((s) => <option key={s} value={s}>{s}</option>)}
          </select>
          <div style={{ overflowX: 'auto' }}>
            <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
              <thead>
                <tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
                  {['Week', 'Contest', 'Pool', 'Capacity', 'Cash %', 'Rake %', 'Top 1', 'Top 10', 'Top 1%', 'Min cash'].map((h, i) => (
                    <th key={h} style={{ ...th, cursor: 'default', textAlign: i === 1 ? 'left' : 'right' }}>{h}</th>))}
                </tr>
              </thead>
              <tbody>
                {(history[histStem] || []).map((r, i) => (
                  <tr key={i} style={{ borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
                    <td style={td}>{r.week}</td>
                    <td style={{ ...td, textAlign: 'left', whiteSpace: 'normal' }}>{r.name}</td>
                    <td style={td}>{money(r.prize_pool)}</td>
                    <td style={td}>{int(r.capacity)}</td>
                    <td style={td}>{pct(r.cash_pct)}</td>
                    <td style={td}>{pct(r.rake_pct, 2)}</td>
                    <td style={td}>{pct(r.top1_share, 2)}</td>
                    <td style={td}>{pct(r.top10_share, 2)}</td>
                    <td style={td}>{pct(r.top1pct_share, 2)}</td>
                    <td style={td}>{mult(r.min_cash_x)}</td>
                  </tr>))}
              </tbody>
            </table>
          </div>
        </div>
      )}
    </div>
  );
}
