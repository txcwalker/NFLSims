import { useEffect, useState } from 'react';
import { ApiService } from '../api';

// The Bankroll page's four charts, drawn as plain SVG from
// GET /api/bankroll/actual/charts (src/api/actual_bankroll_charts.py).

// Blue = what happened, orange = what the sims expected. Checked together for
// colour-blind separation and contrast on the page's dark background.
const ACTUAL = '#338ced';
const EXPECTED = '#e76624';
const SURFACE = '#0b1126';
const GRID = 'rgba(255,255,255,0.08)';
const AXIS = 'rgba(255,255,255,0.3)';
const INK = 'var(--text-white)';
const MUTED = 'var(--text-muted)';

const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '16px', minWidth: 0 };
const mutedText = { color: MUTED, fontSize: '0.76rem' };
const selectStyle = { background: SURFACE, border: '1px solid rgba(255,255,255,0.14)', borderRadius: '6px', color: INK, padding: '3px 8px', fontSize: '0.78rem' };

const money = (v) => `${v < -0.004 ? '-' : v > 0.004 ? '+' : ''}$${Math.abs(v).toFixed(2)}`;
const dollars = (v) => `${v < 0 ? '-' : v > 0 ? '+' : ''}$${Math.abs(Math.round(v)).toLocaleString()}`;
const percent = (v, digits = 0) => (v == null ? '—' : `${(100 * v).toFixed(digits)}%`);
const signedPercent = (v) => {
  if (v == null) return '—';
  const n = Math.round(100 * v);
  return `${n > 0 ? '+' : ''}${n || 0}%`;
};

/** Round tick values covering lo..hi: about `count` steps of 1, 2, 2.5 or 5 x 10^n. */
function niceTicks(lo, hi, count = 5) {
  const raw = (hi - lo || 1) / count;
  const power = 10 ** Math.floor(Math.log10(raw));
  const step = [1, 2, 2.5, 5, 10].map(m => m * power).find(s => s >= raw);
  const ticks = [];
  for (let t = Math.floor(lo / step) * step; t < hi + step; t += step) ticks.push(Math.round(t * 1e6) / 1e6);
  return ticks;
}

/** Hover / keyboard-focus readout, placed in viewBox units over its chart. */
function Tooltip({ tip, width, height }) {
  if (!tip) return null;
  const flip = tip.x > width * 0.6;
  return (
    <div role="status" style={{ position: 'absolute', left: `${(100 * tip.x) / width}%`, top: `${(100 * tip.y) / height}%`, transform: flip ? 'translateX(calc(-100% - 10px))' : 'translateX(10px)', background: '#111827', border: '1px solid rgba(255,255,255,0.18)', borderRadius: '8px', padding: '7px 10px', fontSize: '0.74rem', pointerEvents: 'none', whiteSpace: 'nowrap', zIndex: 5 }}>
      <div style={{ color: MUTED, marginBottom: '2px' }}>{tip.title}</div>
      {tip.rows.map(([value, label, color]) => (
        <div key={label} style={{ display: 'flex', gap: '6px', alignItems: 'center' }}>
          <span style={{ width: '10px', height: '2px', background: color || 'transparent' }} />
          <b>{value}</b><span style={{ color: MUTED }}>{label}</span>
        </div>
      ))}
    </div>
  );
}

function Legend({ items }) {
  return (
    <div style={{ display: 'flex', gap: '14px', flexWrap: 'wrap', ...mutedText }}>
      {items.map(([label, color, shape]) => (
        <span key={label} style={{ display: 'inline-flex', alignItems: 'center', gap: '5px' }}>
          <span style={{ width: shape === 'dot' ? 8 : shape === 'line' ? 12 : 10, height: shape === 'line' ? 2 : shape === 'dot' ? 8 : 10, borderRadius: shape === 'dot' ? '50%' : 2, background: color, opacity: shape === 'band' ? 0.3 : 1 }} />
          {label}
        </span>
      ))}
    </div>
  );
}

/** Card around one chart: title, optional control, legend, caption and a table twin. */
function ChartCard({ title, control, legend, children, caption, columns, rows }) {
  return (
    <section style={cardStyle}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', gap: '10px', flexWrap: 'wrap', marginBottom: '6px' }}>
        <h3 style={{ fontSize: '0.92rem', margin: 0 }}>{title}</h3>
        {control}
      </div>
      {legend && <Legend items={legend} />}
      {children}
      {caption && <div style={{ ...mutedText, marginTop: '6px' }}>{caption}</div>}
      <details style={{ marginTop: '6px' }}>
        <summary style={{ ...mutedText, cursor: 'pointer' }}>Table</summary>
        <div style={{ overflowX: 'auto' }}>
          <table style={{ width: '100%', fontSize: '0.74rem', borderCollapse: 'collapse', fontVariantNumeric: 'tabular-nums' }}>
            <thead><tr style={{ color: MUTED }}>{columns.map((c, i) => <th key={c} style={{ textAlign: i ? 'right' : 'left', padding: '3px 6px' }}>{c}</th>)}</tr></thead>
            <tbody>
              {rows.map(r => (
                <tr key={r[0]} style={{ borderTop: '1px solid var(--border-glass)' }}>
                  {r.map((v, i) => <td key={columns[i]} style={{ textAlign: i ? 'right' : 'left', padding: '3px 6px' }}>{v}</td>)}
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </details>
    </section>
  );
}

/** Cumulative net P&L by week: actual and expected lines over the simulated range. */
function PnlChart({ data }) {
  const [tip, setTip] = useState(null);
  const { timeline, luck, low_pct: low, high_pct: high } = data;
  const W = 560, H = 270, left = 52, right = 70, top = 14, bottom = 28;
  const points = [{ week: null, cum_net: 0, cum_exp: 0, low: 0, high: 0 }, ...timeline];
  const values = points.flatMap(p => [p.cum_net, p.cum_exp, p.low, p.high]);
  const ticks = niceTicks(Math.min(...values), Math.max(...values));
  const y0 = ticks[0], y1 = ticks[ticks.length - 1];
  const x = (i) => left + (i * (W - left - right)) / (points.length - 1);
  const y = (v) => top + ((y1 - v) * (H - top - bottom)) / (y1 - y0);
  const line = (key) => points.map((p, i) => `${x(i)},${y(p[key])}`).join(' ');
  const band = `${line('high')} ${points.map((p, i) => `${x(i)},${y(p.low)}`).reverse().join(' ')}`;
  const last = points[points.length - 1];
  // End labels, nudged apart when the two lines finish close together.
  let actualY = y(last.cum_net), expectedY = y(last.cum_exp);
  if (Math.abs(actualY - expectedY) < 14) {
    const mid = (actualY + expectedY) / 2;
    const up = last.cum_net >= last.cum_exp ? -1 : 1;
    actualY = mid + 7 * up;
    expectedY = mid - 7 * up;
  }
  const every = Math.max(1, Math.ceil(points.length / 10));
  const showTip = (p, i) => setTip({
    x: x(i), y: top, title: `Through week ${p.week}`,
    rows: [[money(p.cum_net), 'actual', ACTUAL], [money(p.cum_exp), 'expected', EXPECTED],
      [`${dollars(p.low)} to ${dollars(p.high)}`, `${low}th–${high}th pct`], [money(p.net), 'that week']],
  });
  return (
    <ChartCard title="Net P&L over time"
      legend={[['Actual', ACTUAL, 'line'], ['Expected', EXPECTED, 'line'], [`Middle ${high - low}% of simulations`, EXPECTED, 'band']]}
      caption={(
        <>
          Your result beat <b style={{ color: INK }}>{percent(luck.beat)}</b> of {luck.iterations.toLocaleString()} simulated runs of these {luck.n} lineups.
          The typical run finished at {money(luck.median)}; the expected line sits above it because it includes rare big wins.
          {luck.weeks < 4 && ` ${luck.weeks === 1 ? 'One week is' : `${luck.weeks} weeks are`} too few to separate skill from luck.`}
        </>
      )}
      columns={['Through week', 'Actual', 'Expected', `${low}th pct`, `${high}th pct`]}
      rows={timeline.map(p => [p.week, money(p.cum_net), money(p.cum_exp), money(p.low), money(p.high)])}>
      <div style={{ position: 'relative' }}>
        <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', display: 'block' }} role="img" aria-label="Cumulative net profit and loss by week, actual against expected">
          {ticks.map(t => (
            <g key={t}>
              <line x1={left} x2={W - right} y1={y(t)} y2={y(t)} stroke={t === 0 ? AXIS : GRID} />
              <text x={left - 8} y={y(t) + 3.5} textAnchor="end" fontSize="10.5" fill={MUTED}>{dollars(t)}</text>
            </g>
          ))}
          <polygon points={band} fill={EXPECTED} opacity="0.14" />
          <polyline points={line('cum_exp')} fill="none" stroke={EXPECTED} strokeWidth="2" strokeLinejoin="round" />
          <polyline points={line('cum_net')} fill="none" stroke={ACTUAL} strokeWidth="2" strokeLinejoin="round" />
          {points.map((p, i) => (
            <g key={p.week ?? 'start'}>
              {i > 0 && <circle cx={x(i)} cy={y(p.cum_exp)} r="4" fill={EXPECTED} stroke={SURFACE} strokeWidth="2" />}
              <circle cx={x(i)} cy={y(p.cum_net)} r="4" fill={ACTUAL} stroke={SURFACE} strokeWidth="2" />
              {i % every === 0 && <text x={x(i)} y={H - 9} textAnchor="middle" fontSize="10.5" fill={MUTED}>{p.week == null ? 'Start' : `Wk ${p.week}`}</text>}
              {i > 0 && (
                <rect x={x(i) - (W - left - right) / (points.length - 1) / 2} y={top} width={(W - left - right) / (points.length - 1)} height={H - top - bottom}
                  fill="transparent" tabIndex={0} aria-label={`Through week ${p.week}: actual ${money(p.cum_net)}, expected ${money(p.cum_exp)}`}
                  onPointerEnter={() => showTip(p, i)} onPointerLeave={() => setTip(null)} onFocus={() => showTip(p, i)} onBlur={() => setTip(null)} />
              )}
            </g>
          ))}
          <text x={W - right + 8} y={actualY + 3.5} fontSize="11" fontWeight="600" fill={INK}>{money(last.cum_net)}</text>
          <text x={W - right + 8} y={expectedY + 3.5} fontSize="11" fill={MUTED}>{money(last.cum_exp)}</text>
        </svg>
        <Tooltip tip={tip} width={W} height={H} />
      </div>
    </ChartCard>
  );
}

const GROUPS = [['contest', 'Contest'], ['format', 'Format'], ['slate', 'Slate'], ['buy_in', 'Buy-in']];

/** Expected vs actual ROI for each group, one row each. */
function RoiChart({ data }) {
  const [by, setBy] = useState('contest');
  const [tip, setTip] = useState(null);
  const rows = data.groups[by];
  const W = 560, left = 190, right = 52, top = 8, rowHeight = 30, bottom = 24;
  const H = top + rows.length * rowHeight + bottom;
  const values = rows.flatMap(r => [r.roi, r.exp_roi]).filter(v => v != null);
  const ticks = niceTicks(Math.min(0, ...values), Math.max(0, ...values), 4);
  const x0 = ticks[0], x1 = ticks[ticks.length - 1];
  const x = (v) => left + ((v - x0) * (W - left - right)) / (x1 - x0);
  const y = (i) => top + i * rowHeight + rowHeight / 2;
  const showTip = (r, i) => setTip({
    x: x(r.roi ?? 0), y: y(i), title: r.label,
    rows: [[signedPercent(r.roi), 'actual ROI', ACTUAL], [signedPercent(r.exp_roi), 'expected ROI', EXPECTED],
      [`${r.n}`, `lineup${r.n === 1 ? '' : 's'}, $${r.cost.toFixed(2)} entered`]],
  });
  const short = (label) => (label.length > 24 ? `${label.slice(0, 23)}…` : label);
  return (
    <ChartCard title="ROI: expected vs actual"
      control={(
        <label style={mutedText}>Group by{' '}
          <select value={by} onChange={e => { setBy(e.target.value); setTip(null); }} style={selectStyle}>
            {GROUPS.map(([id, label]) => <option key={id} value={id}>{label}</option>)}
          </select>
        </label>
      )}
      legend={[['Actual', ACTUAL, 'dot'], ['Expected', EXPECTED, 'dot']]}
      caption="The number after each name is how many lineups it holds. A group with only a few tells you very little."
      columns={['Group', 'Lineups', 'Entered', 'Expected ROI', 'Actual ROI']}
      rows={rows.map(r => [r.label, r.n, `$${r.cost.toFixed(2)}`, signedPercent(r.exp_roi), signedPercent(r.roi)])}>
      <div style={{ position: 'relative' }}>
        <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', display: 'block' }} role="img" aria-label="Expected and actual return on investment by group">
          {ticks.map(t => (
            <g key={t}>
              <line x1={x(t)} x2={x(t)} y1={top} y2={H - bottom} stroke={t === 0 ? AXIS : GRID} />
              <text x={x(t)} y={H - 8} textAnchor="middle" fontSize="10.5" fill={MUTED}>{signedPercent(t)}</text>
            </g>
          ))}
          {rows.map((r, i) => (
            <g key={r.label}>
              <text x={left - 12} y={y(i) + 3.5} textAnchor="end" fontSize="11" fill={INK}>
                {short(r.label)}<tspan fill={MUTED}> · {r.n}</tspan>
              </text>
              {r.roi != null && r.exp_roi != null && <line x1={x(r.exp_roi)} x2={x(r.roi)} y1={y(i)} y2={y(i)} stroke={AXIS} strokeWidth="2" />}
              {r.exp_roi != null && <circle cx={x(r.exp_roi)} cy={y(i)} r="5" fill={EXPECTED} stroke={SURFACE} strokeWidth="2" />}
              {r.roi != null && <circle cx={x(r.roi)} cy={y(i)} r="5" fill={ACTUAL} stroke={SURFACE} strokeWidth="2" />}
              <text x={W - 2} y={y(i) + 3.5} textAnchor="end" fontSize="11" fill={MUTED}>{signedPercent(r.roi)}</text>
              <rect x="0" y={y(i) - rowHeight / 2} width={W} height={rowHeight} fill="transparent" tabIndex={0}
                aria-label={`${r.label}: actual ${signedPercent(r.roi)}, expected ${signedPercent(r.exp_roi)}, ${r.n} lineups`}
                onPointerEnter={() => showTip(r, i)} onPointerLeave={() => setTip(null)} onFocus={() => showTip(r, i)} onBlur={() => setTip(null)} />
            </g>
          ))}
        </svg>
        <Tooltip tip={tip} width={W} height={H} />
      </div>
    </ChartCard>
  );
}

// A column with 4px rounded top corners, square on the baseline.
const column = (x, y, w, h) => {
  const r = Math.min(4, h, w / 2);
  return `M${x},${y + h}V${y + r}Q${x},${y} ${x + r},${y}H${x + w - r}Q${x + w},${y} ${x + w},${y + r}V${y + h}Z`;
};

/**
 * Columns of shares with an optional expected tick per column (`expected`) or one
 * flat reference level (`reference`). `labelAt` names the columns to print.
 */
function ShareColumns({ labels, shares, expected, reference, referenceText, labelAt, axisTitle, tipFor, ariaLabel }) {
  const [tip, setTip] = useState(null);
  const W = 560, H = 250, left = 40, right = 12, top = 18, bottom = 42;
  const ticks = niceTicks(0, Math.max(...shares, ...(expected || []), reference || 0), 4);
  const max = ticks[ticks.length - 1];
  const slot = (W - left - right) / shares.length;
  const width = Math.min(24, slot * 0.6);
  const y = (v) => top + ((max - v) * (H - top - bottom)) / max;
  return (
    <div style={{ position: 'relative' }}>
      <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', display: 'block' }} role="img" aria-label={ariaLabel}>
        {ticks.map(t => (
          <g key={t}>
            <line x1={left} x2={W - right} y1={y(t)} y2={y(t)} stroke={t === 0 ? AXIS : GRID} />
            <text x={left - 7} y={y(t) + 3.5} textAnchor="end" fontSize="10.5" fill={MUTED}>{percent(t)}</text>
          </g>
        ))}
        {reference != null && (
          <g>
            <line x1={left} x2={W - right} y1={y(reference)} y2={y(reference)} stroke={AXIS} strokeWidth="1.5" />
            <text x={W - right} y={top - 6} textAnchor="end" fontSize="10.5" fill={MUTED}>{referenceText}</text>
          </g>
        )}
        {shares.map((v, i) => {
          const cx = left + slot * i + slot / 2;
          return (
            <g key={labels[i]}>
              {v > 0 && <path d={column(cx - width / 2, y(v), width, y(0) - y(v))} fill={ACTUAL} />}
              {expected && <line x1={cx - width / 2 - 6} x2={cx + width / 2 + 6} y1={y(expected[i])} y2={y(expected[i])} stroke={EXPECTED} strokeWidth="3" strokeLinecap="round" />}
              {labelAt.includes(i) && <text x={cx} y={Math.min(y(v), expected ? y(expected[i]) : H) - 6} textAnchor="middle" fontSize="11" fontWeight="600" fill={INK}>{percent(v)}</text>}
              <text x={cx} y={H - 25} textAnchor="middle" fontSize="10.5" fill={MUTED}>{labels[i]}</text>
              <rect x={left + slot * i} y={top} width={slot} height={H - top - bottom} fill="transparent" tabIndex={0}
                aria-label={`${labels[i]}: ${tipFor(i).rows.map(r => `${r[0]} ${r[1]}`).join(', ')}`}
                onPointerEnter={() => setTip({ ...tipFor(i), x: cx, y: top })} onPointerLeave={() => setTip(null)}
                onFocus={() => setTip({ ...tipFor(i), x: cx, y: top })} onBlur={() => setTip(null)} />
            </g>
          );
        })}
        <text x={(left + W - right) / 2} y={H - 7} textAnchor="middle" fontSize="10.5" fill={MUTED}>{axisTitle}</text>
      </svg>
      <Tooltip tip={tip} width={W} height={H} />
    </div>
  );
}

function FinishChart({ finishes }) {
  const { actual, expected, n } = finishes;
  const step = 100 / actual.length;
  const labels = actual.map((_, i) => `${i * step}–${(i + 1) * step}`);
  return (
    <ChartCard title="Where your lineups finished"
      legend={[['Actual', ACTUAL, 'box'], ['Expected', EXPECTED, 'line']]}
      caption={`${n} lineups. ${finishes.cashed} cashed; the sims expected ${finishes.exp_cashed.toFixed(1)}. Top 1% and 0.1% are in the figures above.`}
      columns={['Share of field beaten', 'Actual', 'Expected']}
      rows={labels.map((l, i) => [`${l}%`, percent(actual[i], 1), percent(expected[i], 1)])}>
      <ShareColumns labels={labels} shares={actual} expected={expected} labelAt={[actual.length - 1]}
        axisTitle="Share of the field beaten (%) — further right is better" ariaLabel="Share of lineups at each finishing level, actual against expected"
        tipFor={i => ({ title: `Beat ${labels[i]}% of the field`, rows: [[percent(actual[i], 1), `actual (${Math.round(actual[i] * n)} lineups)`, ACTUAL], [percent(expected[i], 1), 'expected', EXPECTED]] })} />
    </ChartCard>
  );
}

const FIFTHS = ['Bottom fifth', '2nd', 'Middle', '4th', 'Top fifth'];

function RangeChart({ ranges }) {
  const { shares, n } = ranges;
  return (
    <ChartCard title="Where players landed in their projected range"
      caption={`${n} rostered players projected ${ranges.min_proj}+ points. Columns near 20% mean the ranges, and so the boom and bust flags, are about right. A tall bottom fifth means we project too high; a tall top fifth, too low.`}
      columns={['Part of own range', 'Share of players']}
      rows={FIFTHS.map((l, i) => [l, percent(shares[i], 1)])}>
      <ShareColumns labels={FIFTHS} shares={shares} reference={0.2} referenceText="line = 20%, the share a perfect range gives"
        labelAt={[0, FIFTHS.length - 1]} axisTitle="Where the real score fell inside the player's pre-lock range" ariaLabel="Share of players in each fifth of their projected range"
        tipFor={i => ({ title: FIFTHS[i], rows: [[percent(shares[i], 1), `of players (${Math.round(shares[i] * n)})`, ACTUAL]] })} />
    </ChartCard>
  );
}

/** The chart grid for one format and set of weeks (none picked = all weeks). */
export default function BankrollCharts({ format, weeks }) {
  const key = `${format}|${[...weeks].sort((a, b) => a - b).join(',')}`;
  const [loaded, setLoaded] = useState(null); // {key, data}
  useEffect(() => {
    let current = true;
    const [fmt, list] = key.split('|');
    ApiService.getActualBankrollCharts(fmt, list).then(data => { if (current) setLoaded({ key, data }); });
    return () => { current = false; };
  }, [key]);

  if (!loaded) return <div style={mutedText}>Loading charts…</div>;
  const { data } = loaded;
  if (data.loadError) return <div style={{ color: '#ef4444' }}>Could not load the charts: {data.loadError}</div>;
  if (!data.finishes) return <div style={mutedText}>Nothing graded to chart yet.</div>;
  return (
    // While a new selection loads, the previous charts stay put, dimmed.
    <div style={{ display: 'grid', gridTemplateColumns: 'repeat(auto-fit, minmax(min(460px, 100%), 1fr))', gap: '14px', alignItems: 'start', opacity: loaded.key === key ? 1 : 0.5 }}>
      {data.luck && <PnlChart data={data} />}
      <RoiChart data={data} />
      <FinishChart finishes={data.finishes} />
      {data.ranges && <RangeChart ranges={data.ranges} />}
    </div>
  );
}
