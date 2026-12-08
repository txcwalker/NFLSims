import { useEffect, useMemo, useState } from 'react';
import { ApiService } from '../api';

/**
 * "What the sims are thinking" (2026-10-28) -- Evaluation > What the Sims Think.
 * Rendered by pages/EvaluationPage.jsx.
 *
 * Inputs (props):
 *   selectedWeek -- the site-wide week; used if an attribution file exists for it, else the latest available week
 * Data: GET /api/sim_thinking (src/evaluation/sim_thinking.py) --
 *   { weeks, game_view: { week, n_iter, games: [{away, home, sim_margin, sim_total, noise_margin, residual, units}] },
 *     engine_view: { rows: [{spec, group, down, up, se, step, overweight, real_ref}], done, n_specs, complete } }
 *
 * Two sections:
 *   1. This game -- two panels (away, home); each bar = points of spread that team's unit adds to ITS OWN team vs a
 *      league-average unit, never flipped into the other team's view. Bars do not add to the sim margin: the gap is the
 *      "interaction" the one-at-a-time method cannot attribute.
 *   2. The engine -- tornado: how many points of margin move when ONE input shifts -1 / +1 standard step, everything else
 *      held at league average. Diamond = what real 2021-2025 games say for the same input (noise-corrected), where one exists.
 *
 * Charts are hand-rolled inline SVG (the DFS site has no chart library). Colors: home = teal, away = amber (both used by
 * GameLinesEval and validated for the dark surface); tornado down = amber, up = teal.
 */

const C_HOME = '#0fa3b1';
const C_AWAY = '#c97d00';
const GRID = 'rgba(255,255,255,0.08)';
const cardStyle = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '16px', marginBottom: '18px' };
const btn = (active) => ({
  background: active ? 'rgba(15,163,177,0.18)' : 'rgba(0,0,0,0.25)',
  border: `1px solid ${active ? C_HOME : 'rgba(255,255,255,0.14)'}`,
  borderRadius: '6px', color: 'var(--text-white)', padding: '4px 10px', fontSize: '0.8rem', cursor: 'pointer',
});
const fmt = (v, d = 1) => `${v > 0 ? '+' : ''}${v.toFixed(d)}`;

/**
 * Side-by-side unit panels. rows: [{label, away, home}] -- each value is points of spread that team's unit adds to ITS OWN
 * team versus a league-average unit (positive = that unit helps its own team). Each team gets its own panel and zero line,
 * so no number is ever flipped into the other team's view.
 */
function UnitPanels({ rows, awayName, homeName }) {
  const rowH = 30, labelW = 140, panelW = 300, gap = 30, W = labelW + panelW * 2 + gap + 20;
  const max = Math.max(1, ...rows.flatMap(r => [Math.abs(r.away), Math.abs(r.home)]));
  const lim = Math.ceil(max), scale = (panelW / 2 - 28) / lim;
  const top = 26, H = top + rows.length * rowH + 28;
  const panels = [[awayName, 'away', C_AWAY, labelW + panelW / 2], [homeName, 'home', C_HOME, labelW + panelW + gap + panelW / 2]];
  return (
    <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', height: 'auto', display: 'block' }} role="img"
      aria-label="Points of spread by unit, each team in its own view">
      {panels.map(([name, key, color, mid]) => (
        <g key={key}>
          <text x={mid} y={14} textAnchor="middle" fontSize="13" fontWeight="700" fill={color}>{name}{key === 'away' ? ' (away)' : ' (home)'}</text>
          <line x1={mid} x2={mid} y1={top - 4} y2={top + rows.length * rowH} stroke="rgba(255,255,255,0.35)" strokeWidth={1.5} />
          <text x={mid - lim * scale} y={top + rows.length * rowH + 16} textAnchor="start" fontSize="10" fill="var(--text-muted)">← worse than avg</text>
          <text x={mid + lim * scale} y={top + rows.length * rowH + 16} textAnchor="end" fontSize="10" fill="var(--text-muted)">better than avg →</text>
          {rows.map((r, i) => {
            const v = r[key], y = top + i * rowH + 5, w = Math.abs(v) * scale;
            return (
              <g key={r.label}>
                <title>{`${name} ${r.label}: ${fmt(v, 2)} pts of spread for ${name} vs a league-average ${r.label.toLowerCase()}`}</title>
                <rect x={v >= 0 ? mid : mid - w} y={y} width={Math.max(w, 1)} height={18} rx={3} fill={color} opacity={v >= 0 ? 1 : 0.45} />
                <text x={v >= 0 ? mid + w + 5 : mid - w - 5} y={y + 14} textAnchor={v >= 0 ? 'start' : 'end'} fontSize="11" fill="var(--text-muted)">{fmt(v)}</text>
              </g>
            );
          })}
        </g>
      ))}
      {rows.map((r, i) => (
        <text key={r.label} x={labelW - 8} y={top + i * rowH + 19} textAnchor="end" fontSize="12" fill="var(--text-white)">{r.label}</text>
      ))}
    </svg>
  );
}

/** Tornado: rows [{spec, down, up, se, overweight, real_ref}]; down bar amber on the left, up bar teal on the right. */
function Tornado({ rows }) {
  const rowH = 30, labelW = 230, W = 820, padR = 70;
  const max = Math.max(1, ...rows.flatMap(r => [Math.abs(r.down), Math.abs(r.up), Math.abs(r.real_ref ?? 0)]));
  const lim = Math.ceil(max);
  const plotW = W - labelW - padR, mid = labelW + plotW / 2, scale = (plotW / 2) / lim;
  const H = rows.length * rowH + 40;
  const ticks = [];
  for (let v = -lim; v <= lim; v += lim > 6 ? 2 : 1) ticks.push(v);
  return (
    <svg viewBox={`0 0 ${W} ${H}`} style={{ width: '100%', height: 'auto', display: 'block' }} role="img"
      aria-label="Engine sensitivity tornado">
      {ticks.map(v => (
        <g key={v}>
          <line x1={mid + v * scale} x2={mid + v * scale} y1={4} y2={rows.length * rowH + 4}
            stroke={v === 0 ? 'rgba(255,255,255,0.35)' : GRID} strokeWidth={v === 0 ? 1.5 : 1} />
          <text x={mid + v * scale} y={rows.length * rowH + 20} textAnchor="middle" fontSize="11" fill="var(--text-muted)">{fmt(v, 0)}</text>
        </g>
      ))}
      <text x={mid} y={rows.length * rowH + 36} textAnchor="middle" fontSize="11" fill="var(--text-muted)">change in the team's margin (points)</text>
      {rows.map((r, i) => {
        const y = 4 + i * rowH + 5;
        const dn = r.down * scale, up = r.up * scale;
        return (
          <g key={r.spec}>
            <title>{`${r.spec}: ${fmt(r.down, 2)} pts at -1 step, ${fmt(r.up, 2)} pts at +1 step (SE ${r.se.toFixed(2)})`}</title>
            <text x={labelW - 10} y={y + 14} textAnchor="end" fontSize="12" fill="var(--text-white)">{r.spec}{r.overweight ? ' ⚠' : ''}</text>
            <rect x={Math.min(mid, mid + dn)} y={y} width={Math.max(Math.abs(dn), 1)} height={18} rx={3}
              fill={r.down <= 0 ? C_AWAY : C_HOME} />
            <rect x={Math.min(mid, mid + up)} y={y} width={Math.max(Math.abs(up), 1)} height={18} rx={3}
              fill={r.up >= 0 ? C_HOME : C_AWAY} />
            {r.real_ref != null && (
              <g>
                <title>{`Real 2021-2025 games, noise-corrected: ${fmt(r.real_ref, 1)} pts per +1 step`}</title>
                <rect x={mid + r.real_ref * scale - 5} y={y + 4} width={10} height={10} fill="#fff" stroke="#000" strokeWidth={2}
                  transform={`rotate(45 ${mid + r.real_ref * scale} ${y + 9})`} />
              </g>
            )}
            <text x={Math.max(mid + up, mid + (r.real_ref ?? 0) * scale) + 12} y={y + 14} fontSize="11" fill="var(--text-muted)">{fmt(r.up)}</text>
          </g>
        );
      })}
    </svg>
  );
}

export default function SimThinking({ selectedWeek }) {
  const [data, setData] = useState(undefined);   // undefined = loading, null = unreachable
  const [gameIdx, setGameIdx] = useState(0);
  const [group, setGroup] = useState('all');
  const [showAll, setShowAll] = useState(false);

  useEffect(() => {
    let live = true;
    ApiService.getSimThinking(2026, selectedWeek).then(d => { if (live) { setData(d); setGameIdx(0); } });
    return () => { live = false; };
  }, [selectedWeek]);

  const game = data?.game_view?.games?.[gameIdx];
  // one row per unit type, each team's value in its OWN view; rows ordered by the biggest swing either team gets
  const unitRows = useMemo(() => {
    if (!game) return [];
    const byUnit = {};
    game.units.forEach(u => {
      byUnit[u.unit] = byUnit[u.unit] || { label: u.label };
      byUnit[u.unit][u.team === game.home ? 'home' : 'away'] = u.margin;
    });
    return Object.values(byUnit).map(r => ({ ...r, away: r.away ?? 0, home: r.home ?? 0 }))
      .sort((x, y) => Math.max(Math.abs(y.away), Math.abs(y.home)) - Math.max(Math.abs(x.away), Math.abs(x.home)));
  }, [game]);

  const ev = data?.engine_view;
  const tornadoRows = useMemo(() => {
    if (!ev?.rows) return [];
    const rows = ev.rows.filter(r => group === 'all' || r.group === group);
    return showAll ? rows : rows.slice(0, 15);
  }, [ev, group, showAll]);

  if (data === undefined) return <div style={cardStyle}>Loading…</div>;
  if (data === null) return <div style={cardStyle}>Couldn't reach /api/sim_thinking — is the DFS API (port 8002) running?</div>;

  return (
    <div>
      <div style={cardStyle}>
        <h3 style={{ margin: '0 0 6px', color: 'var(--text-white)' }}>Why the sim likes each side</h3>
        <p style={{ margin: '0 0 12px', fontSize: '0.85rem', color: 'var(--text-muted)' }}>
          Each bar answers: "how many points of spread does this team's unit add to ITS OWN team, compared with a league-average
          unit?" (week {data.game_view.week ?? '—'}{data.game_view.n_iter ? `, ${data.game_view.n_iter} sims per variant` : ''}).
          Right of a panel's line = better than average (helps that team); left, faded = worse than average (costs that team).
          Compare the two panels row by row for the matchup, e.g. QB vs QB.
        </p>
        {data.game_view.games.length === 0 ? (
          <div style={{ color: 'var(--text-muted)' }}>No attribution has been run yet. Run <code>scripts/evaluation/sim_attribution.py &lt;week&gt;</code>.</div>
        ) : (
          <>
            <div style={{ display: 'flex', gap: '6px', flexWrap: 'wrap', marginBottom: '12px' }}>
              {data.game_view.games.map((g, i) => (
                <button key={`${g.away}@${g.home}`} style={btn(i === gameIdx)} onClick={() => setGameIdx(i)}>{g.away} @ {g.home}</button>
              ))}
            </div>
            {game && (
              <>
                <div style={{ display: 'flex', gap: '24px', flexWrap: 'wrap', marginBottom: '8px', fontSize: '0.9rem' }}>
                  <span>
                    <b style={{ color: game.sim_margin >= 0 ? C_HOME : C_AWAY }}>{game.sim_margin >= 0 ? game.home : game.away}</b>
                    {' '}by <b>{Math.abs(game.sim_margin).toFixed(1)}</b>
                  </span>
                  <span style={{ color: 'var(--text-muted)' }}>total {game.sim_total.toFixed(1)}</span>
                  <span style={{ color: 'var(--text-muted)' }} title="Sim run-to-run noise on the margin">noise ±{game.noise_margin.toFixed(1)}</span>
                  <span style={{ color: 'var(--text-muted)' }} title="Part of the margin the one-at-a-time bars cannot explain: units interact">
                    unexplained {fmt(game.residual)}</span>
                  {game.run_at && (
                    <span style={{ color: 'var(--text-muted)' }} title="Attribution is recomputed automatically after each week sim / resim">
                      computed {new Date(game.run_at * 1000).toLocaleString([], { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit' })}</span>
                  )}
                </div>
                <UnitPanels rows={unitRows} awayName={game.away} homeName={game.home} />
              </>
            )}
          </>
        )}
      </div>

      <div style={cardStyle}>
        <h3 style={{ margin: '0 0 6px', color: 'var(--text-white)' }}>What the engine cares about</h3>
        <p style={{ margin: '0 0 8px', fontSize: '0.85rem', color: 'var(--text-muted)' }}>
          Move one input down or up by a typical team-to-team spread (one standard step), hold everything else at league average,
          and see how far the team's margin moves. Wider bar = the sim leans on that input more.
        </p>
        <p style={{ margin: '0 0 8px', fontSize: '0.8rem', color: 'var(--text-muted)' }}>
          This test starts from an all-average matchup, so engine dials that only act on extreme teams (the tail stretch on
          blocking, receiver-depth compression, pass-rate fade, the defense scale) read 0 here. Zero means "not active for an
          average team", not "unused".
        </p>
        <p style={{ margin: '0 0 12px', fontSize: '0.8rem', color: '#e0b04a' }}>
          ⚠ Known issue: the sim over-weights QB completion-over-expected, about 2× what real 2021–2025 games show (white diamond).
          Treat QB bars as an upper bound.
        </p>
        {ev && ev.rows.length === 0 ? (
          <div style={{ color: 'var(--text-muted)' }}>No sensitivity run found yet (<code>scripts/evaluation/sim_sensitivity.py</code>).</div>
        ) : ev && (
          <>
            {!ev.complete && (
              <div style={{ fontSize: '0.8rem', color: 'var(--text-muted)', marginBottom: '8px' }}>
                Run in progress: {ev.done} of {ev.n_specs} inputs measured so far.
              </div>
            )}
            <div style={{ display: 'flex', gap: '6px', flexWrap: 'wrap', marginBottom: '10px' }}>
              {[['all', 'All'], ['team', 'Team units'], ['player', 'Players'], ['dials', 'Engine dials']].map(([k, l]) => (
                <button key={k} style={btn(group === k)} onClick={() => setGroup(k)}>{l}</button>
              ))}
              <button style={btn(showAll)} onClick={() => setShowAll(s => !s)}>{showAll ? 'Top 15' : 'Show all'}</button>
            </div>
            <div style={{ display: 'flex', gap: '14px', fontSize: '0.8rem', color: 'var(--text-muted)', marginBottom: '4px' }}>
              <span><span style={{ color: C_HOME }}>■</span> helps the team</span>
              <span><span style={{ color: C_AWAY }}>■</span> hurts the team</span>
              <span>◆ real games say</span>
            </div>
            <Tornado rows={tornadoRows} />
          </>
        )}
      </div>
    </div>
  );
}
