import { useState, useEffect, useRef } from 'react';
import { ApiService } from '../api';

/**
 * Tipping points: how many points a player needs, relative to everyone else, to make a lineup.
 *
 * Inputs : awayTeam, homeTeam, week -> POST /api/tipping_points (src/api/tipping_points_job.py). Needs the game's one-game ETR
 *          Showdown export; without it the card says so. The first open per ETR file starts a ~100 s background job and polls.
 * Output : (display only, nothing is saved or fed to the optimizer) one row per player: salary, ETR projection, ownership,
 *          and for CAPTAIN and FLEX the scores at which he is the optimal slot player / keeps a top-1% lineup alive, with his
 *          own chance of getting there.
 * Purpose: Cam's "what does a $X player need to do" question. Only salary and ownership drive the thresholds; how a player
 *          gets his points does not matter here.
 * Caveat : independent player draws around ETR means (no team or QB-to-receiver correlation); checked against 21 real finished
 *          slates in Phase 4 (docs/eda_outputs/lineup_conditions/PHASE4_REPORT.md): about calibrated on average. Optimal-captain levels move about 1 point between runs.
 */
const box = { background: 'rgba(255,255,255,0.04)', border: '1px solid rgba(255,255,255,0.08)', borderRadius: '12px', padding: '16px' };
const th = { textAlign: 'right', fontSize: '0.68rem', color: 'var(--text-muted)', textTransform: 'uppercase', letterSpacing: '0.05em', padding: '3px 8px' };
const td = { padding: '3px 8px', fontSize: '0.82rem', whiteSpace: 'nowrap', textAlign: 'right' };
const left = { textAlign: 'left' };
const group = { borderLeft: '1px solid rgba(255,255,255,0.12)' };
const pts = (v) => (v == null ? '–' : v.toFixed(1));
const pct = (v) => (v == null ? '–' : `${(v * 100).toFixed(v < 0.1 ? 1 : 0)}%`);
const own = (v) => (v == null ? '–' : `${v.toFixed(v < 10 ? 1 : 0)}%`);
// Optimal-captain levels depend on rare huge games and move about a point between runs: show whole points.
const whole = (v) => (v == null ? '–' : String(Math.round(v)));
const range = (lo, hi) => (lo == null ? '–' : `${pts(lo)} – ${hi == null ? '+' : pts(hi)}`);

export default function TippingPointsCard({ awayTeam, homeTeam, week }) {
  const [open, setOpen] = useState(false);
  const [res, setRes] = useState(null);
  const timer = useRef(null);
  const key = `${awayTeam}|${homeTeam}|${week}`;

  useEffect(() => {
    setRes(null);                                   // a different game / week: forget the old table
    return () => clearTimeout(timer.current);
  }, [key]);

  useEffect(() => {
    if (!open || !awayTeam || !homeTeam) return undefined;
    let cancelled = false;
    const poll = async (retry = false) => {
      const r = await ApiService.getTippingPoints(awayTeam, homeTeam, week, retry);
      if (cancelled) return;
      setRes(r);
      if (r.status === 'running') timer.current = setTimeout(() => poll(false), 5000);
    };
    poll(false);
    return () => { cancelled = true; clearTimeout(timer.current); };
  }, [open, key]); // eslint-disable-line react-hooks/exhaustive-deps

  const retry = async () => { setRes({ status: 'running' }); setRes(await ApiService.getTippingPoints(awayTeam, homeTeam, week, true)); };
  const started = res?.started ? Math.max(0, Math.round(Date.now() / 1000 - res.started)) : null;

  return (
    <div style={box}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', cursor: 'pointer' }} onClick={() => setOpen(o => !o)}>
        <h2 style={{ margin: 0, fontSize: '1rem' }}>Tipping points — what a player needs to score {open ? '▾' : '▸'}</h2>
        <span style={{ fontSize: '0.75rem', color: 'var(--text-muted)' }}>from the ETR Showdown export · points relative to the rest of the slate</span>
      </div>
      {open && (
        <div style={{ marginTop: 12, display: 'flex', flexDirection: 'column', gap: 10 }}>
          {!res && <div style={{ fontSize: '0.85rem' }}>Loading…</div>}
          {res?.status === 'unavailable' && <div style={{ color: '#f59e0b', fontSize: '0.85rem' }}>{res.reason}</div>}
          {res?.status === 'failed' && (
            <div style={{ color: '#f87171', fontSize: '0.85rem' }}>
              Tipping points failed: {res.error}{' '}
              <button onClick={retry} style={{ marginLeft: 8, padding: '3px 10px', borderRadius: 6, border: '1px solid rgba(255,255,255,0.2)', background: 'none', color: 'inherit', cursor: 'pointer' }}>Retry</button>
            </div>
          )}
          {res?.status === 'running' && (
            <div style={{ fontSize: '0.85rem', color: 'var(--text-muted)' }}>
              Working on this slate — about 2 minutes the first time for each ETR file ({res.draws || 600} simulated slates){started != null ? `, ${started}s so far` : ''}. This page checks every few seconds.
            </div>
          )}
          {res?.status === 'ready' && (
            <>
              <div style={{ fontSize: '0.8rem', color: 'var(--text-muted)', lineHeight: 1.5 }}>
                <strong>Optimal</strong> = the score at which he is in the best possible lineup in that slot more often than not.{' '}
                <strong>Top-1% line</strong> = the score at which the best lineup built around him stays within 8.5% of the best possible
                lineup (about where the top 1% of real contests land) more often than not. A flex has a <em>range</em>: above its top end he
                would rather be your captain. <strong>Chance</strong> = how likely he is to get there on his ETR projection.
              </div>
              <div style={{ overflowX: 'auto' }}>
                <table style={{ borderCollapse: 'collapse' }}>
                  <thead>
                    <tr>
                      <th style={{ ...th, ...left }} colSpan={4} />
                      <th style={{ ...th, ...group, textAlign: 'center' }} colSpan={4}>Captain</th>
                      <th style={{ ...th, ...group, textAlign: 'center' }} colSpan={4}>Flex</th>
                    </tr>
                    <tr>
                      <th style={{ ...th, ...left }}>Player</th><th style={th}>Pos</th><th style={th}>Salary</th><th style={th}>ETR</th>
                      <th style={{ ...th, ...group }}>Own</th><th style={th}>Optimal at</th><th style={th}>Top-1% at</th><th style={th}>Chance</th>
                      <th style={{ ...th, ...group }}>Own</th><th style={th}>Optimal range</th><th style={th}>Top-1% at</th><th style={th}>Chance</th>
                    </tr>
                  </thead>
                  <tbody>
                    {res.players.map(p => (
                      <tr key={`${p.name}|${p.team}`}>
                        <td style={{ ...td, ...left }}>{p.name} <span style={{ color: 'var(--text-muted)', fontSize: '0.7rem' }}>{p.team}</span></td>
                        <td style={td}>{p.pos}</td><td style={td}>${p.salary.toLocaleString()}</td><td style={td}>{pts(p.mean)}</td>
                        <td style={{ ...td, ...group }}>{own(p.own_cpt)}</td>
                        <td style={td}>{whole(p.cpt.opt['0.5'][0])}</td><td style={td}>{pts(p.cpt.top1['0.5'][0])}</td><td style={td}>{pct(p.cpt.p_opt)}</td>
                        <td style={{ ...td, ...group }}>{own(p.own_flex)}</td>
                        <td style={td}>{range(p.flex.opt['0.5'][0], p.flex.opt['0.5'][1])}</td><td style={td}>{pts(p.flex.top1['0.5'][0])}</td><td style={td}>{pct(p.flex.p_opt)}</td>
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
              <div style={{ fontSize: '0.7rem', color: 'var(--text-muted)' }}>
                {res.draws} simulated slates; players drawn independently around ETR means (no team or QB-to-receiver correlation), shapes from
                2021-2025 games. Optimal-captain levels move about 1 point between runs.
                Checked against 21 finished slates (salary-based projections): the chances were about right on average, but a single night can sit far
                from the average, and the middle FLEX top-1% chances ran 5-15 points high. Treat them as a guide, not a guarantee.
                ETR file {res.file}, saved {new Date(res.file_mtime * 1000).toLocaleString()} — ownership moves between Wednesday and Sunday.
              </div>
            </>
          )}
        </div>
      )}
    </div>
  );
}
