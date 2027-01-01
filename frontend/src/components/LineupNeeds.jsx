import { useState, useEffect, useRef } from 'react';
import { ApiService } from '../api';

/**
 * "What it needs": one lineup's chances next to the average entry's, and the player scores that help it most.
 *
 * Inputs : awayTeam, homeTeam, week (which game's ETR Showdown export to use), lineup (one optimizer lineup: `players`
 *          with slot CPT/FLEX, name, team, pos). POST /api/lineup_needs (src/api/lineup_needs_job.py).
 * Output : a button for the lineup's action row and, when opened, a panel that wraps onto its own line under it
 *          (the row must allow wrapping). Display only.
 * Purpose: answer "what does this lineup need" in three lines. 'Big night' is the top-5% score line (`win` in the API),
 *          compared with the average entry of a simulated field, because the bare percentage means little on its own.
 *          Only the strongest rule is shown; the API's other rules and bust rules were cut as too thin to read.
 */
const muted = { color: 'var(--text-muted)' };
const strong = { color: 'var(--text-white)' };
const pct = (v, digits = 1) => `${(100 * v).toFixed(digits)}%`;

const toPayload = (lu) => {
  const cpt = lu.players.find(p => p.slot === 'CPT');
  return [cpt, ...lu.players.filter(p => p.slot === 'FLEX')].map(p => ({ name: p.name, team: p.team, pos: p.pos }));
};

/** 'Brock Purdy 23+ (34.5 as your captain)'. `c` is a rule condition; player 0 is the captain and `cut` is his raw score. */
const condition = (c) => {
  const cut = Math.round(c.cut);
  return `${c.name} ${cut}+${c.player === 0 ? ` (${1.5 * cut} as your captain)` : ''}`;
};

function Answer({ one, field }) {
  const { baseline, win_rules: rules, thin } = one.needs;
  const rule = rules.rules[0];
  const both = rule?.conditions.length > 1;
  return (
    <>
      <div>
        <span style={muted}>Big night: </span><strong style={strong}>{pct(baseline.win)}</strong>
        {field && <span style={muted}> (average entry {pct(field.win)})</span>}
        <span style={muted}> · Cashes: </span><strong style={strong}>{pct(baseline.cash, 0)}</strong>
        {field && <span style={muted}> (average {pct(field.cash, 0)})</span>}
      </div>
      {rule ? (<>
        <div><span style={muted}>What helps most: </span><strong style={strong}>{rule.conditions.map(condition).join(' and ')}</strong></div>
        <div>
          <span style={muted}>How much: </span>
          with {both ? 'both' : 'that'}, {pct(rule.precision)}.
          {rule.precision_without != null && ` Without, ${pct(rule.precision_without)}.`}
        </div>
      </>) : <div style={muted}>No single player score stands out for this lineup.</div>}
      {!thin.reliable && <div style={{ color: '#f59e0b' }}>Very few big nights in the simulation, so treat this as rough.</div>}
    </>
  );
}

export default function LineupNeeds({ awayTeam, homeTeam, week, lineup }) {
  const [open, setOpen] = useState(false);
  const [res, setRes] = useState(null);
  const timer = useRef(null);

  // The parent remounts this per lineup (key), so only opening/closing and the game can change underneath it.
  useEffect(() => {
    if (!open || !awayTeam || !homeTeam) return undefined;
    let cancelled = false;
    const poll = async () => {
      const r = await ApiService.getLineupNeeds(awayTeam, homeTeam, week, [toPayload(lineup)]);
      if (cancelled) return;
      setRes(r);
      if (r.status === 'running') timer.current = setTimeout(poll, 4000);
    };
    poll();
    return () => { cancelled = true; clearTimeout(timer.current); };
  }, [open, awayTeam, homeTeam, week]); // eslint-disable-line react-hooks/exhaustive-deps

  const one = res?.status === 'ready' ? res.lineups?.[0] : null;

  return (
    <>
      <button onClick={e => { e.stopPropagation(); setOpen(o => !o); }}
        title="What this lineup needs from its players to have a big night"
        style={{ background: open ? 'rgba(0,242,254,0.22)' : 'rgba(0,242,254,0.1)', border: '1px solid rgba(0,242,254,0.25)', borderRadius: '6px', color: 'var(--accent-primary)', cursor: 'pointer', fontSize: '0.72rem', padding: '3px 8px', fontWeight: 600 }}>
        🎯 What it needs
      </button>
      {open && (
        <div onClick={e => e.stopPropagation()}
          style={{ order: 1, flexBasis: '100%', background: 'rgba(255,255,255,0.04)', border: '1px solid rgba(255,255,255,0.08)', borderRadius: '8px', padding: '10px 12px', fontSize: '0.82rem', lineHeight: 1.6, color: 'var(--text-white)', textAlign: 'left', whiteSpace: 'normal', maxWidth: '620px' }}>
          {(!res || res.status === 'running') && <div style={muted}>Preparing this game (about 30 seconds the first time)…</div>}
          {res?.status === 'unavailable' && <div style={muted}>{res.reason}</div>}
          {res?.status === 'failed' && <div style={{ color: '#ef4444' }}>{res.error}</div>}
          {one && !one.ok && <div style={{ color: '#ef4444' }}>{one.error}</div>}
          {one?.ok && (<>
            <Answer one={one} field={res.field} />
            <div style={{ ...muted, fontSize: '0.7rem', lineHeight: 1.45, marginTop: '8px' }}>
              Big night = at least 85% of the best possible lineup's score, about where a top-5% finish has landed; cashes = 77%.
              Average entry comes from a simulated field, scores from the ETR Showdown export. Players are scored one at a time
              (no QB-to-receiver link), so stacks are probably underrated and this can disagree with the Top1% above.
            </div>
          </>)}
        </div>
      )}
    </>
  );
}
