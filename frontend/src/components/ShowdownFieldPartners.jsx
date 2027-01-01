import { useState, useMemo } from 'react';
import { ApiService } from '../api';

/**
 * Showdown field partners: pick a core (a captain and/or flex players) and see who the field pairs it with.
 *
 * Inputs : buildPlayers() -> the page's player pool payload (name, team, pos, salary, projection, ownership_pct,
 *          cpt_ownership_pct); fieldSize -> entries in the contest being played.
 * Output : (display only, nothing is saved or fed to the optimizer)
 *          * share of the field holding the core, and about how many entries that is
 *          * its partners: P(in FLEX | core), and P(captain) when no captain is picked
 *          * the most common full lineups containing the core, with expected copies in this contest
 *          * with a full lineup (captain + 5 flex): its expected copies and how crowded it is
 * Purpose: Cam's joint-ownership idea. A player's ownership does not say how many lineups he shares with the rest
 *          of a build; the pairing does. Use it while hand-building: keep the core, vary the rest.
 * Caveat : model learned on two games (src/nfl_sim/showdown_field_model.py): exact copies only, and the level is
 *          calibrated per field size, so treat expected copies as roughly +/-50%.
 */
const box = { background: 'rgba(255,255,255,0.04)', border: '1px solid rgba(255,255,255,0.08)', borderRadius: '12px', padding: '16px' };
const sel = { background: 'rgba(255,255,255,0.06)', border: '1px solid rgba(255,255,255,0.1)', color: 'white', borderRadius: '6px', padding: '5px 8px', fontSize: '0.85rem' };
const chip = { display: 'inline-flex', alignItems: 'center', gap: '4px', padding: '2px 8px', borderRadius: '10px', background: 'rgba(0,242,254,0.12)', border: '1px solid rgba(0,242,254,0.3)', fontSize: '0.8rem' };
const th = { textAlign: 'left', fontSize: '0.68rem', color: 'var(--text-muted)', textTransform: 'uppercase', letterSpacing: '0.05em', padding: '3px 8px' };
const td = { padding: '3px 8px', fontSize: '0.82rem', whiteSpace: 'nowrap' };
const pct = (v, d = 0) => `${(v * 100).toFixed(d)}%`;

function Bar({ v, color = 'var(--accent-primary)' }) {
  return (
    <span style={{ display: 'inline-block', width: 80, height: 8, background: 'rgba(255,255,255,0.08)', borderRadius: 4, verticalAlign: 'middle' }}>
      <span style={{ display: 'block', width: `${Math.min(100, v * 100)}%`, height: '100%', background: color, borderRadius: 4 }} />
    </span>
  );
}

// Both teams' defences are called "Defense" in the pool: label them by team so they can be told apart (and used as keys).
const labelOf = (p) => (p.pos === 'DST' && /^defen[cs]e$/i.test(p.name) ? `${p.team} Defense` : p.name);

export default function ShowdownFieldPartners({ buildPlayers, fieldSize, poolRows }) {
  const [open, setOpen] = useState(false);
  const [cpt, setCpt] = useState('');
  const [flex, setFlex] = useState([]);
  const [res, setRes] = useState(null);
  const [busy, setBusy] = useState(false);

  const names = useMemo(() => [...new Set(poolRows.map(labelOf))].sort(), [poolRows]);
  const taken = new Set([cpt, ...flex]);
  const canRun = (cpt || flex.length > 0) && fieldSize > 0 && !busy;

  const run = async () => {
    setBusy(true);
    const body = { players: buildPlayers().map(p => ({ ...p, name: labelOf(p) })), field_size: Math.round(fieldSize), cpt: cpt || null, flex, top_partners: 14, top_lineups: 10 };
    if (cpt && flex.length === 5) body.lineups = [{ cpt, flex }];
    setRes(await ApiService.getShowdownField(body));
    setBusy(false);
  };

  const addFlex = (n) => { if (n && flex.length < 5 && !taken.has(n)) setFlex([...flex, n]); };
  const lineupCheck = res?.lineup_crowding?.[0];

  return (
    <div style={box}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', cursor: 'pointer' }} onClick={() => setOpen(o => !o)}>
        <h2 style={{ margin: 0, fontSize: '1rem' }}>Field partners — who travels with whom {open ? '▾' : '▸'}</h2>
        <span style={{ fontSize: '0.75rem', color: 'var(--text-muted)' }}>joint ownership of a core · {Number(fieldSize || 0).toLocaleString()}-entry field</span>
      </div>
      {open && (
        <div style={{ marginTop: 12, display: 'flex', flexDirection: 'column', gap: 12 }}>
          {names.length === 0 && (
            <div style={{ color: '#f59e0b', fontSize: '0.85rem' }}>
              No player has ownership yet, so there is no field to model. Load DK salaries (or import ownership) first.
            </div>
          )}
          {names.length > 0 && !poolRows.some(p => p.pos === 'K') && (
            <div style={{ color: '#f59e0b', fontSize: '0.85rem' }}>
              No kickers in this pool. Real fields hold a kicker in roughly 40-50% of lineups, so every number here is
              distorted until DK salaries load and bring them in.
            </div>
          )}
          <div style={{ display: 'flex', gap: 10, flexWrap: 'wrap', alignItems: 'center' }}>
            <label style={{ fontSize: '0.75rem', color: 'var(--text-muted)' }}>Captain&nbsp;
              <select style={sel} value={cpt} onChange={e => setCpt(e.target.value)}>
                <option value="">(any)</option>
                {names.filter(n => !flex.includes(n)).map(n => <option key={n} value={n}>{n}</option>)}
              </select>
            </label>
            <label style={{ fontSize: '0.75rem', color: 'var(--text-muted)' }}>Add flex&nbsp;
              <select style={sel} value="" onChange={e => addFlex(e.target.value)} disabled={flex.length >= 5}>
                <option value="">{flex.length >= 5 ? '(5 chosen)' : '+ player'}</option>
                {names.filter(n => !taken.has(n)).map(n => <option key={n} value={n}>{n}</option>)}
              </select>
            </label>
            {flex.map(n => (
              <span key={n} style={chip}>{n}
                <button onClick={() => setFlex(flex.filter(x => x !== n))} style={{ background: 'none', border: 'none', color: 'inherit', cursor: 'pointer' }}>×</button>
              </span>
            ))}
            <button onClick={run} disabled={!canRun}
              style={{ padding: '6px 14px', borderRadius: 7, border: '1px solid rgba(0,242,254,0.3)', background: 'rgba(0,242,254,0.12)', color: 'var(--accent-primary)', fontWeight: 600, cursor: canRun ? 'pointer' : 'not-allowed' }}>
              {busy ? 'Working…' : 'Show partners'}
            </button>
            {(cpt || flex.length > 0) && <button onClick={() => { setCpt(''); setFlex([]); setRes(null); }} style={{ ...sel, cursor: 'pointer' }}>Clear</button>}
          </div>

          {res?.error && <div style={{ color: '#f87171', fontSize: '0.85rem' }}>{res.error}</div>}

          {res && !res.error && (
            <>
              <div style={{ fontSize: '0.88rem' }}>
                <strong>{pct(res.core_share, 1)}</strong> of the field holds this core
                {' '}(about <strong>{Math.round(res.core_expected_entries).toLocaleString()}</strong> entries
                {' '}of {res.field_size.toLocaleString()}).
                {res.core_share === 0 && ' No legal lineup holds it under these salaries.'}
              </div>

              {lineupCheck && !lineupCheck.error && (
                <div style={{ fontSize: '0.88rem', padding: '8px 10px', borderRadius: 8, background: 'rgba(255,255,255,0.05)' }}>
                  This exact lineup: expected <strong>{lineupCheck.expected_copies.toFixed(1)}</strong> copies in the field
                  {' '}· among the most common lineups holding the top <strong>{pct(lineupCheck.crowd_pct, 1)}</strong> of entries
                  {' '}(lower = more crowded).
                </div>
              )}
              {lineupCheck?.error && <div style={{ color: '#f59e0b', fontSize: '0.85rem' }}>Lineup check: {lineupCheck.error}</div>}

              {res.partners.length > 0 && (
                <div style={{ overflowX: 'auto' }}>
                  <table style={{ borderCollapse: 'collapse' }}>
                    <thead><tr>
                      <th style={th}>Partner</th><th style={th}>Pos</th><th style={th}>Team</th><th style={th}>Salary</th>
                      <th style={th}>In flex</th><th style={th} />
                      {!cpt && <th style={th}>Captain</th>}
                    </tr></thead>
                    <tbody>
                      {res.partners.map(p => (
                        <tr key={p.player}>
                          <td style={td}>{p.player}</td><td style={td}>{p.pos}</td><td style={td}>{p.team}</td>
                          <td style={td}>${p.salary.toLocaleString()}</td>
                          <td style={td}>{pct(p.p_flex)}</td><td style={td}><Bar v={p.p_flex} /></td>
                          {!cpt && <td style={td}>{p.p_captain > 0.005 ? pct(p.p_captain) : '–'}</td>}
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              )}

              {res.completions.length > 0 && (
                <div style={{ overflowX: 'auto' }}>
                  <div style={{ fontSize: '0.72rem', color: 'var(--text-muted)', margin: '4px 0' }}>
                    MOST COMMON LINEUPS WITH THIS CORE (the ones to avoid copying) · expected copies in this contest
                  </div>
                  <table style={{ borderCollapse: 'collapse' }}>
                    <thead><tr><th style={th}>Captain</th><th style={th}>Flex</th><th style={th}>Salary</th><th style={th}>Proj</th><th style={th}>Copies</th></tr></thead>
                    <tbody>
                      {res.completions.map((c, i) => (
                        <tr key={i}>
                          <td style={td}>{c.cpt}</td>
                          <td style={{ ...td, whiteSpace: 'normal' }}>{c.flex.join(', ')}</td>
                          <td style={td}>${c.salary.toLocaleString()}</td><td style={td}>{c.projection}</td>
                          <td style={td}><strong>{c.expected_copies >= 10 ? Math.round(c.expected_copies) : c.expected_copies.toFixed(1)}</strong></td>
                        </tr>
                      ))}
                    </tbody>
                  </table>
                </div>
              )}
              <div style={{ fontSize: '0.7rem', color: 'var(--text-muted)' }}>
                Field model learned on two games ({res.params.tier.replace(/_/g, ' ')} contests; level x{res.params.kappa}): exact copies only, no
                near-duplicates, expected copies roughly ±50%. Pool: {res.pool_size} players with ownership.
              </div>
            </>
          )}
        </div>
      )}
    </div>
  );
}
