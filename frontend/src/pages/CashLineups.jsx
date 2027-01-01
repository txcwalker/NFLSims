import { useState, useEffect, useMemo } from 'react';
import { ApiService } from '../api';
import ProjectionSourceToggle from '../components/ProjectionSourceToggle';

const TEAM_COLORS = {
  ARI: '#97233F', ATL: '#A71930', BAL: '#241773', BUF: '#00338D',
  CAR: '#0085CA', CHI: '#0B162A', CIN: '#FB4F14', CLE: '#311D00',
  DAL: '#003594', DEN: '#FB4F14', DET: '#0076B6', GB: '#203731',
  HOU: '#03202F', IND: '#002C5F', JAX: '#006778', KC: '#E31837',
  LV: '#000000', LAC: '#0080C6', LA: '#003594', MIA: '#008E97',
  MIN: '#4F2683', NE: '#002244', NO: '#D3BC8D', NYG: '#0B2265',
  NYJ: '#125740', PHI: '#004C54', PIT: '#FFB612', SF: '#AA0000',
  SEA: '#002244', TB: '#D50A0A', TEN: '#4B92DB', WAS: '#5A1414'
};

const POS_COLORS = { QB: '#ef4444', RB: '#22c55e', WR: '#3b82f6', TE: '#a855f7', FLEX: '#eab308', DST: '#f97316' };

const cardStyle = {
  background: 'rgba(11, 17, 38, 0.6)',
  border: '1px solid var(--border-glass)',
  borderRadius: '12px',
  padding: '16px',
};

const pillBtnBase = {
  padding: '4px 10px', borderRadius: '20px', fontSize: '0.76rem', fontWeight: 700,
  border: '1px solid rgba(255,255,255,0.08)', background: 'rgba(255,255,255,0.04)',
  color: 'var(--text-muted)', cursor: 'pointer',
};

const inputStyle = {
  background: 'rgba(0,0,0,0.3)', border: '1px solid var(--border-glass)', color: '#fff',
  borderRadius: '6px', padding: '5px 10px', fontSize: '0.82rem', outline: 'none',
};

const SLOT_ORDER = ['QB', 'RB', 'RB', 'WR', 'WR', 'WR', 'TE', 'FLEX', 'DST'];

function getSlottedColumns(slots) {
  const bySlot = { QB: [], RB: [], WR: [], TE: [], FLEX: [], DST: [] };
  slots.forEach(p => { if (bySlot[p.slot]) bySlot[p.slot].push(p); });
  return [bySlot.QB[0], bySlot.RB[0], bySlot.RB[1], bySlot.WR[0], bySlot.WR[1], bySlot.WR[2], bySlot.TE[0], bySlot.FLEX[0], bySlot.DST[0]];
}

const poolKey = (name, team) => `${name}_${team}`;

const SOURCE_LABEL = { sim: 'Our Sims', etr: 'ETR' };

/** Surname for a lineup cell -- skips suffixes, so "Kenneth Walker III" is "Walker". */
const shortName = (name) => name.replace(/\s+(Jr\.?|Sr\.?|II|III|IV|V)$/i, '').split(' ').slice(-1)[0];

/** This slate's own top cash-optimal (pure median, zero-variance) builds --
 * the same output _generate_cash_consensus_lineups() feeds into ownership
 * as a chalk signal, surfaced directly here so overlap across the set is
 * visible at a glance (see WORKLOG discussion: real-world cash consensus
 * is normally "solved" to 1-2 builds by Thursday, occasionally 3-5).
 *
 * Player pool: the solver treats every priced player as a fair cash play,
 * which isn't true (a rookie/backup can look value-efficient on pure salary
 * math but not be a real-world cash play). Laid out like the Optimizer's
 * pool table (search, position filter, sortable columns, lock/exclude per
 * row) but deliberately without anything tournament-specific -- no
 * ownership, ceiling/GPP blend, exposure caps, or contest settings, since
 * cash is just "most median points, zero variance" and nothing else. Rerun
 * re-solves with the current lock/exclude picks and saves them server-side
 * (cash_pool_store) so they're still applied next time this week loads.
 *
 * Inputs: projectionSource ('sim' | 'etr', owned by App and shared with both
 * optimizers; App re-keys this page on it), setProjectionSource, weeks and the
 * app-wide selectedWeek. In ETR mode the server builds both the pool and the
 * lineups; each source keeps its own saved lock/exclude list. */
export default function CashLineups({ projectionSource = 'sim', setProjectionSource, weeks = [], selectedWeek, setSelectedWeek }) {
  const isEtr = projectionSource === 'etr';
  const otherSource = isEtr ? 'sim' : 'etr';
  const [etrInfo, setEtrInfo] = useState(null);
  const [loadFailed, setLoadFailed] = useState(false);
  const [otherEval, setOtherEval] = useState(null);
  const [lineups, setLineups] = useState([]);
  const [loading, setLoading] = useState(false);

  const [allPlayers, setAllPlayers] = useState([]);
  const [excluded, setExcluded] = useState([]);
  const [locked, setLocked] = useState([]);
  // What the lineups table currently reflects (i.e. what was last actually
  // sent to the backend) -- lets a toggle-then-forget-to-Rerun state show up
  // as "pending" instead of silently going stale.
  const [appliedExcluded, setAppliedExcluded] = useState([]);
  const [appliedLocked, setAppliedLocked] = useState([]);
  const [regenerating, setRegenerating] = useState(false);
  const [regenError, setRegenError] = useState('');

  const [poolOpen, setPoolOpen] = useState(true);
  const [playerSearch, setPlayerSearch] = useState('');
  const [posFilter, setPosFilter] = useState('ALL');
  const [sortField, setSortField] = useState('median');
  const [sortAsc, setSortAsc] = useState(false);

  // Post-slate grading (GET /api/eval/cash_lineups) -- loaded alongside, never
  // blocks the lineups table; gradable=false for weeks not yet settled.
  const [cashEval, setCashEval] = useState(null);

  useEffect(() => {
    // No synchronous reset here -- a previous week's grade is ignored via the
    // week check in `graded` until this week's arrives.
    let cancelled = false;
    ApiService.getCashLineupsEval(selectedWeek, projectionSource).then(d => { if (!cancelled) setCashEval(d); });
    ApiService.getCashLineupsEval(selectedWeek, otherSource).then(d => { if (!cancelled) setOtherEval(d); });
    return () => { cancelled = true; };
  }, [selectedWeek, projectionSource, otherSource]);

  useEffect(() => {
    let cancelled = false;
    setLoading(true);
    setRegenError('');
    setLoadFailed(false);
    Promise.all([
      ApiService.getWeekCashLineups(selectedWeek, projectionSource),
      isEtr ? null : ApiService.getWeekProjections(selectedWeek),
    ])
      .then(([cashData, projData]) => {
        if (cancelled) return;
        setLoadFailed(!!cashData.failed);
        setEtrInfo(cashData.etr || null);
        setLineups(cashData.lineups || []);
        setExcluded(cashData.excluded || []);
        setLocked(cashData.locked || []);
        setAppliedExcluded(cashData.excluded || []);
        setAppliedLocked(cashData.locked || []);
        // Main-slate, priced players only -- an off-slate/unpriced player
        // can never actually land in a real DK lineup here anyway (mirrors
        // the Optimizer's own slate-restriction, see buildPlayerPool there).
        const priced = isEtr
          ? (cashData.pool || []).map(p => ({ ...p, dk_score: Math.round(p.projection * 100) / 100 }))
          : (projData.players || []).filter(p => p.is_main && p.salary != null);
        setAllPlayers(priced);
      })
      .catch(() => {
        if (cancelled) return;
        setLoadFailed(true);
        setLineups([]);
        setExcluded([]);
        setLocked([]);
        setAppliedExcluded([]);
        setAppliedLocked([]);
        setAllPlayers([]);
      })
      .finally(() => { if (!cancelled) setLoading(false); });
    return () => { cancelled = true; };
  }, [selectedWeek, projectionSource, isEtr]);

  // How many of these builds each player appears in -- the overlap signal
  // itself, computed the same way the backend does for ownership.
  const appearanceCounts = useMemo(() => {
    const counts = {};
    lineups.forEach(lu => {
      lu.slots.forEach(p => {
        const key = poolKey(p.name, p.team);
        counts[key] = (counts[key] || 0) + 1;
      });
    });
    return counts;
  }, [lineups]);

  // Grades line up with the table row-for-row only if they were computed
  // from the same builds (same saved pool) -- checked by projected totals, so
  // a stale grade never gets painted onto different lineups.
  const graded = useMemo(() => {
    const ours = cashEval?.gradable && cashEval.week === selectedWeek ? cashEval.ours || [] : [];
    const matches = ours.length > 0 && ours.length === lineups.length
      && ours.every((g, i) => Math.abs(g.projected - lineups[i].projected_score) < 0.1);
    return matches ? ours.map(g => ({ ...g, byKey: Object.fromEntries(g.players.map(p => [poolKey(p.name, p.team), p])) })) : null;
  }, [cashEval, lineups, selectedWeek]);
  const benchmarks = useMemo(() => (graded ? cashEval.benchmarks || [] : []), [graded, cashEval]);

  const excludedKeys = useMemo(() => new Set(excluded.map(e => poolKey(e.name, e.team))), [excluded]);
  const lockedKeys = useMemo(() => new Set(locked.map(e => poolKey(e.name, e.team))), [locked]);
  const hasPendingChanges = useMemo(() => {
    const sameSet = (a, b) => a.size === b.size && [...a].every(k => b.has(k));
    const appliedExcludedKeys = new Set(appliedExcluded.map(e => poolKey(e.name, e.team)));
    const appliedLockedKeys = new Set(appliedLocked.map(e => poolKey(e.name, e.team)));
    return !sameSet(excludedKeys, appliedExcludedKeys) || !sameSet(lockedKeys, appliedLockedKeys);
  }, [excludedKeys, lockedKeys, appliedExcluded, appliedLocked]);

  const toggleExclude = (name, team) => {
    const key = poolKey(name, team);
    setExcluded(prev => (
      excludedKeys.has(key) ? prev.filter(e => poolKey(e.name, e.team) !== key) : [...prev, { name, team }]
    ));
    // Excluding and locking the same player at once is a contradiction --
    // excluding always wins and clears any lock.
    if (lockedKeys.has(key)) setLocked(prev => prev.filter(e => poolKey(e.name, e.team) !== key));
  };
  const toggleLock = (name, team) => {
    const key = poolKey(name, team);
    setLocked(prev => (
      lockedKeys.has(key) ? prev.filter(e => poolKey(e.name, e.team) !== key) : [...prev, { name, team }]
    ));
    if (excludedKeys.has(key)) setExcluded(prev => prev.filter(e => poolKey(e.name, e.team) !== key));
  };

  const handleRerun = async () => {
    setRegenerating(true);
    setRegenError('');
    try {
      const data = await ApiService.regenerateCashLineups(selectedWeek, { excluded, locked }, projectionSource);
      setLineups(data.lineups || []);
      setAppliedExcluded(data.excluded || excluded);
      setAppliedLocked(data.locked || locked);
      // The rerun saved a new pool, so the graded builds changed too.
      ApiService.getCashLineupsEval(selectedWeek, projectionSource).then(setCashEval);
    } catch (err) {
      setRegenError(err.message || 'Rerun failed');
    } finally {
      setRegenerating(false);
    }
  };

  // One cash line per week, shared by both sources, so both grades reload.
  const saveCashLine = async (score) => {
    await ApiService.putCashLine(selectedWeek, score);
    const [mine, other] = await Promise.all([
      ApiService.getCashLineupsEval(selectedWeek, projectionSource),
      ApiService.getCashLineupsEval(selectedWeek, otherSource),
    ]);
    setCashEval(mine);
    setOtherEval(other);
  };

  const handleSort = (field) => {
    if (sortField === field) {
      setSortAsc(a => !a);
    } else {
      setSortField(field);
      setSortAsc(field === 'name' || field === 'pos' || field === 'team');
    }
  };

  const visiblePool = useMemo(() => {
    const q = playerSearch.trim().toLowerCase();
    let rows = allPlayers;
    if (posFilter !== 'ALL') rows = rows.filter(p => p.pos === posFilter);
    if (q) rows = rows.filter(p => p.name && p.name.toLowerCase().includes(q));
    const sorted = [...rows].sort((a, b) => {
      let av, bv;
      if (sortField === 'median') { av = a.dk_score ?? -Infinity; bv = b.dk_score ?? -Infinity; }
      else if (sortField === 'salary') { av = a.salary ?? -Infinity; bv = b.salary ?? -Infinity; }
      else { av = (a[sortField] || '').toString(); bv = (b[sortField] || '').toString(); }
      if (av < bv) return sortAsc ? -1 : 1;
      if (av > bv) return sortAsc ? 1 : -1;
      return 0;
    });
    return sorted;
  }, [allPlayers, posFilter, playerSearch, sortField, sortAsc]);

  return (
    <div style={{ flexGrow: 1, paddingBottom: '20px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'flex-start', marginBottom: '16px', flexWrap: 'wrap', gap: '10px' }}>
        <div>
          <h1 style={{ marginBottom: '2px', fontSize: '1.6rem' }}>💰 Cash Lineups</h1>
          <p style={{ fontSize: '0.85rem', color: 'var(--text-muted)', margin: 0 }}>
            This slate's own top {lineups.length || 10} cash-optimal builds — the most {isEtr ? 'ETR' : 'simulated'} points under the salary cap, with no ceiling or ownership weighting. A player highlighted across most or all of them is likely cash chalk.
          </p>
        </div>
        <div style={{ display: 'flex', alignItems: 'center', gap: '8px', flexWrap: 'wrap' }}>
          <ProjectionSourceToggle value={projectionSource} onChange={setProjectionSource} disabled={regenerating} />
          <span style={{ fontWeight: 600, fontSize: '0.85rem', color: 'var(--text-white)', marginLeft: '8px' }}>Week:</span>
          <select
            value={selectedWeek}
            onChange={e => setSelectedWeek(parseInt(e.target.value))}
            style={{
              background: 'rgba(11, 17, 38, 0.6)', border: '1px solid var(--border-glass)',
              color: 'var(--text-white)', borderRadius: '8px', padding: '6px 12px', fontWeight: 600, cursor: 'pointer',
            }}
          >
            {(weeks.length > 0 ? weeks : Array.from({ length: 18 }, (_, i) => i + 1)).map(w => (
              <option key={w} value={w}>{w}</option>
            ))}
          </select>
        </div>
      </div>

      {isEtr && etrInfo && (
        <div style={{ ...cardStyle, marginBottom: '16px', fontSize: '0.8rem', color: etrInfo.available ? 'var(--text-muted)' : '#eab308' }}>
          {etrInfo.available
            ? `ETR file: ${etrInfo.file} (saved ${new Date(etrInfo.file_mtime * 1000).toLocaleString()}) · ${etrInfo.n_omitted} players ETR omits are left out · ${etrInfo.n_added} players only ETR has were added`
              + (etrInfo.n_sim_fallback ? ` · ${etrInfo.n_sim_fallback} players on teams ETR does not cover keep our projection` : '')
            : etrInfo.reason}
        </div>
      )}

      {/* Player pool -- lock/exclude anyone the solver would otherwise treat
          purely on salary/value math, same interaction as the Optimizer's
          pool minus everything tournament-specific. */}
      <div style={{ ...cardStyle, marginBottom: '16px' }}>
        <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', flexWrap: 'wrap', gap: '10px', marginBottom: poolOpen ? '12px' : 0 }}>
          <button
            onClick={() => setPoolOpen(o => !o)}
            style={{
              background: 'transparent', border: 'none', color: 'var(--text-white)',
              fontWeight: 700, fontSize: '0.95rem', cursor: 'pointer', padding: 0,
              display: 'flex', alignItems: 'center', gap: '6px',
            }}
          >
            <span style={{ transform: poolOpen ? 'rotate(90deg)' : 'none', transition: 'transform 0.15s', display: 'inline-block' }}>▶</span>
            Player Pool
            {locked.length > 0 && (
              <span style={{ fontSize: '0.72rem', fontWeight: 700, color: '#eab308', background: 'rgba(234,179,8,0.12)', borderRadius: '10px', padding: '2px 8px' }}>
                {locked.length} locked
              </span>
            )}
            {excluded.length > 0 && (
              <span style={{ fontSize: '0.72rem', fontWeight: 700, color: '#ef4444', background: 'rgba(239,68,68,0.12)', borderRadius: '10px', padding: '2px 8px' }}>
                {excluded.length} excluded
              </span>
            )}
          </button>
          <div style={{ display: 'flex', alignItems: 'center', gap: '10px', flexWrap: 'wrap' }}>
            {hasPendingChanges && (
              <span style={{ fontSize: '0.78rem', color: '#eab308', fontWeight: 600 }}>Pool changed — rerun to apply</span>
            )}
            {regenError && (
              <span style={{ fontSize: '0.78rem', color: '#ef4444', fontWeight: 600 }}>{regenError}</span>
            )}
            <button
              onClick={handleRerun}
              disabled={regenerating || loading}
              style={{
                background: hasPendingChanges ? 'linear-gradient(135deg, #06b6d4, #9d4edd)' : 'rgba(255,255,255,0.06)',
                border: '1px solid var(--border-glass)', color: '#fff', fontWeight: 700,
                fontSize: '0.82rem', padding: '7px 14px', borderRadius: '8px',
                cursor: regenerating || loading ? 'default' : 'pointer',
                opacity: regenerating || loading ? 0.7 : 1, whiteSpace: 'nowrap',
              }}
            >
              {regenerating ? 'Rerunning…' : '🔄 Rerun Cash Lineups'}
            </button>
          </div>
        </div>

        {poolOpen && (
          <>
            <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', flexWrap: 'wrap', gap: '8px', marginBottom: '10px' }}>
              <div style={{ display: 'flex', gap: '4px' }}>
                {['ALL', 'QB', 'RB', 'WR', 'TE', 'DST'].map(pos => (
                  <button key={pos} onClick={() => setPosFilter(pos)} style={{
                    ...pillBtnBase,
                    background: posFilter === pos ? (POS_COLORS[pos] ? POS_COLORS[pos] + '22' : 'rgba(0,242,254,0.15)') : 'rgba(255,255,255,0.04)',
                    color: posFilter === pos ? (POS_COLORS[pos] || 'var(--accent-primary)') : 'var(--text-muted)',
                    borderColor: posFilter === pos ? (POS_COLORS[pos] || 'rgba(0,242,254,0.4)') + '88' : 'rgba(255,255,255,0.08)',
                  }}>{pos}</button>
                ))}
              </div>
              <input
                type="text" placeholder="Search player…"
                value={playerSearch} onChange={e => setPlayerSearch(e.target.value)}
                style={{ ...inputStyle, width: '180px' }}
              />
            </div>

            <div style={{ maxHeight: '50vh', overflowY: 'auto', border: '1px solid rgba(255,255,255,0.05)', borderRadius: '8px' }}>
              <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
                <thead>
                  <tr style={{ position: 'sticky', top: 0, background: '#0c122b', zIndex: 1 }}>
                    <th style={{ width: '28px', textAlign: 'center', padding: '7px 4px', userSelect: 'none' }}>🔒</th>
                    <th style={{ width: '28px', textAlign: 'center', padding: '7px 4px', userSelect: 'none' }}>✕</th>
                    {[
                      ['name', 'Player'], ['pos', 'Pos'], ['team', 'Team'], ['salary', 'Salary'], ['median', isEtr ? 'ETR' : 'Proj'],
                    ].map(([field, label]) => (
                      <th key={field} style={{ cursor: 'pointer', padding: '7px 8px', whiteSpace: 'nowrap' }} onClick={() => handleSort(field)}>
                        {label} {sortField === field ? (sortAsc ? '↑' : '↓') : ''}
                      </th>
                    ))}
                    {isEtr && <th style={{ padding: '7px 8px', fontSize: '0.7rem', color: 'var(--text-muted)' }} title="Our sims' projection, for comparison">Sim</th>}
                    <th style={{ padding: '7px 8px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>Opp</th>
                  </tr>
                </thead>
                <tbody>
                  {visiblePool.length === 0 ? (
                    <tr><td colSpan={isEtr ? 9 : 8} style={{ textAlign: 'center', padding: '30px', color: 'var(--text-muted)' }}>No players match your filters.</td></tr>
                  ) : visiblePool.map(p => {
                    const key = poolKey(p.name, p.team);
                    const isExcluded = excludedKeys.has(key);
                    const isLocked = lockedKeys.has(key);
                    return (
                      <tr key={key} style={{
                        opacity: isExcluded || (p.etr_omitted && !isLocked) ? 0.35 : 1,
                        background: isLocked ? 'rgba(234,179,8,0.06)' : 'transparent',
                        borderBottom: '1px solid rgba(255,255,255,0.04)',
                        transition: 'opacity 0.15s',
                      }}>
                        <td style={{ textAlign: 'center', padding: '5px 4px' }}>
                          <button onClick={() => toggleLock(p.name, p.team)} title={isLocked ? 'Unlock' : 'Lock into every build'} style={{
                            background: isLocked ? 'rgba(234,179,8,0.2)' : 'rgba(255,255,255,0.04)',
                            border: `1px solid ${isLocked ? 'rgba(234,179,8,0.5)' : 'rgba(255,255,255,0.08)'}`,
                            color: isLocked ? '#eab308' : 'var(--text-muted)',
                            borderRadius: '4px', padding: '2px 5px', cursor: 'pointer', fontSize: '0.68rem',
                          }}>🔒</button>
                        </td>
                        <td style={{ textAlign: 'center', padding: '5px 4px' }}>
                          <button onClick={() => toggleExclude(p.name, p.team)} title={isExcluded ? 'Re-include' : 'Exclude from pool'} style={{
                            background: isExcluded ? 'rgba(239,68,68,0.15)' : 'rgba(255,255,255,0.04)',
                            border: `1px solid ${isExcluded ? 'rgba(239,68,68,0.4)' : 'rgba(255,255,255,0.08)'}`,
                            color: isExcluded ? '#ef4444' : 'var(--text-muted)',
                            borderRadius: '4px', padding: '2px 5px', cursor: 'pointer', fontSize: '0.68rem',
                          }}>✕</button>
                        </td>
                        <td style={{ fontWeight: 600, padding: '5px 8px', whiteSpace: 'nowrap' }}>
                          <span style={{ display: 'inline-block', width: '7px', height: '7px', borderRadius: '50%', background: TEAM_COLORS[p.team] || '#888', marginRight: '6px', verticalAlign: 'middle' }} />
                          {p.pos === 'DST' ? `${p.team} DST` : p.name}
                          {p.etr_omitted && <span style={{ marginLeft: '6px', fontSize: '0.65rem', color: '#eab308' }}>ETR omits</span>}
                          {p.etr_only && <span style={{ marginLeft: '6px', fontSize: '0.65rem', color: '#eab308' }}>ETR only</span>}
                        </td>
                        <td style={{ padding: '5px 6px' }}>
                          <span style={{
                            padding: '2px 5px', borderRadius: '4px', fontSize: '0.68rem', fontWeight: 700,
                            background: (POS_COLORS[p.pos] || '#888') + '22',
                            color: POS_COLORS[p.pos] || '#888',
                            border: `1px solid ${POS_COLORS[p.pos] || '#888'}44`,
                          }}>{p.pos}</span>
                        </td>
                        <td style={{ padding: '5px 6px', fontWeight: 600 }}>{p.team}</td>
                        <td style={{ padding: '5px 6px', fontWeight: 600 }}>{p.salary == null ? '—' : `$${p.salary.toLocaleString()}`}</td>
                        <td style={{ padding: '5px 6px', fontWeight: 700, color: 'var(--accent-primary)' }}>{p.dk_score ?? '—'}</td>
                        {isEtr && <td style={{ padding: '5px 6px', color: 'var(--text-muted)' }}>{p.sim_mean ?? '—'}</td>}
                        <td style={{ padding: '5px 6px', fontSize: '0.75rem', color: 'var(--text-muted)', whiteSpace: 'nowrap' }}>{p.opponent}</td>
                      </tr>
                    );
                  })}
                </tbody>
              </table>
            </div>
          </>
        )}
      </div>

      {!loading && cashEval?.gradable && cashEval.week === selectedWeek && (graded
        ? (
          <>
            <EvalSummaryStrip summary={cashEval.summary} />
            <CashLineBox key={`${selectedWeek}_${cashEval.summary?.cash_line}`} value={cashEval.summary?.cash_line} onSave={saveCashLine} />
            {otherEval?.gradable && otherEval.week === selectedWeek && (
              <SourceComparison rows={[
                [SOURCE_LABEL[projectionSource], cashEval.summary],
                [SOURCE_LABEL[otherSource], otherEval.summary],
              ]} />
            )}
          </>
        )
        : (
          <div style={{ ...cardStyle, marginBottom: '16px', fontSize: '0.8rem', color: '#eab308' }}>
            This week has results, but the builds below differ from the ones that were graded (pool changed?) — reload to re-grade.
          </div>
        ))}

      {loading ? (
        <div style={{ ...cardStyle, textAlign: 'center', padding: '40px', color: 'var(--text-muted)' }}>
          Generating cash-optimal builds… (first load of the week can take a bit — 10 ILP solves)
        </div>
      ) : lineups.length === 0 ? (
        <div style={{ ...cardStyle, textAlign: 'center', padding: '40px', color: loadFailed ? '#ef4444' : 'var(--text-muted)' }}>
          {loadFailed ? 'Cash lineups failed to load. Check that the backend is running, then reload.' : 'No cash lineups available for this week yet.'}
        </div>
      ) : (
        <div style={{ ...cardStyle, overflowX: 'auto' }}>
          <table style={{ width: '100%', borderCollapse: 'collapse', fontSize: '0.8rem' }}>
            <thead>
              <tr style={{ borderBottom: '1px solid var(--border-glass)' }}>
                <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>#</th>
                {SLOT_ORDER.map((slot, i) => (
                  <th key={`${slot}${i}`} style={{ padding: '7px 6px', fontSize: '0.68rem', color: POS_COLORS[slot] || 'var(--text-muted)' }}>{slot}</th>
                ))}
                <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>{isEtr ? 'ETR' : 'Proj'}</th>
                <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>Salary</th>
                {graded && <>
                  <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>Actual</th>
                  <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}>vs Proj</th>
                  <th style={{ padding: '7px 6px', fontSize: '0.7rem', color: 'var(--text-muted)' }}
                    title="Where the actual score landed among this exact lineup's own sim runs (50 = right on its median)">Sim %ile</th>
                </>}
              </tr>
            </thead>
            <tbody>
              {lineups.map((lu, idx) => {
                const cols = getSlottedColumns(lu.slots);
                const g = graded?.[idx];
                return (
                  <tr key={idx} style={{ borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
                    <td style={{ padding: '6px 6px', fontWeight: 700, color: 'var(--text-muted)' }}>{idx + 1}</td>
                    {cols.map((p, i) => {
                      if (!p) return <td key={i} style={{ padding: '5px 6px', color: 'rgba(255,255,255,0.2)' }}>—</td>;
                      const key = poolKey(p.name, p.team);
                      const count = appearanceCounts[key] || 0;
                      const isConsensus = count >= Math.max(2, Math.ceil(lineups.length * 0.6));
                      const isLocked = lockedKeys.has(key);
                      const displayName = p.pos === 'DST' ? `${p.team} DST` : shortName(p.name);
                      return (
                        <td key={i} style={{
                          padding: '5px 6px', whiteSpace: 'nowrap',
                          background: isConsensus ? 'rgba(34,197,94,0.08)' : 'transparent',
                          borderRadius: '4px',
                        }} title={`In ${count}/${lineups.length} of this slate's top cash builds${gradeTitle(g?.byKey[key])}`}>
                          <span style={{ display: 'inline-block', width: '6px', height: '6px', borderRadius: '50%', background: TEAM_COLORS[p.team] || '#888', marginRight: '4px', verticalAlign: 'middle' }} />
                          <span style={{ fontWeight: isConsensus ? 700 : 600, color: isConsensus ? '#22c55e' : 'var(--text-white)' }}>{displayName}</span>
                          {isLocked && <span title="Locked" style={{ marginLeft: '3px', fontSize: '0.65rem' }}>🔒</span>}
                          {g && <PlayerActual gp={g.byKey[key]} />}
                        </td>
                      );
                    })}
                    <td style={{ padding: '6px 6px', color: 'var(--accent-primary)', fontWeight: 600 }}>{lu.projected_score}</td>
                    <td style={{ padding: '6px 6px', color: 'var(--text-muted)' }}>${lu.total_salary?.toLocaleString()}</td>
                    {g && <GradeCells g={g} />}
                  </tr>
                );
              })}
              {benchmarks.map((b, bi) => (
                // Benchmark lineup (hand-entered, data/eval/{year}/benchmark_cash_lineups.json),
                // projected by OUR sims so its Median is comparable to the rows above.
                <tr key={`bench${bi}`} style={{ borderTop: bi === 0 ? '2px solid rgba(234,179,8,0.35)' : undefined, background: 'rgba(234,179,8,0.05)' }}>
                  <td style={{ padding: '6px 6px', fontWeight: 700, color: '#eab308', fontSize: '0.7rem', whiteSpace: 'nowrap' }} title={b.source ? `Entered: ${b.source}` : undefined}>{b.label}</td>
                  {getSlottedColumns(b.players).map((p, i) => {
                    if (!p) return <td key={i} style={{ padding: '5px 6px', color: 'rgba(255,255,255,0.2)' }}>—</td>;
                    const n = appearanceCounts[poolKey(p.name, p.team)] || 0;
                    return (
                      <td key={i} style={{ padding: '5px 6px', whiteSpace: 'nowrap' }}
                        title={`${n ? `In ${n}/${lineups.length} of our builds` : 'Not in any of our builds'}${gradeTitle(p)}`}>
                        <span style={{ display: 'inline-block', width: '6px', height: '6px', borderRadius: '50%', background: TEAM_COLORS[p.team] || '#888', marginRight: '4px', verticalAlign: 'middle' }} />
                        <span style={{ fontWeight: 600, color: n ? 'var(--text-white)' : '#eab308' }}>{p.pos === 'DST' ? `${p.team} DST` : shortName(p.name)}</span>
                        <PlayerActual gp={p} />
                      </td>
                    );
                  })}
                  <td style={{ padding: '6px 6px', color: 'var(--accent-primary)', fontWeight: 600 }} title={`${SOURCE_LABEL[projectionSource]} projection for this lineup`}>{b.projected ?? '—'}</td>
                  <td style={{ padding: '6px 6px', color: 'var(--text-muted)' }}>{b.salary ? `$${b.salary.toLocaleString()}` : '—'}</td>
                  <GradeCells g={b} />
                </tr>
              ))}
            </tbody>
          </table>
          {graded && (
            <div style={{ fontSize: '0.72rem', color: 'var(--text-muted)', marginTop: '8px' }}>
              Small number under each player = real DK points (green beat our projection, red missed; hover for both).
              {benchmarks.length > 0 && ` Gold row = benchmark lineup, projected with ${isEtr ? 'ETR' : 'our sim'} numbers; gold names are players in none of these builds.`}
            </div>
          )}
        </div>
      )}

      {graded && (cashEval.summary?.benchmarks || []).map(bs => (
        <BenchmarkComparison key={bs.label} bs={bs} />
      ))}

      <SeasonComparison source={projectionSource} />
    </div>
  );
}

const diffColor = (v) => (v == null ? 'var(--text-muted)' : v > 0 ? '#22c55e' : v < 0 ? '#ef4444' : 'var(--text-muted)');
const signed = (v, d = 1) => (v == null ? '—' : `${v > 0 ? '+' : ''}${Number(v).toFixed(d)}`);

/** Tooltip suffix for a graded player: " · proj 14.2 → actual 22.6 (source)". */
function gradeTitle(gp) {
  if (!gp) return '';
  const src = gp.source === 'dk' ? '' : gp.source === 'nflverse' ? ' (nflverse — nobody rostered him)' : ' (no real score found)';
  return ` · proj ${gp.projection ?? '—'} → actual ${gp.actual ?? '—'}${src}`;
}

/** The small real-points line under a player's name in a lineup cell.
 * Input: gp -- that player's graded row from /api/eval/cash_lineups. */
function PlayerActual({ gp }) {
  if (!gp) return null;
  return (
    <div style={{ fontSize: '0.68rem', fontWeight: 700, color: diffColor(gp.diff), paddingLeft: '10px' }}>
      {gp.actual == null ? '—' : gp.actual.toFixed(1)}
      {gp.source !== 'dk' && <span style={{ color: '#eab308' }}>*</span>}
    </div>
  );
}

/** Actual / vs-projection / sim-percentile cells for one graded lineup row. */
function GradeCells({ g }) {
  const pct = g.sim?.actual_percentile;
  return (
    <>
      <td style={{ padding: '6px 6px', fontWeight: 700, color: 'var(--text-white)' }}
        title={g.missing?.length ? `No real score for: ${g.missing.join(', ')} (counted 0)` : undefined}>
        {g.actual.toFixed(1)}{g.missing?.length ? <span style={{ color: '#eab308' }}>*</span> : null}
        {g.cashed != null && (
          <span style={{ marginLeft: '5px', color: g.cashed ? '#22c55e' : '#ef4444' }}
            title={g.cashed ? 'At or above the cash line' : 'Below the cash line'}>{g.cashed ? '✓' : '✗'}</span>
        )}
      </td>
      <td style={{ padding: '6px 6px', fontWeight: 700, color: diffColor(g.diff) }}>{signed(g.diff)}</td>
      <td style={{ padding: '6px 6px', fontWeight: 600, color: pct == null ? 'var(--text-muted)' : pct >= 50 ? '#22c55e' : pct < 20 ? '#ef4444' : 'var(--text-white)' }}
        title={g.sim ? `Beat ${pct}% of this lineup's sim runs · sim P10 ${g.sim.p10} / P50 ${g.sim.p50} / P90 ${g.sim.p90}` : 'No percentile: at least one player in this lineup has no sim runs'}>
        {pct == null ? '—' : Math.round(pct)}
      </td>
    </>
  );
}

/** Week roll-up above the table. Input: summary -- cash_lineup_eval.summarize(). */
function EvalSummaryStrip({ summary }) {
  const tile = (label, value, sub, color) => (
    <div key={label} style={{ minWidth: '130px' }}>
      <div style={{ fontSize: '0.68rem', color: 'var(--text-muted)', textTransform: 'uppercase', letterSpacing: '0.04em' }}>{label}</div>
      <div style={{ fontSize: '1.15rem', fontWeight: 800, color: color || 'var(--text-white)' }}>{value}</div>
      {sub && <div style={{ fontSize: '0.72rem', color: 'var(--text-muted)' }}>{sub}</div>}
    </div>
  );
  return (
    <div style={{ ...cardStyle, marginBottom: '16px', display: 'flex', gap: '28px', flexWrap: 'wrap', alignItems: 'flex-start' }}>
      <div style={{ fontWeight: 700, fontSize: '0.9rem', color: 'var(--text-white)', alignSelf: 'center' }}>📋 Results</div>
      {tile('Our builds (avg)', `${summary.avg_projected} → ${summary.avg_actual}`, 'projected → actual')}
      {tile('vs projection', signed(summary.avg_diff), 'avg per build', diffColor(summary.avg_diff))}
      {tile('Beat projection', `${summary.n_beat_projection}/${summary.n}`, 'builds')}
      {tile('Top build', `${summary.top_build?.actual}`, `projected ${summary.top_build?.projected} · best of ${summary.n}: ${summary.best_actual}`)}
      {summary.cash_line != null && tile('Cashed', `${summary.n_cashed}/${summary.n}`, `line ${summary.cash_line}`)}
      {(summary.benchmarks || []).map(b => tile(
        b.label, `${b.actual}`,
        `${b.projected == null ? 'no projection (a player we never priced)' : `proj ${b.projected}`} · ${b.n_ours_beat_it}/${summary.n} builds beat it${b.h2h_win_pct == null ? '' : ` · won ${b.h2h_win_pct}% of H2H`}${b.cashed == null ? '' : b.cashed ? ' · cashed' : ' · missed'}`,
        '#eab308',
      ))}
    </div>
  );
}

/** Type in the lowest score that cashed this week. Inputs: value (saved line or
 * null), onSave(number | null) -- may throw; the message is shown. */
function CashLineBox({ value, onSave }) {
  const [text, setText] = useState(value == null ? '' : String(value));
  const [error, setError] = useState('');
  const [saving, setSaving] = useState(false);
  const submit = async (e) => {
    e.preventDefault();
    const score = text.trim() === '' ? null : Number(text);
    if (score != null && !Number.isFinite(score)) { setError('Enter a number'); return; }
    setSaving(true);
    setError('');
    try { await onSave(score); } catch (err) { setError(err.message || 'Save failed'); }
    setSaving(false);
  };
  return (
    <form onSubmit={submit} style={{ ...cardStyle, marginBottom: '16px', display: 'flex', alignItems: 'center', gap: '10px', flexWrap: 'wrap', fontSize: '0.8rem' }}>
      <label htmlFor="cash-line" style={{ fontWeight: 700, color: 'var(--text-white)' }}>Cash line</label>
      <input id="cash-line" type="number" step="0.01" min="0" max="400" value={text} onChange={e => setText(e.target.value)}
        placeholder="e.g. 128.5" style={{ ...inputStyle, width: '110px' }} />
      <button type="submit" disabled={saving} style={{ ...pillBtnBase, color: 'var(--text-white)', padding: '6px 14px' }}>
        {saving ? 'Saving…' : 'Save'}
      </button>
      <span style={{ color: 'var(--text-muted)' }}>Lowest score that cashed in a 50/50 or double-up this week. Leave blank to clear.</span>
      {error && <span style={{ color: '#ef4444', fontWeight: 600 }}>{error}</span>}
    </form>
  );
}

/** Both sources' week results side by side. Input: rows [[label, summary], ...]. */
function SourceComparison({ rows }) {
  const hasLine = rows.some(([, s]) => s.cash_line != null);
  const head = ['Source', 'Avg projected', 'Avg actual', 'Top build', 'Best build', ...(hasLine ? ['Cashed'] : [])];
  return (
    <div style={{ ...cardStyle, marginBottom: '16px', overflowX: 'auto' }}>
      <table style={{ borderCollapse: 'collapse', fontSize: '0.8rem', minWidth: '420px' }}>
        <thead>
          <tr>{head.map(h => <th key={h} style={{ textAlign: 'left', padding: '4px 14px 4px 0', fontSize: '0.7rem', color: 'var(--text-muted)' }}>{h}</th>)}</tr>
        </thead>
        <tbody>
          {rows.map(([label, s]) => (
            <tr key={label}>
              {[label, s.avg_projected, s.avg_actual, s.top_build?.actual, s.best_actual, ...(hasLine ? [`${s.n_cashed}/${s.n}`] : [])]
                .map((v, i) => <td key={i} style={{ padding: '4px 14px 4px 0', fontWeight: i === 0 ? 700 : 600 }}>{v}</td>)}
            </tr>
          ))}
        </tbody>
      </table>
    </div>
  );
}

/** Every graded week: our builds' real points next to the benchmark lineup's.
 * Input: source ('sim' | 'etr'). Loads on its own so it never delays the week. */
function SeasonComparison({ source }) {
  const [data, setData] = useState(null);
  useEffect(() => {
    let cancelled = false;
    ApiService.getCashSeason(source).then(d => { if (!cancelled) setData(d); });
    return () => { cancelled = true; };
  }, [source]);

  const box = { ...cardStyle, marginTop: '16px', overflowX: 'auto', fontSize: '0.8rem' };
  if (!data) return <div style={{ ...box, color: 'var(--text-muted)' }}>Loading the season comparison… (the first load reads every week and can take a minute)</div>;
  if (data.loadError) return <div style={{ ...box, color: '#ef4444' }}>Season comparison failed to load: {data.loadError}</div>;
  const t = data.totals;
  const label = data.rows.find(r => r.label)?.label || 'Benchmark';
  const th = { textAlign: 'left', padding: '5px 16px 5px 0', fontSize: '0.7rem', color: 'var(--text-muted)' };
  const td = { padding: '4px 16px 4px 0', fontWeight: 600, whiteSpace: 'nowrap' };
  const pts = (v) => (v == null ? '—' : v.toFixed(1));
  const vs = (v, bench) => (bench == null ? 'var(--text-white)' : v > bench ? '#22c55e' : '#ef4444');
  const heads = ['Week', label, 'H2H won', 'Our top build', 'Our avg build', 'Our best (hindsight)', `Builds that beat ${label}`, 'Shared with top build'];
  return (
    <div style={box}>
      <h2 style={{ margin: '0 0 4px', fontSize: '1rem' }}>Season: {SOURCE_LABEL[source]} vs {label}</h2>
      {t && (
        <p style={{ margin: '0 0 10px', color: 'var(--text-muted)' }}>
          Over {t.weeks} week{t.weeks === 1 ? '' : 's'} with both: our top build averaged {pts(t.top)} to {label}'s {pts(t.bench)} and beat that lineup {t.top_beat_weeks} of {t.weeks} times.
        </p>
      )}
      <table style={{ borderCollapse: 'collapse' }}>
        <thead><tr>{heads.map(h => <th key={h} style={th}>{h}</th>)}</tr></thead>
        <tbody>
          {data.rows.map(r => (
            <tr key={r.week} style={{ borderTop: '1px solid rgba(255,255,255,0.04)' }}>
              <td style={td}>{r.week}{r.rebuilt ? <span title="Our lineups were rebuilt after the games, from pre-game sims"> †</span> : null}</td>
              <td style={{ ...td, color: '#eab308' }}>{r.bench == null ? 'did not play' : pts(r.bench)}</td>
              <td style={td}>{r.h2h_win_pct == null ? '—' : `${r.h2h_win_pct}%`}</td>
              <td style={{ ...td, color: vs(r.top, r.bench) }}>{pts(r.top)}</td>
              <td style={{ ...td, color: vs(r.avg, r.bench) }}>{pts(r.avg)}</td>
              <td style={td}>{pts(r.best)}</td>
              <td style={td}>{r.n_beat_bench == null ? '—' : `${r.n_beat_bench}/${r.n}`}</td>
              <td style={td}>{r.shared == null ? '—' : `${r.shared}/9`}</td>
            </tr>
          ))}
          {t && (
            <tr style={{ borderTop: '2px solid var(--border-glass)' }}>
              <td style={td}>Average</td>
              <td style={{ ...td, color: '#eab308' }}>{pts(t.bench)}</td>
              <td style={td}>{t.h2h_win_pct == null ? '—' : `${t.h2h_win_pct.toFixed(1)}%`}</td>
              <td style={{ ...td, color: vs(t.top, t.bench) }}>{pts(t.top)}</td>
              <td style={{ ...td, color: vs(t.avg, t.bench) }}>{pts(t.avg)}</td>
              <td style={td}>{pts(t.best)}</td>
              <td style={td}>{t.n_beat_bench}/{t.n_builds}</td>
              <td style={td} />
            </tr>
          )}
        </tbody>
      </table>
      {data.rows.some(r => r.rebuilt) && (
        <div style={{ fontSize: '0.72rem', color: 'var(--text-muted)', marginTop: '8px' }}>† Rebuilt after the games from pre-game sims, so later roster edits may have shaped the player pool.</div>
      )}
      {data.errors.map(e => <div key={e.week} style={{ color: '#ef4444', marginTop: '6px' }}>Week {e.week} failed to load: {e.error}</div>)}
    </div>
  );
}

/** Our top build vs one benchmark lineup, split into shared players and each
 * side's unique picks with their real points -- the unique picks are where
 * the week was won or lost. Input: bs -- one summary.benchmarks entry. */
function BenchmarkComparison({ bs }) {
  const total = (ps) => ps.reduce((a, p) => a + (p.actual || 0), 0);
  const col = (title, players, color) => (
    <div style={{ flex: '1 1 220px' }}>
      <div style={{ fontSize: '0.75rem', fontWeight: 700, color, marginBottom: '6px' }}>
        {title} <span style={{ color: 'var(--text-muted)', fontWeight: 600 }}>· {players.length} · {total(players).toFixed(1)} pts</span>
      </div>
      {players.length === 0 ? <div style={{ fontSize: '0.78rem', color: 'var(--text-muted)' }}>—</div> : players.map(p => (
        <div key={`${p.name}_${p.team}`} style={{ display: 'flex', justifyContent: 'space-between', fontSize: '0.8rem', padding: '2px 0', borderBottom: '1px solid rgba(255,255,255,0.04)' }}>
          <span>
            <span style={{ display: 'inline-block', width: '6px', height: '6px', borderRadius: '50%', background: TEAM_COLORS[p.team] || '#888', marginRight: '6px', verticalAlign: 'middle' }} />
            {p.pos === 'DST' ? `${p.team} DST` : p.name} <span style={{ color: 'var(--text-muted)', fontSize: '0.7rem' }}>{p.pos}</span>
          </span>
          <span style={{ fontWeight: 700 }}>{p.actual == null ? '—' : p.actual.toFixed(1)}</span>
        </div>
      ))}
    </div>
  );
  const edge = total(bs.only_ours) - total(bs.only_theirs);
  return (
    <div style={{ ...cardStyle, marginTop: '16px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', flexWrap: 'wrap', gap: '8px', marginBottom: '10px' }}>
        <h2 style={{ margin: 0, fontSize: '1rem' }}>Our top build vs {bs.label}</h2>
        <span style={{ fontSize: '0.82rem', fontWeight: 700, color: diffColor(bs.top_build_minus_benchmark) }}>
          {signed(bs.top_build_minus_benchmark)} pts overall · unique picks {signed(edge)}
        </span>
      </div>
      <div style={{ display: 'flex', gap: '24px', flexWrap: 'wrap' }}>
        {col('Only ours', bs.only_ours, 'var(--accent-primary)')}
        {col(`Only ${bs.label}`, bs.only_theirs, '#eab308')}
        {col('Shared', bs.shared, 'var(--text-white)')}
      </div>
    </div>
  );
}
