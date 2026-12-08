// Shared by pages/Optimizer.jsx (Classic), components/ClassicLineupAnalysis.jsx and
// pages/Shortlist.jsx -- the colors, styles, player-pool builder and DK
// export helpers that used to live inside Optimizer.jsx. Moved verbatim (2026-10-08)
// when the results view was extracted so the Shortlist page could reuse it.
import { ALL_ROSTERS } from './allRosters';

// ─── Team Colors ─────────────────────────────────────────────────────────────
export const TEAM_COLORS = {
  ARI: '#97233F', ATL: '#A71930', BAL: '#241773', BUF: '#00338D',
  CAR: '#0085CA', CHI: '#0B162A', CIN: '#FB4F14', CLE: '#311D00',
  DAL: '#003594', DEN: '#FB4F14', DET: '#0076B6', GB:  '#203731',
  HOU: '#03202F', IND: '#002C5F', JAX: '#006778', KC:  '#E31837',
  LV:  '#888888', LAC: '#0080C6', LAR: '#003594', MIA: '#008E97',
  MIN: '#4F2683', NE:  '#002244', NO:  '#D3BC8D', NYG: '#0B2265',
  NYJ: '#125740', PHI: '#004C54', PIT: '#FFB612', SF:  '#AA0000',
  SEA: '#002244', TB:  '#D50A0A', TEN: '#4B92DB', WAS: '#5A1414'
};

export const POS_COLORS = {
  QB: '#ef4444', RB: '#22c55e', WR: '#3b82f6', TE: '#a855f7', DST: '#f97316'
};


// ─── Styles ───────────────────────────────────────────────────────────────────
export const cardStyle = {
  background: 'rgba(255,255,255,0.04)',
  border: '1px solid rgba(255,255,255,0.08)',
  borderRadius: '12px',
  padding: '16px',
};

export const inputStyle = {
  background: 'rgba(255,255,255,0.06)',
  border: '1px solid rgba(255,255,255,0.1)',
  color: 'white',
  borderRadius: '6px',
  padding: '5px 8px',
  width: '100%',
  fontSize: '0.85rem',
  outline: 'none',
};

export const labelStyle = {
  fontSize: '0.72rem',
  fontWeight: 600,
  color: 'var(--text-muted)',
  marginBottom: '3px',
  display: 'block',
  textTransform: 'uppercase',
  letterSpacing: '0.05em',
};

export const sectionTitleStyle = {
  fontSize: '0.68rem',
  fontWeight: 700,
  color: 'var(--accent-primary)',
  textTransform: 'uppercase',
  letterSpacing: '0.1em',
  marginBottom: '8px',
  marginTop: '2px',
  paddingBottom: '5px',
  borderBottom: '1px solid rgba(255,255,255,0.06)',
};

export const pillBtnBase = {
  border: '1px solid rgba(255,255,255,0.12)',
  borderRadius: '6px',
  padding: '3px 7px',
  fontSize: '0.72rem',
  fontWeight: 600,
  cursor: 'pointer',
  transition: 'all 0.15s',
};

// ─── Helpers ─────────────────────────────────────────────────────────────────
export function buildGameMap(games) {
  const map = {};
  if (!games || !games.length) return map;
  for (const g of games) {
    const label = `${g.away_team}@${g.home_team}`;
    map[g.away_team] = label;
    map[g.home_team] = label;
  }
  return map;
}

/** ETR mode (2026-12-06): overlay ETR projections on a sim-built pool.
 *
 * Inputs: pool (buildPlayerPool output), etr (GET /api/etr/projections payload;
 * `matches` keyed `${name}_${team}` -> { mean, ceiling }).
 * Output: a new pool array; matched players carry ETR's numbers. A player ETR
 * omits whose TEAM ETR does cover (`etr.teams`) is ZEROED (`etrOmitted: true`,
 * every projection field 0; Optimizer.jsx also auto-excludes him) -- Cam's rule
 * 2026-12-06: ETR leaves out players it doesn't expect to play, so the sim's role
 * for them (e.g. a bogus RB2 share) must not leak into ETR mode. Players on a team
 * ETR has no rows for keep their sim projection (`etr: false`).
 *
 * ETR gives a MEAN and a ceiling only. A matched player's whole sim distribution
 * (percentile curve, p25..p95) is multiplied by k = etrMean / simMean, so its mean
 * becomes ETR's while shape/skew stay the sim's -- the median `projection` follows
 * from that shape, which is why a mean is NOT dropped straight into the median
 * field. This is the same multiplicative rescale /api/optimize applies to a
 * player's per-iteration sim scores when `projection` is edited, so the field-sim
 * EV/ITM metrics stay consistent with what the pool shows. ETR's own ceiling
 * replaces p95 (the 'ceiling' objective's input). A player with no sim
 * distribution just takes ETR's mean as his projection. */
export function applyEtrProjections(pool, etr) {
  const matches = etr?.matches || {};
  const r1 = v => (v == null ? v : parseFloat(v.toFixed(1)));
  const etrTeams = new Set(etr?.teams || []);
  const scaled = pool.map(p => {
    const m = matches[`${p.name}_${p.team}`];
    if (!m || m.mean == null) {
      if (etrTeams.has(p.team)) {
        const z = a => (Array.isArray(a) ? a.map(() => 0) : a);
        return {
          ...p, etr: true, etrOmitted: true, etrMean: 0, etrCeiling: 0, simMean: p.mean,
          projection: 0, mean: 0, p25: 0, p40: 0, p50: 0, p75: 0, p95: 0,
          dk_pcts_all: z(p.dk_pcts_all), fd_pcts_all: z(p.fd_pcts_all),
        };
      }
      return { ...p, etr: false };
    }
    // Scale by the mean of the CURVE we are rescaling, not the player's reported mean:
    // for a DST the week_sim_results curve was a two-defense blend (see the (Player,
    // Team) note in app.py), so dk_points and the curve disagreed (ARI 4.45 vs 7.43)
    // and k = etrMean / dk_points left the median far from ETR's mean (Proj 9.7 vs 7.3).
    const curve = Array.isArray(p.dk_pcts_all) && p.dk_pcts_all.length > 1 ? p.dk_pcts_all : null;
    const simMean = curve ? curve.reduce((a, v) => a + v, 0) / curve.length : p.mean;
    const out = { ...p, etr: true, etrMean: m.mean, etrCeiling: m.ceiling ?? null, simMean };
    if (p.hasPcts && simMean > 1 && p.p50 != null) {
      const k = m.mean / simMean;
      out.projection = r1(p.p50 * k);
      out.p25 = r1(p.p25 * k); out.p40 = r1(p.p40 * k); out.p50 = r1(p.p50 * k);
      out.p75 = r1(p.p75 * k);
      const scaledP95 = p.p95 * k;
      out.p95 = r1(m.ceiling != null ? Math.max(m.ceiling, out.p75) : scaledP95);
      out.mean = r1(m.mean);
      out.dk_pcts_all = p.dk_pcts_all ? p.dk_pcts_all.map(v => v * k) : p.dk_pcts_all;
    } else {
      out.projection = r1(m.mean);
      out.mean = r1(m.mean);
    }
    return out;
  });
  return scaled.concat(etrOnlyPlayers(scaled, etr));
}

/** ETR is the source of truth for who plays (Cam, 2026-12-06): players the sim has
 * no one for (wrong starting QB, an IR player ETR says is back...) are ADDED to the
 * ETR pool from `etr.etr_only` -- ETR's salary, mean and ceiling, nothing from the sim.
 *
 * Only teams already in the pool are used, so a smaller DK slate never gets main-slate
 * players. Each has no sim distribution (`hasPcts` still true, shape borrowed): the
 * p25/p40/p50/p75 curve is the median ratio-to-mean of the same-position MATCHED
 * players, p95 is ETR's ceiling. The server gives a player with no sim rows an
 * independent draw, so he has no correlation with his teammates (a stack with an
 * injected QB gets no correlation credit). `dk_id` is null: ETR's `id` column is
 * NOT DK's draftableId (off by one), so a DK upload carries the name for these.
 * Ownership is ETR's Large Field number. */
function etrOnlyPlayers(scaled, etr) {
  const poolTeams = new Set(scaled.map(p => p.team));
  const have = new Set(scaled.map(p => p.id));
  const med = a => { const s = [...a].sort((x, y) => x - y); return s.length ? s[Math.floor(s.length / 2)] : null; };
  const shape = {};   // pos -> { p25, p40, p50, p75 } as ratios of the mean
  for (const pos of ['QB', 'RB', 'WR', 'TE', 'DST']) {
    const ok = scaled.filter(p => p.pos === pos && p.etr && !p.etrOmitted && p.hasPcts && p.mean > 1 && p.p50 != null);
    const r = k => med(ok.map(p => p[k] / p.mean));
    shape[pos] = { p25: r('p25'), p40: r('p40'), p50: r('p50'), p75: r('p75') };
  }
  const r1 = v => parseFloat(v.toFixed(1));
  const out = [];
  for (const e of etr?.etr_only || []) {
    const id = `${e.name}_${e.team}`;
    if (!poolTeams.has(e.team) || have.has(id)) continue;
    const sh = shape[e.pos] || {};
    const at = k => (sh[k] != null ? r1(e.mean * sh[k]) : r1(e.mean));
    const p75 = at('p75');
    out.push({
      id, name: e.name, pos: e.pos, team: e.team, salary: e.salary, game: e.game,
      projection: at('p50'), simProjection: null, simMean: null,
      p25: at('p25'), p40: at('p40'), p50: at('p50'), p75,
      p95: r1(Math.max(e.ceiling ?? 0, p75)),
      mean: r1(e.mean), hasPcts: true,
      locked: false, excluded: false, ownershipPct: e.own ?? null, optimal_pct: null,
      dk_pcts_all: null, fd_pcts_all: null, dk_id: null, dk_name: null,
      etr: true, etrOnly: true, etrMean: e.mean, etrCeiling: e.ceiling ?? null,
    });
  }
  return out;
}

/** ETR mode for the SHOWDOWN pool.
 *
 * Inputs: rows (Showdown pool rows: id, pos, team, simProjection, p85, ceiling,
 * dk_pcts_all), etr (POST /api/etr/showdown payload; `matches` keyed row.id).
 * Output: new rows with ETR applied to the sim baseline fields, plus
 * `etrK` (the factor a Game-Read conditioned distribution must be multiplied by;
 * null = this row's curve is borrowed, so ignore its own conditioned sim).
 *
 * Matched with a usable sim curve (median > 1): the curve is scaled so its mean is
 * ETR's. Matched without one (DK-only add, or a player the sim barely uses): the
 * shape of the same-position matched players is borrowed. Omitted by ETR on a
 * covered team: zeroed (`etrOmitted`). Kickers/DST are only "omitted" when the
 * file lists that team's K/DST at all -- an export with no kickers must not
 * delete them. When the file carries ownership (Showdown export), it replaces
 * our model's: FLEX = Total Own - CPT Own; a hand override still wins. */
export function applyEtrShowdown(rows, etr) {
  if (!etr?.available) return rows;
  const matches = etr.matches || {};
  const teams = new Set(etr.teams || []);
  const teamPos = new Set(etr.team_positions || []);
  const r1 = v => parseFloat(v.toFixed(1));
  const curveOf = p => (p.dk_pcts_all?.length === 101 ? p.dk_pcts_all : null);
  const meanOf = c => c.reduce((a, v) => a + v, 0) / c.length;
  const usable = p => (curveOf(p)?.[50] ?? 0) > 1;

  const byPos = {};   // pos -> normalised (mean 1) curves of matched, usable rows
  for (const p of rows) {
    if (!matches[p.id] || !usable(p)) continue;
    const c = curveOf(p), m = meanOf(c);
    (byPos[p.pos] ||= []).push(c.map(v => v / m));
  }
  const shapeOf = pos => {
    // Kickers / DST never borrow a skill player's shape.
    const list = byPos[pos] || (pos === 'K' || pos === 'DST' ? null
      : Object.entries(byPos).filter(([k]) => k !== 'K' && k !== 'DST').flatMap(([, v]) => v));
    if (!list?.length) return null;
    const med = list[0].map((_, i) => {
      const s = list.map(c => c[i]).sort((a, b) => a - b);
      const mid = Math.floor(s.length / 2);
      return s.length % 2 ? s[mid] : (s[mid - 1] + s[mid]) / 2;
    });
    const m = meanOf(med);
    return med.map(v => v / m);
  };

  return rows.map(p => {
    const hit = matches[p.id];
    if (!hit || hit.mean == null) {
      const needsOwnRow = p.pos === 'K' || p.pos === 'DST';
      if (!teams.has(p.team) || (needsOwnRow && !teamPos.has(`${p.team}|${p.pos}`))) {
        return { ...p, etr: false, etrK: 1 };
      }
      return {
        ...p, etr: true, etrOmitted: true, etrK: 0, etrMean: 0,
        simProjection: 0, p85: 0, ceiling: 0,
        // 0.1, not 0: the server reads a 0 ownership as "unknown" and weights it 0.5.
        ...(etr.has_ownership ? { ownFlexModel: 0.1, ownCptModel: 0.1 } : {}),
        dk_pcts_all: curveOf(p) ? p.dk_pcts_all.map(() => 0) : null,
      };
    }
    let curve = null, k = null;
    if (usable(p)) {
      k = hit.mean / meanOf(curveOf(p));
      curve = curveOf(p).map(v => v * k);
    } else {
      const shape = shapeOf(p.pos);
      if (shape) curve = shape.map(v => v * hit.mean);
    }
    const own = hit.own_total != null && hit.own_cpt != null ? {
      ownCptModel: Math.max(0.1, r1(hit.own_cpt)),
      ownFlexModel: Math.max(0.1, r1(hit.own_total - hit.own_cpt)),
    } : {};
    const base = { ...p, ...own, etr: true, etrK: k, etrMean: hit.mean, etrCeiling: hit.ceiling ?? null };
    if (!curve) {
      return { ...base, simProjection: r1(hit.mean), p85: null, ceiling: hit.ceiling ?? null, dk_pcts_all: null };
    }
    return {
      ...base,
      simProjection: r1(curve[50]),
      p85: r1(curve[85]),
      ceiling: r1(hit.ceiling != null ? Math.max(hit.ceiling, curve[75]) : curve[95]),
      dk_pcts_all: curve,
    };
  });
}

/** Build player pool from allSimResults (primary) → weekProjections (secondary) → ALL_ROSTERS fallback.
 * `slateTeams`, when non-empty, restricts the pool to those teams -- see the
 * note below on why this replaced the old "keep everyone" behavior. */
export function buildPlayerPool(weekProjections, allSimResults, games, slateTeams) {
  const gameMap = buildGameMap(games);
  const seen = new Set();
  const pool = [];
  // A smaller Classic slate (Thanksgiving, Afternoon...): its week_projections
  // rows carry slate_priced and are the only source of that slate's prices,
  // ownership and team list. allSimResults holds MAIN-slate salary/ownership.
  const wpRows = Array.isArray(weekProjections) ? weekProjections : (weekProjections?.players || []);
  const slatePriced = wpRows.some(p => p.slate_priced);
  if (slatePriced) slateTeams = new Set(wpRows.filter(p => p.is_main).map(p => p.team));
  const restrictToSlate = slatePriced || (slateTeams && slateTeams.size > 0);

  // Previously every team was kept regardless of dk_main, on the theory that
  // a Thursday/Monday game just sits on its own separate slate rather than
  // being unpriced. In practice the Optimizer only ever builds lineups
  // against the single currently-selected slate (Main Slate today -- "Only
  // Main Slate is wired up today" per the DK Slate picker), so a player from
  // an off-slate game (e.g. IND@KC's Sunday Night game, or a Thu/Mon game)
  // can never actually be rostered here -- showing them with a blank "—"
  // salary just cluttered the pool (Cam flagged Jonathan Taylor/Jahmyr Gibbs
  // appearing on the Week 2 Main Slate pool, 2026-09-17). Filtered out below
  // via `slateTeams` (the teams on `games` whose `dk_main` flag is true).

  // Helper to standardize game labels as AWAY@HOME
  const getStandardGameLabel = (team, opponent) => {
    let label = gameMap[team];
    if (!label && opponent) {
      const oppClean = opponent.replace('@', '').replace('vs ', '');
      label = opponent.startsWith('@') ? `${team}@${oppClean}` : `${oppClean}@${team}`;
    }
    return label || team;
  };

  // DK's per-slate draftableId AND salary, keyed the same way as `seen`
  // below. Built up front from weekProjections -- the freshest source for
  // both (see get_week_projections()'s _overlay_live_salaries, which
  // re-resolves salary/dk_id on every read; allSimResults' projections are
  // baked once, whenever that game was last simmed, and never refreshed) --
  // so Tier 1, which wins the name/team dedup for virtually every player,
  // can still backfill either field when its own copy is missing or stale.
  // Without this, any player whose allSimResults entry predates a salary
  // resolution fix (or simply never had one) got stuck with Tier 1's null,
  // and Tier 2 below -- which has the real value -- never got a chance to
  // fill it in because `seen` already blocked it. This was the actual cause
  // of "Export for DK Upload" exporting names-only for nearly the whole pool
  // (dk_id case) and, identically, of specific players showing a blank
  // salary in the pool table despite /api/week_projections having a real
  // price for them (salary case).
  // optimal_pct specifically must ALWAYS come from /api/week_projections
  // (a true whole-slate Classic 9-slot lineup rate — precomputed exactly via
  // compute_optimal_pct_2026.py when available, else a live 50-iteration
  // solve_optimal_lineup_milp sample) and never from allSimResults' own
  // per-game optimal_pct, which is a DIFFERENT, showdown-scoped statistic
  // (how often a player is in the best 6-man captain+FLEX lineup drawn from
  // just its own 2 teams -- see run_simulation()'s solve_showdown_iteration
  // call in src/api/app.py, and Leverage.jsx's own comment making the same
  // distinction). A 2-team pool is trivially easier to dominate than the
  // full ~300-player slate, so that number runs 70-90%+ for most any decent
  // starter -- confirmed 2026-09-19 as the cause of "optimal % way too high"
  // in this pool once the showdown-side sample size got large enough to
  // converge on that (real, but wrong-context) rate instead of noise.
  // Because Tier 1 (allSimResults) wins the seen-key dedup for virtually
  // every player, this must be resolved up front and applied unconditionally
  // in both tiers below, not left as a per-tier fallback.
  const dkIdByKey = new Map();
  const dkNameByKey = new Map();
  const salaryByKey = new Map();
  const optimalPctByKey = new Map();
  const ownByKey = new Map();
  (Array.isArray(weekProjections) ? weekProjections : (weekProjections?.players || [])).forEach(p => {
    if (p.name && p.team) {
      const key = `${p.name}_${p.team}`;
      dkIdByKey.set(key, p.dk_id ?? null);
      dkNameByKey.set(key, p.dk_name ?? null);
      salaryByKey.set(key, p.salary ?? null);
      optimalPctByKey.set(key, p.optimal_pct ?? null);
      ownByKey.set(key, p.ownership_proj ?? null);
    }
  });

  // ── Tier 1: allSimResults (session simulations, custom user projections & stats)
  Object.values(allSimResults || {}).forEach(res => {
    if (!res?.projections) return;
    res.projections.forEach(p => {
      if (restrictToSlate && !slateTeams.has(p.team)) return;
      const key = `${p.name}_${p.team}`;
      if (seen.has(key)) return;
      seen.add(key);
      const pcts = p.dk_pcts_all || null;
      const median = pcts ? pcts[50] : (p.dk_points || 0);
      const gameLabel = getStandardGameLabel(p.team, p.opponent);
      pool.push({
        id: key,
        name: p.name,
        pos: p.pos,
        team: p.team,
        salary: slatePriced ? (salaryByKey.get(key) ?? null) : (p.salary ?? salaryByKey.get(key) ?? null),
        projection: parseFloat((median || 0).toFixed(1)),
        simProjection: parseFloat((median || 0).toFixed(1)),
        p25:  pcts ? parseFloat((pcts[25] ?? 0).toFixed(1)) : null,
        p40:  pcts ? parseFloat((pcts[40] ?? 0).toFixed(1)) : null,
        p50:  pcts ? parseFloat((pcts[50] ?? 0).toFixed(1)) : null,
        p75:  pcts ? parseFloat((pcts[75] ?? 0).toFixed(1)) : null,
        p95:  pcts ? parseFloat((pcts[95] ?? 0).toFixed(1)) : null,
        mean: parseFloat((p.dk_points || median || 0).toFixed(1)),
        hasPcts: !!pcts,
        locked: false,
        excluded: false,
        ownershipPct: slatePriced ? (ownByKey.get(key) ?? null) : (p.ownership_proj ?? null),
        optimal_pct: optimalPctByKey.get(key) ?? null,
        game: gameLabel,
        dk_pcts_all: pcts,
        dk_id: dkIdByKey.get(key) ?? null,
        dk_name: dkNameByKey.get(key) ?? null,
      });
    });
  });

  // ── Tier 2: weekProjections from /api/week_projections (baseline projections)
  const wpList = Array.isArray(weekProjections)
    ? weekProjections
    : (weekProjections?.players || []);

  wpList.forEach(p => {
    if (!p.name || !p.pos) return;
    if (restrictToSlate && !slateTeams.has(p.team)) return;
    const pos = (p.pos || '').replace(/\d/g, '').toUpperCase();
    if (!['QB','RB','WR','TE','DST'].includes(pos)) return;
    const key = `${p.name}_${p.team}`;
    if (seen.has(key)) return;
    seen.add(key);
    const pcts = p.dk_pcts_all || null;
    const median = pcts ? pcts[50] : (p.dk_p50 ?? p.dk_score ?? 0);
    const gameLabel = getStandardGameLabel(p.team, p.opponent);
    pool.push({
      id: key,
      name: p.name,
      pos,
      team: p.team,
      salary: p.salary ?? null,
      projection: parseFloat((median || 0).toFixed(1)),
      simProjection: parseFloat((median || 0).toFixed(1)),
      // DK percentiles
      p25:  pcts ? parseFloat((pcts[25] ?? p.dk_p25 ?? 0).toFixed(1)) : (p.dk_p25 != null ? parseFloat(p.dk_p25.toFixed(1)) : null),
      p40:  pcts ? parseFloat((pcts[40] ?? 0).toFixed(1)) : null,
      p50:  pcts ? parseFloat((pcts[50] ?? p.dk_p50 ?? 0).toFixed(1)) : (p.dk_p50 != null ? parseFloat(p.dk_p50.toFixed(1)) : null),
      p75:  pcts ? parseFloat((pcts[75] ?? p.dk_p75 ?? 0).toFixed(1)) : (p.dk_p75 != null ? parseFloat(p.dk_p75.toFixed(1)) : null),
      p95:  pcts ? parseFloat((pcts[95] ?? p.dk_p95 ?? 0).toFixed(1)) : (p.dk_p95 != null ? parseFloat(p.dk_p95.toFixed(1)) : null),
      mean: parseFloat((p.dk_score ?? median ?? 0).toFixed(1)),
      hasPcts: !!(pcts || p.dk_p50 != null),
      // FD percentiles (used when platform === 'FD')
      fd_p25: p.fd_p25 != null ? parseFloat(p.fd_p25.toFixed(1)) : null,
      fd_p50: p.fd_p50 != null ? parseFloat(p.fd_p50.toFixed(1)) : null,
      fd_p75: p.fd_p75 != null ? parseFloat(p.fd_p75.toFixed(1)) : null,
      fd_p95: p.fd_p95 != null ? parseFloat(p.fd_p95.toFixed(1)) : null,
      fd_pcts_all: p.fd_pcts_all ?? null,
      locked: false,
      excluded: false,
      ownershipPct: p.ownership_proj ?? null,
      optimal_pct: optimalPctByKey.get(key) ?? null,
      game: gameLabel,
      dk_pcts_all: pcts,
      dk_id: p.dk_id ?? null,
      dk_name: dkNameByKey.get(key) ?? p.dk_name ?? null,
    });
  });

  // ── Tier 3: ALL_ROSTERS fallback (always available, flat projections)
  // Never for a smaller slate: placeholder $5,000 salaries would look real.
  if (!slatePriced && pool.length < 20) {
    Object.entries(ALL_ROSTERS).forEach(([team, data]) => {
      if (!data || !Array.isArray(data.roster)) return;
      data.roster.forEach(p => {
        const key = `${p.name}_${team}`;
        if (seen.has(key)) return;
        seen.add(key);
        const pos = (p.pos || 'WR').replace(/\d/g, '').toUpperCase();
        if (!['QB','RB','WR','TE','DST'].includes(pos)) return;
        const basePts = pos === 'QB' ? 18 : pos === 'RB' ? 10 : pos === 'WR' ? 9 : pos === 'TE' ? 7 : 6;
        pool.push({
          id: key,
          name: p.name, pos, team,
          salary: p.salary || 5000,
          projection: parseFloat(basePts.toFixed(1)),
          simProjection: parseFloat(basePts.toFixed(1)),
          p25: null, p40: null, p50: null, p75: null, p95: null,
          mean: parseFloat(basePts.toFixed(1)),
          hasPcts: false,
          fd_p25: null, fd_p50: null, fd_p75: null, fd_p95: null, fd_pcts_all: null,
          locked: false, excluded: false,
          ownershipPct: null,
          game: gameMap[team] || team,
          dk_pcts_all: null,
          dk_id: dkIdByKey.get(key) ?? null,
          dk_name: dkNameByKey.get(key) ?? null,
        });
      });
    });
  }

  return pool;
}


/** Players of one lineup in display/upload column order.
 * Input: lineup.players (each with .slot or .pos). Output: 9-element array, undefined where a slot is empty. */
export const getSlottedColumns = (players) => {
  const slots = { QB: [], RB: [], WR: [], TE: [], FLEX: [], DST: [] };
  players.forEach(p => { const s = p.slot || p.pos; if (slots[s]) slots[s].push(p); });
  return [slots.QB[0], slots.RB[0], slots.RB[1], slots.WR[0], slots.WR[1], slots.WR[2], slots.TE[0], slots.FLEX[0], slots.DST[0]];
};

const _download = (rows, header, filename) => {
  const blob = new Blob([[header, ...rows].join('\n')], { type: 'text/csv' });
  const url = URL.createObjectURL(blob);
  const a = document.createElement('a');
  a.href = url; a.download = filename; a.click();
  URL.revokeObjectURL(url);
};

/** Human-readable summary CSV (last names + salary + projected score). NOT accepted by DK's upload form.
 * Input: lineups (array of optimizer lineup objects). Output: browser download. */
export const exportSummaryCSV = (lineups, filename = 'optimizer_lineups_summary.csv') => {
  const rows = lineups.map(lu => {
    const names = getSlottedColumns(lu.players).map(p => {
      if (!p) return '';
      if (p.pos === 'DST') return p.dk_name || `${p.team} DST`;
      return p.name.split(' ').slice(-1)[0];
    });
    return [...names, lu.total_salary, lu.projected_score].join(',');
  });
  _download(rows, 'QB,RB,RB,WR,WR,WR,TE,FLEX,DST,Salary,Projected Score', filename);
};

/** DK Bulk Upload CSV: header QB,RB,RB,WR,WR,WR,TE,FLEX,DST, each cell "Name (draftableId)".
 * draftableId is each player's dk_id from the live DK salary feed, so it is only valid for the
 * CURRENT main slate -- re-export if salaries refresh. A player with dk_id null exports by name only
 * (DK will reject it) and triggers the alert. DST cells use dk_name (e.g. "Buccaneers"), since the
 * sim's own DST name is the generic placeholder "Defense".
 * Input: lineups (array). Output: browser download. */
export const exportDkUploadCSV = (lineups, filename = 'dk_upload_lineups.csv') => {
  let missingIds = 0;
  const rows = lineups.map(lu => getSlottedColumns(lu.players).map(p => {
    if (!p) return '';
    const label = p.pos === 'DST' ? (p.dk_name || `${p.team} DST`) : p.name;
    if (p.dk_id == null) { missingIds++; return label; }
    return `${label} (${p.dk_id})`;
  }).join(','));
  if (missingIds > 0) {
    alert(`${missingIds} player slot(s) don't have a live DK ID (not matched to DK's current salary feed) and were exported by name only -- DK's upload will likely reject those rows. Refresh salaries or swap those players before uploading.`);
  }
  _download(rows, 'QB,RB,RB,WR,WR,WR,TE,FLEX,DST', filename);
};

/** Slim a lineup for storage in the shortlist: the /optimize response carries the full 101-point
 * dk_pcts_all array on every player (~130 KB/build of noise). Keeps dk_id so DK export still works.
 * Input: one optimizer lineup. Output: same lineup with players reduced to display + export fields. */
export const slimLineup = (lu) => ({
  ...lu,
  players: (lu.players || []).map(pl => ({
    name: pl.name, pos: pl.pos, team: pl.team, slot: pl.slot,
    salary: pl.salary, projection: pl.projection, ownership_pct: pl.ownership_pct,
    dk_id: pl.dk_id, dk_name: pl.dk_name,
  })),
});
