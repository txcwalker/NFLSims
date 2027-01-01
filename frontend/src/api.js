const API_BASE = import.meta.env.VITE_API_BASE_URL ?? 'http://127.0.0.1:8002/api';

let isSandboxMode = false;

// Retries before giving up — the backend can take ~10s to warm up
// (loading season sim caches) after the frontend has already mounted and fired its
// first requests, so a single failed attempt shouldn't count as unreachable.
// `fallbackData` must be empty or flagged `failed` -- never invented numbers: a
// page that shows placeholder players or lineups looks like it is working.
const FETCH_RETRIES = 4;
const FETCH_RETRY_DELAY_MS = 2000;

async function safeFetch(url, options = {}, fallbackData = null) {
  for (let attempt = 0; attempt <= FETCH_RETRIES; attempt++) {
    try {
      const res = await fetch(url, {
        ...options,
        headers: {
          'Content-Type': 'application/json',
          ...options.headers,
        },
      });
      if (!res.ok) throw new Error(`HTTP Error: ${res.status}`);
      isSandboxMode = false;
      return await res.json();
    } catch (err) {
      if (attempt < FETCH_RETRIES) {
        await new Promise(r => setTimeout(r, FETCH_RETRY_DELAY_MS));
        continue;
      }
      console.warn(`DFS API Connection to ${url} failed after ${FETCH_RETRIES + 1} attempts.`, err);
      isSandboxMode = true;
      return fallbackData;
    }
  }
}

/** Read saved work. Input: url. Output: the server's JSON, or { loadError: string }
 *  when it couldn't be read (backend down, damaged file). */
async function readSaved(url) {
  try {
    const res = await fetch(url);
    if (res.ok) return await res.json();
    const body = await res.json().catch(() => ({}));
    return { loadError: body.detail || `HTTP ${res.status}` };
  } catch {
    return { loadError: 'Backend unreachable.' };
  }
}

// -------------------------------------------------------------------------
// PUBLIC API SERVICE
// -------------------------------------------------------------------------
export const ApiService = {
  async checkHealth() {
    try {
      const controller = new AbortController();
      const timeoutId = setTimeout(() => controller.abort(), 3000);
      const res = await fetch(`${API_BASE}/health`, {
        signal: controller.signal
      });
      clearTimeout(timeoutId);
      return res.ok;
    } catch {
      return false;
    }
  },

  isSandbox() {
    return isSandboxMode;
  },

  async getWeeks() {
    return safeFetch(`${API_BASE}/weeks`, {}, { weeks: [], failed: true });
  },

  async getGames(week, draftGroupId) {
    const q = draftGroupId ? `&draft_group_id=${draftGroupId}` : '';
    return safeFetch(`${API_BASE}/games?week=${week}${q}`, {}, { games: [], failed: true });
  },

  // Button-triggered (Navbar) -- re-pulls the nflverse schedule feed and
  // overwrites data/external/schedule_2026.csv server-side. Deliberately not
  // routed through safeFetch: that helper silently swallows the failure on
  // failure, which would tell the user a refresh succeeded when the backend
  // never actually ran it. Throws so the caller can show a real error.
  async refreshVegasLines(year = 2026) {
    const res = await fetch(`${API_BASE}/refresh_vegas_lines?year=${year}`, { method: 'POST' });
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  // DK injury report (2026-11-05, pages/InjuryReport.jsx). Same rule as
  // refreshVegasLines: no safeFetch -- a silent fallback would show a fake
  // report. getInjuryReport -> {report: {...}|null, run: {state, phase, done, total, error}};
  // runInjuryReport starts the ~2 min background run (poll getInjuryReport for progress).
  async getInjuryReport() {
    const res = await fetch(`${API_BASE}/injury_report`);
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  // DK rosters vs ours + stale sims for the current week (GET /api/roster_check).
  async getRosterCheck() {
    const res = await fetch(`${API_BASE}/roster_check`);
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  async runInjuryReport() {
    const res = await fetch(`${API_BASE}/injury_report/refresh`, { method: 'POST' });
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  async getWeekProjections(week, draftGroupId) {
    const fallback = {
      week: week,
      players: [],
      games: [],
      isSandbox: true,
      sandboxReason: 'Backend API unreachable — simulation projections unavailable.'
    };
    const q = draftGroupId ? `&draft_group_id=${draftGroupId}` : '';
    return safeFetch(`${API_BASE}/week_projections?week=${week}${q}`, {}, fallback);
  },

  async getWeekSimResults(week) {
    const fallback = { week: week, games: {}, failed: true };
    const res = await safeFetch(`${API_BASE}/week_sim_results?week=${week}`, {}, fallback);
    // Tag every game as the week's BASELINE result (vs. a custom Run Engine
    // result) -- the Game Explorer uses this to know it may swap in the live
    // /api/game_distribution for the score charts (2026-09-23).
    Object.values(res?.games || {}).forEach(g => { if (g) g._source = 'week'; });
    return res;
  },

  // Cheap poll target (GET /api/sim_status): version token, sims per game,
  // whether a run is in progress, whether rebuilt week results are ready.
  // App.jsx polls this to auto-refresh when a new sim run lands. null on error.
  async getSimStatus(week) {
    return safeFetch(`${API_BASE}/sim_status?week=${week}`, {}, null);
  },

  // source: 'sim' (our projections) or 'etr'. The ETR response also carries
  // `pool` (the player table) and `etr` ({available, reason, file, ...}).
  async getWeekCashLineups(week, source = 'sim') {
    const fallback = { week: week, lineups: [], excluded: [], locked: [], failed: true };
    return safeFetch(`${API_BASE}/week_cash_lineups?week=${week}&source=${source}`, {}, fallback);
  },

  // Cash Lineups grading (src/evaluation/cash_lineup_eval.py): this week's
  // cash builds + hand-entered benchmark lineups vs real DK scores.
  // gradable=false until the week's main-slate standings CSVs are archived.
  async getCashLineupsEval(week, source = 'sim', year = 2026) {
    const fallback = { week, gradable: false, ours: [], benchmarks: [], summary: {}, failed: true };
    return safeFetch(`${API_BASE}/eval/cash_lineups?week=${week}&year=${year}&source=${source}`, {}, fallback);
  },

  // Week-by-week: our cash builds vs the benchmark lineup, or { loadError }.
  // The first call reads every week's standings and can take a minute.
  async getCashSeason(source = 'sim', year = 2026) {
    return readSaved(`${API_BASE}/eval/cash_season?year=${year}&source=${source}`);
  },

  // The lowest score that cashed that week, typed in by hand (null clears it).
  async putCashLine(week, score, year = 2026) {
    const res = await fetch(`${API_BASE}/eval/cash_line?week=${week}&year=${year}`, {
      method: 'PUT',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ score }),
    });
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(typeof body.detail === 'string' ? body.detail : `HTTP ${res.status}`);
    }
    return res.json();
  },

  // Tournament Pool grading (src/evaluation/tournament_pool_eval.py): every
  // lineup the Optimizer generated pre-lock vs the real $1 First Down field.
  // First call per week after a new build/standings file takes ~20-40s.
  async getTournamentPoolEval(week, year = 2026) {
    const fallback = { week, gradable: false, reason: 'Could not reach the API.' };
    return safeFetch(`${API_BASE}/eval/tournament_pool?week=${week}&year=${year}`, {}, fallback);
  },

  // Contest payout structures (src/evaluation/contest_structure.py): every
  // contest with a saved DK payout table for the week, pre-lock (capacity)
  // and post-lock (real entries) stats + money-per-payout-window tables.
  async getContestStructures(week, year = 2026) {
    const fallback = { week, slates: [], available_weeks: [], history: {}, error: 'Could not reach the API.' };
    return safeFetch(`${API_BASE}/eval/contest_structures?week=${week}&year=${year}`, {}, fallback);
  },

  // Sim-based rake-payer shares per contest (src/evaluation/rake_payers.py).
  // week=0 -> every computed week (across-stakes view).
  async getRakePayers(week = 0, year = 2026) {
    const fallback = { week, computed: false, contests: [] };
    return safeFetch(`${API_BASE}/eval/rake_payers?week=${week}&year=${year}`, {}, fallback);
  },

  // Button-triggered (Cash Lineups page player pool) -- re-solves the
  // consensus builds with `excluded` players removed and `locked` players
  // ([{name, team}, ...] each) forced into every build, and persists both
  // lists server-side for this week. Not routed through safeFetch, same
  // reasoning as refreshVegasLines: a silent fallback would tell the
  // user the rerun succeeded when it didn't.
  async regenerateCashLineups(week, { excluded = [], locked = [] } = {}, source = 'sim', year = 2026) {
    const res = await fetch(`${API_BASE}/week_cash_lineups?week=${week}&year=${year}&source=${source}`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ excluded, locked }),
    });
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  async getDkSlates(week, year = 2026) {
    const fallback = { is_live: false, fetched_at: null, default_draft_group_id: null, slates: [] };
    const q = week ? `?week=${week}&year=${year}` : '';
    return safeFetch(`${API_BASE}/dk/slates${q}`, {}, fallback);
  },

  async getDkContests(draftGroupId) {
    const fallback = { is_live: false, draft_group_id: null, fetched_at: null, contests: [] };
    const q = draftGroupId ? `?draft_group_id=${draftGroupId}` : '';
    return safeFetch(`${API_BASE}/dk/contests${q}`, {}, fallback);
  },

  // One contest by ID -- full contests the lobby no longer lists.
  async lookupDkContest(contestId) {
    return safeFetch(`${API_BASE}/dk/contest_lookup?contest_id=${contestId}`, {},
      { contest: null, draft_group_id: null, error: 'API unreachable' });
  },

  async getDkContestPayout(contestId) {
    const fallback = { contest_id: contestId, entries: null, max_entries: null, entry_fee: null, tiers: [], error: 'unreachable' };
    return safeFetch(`${API_BASE}/dk/contest_payout?contest_id=${contestId}`, {}, fallback);
  },

  // Pass `week` to read the DFS-week-adjusted traits tree (gameday active/
  // inactive + starter toggles applied, see postRosterStatus) instead of
  // the season-long default. Throws when the backend can't answer.
  async getRosters(away, home, draftGroupId, week) {
    const q = (draftGroupId ? `&draft_group_id=${draftGroupId}` : '') + (week ? `&week=${week}` : '');
    const res = await safeFetch(`${API_BASE}/rosters?away=${away}&home=${home}&year=2026${q}`, {}, null);
    if (!res) throw new Error('Could not load rosters from the API.');
    return res;
  },

  // Throws when the backend can't run the game.
  async runSimulation(payload) {
    const res = await safeFetch(`${API_BASE}/simulate`, {
      method: 'POST',
      body: JSON.stringify(payload)
    }, null);
    if (!res) throw new Error('Simulation failed — is the backend running?');
    return res;
  },

  // null when the solver request fails.
  async optimizeLineups(payload) {
    return safeFetch(`${API_BASE}/optimize`, {
      method: 'POST',
      body: JSON.stringify(payload)
    }, null);
  },

  // Showdown (single-game) optimizer — see /api/optimize_showdown. No mock
  // fallback: the page requires a real sim run for the game anyway, so if the
  // backend is unreachable there's nothing sensible to synthesize.
  async optimizeShowdown(payload) {
    return safeFetch(`${API_BASE}/optimize_showdown`, {
      method: 'POST',
      body: JSON.stringify(payload)
    }, null);
  },

  // Live DK Showdown salary pool for one game (base + captain salary + both
  // draftableIds). Found by away/home team match against DK's live showdown
  // slates. Returns { found:false, ... } when DK has no showdown slate for
  // that game yet.
  async getDkShowdownSalaries(away, home) {
    const q = new URLSearchParams({ away, home }).toString();
    return safeFetch(`${API_BASE}/dk/showdown_salaries?${q}`, {}, { found: false, players: [], defense: [] });
  },

  // Pre-compute modelled FLEX/CPT ownership for the whole showdown pool + a
  // synthetic line for each kicker (see /api/showdown_prep). Called once the
  // pool + DK salaries are in place, to fill those columns before optimizing.
  async showdownPrep(payload) {
    return safeFetch(`${API_BASE}/showdown_prep`, {
      method: 'POST', body: JSON.stringify(payload),
    }, { players: [], kicker_source: 'none' });
  },

  // Standalone game-outcome distribution (see GET /api/game_distribution) --
  // just the total/margin histograms + joint grid + raw iteration arrays for
  // <GameDistribution>'s box-select, no player-projection simulation. Used to
  // embed the "Game Read" panel on the showdown optimizer without paying for
  // a full /api/simulate call. No mock fallback (null) -- a scenario panel
  // with fabricated numbers is worse than none.
  async getGameDistribution(awayTeam, homeTeam, week) {
    const q = new URLSearchParams({ away_team: awayTeam, home_team: homeTeam, ...(week != null ? { week } : {}) }).toString();
    return safeFetch(`${API_BASE}/game_distribution?${q}`, {}, null);
  },

  // ── Paper trading (see paper_store.py) -- flag a lineup as "I'm actually
  // entering this"; scripts/dfs_ownership/score_paper_entries.py settles it
  // later against a dropped-in standings CSV. `slateId` is the ownership-
  // archive folder name (`showdown_<AWAY>_<HOME>` / `main_slate`), not a
  // game_id. Light-touch, no retry: a failed save just means try again.
  async listPaperEntries(slateId, week, year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/paper/entries?${new URLSearchParams({ slate_id: slateId, week, year })}`);
      return res.ok ? await res.json() : { entries: [] };
    } catch {
      return { entries: [] };
    }
  },

  async savePaperEntry(slateId, entry, week, year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/paper/entries?${new URLSearchParams({ slate_id: slateId, week, year })}`, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(entry),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  async deletePaperEntry(entryId, slateId, week, year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/paper/entries/${entryId}?${new URLSearchParams({ slate_id: slateId, week, year })}`, { method: 'DELETE' });
      return res.ok;
    } catch {
      return false;
    }
  },

  // UI-triggered equivalent of running score_paper_entries.py by hand --
  // rescans every paper_entries.json against any dropped-in standings CSV.
  // Cheap/idempotent; callers use it both automatically (on page load) and
  // from an explicit "Grade Now" button.
  async gradePaperEntries({ week, year } = {}) {
    try {
      const params = new URLSearchParams();
      if (week != null) params.set('week', week);
      if (year != null) params.set('year', year);
      const res = await fetch(`${API_BASE}/paper/grade${params.toString() ? `?${params}` : ''}`, { method: 'POST' });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  // ── Evaluation tab reads (offline-built by score_paper_entries.py /
  // eval_field.py -- these are just JSON views over their parquet output).
  // Game Lines evaluation (2026-09-25) -- sim vs. Vegas (open + close) vs.
  // actual for spreads/totals/winners. Computed live by the API from the sim
  // parquets + data/eval/{year}/line_history.csv; see src/evaluation/.
  // "What the sims are thinking": per-game unit attribution + engine input-sensitivity
  // tornado (src/evaluation/sim_thinking.py). null on any failure.
  async getSimThinking(year = 2026, week = null) {
    try {
      const q = new URLSearchParams(week ? { year, week } : { year });
      const res = await fetch(`${API_BASE}/sim_thinking?${q}`);
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  async getGameLinesEval(year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/eval/game_lines?${new URLSearchParams({ year })}`);
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  // Player Projections evaluation (2026-09-25) -- sim projection vs. real
  // stat line + percentile finish within our own sims. First call after a new
  // sim run takes ~30s server-side (then cached). See src/evaluation/player_proj_eval.py.
  async getPlayerProjectionsEval(minDk = 5, year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/eval/player_projections?${new URLSearchParams({ year, min_dk: minDk })}`);
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  // Rankings evaluation (2026-09-26) -- weekly positional rankings vs. actual
  // finishes in season-long scoring; see src/evaluation/rankings_eval.py.
  async getRankingsEval(fmt = '4_ppr', year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/eval/rankings?${new URLSearchParams({ year, fmt })}`);
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  // Prediction-market props (draft 2026-09-26) -- Polymarket US ladders vs.
  // our week sims; see src/evaluation/prop_markets.py. Deliberately NOT via
  // safeFetch: no mock fallback, the page shows the error instead.
  // Returns {ok: true, data} | {ok: false, error}.
  async getPolymarketProps(week, refresh = false, year = 2026) {
    try {
      const params = new URLSearchParams({ year, refresh });
      if (week != null) params.set('week', week);
      const res = await fetch(`${API_BASE}/props/polymarket?${params}`);
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  // Pickems > Underdog Lines: the accumulated board for a week (every leg pasted
  // so far), graded against the week's sims. No mock fallback.
  // Returns {ok: true, data} | {ok: false, error}.
  async getPickemBoard(week) {
    try {
      const res = await fetch(`${API_BASE}/pickems/board?${new URLSearchParams({ week })}`);
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  // Pickems > Underdog Lines: sim probability + break-even multiplier at lines around one leg's line.
  // Returns {ok: true, data: {mean, median, lines}} | {ok: false, error}.
  async getPickemLadder(week, team, player, market, line) {
    try {
      const res = await fetch(`${API_BASE}/pickems/ladder?${new URLSearchParams({ week, team, player, market, line })}`);
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  // Pickems > Underdog Lines entry calculators: joint hit probability of a slip's legs.
  // legs: [{team, player, market, line, side}]. Returns {ok: true, data: {joint, independent, singles, games}} | {ok: false, error}.
  async getPickemSlip(week, legs) {
    try {
      const res = await fetch(`${API_BASE}/pickems/slip`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ week, legs }),
      });
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  // Pickems > Underdog Grading: ledger legs settled against real results. week = null for all weeks.
  // Returns {ok: true, data} | {ok: false, error}.
  async getPickemResults(week, minUsage = 3, closeMaxAgeH = 6) {
    try {
      const params = new URLSearchParams({ min_usage: minUsage, close_max_age_h: closeMaxAgeH });
      if (week != null) params.set('week', week);
      const res = await fetch(`${API_BASE}/pickems/results?${params}`);
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  // POST a pasted board: only new/changed legs are added to the ledger; returns the
  // re-graded accumulated board plus `paste` = {parsed, new, changed, unchanged}.
  async gradePickemBoard(text, week) {
    try {
      const res = await fetch(`${API_BASE}/pickems/grade`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ text, week }),
      });
      if (!res.ok) {
        let detail = `HTTP ${res.status}`;
        try { detail = (await res.json()).detail || detail; } catch { /* non-JSON error body */ }
        return { ok: false, error: detail };
      }
      return { ok: true, data: await res.json() };
    } catch (err) {
      return { ok: false, error: String(err) };
    }
  },

  async refreshPlayerActuals(year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/eval/refresh_player_actuals?${new URLSearchParams({ year })}`, { method: 'POST' });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  async getPaperResults(slateId) {
    try {
      const res = await fetch(`${API_BASE}/eval/paper?${new URLSearchParams({ slate_id: slateId })}`);
      return res.ok ? await res.json() : { rows: [] };
    } catch {
      return { rows: [] };
    }
  },

  // ── Contest Replays (see src/api/sim_replay_store.py) -- your own entries,
  // auto-found by DK username in the archived standings CSVs, vs our sim's
  // projected distribution for that exact lineup.
  async listMyContests(year, week) {
    try {
      const params = {};
      if (year != null) params.year = year;
      if (week != null) params.week = week;
      const res = await fetch(`${API_BASE}/sim_replay/contests?${new URLSearchParams(params)}`);
      return res.ok ? await res.json() : { contests: [] };
    } catch {
      return { contests: [] };
    }
  },

  async getMyContestEntries(year, week, slateId, contestName) {
    try {
      const res = await fetch(`${API_BASE}/sim_replay/entries?${new URLSearchParams({ year, week, slate_id: slateId, contest_name: contestName })}`);
      return res.ok ? await res.json() : { entries: [] };
    } catch {
      return { entries: [] };
    }
  },

  // Solver-style field-rescore stats (Sim ROI/Cash Rate/Ceiling/etc, see
  // LineupHistogramModal) for your entries + the real top `topPct`% of the
  // field, ranked against each other under our own sim.
  async getContestFieldStats(year, week, slateId, contestName, { contestType, payingPositions, topPct } = {}) {
    try {
      const params = { year, week, slate_id: slateId, contest_name: contestName };
      if (contestType) params.contest_type = contestType;
      if (payingPositions != null) params.paying_positions = payingPositions;
      if (topPct != null) params.top_pct = topPct;
      const res = await fetch(`${API_BASE}/sim_replay/field_stats?${new URLSearchParams(params)}`);
      return res.ok ? await res.json() : { entries: [] };
    } catch {
      return { entries: [] };
    }
  },

  // ── DFS gameday injury/starter toggle (see app.py's
  // POST/GET /api/dfs/roster_status[/job]). `changesByTeam`:
  // {TEAM: [{player_name, action}]} -- may include one or both teams in the
  // game so a full inactives list touching both sides compiles + resims as
  // ONE job. Not routed through safeFetch -- a fallback "success" here
  // would tell the user a resim kicked off when it didn't, same reasoning
  // as regenerateCashLineups above.
  async postRosterStatus(gameId, changesByTeam) {
    const res = await fetch(`${API_BASE}/dfs/roster_status`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ game_id: gameId, changes: changesByTeam }),
    });
    if (!res.ok) {
      const body = await res.json().catch(() => ({}));
      throw new Error(body.detail || `HTTP ${res.status}`);
    }
    return res.json();
  },

  async getRosterStatusJob(gameId) {
    try {
      const res = await fetch(`${API_BASE}/dfs/roster_status/job?game_id=${encodeURIComponent(gameId)}`);
      return res.ok ? await res.json() : { status: 'idle' };
    } catch {
      return { status: 'idle' };
    }
  },

  // ETR (Establish The Run) projections joined to the week's pool -- see
  // src/api/etr_projections.py. { available:false } when there is no CSV or the
  // backend is down, so the ETR optimizer can say so instead of erroring.
  async getEtrProjections(week) {
    try {
      const res = await fetch(`${API_BASE}/etr/projections?week=${week}`);
      return res.ok ? await res.json() : { available: false, reason: `ETR endpoint returned ${res.status}` };
    } catch {
      return { available: false, reason: 'Backend unreachable.' };
    }
  },

  // ETR projections for one Showdown game, matched to the posted pool.
  // players: [{ name, team, pos }].
  async getEtrShowdown(awayTeam, homeTeam, players, week) {
    try {
      const res = await fetch(`${API_BASE}/etr/showdown`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ away_team: awayTeam, home_team: homeTeam, players, week }),
      });
      return res.ok ? await res.json() : { available: false, reason: `ETR endpoint returned ${res.status}` };
    } catch {
      return { available: false, reason: 'Backend unreachable.' };
    }
  },

  // Showdown field model (src/nfl_sim/showdown_field_model.py): partners / completions / crowding for a core.
  // body: { players, field_size, cpt?, flex?, lineups? }. Failure is { error }, never empty data.
  async getShowdownField(body) {
    try {
      const res = await fetch(`${API_BASE}/showdown/field`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(body),
      });
      if (res.ok) return await res.json();
      let detail = '';
      try { detail = (await res.json()).detail || ''; } catch { /* body was not JSON */ }
      return { error: detail || `Field model returned ${res.status}` };
    } catch {
      return { error: 'Backend unreachable.' };
    }
  },

  // Tipping points for one Showdown game (src/api/tipping_points_job.py). The first call per ETR file starts a ~100 s background job
  // and returns { status: 'running' }; call again to poll. Statuses: ready | running | unavailable | failed. Network trouble is
  // { status: 'failed', error } -- never empty data.
  /** Lineup "what it needs" (Phase 5). lineups = array of six {name, team, pos} (captain first). Failure = {status:'failed', error}. */
  async getLineupNeeds(awayTeam, homeTeam, week, lineups, retry = false) {
    try {
      const res = await fetch(`${API_BASE}/lineup_needs`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ away_team: awayTeam, home_team: homeTeam, week, lineups, retry }),
      });
      if (res.ok) return await res.json();
      return { status: 'failed', error: `Lineup needs endpoint returned ${res.status}` };
    } catch {
      return { status: 'failed', error: 'Backend unreachable.' };
    }
  },

  async getTippingPoints(awayTeam, homeTeam, week, retry = false) {
    try {
      const res = await fetch(`${API_BASE}/tipping_points`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ away_team: awayTeam, home_team: homeTeam, week, retry }),
      });
      if (res.ok) return await res.json();
      return { status: 'failed', error: `Tipping points endpoint returned ${res.status}` };
    } catch {
      return { status: 'failed', error: 'Backend unreachable.' };
    }
  },

  // ── Optimizer weekly working-state persistence (see optimizer_store.py).
  // Light-touch on purpose: one attempt, no retry loop, no sandbox-mode flip.
  // "Nothing saved yet" is {}; a failed read is { loadError } -- the two must
  // stay different, or the autosave writes a blank over work it never saw.
  async getOptimizerState(week, season = 2026, variant = '') {
    return readSaved(`${API_BASE}/optimizer/state?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`);
  },

  async putOptimizerState(week, state, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/state?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify(state),
      });
      return res.ok;
    } catch {
      return false;
    }
  },

  // ── Saved builds (one immutable record per Optimize run).
  async listOptimizerBuilds(week, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/builds?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, {
        headers: { 'Content-Type': 'application/json' },
      });
      return res.ok ? await res.json() : [];
    } catch {
      return [];
    }
  },
  async getOptimizerBuild(week, buildId, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/builds/${buildId}?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, {
        headers: { 'Content-Type': 'application/json' },
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async createOptimizerBuild(week, build, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/builds?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(build),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async patchOptimizerBuild(week, buildId, patch, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/builds/${buildId}?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, {
        method: 'PATCH', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(patch),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async deleteOptimizerBuild(week, buildId, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/builds/${buildId}?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, { method: 'DELETE' });
      return res.ok;
    } catch {
      return false;
    }
  },
  async pruneOptimizerBuilds(week, season = 2026, variant = '') {
    try {
      const res = await fetch(`${API_BASE}/optimizer/prune?week=${week}&season=${season}${variant ? `&variant=${variant}` : ''}`, { method: 'POST' });
      return res.ok ? await res.json() : { removed: [] };
    } catch {
      return { removed: [] };
    }
  },

  // ── Bankroll accounts (see account_store.py) -- paper/real buckets a
  // Build tags itself into via account_id. Same light-touch pattern as the
  // optimizer-state calls above.
  async getAccounts() {
    try {
      const res = await fetch(`${API_BASE}/accounts`);
      return res.ok ? (await res.json()).accounts : [];
    } catch {
      return [];
    }
  },
  async createAccount(label, kind, startingBankroll = 0) {
    try {
      const res = await fetch(`${API_BASE}/accounts`, {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ label, kind, starting_bankroll: startingBankroll }),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async patchAccount(accountId, patch) {
    try {
      const res = await fetch(`${API_BASE}/accounts/${accountId}`, {
        method: 'PATCH', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(patch),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async deleteAccount(accountId) {
    try {
      const res = await fetch(`${API_BASE}/accounts/${accountId}`, { method: 'DELETE' });
      return res.ok;
    } catch {
      return false;
    }
  },
  // The real-money account (actual_bankroll.py). Returns the account payload,
  // or { loadError }.
  async getActualBankroll() {
    return readSaved(`${API_BASE}/bankroll/actual`);
  },
  // Post Mortem page (post_mortem.py). Each returns the payload or { loadError }.
  async getPostMortemSlates() {
    return readSaved(`${API_BASE}/postmortem/slates`);
  },
  async getPostMortemReport(params) {
    return readSaved(`${API_BASE}/postmortem/report?${new URLSearchParams(params)}`);
  },
  async getPostMortemHabits(format, minFee) {
    return readSaved(`${API_BASE}/postmortem/habits?${new URLSearchParams({ format, min_fee: minFee })}`);
  },
  async savePostMortemNotes(week, slate, text) {
    try {
      const res = await fetch(`${API_BASE}/postmortem/notes?${new URLSearchParams({ week, slate })}`, {
        method: 'PUT', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ text }),
      });
      return res.ok ? await res.json() : { loadError: `HTTP ${res.status}` };
    } catch {
      return { loadError: 'Backend unreachable.' };
    }
  },
  async getPostMortemLeaderboard(params) {
    return readSaved(`${API_BASE}/postmortem/leaderboard?${new URLSearchParams(params)}`);
  },
  async getPostMortemPlayer(params) {
    return readSaved(`${API_BASE}/postmortem/player?${new URLSearchParams(params)}`);
  },
  async trackPostMortemPlayer(user, on) {
    try {
      const res = await fetch(`${API_BASE}/postmortem/track?${new URLSearchParams({ user, on })}`, { method: 'POST' });
      return res.ok ? await res.json() : { loadError: `HTTP ${res.status}` };
    } catch {
      return { loadError: 'Backend unreachable.' };
    }
  },
  async fetchPostMortemPayouts(week) {
    try {
      const res = await fetch(`${API_BASE}/postmortem/payouts?week=${week}`, { method: 'POST' });
      return res.ok ? await res.json() : { loadError: `HTTP ${res.status}` };
    } catch {
      return { loadError: 'Backend unreachable.' };
    }
  },
  // One week's contests with my lineups and players, or { loadError }.
  async getActualBankrollWeek(week) {
    return readSaved(`${API_BASE}/bankroll/actual/week/${week}`);
  },
  // Chart figures for a format and comma-separated weeks ('' = all).
  async getActualBankrollCharts(format, weeks) {
    return readSaved(`${API_BASE}/bankroll/actual/charts?${new URLSearchParams({ format, weeks })}`);
  },
  async setActualStartingBankroll(value) {
    try {
      const res = await fetch(`${API_BASE}/bankroll/actual`, {
        method: 'PATCH', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ starting_bankroll: value }),
      });
      return res.ok;
    } catch {
      return false;
    }
  },
  async getBankroll() {
    try {
      const res = await fetch(`${API_BASE}/bankroll`);
      return res.ok ? (await res.json()).accounts : [];
    } catch {
      return [];
    }
  },
  async getBankrollAccountEntries(accountId) {
    try {
      const res = await fetch(`${API_BASE}/bankroll/${accountId}/entries`);
      return res.ok ? (await res.json()).builds : [];
    } catch {
      return [];
    }
  },
  async patchPaperEntry(entryId, slateId, week, patch, year = 2026) {
    try {
      const res = await fetch(`${API_BASE}/paper/entries/${entryId}?${new URLSearchParams({ slate_id: slateId, week, year })}`, {
        method: 'PATCH', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(patch),
      });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },
  async clearBankrollAccount(accountId) {
    try {
      const res = await fetch(`${API_BASE}/bankroll/${accountId}/clear`, { method: 'POST' });
      return res.ok ? await res.json() : null;
    } catch {
      return null;
    }
  },

  // ── Workspace save slots (see workspace_store.py) -- 3 switchable,
  // autosaved workspace snapshots per (season, week, slateKey), shared by the
  // classic and showdown optimizer pages. Same light-touch pattern as the
  // optimizer-state calls above: one attempt, no retry, and a failed read
  // comes back as { loadError } so nothing is saved over it.
  async getWorkspaceSlots(slateKey, week, season = 2026) {
    return readSaved(`${API_BASE}/workspace/slots?${new URLSearchParams({ slate_key: slateKey, week, season })}`);
  },

  async getWorkspaceSlot(slateKey, slot, week, season = 2026) {
    return readSaved(`${API_BASE}/workspace/slot?${new URLSearchParams({ slate_key: slateKey, slot, week, season })}`);
  },

  async putWorkspaceSlot(slateKey, slot, data, week, season = 2026, label = undefined) {
    try {
      const res = await fetch(`${API_BASE}/workspace/slot?${new URLSearchParams({ slate_key: slateKey, slot, week, season })}`, {
        method: 'PUT',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ data, ...(label !== undefined ? { label } : {}) }),
      });
      return res.ok;
    } catch {
      return false;
    }
  },

  async setWorkspaceActive(slateKey, slot, week, season = 2026) {
    try {
      const res = await fetch(`${API_BASE}/workspace/active`, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ slate_key: slateKey, slot, week, season }),
      });
      return res.ok;
    } catch {
      return false;
    }
  },

  async renameWorkspaceSlot(slateKey, slot, label, week, season = 2026) {
    try {
      const res = await fetch(`${API_BASE}/workspace/slot?${new URLSearchParams({ slate_key: slateKey, slot, week, season })}`, {
        method: 'PATCH',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ label }),
      });
      return res.ok;
    } catch {
      return false;
    }
  },

  async clearWorkspaceSlot(slateKey, slot, week, season = 2026) {
    try {
      const res = await fetch(`${API_BASE}/workspace/slot?${new URLSearchParams({ slate_key: slateKey, slot, week, season })}`, { method: 'DELETE' });
      return res.ok;
    } catch {
      return false;
    }
  },
};
