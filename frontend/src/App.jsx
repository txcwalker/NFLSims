import { useState, useEffect, useRef } from 'react'
import { PAGES } from './pagesConfig'
import { ApiService } from './api'
import Navbar from './components/Navbar'
import ProgressFooter from './components/ProgressFooter'
import Home from './pages/Home'
import Simulator from './pages/Simulator'
import SlateLeaders from './pages/SlateLeaders'
import About from './pages/About'
import Roadmap from './pages/Roadmap'
import InDevelopment from './pages/InDevelopment'
import DfsSummary from './pages/DfsSummary'
import Optimizer from './pages/Optimizer'
import ShowdownOptimizer from './pages/ShowdownOptimizer'
import EvaluationPage from './pages/EvaluationPage'
import SimReplays from './pages/SimReplays'
import CashLineups from './pages/CashLineups'
import Bankroll from './pages/Bankroll'
import PostMortem from './pages/PostMortem'
import Leverage from './pages/Leverage'
import PropMarkets from './pages/PropMarkets'
import PickemLines from './pages/PickemLines'
import PickemResults from './pages/PickemResults'
import InjuryReport from './pages/InjuryReport'
import './App.css'

export default function App() {
  const [currentPage, setCurrentPage] = useState('home');

  // Lifted shared simulator states
  const [selectedSlate, setSelectedSlate] = useState('TRADITIONAL');
  const [weeks, setWeeks] = useState([]);
  const [selectedWeek, setSelectedWeek] = useState(1);
  const [games, setGames] = useState([]);
  const [weekProjections, setWeekProjections] = useState([]);
  const [selectedGame, setSelectedGame] = useState(null);
  const [hasSimResults, setHasSimResults] = useState(false);
  const [allSimResults, setAllSimResults] = useState({});
  const [slateOverrides, setSlateOverrides] = useState({});
  const [simResults, setSimResults] = useState(null);
  const [generatedLineups, setGeneratedLineups] = useState([]);
  const [optimizerLineups, setOptimizerLineups] = useState([]);
  const [optimizerSettings, setOptimizerSettings] = useState(null);
  // ETR keeps its own lineups/settings so switching the projection source never
  // shows one source's results under the other.
  const [etrOptimizerLineups, setEtrOptimizerLineups] = useState([]);
  const [etrOptimizerSettings, setEtrOptimizerSettings] = useState(null);
  // Which projections both optimizers run on ('sim' | 'etr'); survives a reload.
  const [projectionSource, setProjectionSource] = useState(
    () => (localStorage.getItem('projectionSource') === 'etr' ? 'etr' : 'sim'));
  useEffect(() => { localStorage.setItem('projectionSource', projectionSource); }, [projectionSource]);
  // Showdown game pick, held here so it survives a source switch.
  const [showdownGameId, setShowdownGameId] = useState('');

  // DK slate selection (Main Slate today; more slate types once DK has them
  // live -- e.g. Showdown/split-Sunday). Lifted here rather than kept local
  // to the Optimizer page so week_projections/games/rosters can all reflect
  // whichever slate is selected as this grows beyond just the Optimizer.
  const [dkSlates, setDkSlates] = useState([]);
  const [selectedDraftGroupId, setSelectedDraftGroupId] = useState(null);
  // Week the dkSlates list belongs to, and which week + slate the loaded
  // weekProjections were priced for (see slateLoad below).
  const [slatesWeek, setSlatesWeek] = useState(null);
  const [loadedSlate, setLoadedSlate] = useState(null);

  // Sim-run auto-refresh state (see the sim-status poll below).
  const [simStatus, setSimStatus] = useState(null);         // latest GET /api/sim_status
  const [loadedVersion, setLoadedVersion] = useState(null); // status.version the on-screen data came from
  const [refreshing, setRefreshing] = useState(false);      // refetch after a new run is in flight
  const [dataNonce, setDataNonce] = useState(0);            // bumped to refetch week data

  // Load failures. A failed load leaves the data empty (never a placeholder),
  // shows LoadErrorBanner and blocks lineup building until a retry works.
  const [retryNonce, setRetryNonce] = useState(0);
  const [weeksFailed, setWeeksFailed] = useState(false);
  const [gamesLoad, setGamesLoad] = useState(null);         // { week, failed } of `games`
  const [resultsFailedWeek, setResultsFailedWeek] = useState(null);
  const weeksLoadedRef = useRef(false);
  const slatesWeekRef = useRef(null);
  const resultsLoadedRef = useRef(null);                    // { week, nonce } of allSimResults

  useEffect(() => {
    // Passing selectedWeek lets the backend apply its sticky per-week
    // "main slate" pin (see dk_scraper.resolve_main_slate_draft_group_id)
    // instead of DK's raw live "most open contests" pick, which silently
    // flips to a small leftover slate once the real main slate's contests
    // lock. This effect only re-fires on a WEEK change (its only dependency),
    // never on an in-week manual slate pick, so always adopting that week's
    // resolved default here is safe -- it can't clobber a same-week user
    // choice. (Previously used `prev ?? ...`, which meant the very first
    // week's resolved default stuck forever across every later week switch --
    // e.g. mounting on Week 1 then switching to Week 2 kept serving Week 1's
    // pinned slate.)
    // Guards against a stale response landing after a newer one -- e.g. the
    // Week 1 request (fired on initial mount) resolving AFTER the Week 2
    // request that supersedes it moments later (selectedWeek now defaults to
    // the most recent week, so both fire in quick succession on every load).
    // Without this, network timing alone decides which week's slate wins.
    let cancelled = false;
    ApiService.getDkSlates(selectedWeek)
      .then(data => {
        if (cancelled) return;
        const list = data.slates || [];
        const sameWeek = slatesWeekRef.current === selectedWeek;
        slatesWeekRef.current = selectedWeek;
        setDkSlates(list);
        // A retry of the same week keeps a manual slate pick.
        setSelectedDraftGroupId(prev => (sameWeek && list.some(s => s.draft_group_id === prev))
          ? prev : data.default_draft_group_id ?? null);
        setSlatesWeek(selectedWeek);
      })
      .catch(err => console.error("Error fetching DK slates:", err));
    return () => { cancelled = true; };
  }, [selectedWeek, retryNonce]);

  // Global data fetching for weeks, games, and week projections. Also
  // defaults selectedWeek to the most recent available week (max of
  // /api/weeks) instead of always starting on Week 1 -- runs once on
  // mount, before the user could have picked a week themselves.
  useEffect(() => {
    if (weeksLoadedRef.current) return;
    ApiService.getWeeks()
      .then(data => {
        setWeeksFailed(!!data.failed);
        if (data.failed) return;
        weeksLoadedRef.current = true;
        const ws = data.weeks && data.weeks.length ? data.weeks : [1];
        setWeeks(ws);
        setSelectedWeek(Math.max(...ws));
      })
      .catch(err => console.error("Error fetching weeks:", err));
  }, [retryNonce]);

  // DK-salary-dependent fetches -- these alone need to react to a slate
  // switch. selectedWeek/selectedDraftGroupId both change in quick
  // succession on mount (week defaults forward, then the slate resolves),
  // so this fires several times before settling -- `cancelled` drops any
  // response that isn't for the most recent request, kept separate from the
  // sim-results effect below so that harmless double-fire doesn't also
  // re-trigger an expensive Monte Carlo re-simulation.
  useEffect(() => {
    let cancelled = false;
    // Right after a week change the selected id still belongs to the old week;
    // send none (= that week's main slate) until the new slate list arrives.
    const draftGroupId = slatesWeek === selectedWeek ? selectedDraftGroupId : null;
    ApiService.getGames(selectedWeek, draftGroupId)
      .then(data => {
        if (cancelled) return;
        setGames(data.games || []);
        setGamesLoad({ week: selectedWeek, failed: !!data.failed });
      })
      .catch(err => console.error("Error fetching games:", err));

    ApiService.getWeekProjections(selectedWeek, draftGroupId)
      .then(data => {
        if (cancelled) return;
        setWeekProjections(data.players || []);
        setLoadedSlate({ week: selectedWeek, draftGroupId, failed: !!data.isSandbox, info: data.slate || null });
      })
      .catch(err => console.error("Error fetching week projections:", err));
    return () => { cancelled = true; };
  }, [selectedWeek, selectedDraftGroupId, slatesWeek, dataNonce, retryNonce]);

  const failedParts = [
    weeksFailed && 'the week list',
    gamesLoad?.failed && gamesLoad.week === selectedWeek && 'games',
    loadedSlate?.failed && loadedSlate.week === selectedWeek && 'projections',
    resultsFailedWeek === selectedWeek && 'sim results',
  ].filter(Boolean);

  const retryLoad = () => {
    setWeeksFailed(false);
    setGamesLoad(g => (g?.failed ? null : g));
    setLoadedSlate(s => (s?.failed ? null : s));
    setResultsFailedWeek(null);
    setRetryNonce(n => n + 1);
  };

  // Are the games and prices on screen the selected week's and slate's? A
  // smaller slate takes a while to price, and until it lands weekProjections
  // still holds the previous one -- `blocked` stops the Optimizer building
  // lineups from stale, missing or failed data.
  const slateLoad = (() => {
    const isSmaller = (id) => dkSlates.some(s => s.draft_group_id === id && !s.is_default);
    const keyOf = (id) => (isSmaller(id) ? id : 'main');
    const wantSmaller = slatesWeek === selectedWeek && isSmaller(selectedDraftGroupId);
    const matches = !!loadedSlate && loadedSlate.week === selectedWeek
      && keyOf(loadedSlate.draftGroupId) === keyOf(selectedDraftGroupId);
    const status = !matches ? 'loading'
      : loadedSlate.failed ? 'error'
      : loadedSlate.info?.priced === false ? 'unpriced'
      : 'ready';
    const gamesReady = gamesLoad?.week === selectedWeek && !gamesLoad.failed;
    return {
      status,
      secondary: wantSmaller,
      blocked: status === 'loading' || status === 'error' || !gamesReady || weeksFailed || resultsFailedWeek === selectedWeek
        || (status === 'unpriced' && (wantSmaller || !!loadedSlate?.info?.secondary)),
      failed: failedParts.length > 0,
      info: status === 'ready' ? loadedSlate.info : null,
    };
  })();

  useEffect(() => {
    // Prepopulate every game's baseline sim results from the parquet cache so
    // the Simulator doesn't need a per-game "Run Engine" click to show data.
    // Unrelated to DK salaries/slate -- must not re-fire on a slate switch.
    //
    // Also re-fires on dataNonce (2026-09-23 auto-refresh, see the sim-status
    // poll below). The sim-status version is read BEFORE the (possibly
    // minutes-long) results request, so if another run lands mid-request the
    // recorded version is already stale and the poll triggers one more refresh.
    let cancelled = false;
    const prior = resultsLoadedRef.current;
    // Refresh = same week, newer run. A week change or a retry is not one.
    const isRefresh = prior?.week === selectedWeek && prior.nonce !== dataNonce;
    (async () => {
      // Another week's results must never stand in for this week's while it
      // loads, or after it fails to.
      if (prior && prior.week !== selectedWeek) {
        resultsLoadedRef.current = null;
        setAllSimResults({});
        setHasSimResults(false);
      }
      const status = await ApiService.getSimStatus(selectedWeek);
      const data = await ApiService.getWeekSimResults(selectedWeek);
      if (cancelled) return;
      if (data.failed) {
        setResultsFailedWeek(selectedWeek);
        setRefreshing(false);
        return;
      }
      resultsLoadedRef.current = { week: selectedWeek, nonce: dataNonce };
      setResultsFailedWeek(null);
      const gameResults = data.games || {};
      // Results are keyed by game_id, and game_ids are unique per week. Merging
      // the previous week's pile into the new one (the old `{...gameResults,
      // ...prev}`) left e.g. Week 5's BAL game -- with Huntley -- in the pool
      // while viewing Week 2. Keep only entries for THIS week's games (those
      // are the user's custom Run Engine results, which must survive a refetch).
      if (!isRefresh) {
        setAllSimResults(prev => {
          const kept = Object.fromEntries(Object.entries(prev).filter(([gid]) => gid in gameResults));
          return { ...gameResults, ...kept };
        });
      }
      if (Object.keys(gameResults).length > 0) {
        if (isRefresh) {
          // A new run replaces everything: the baseline for every game AND any
          // per-game results the Game Explorer saved (custom Run Engine
          // results were computed from the previous run, so they go too).
          setAllSimResults(gameResults);
          setSlateOverrides(prev => Object.fromEntries(Object.entries(prev).map(
            ([gid, o]) => [gid, { ...o, simResults: null, baselineResults: null }])));
        }
        setHasSimResults(true);
      }
      setLoadedVersion(status?.version ?? null);
      setRefreshing(false);
    })().catch(err => { console.error("Error fetching week sim results:", err); setRefreshing(false); });
    return () => { cancelled = true; };
  }, [selectedWeek, dataNonce, retryNonce]);

  // --- AUTO-REFRESH ON NEW SIM RUNS (2026-09-23) ---
  // Poll the cheap GET /api/sim_status every 20s. When its version moves past
  // the one the loaded data was built from, and no run is still writing,
  // bump dataNonce -> the two effects above refetch (week results can take
  // minutes to rebuild at 10K sims; the old data stays on screen meanwhile).
  // simStatus.sims_updated_at is also passed down as `simVersion` so the
  // score-distribution charts refetch from the fast /api/game_distribution
  // the moment the parquet lands, without waiting for that rebuild.
  useEffect(() => {
    setSimStatus(null);
    setLoadedVersion(null);
    let alive = true;
    const poll = () => ApiService.getSimStatus(selectedWeek)
      .then(st => { if (alive && st) setSimStatus(st); });
    poll();
    const id = setInterval(poll, 20000);
    return () => { alive = false; clearInterval(id); };
  }, [selectedWeek]);

  useEffect(() => {
    if (!simStatus || simStatus.week !== selectedWeek || simStatus.running) return;
    if (loadedVersion == null || refreshing) return;
    if (simStatus.version !== loadedVersion) {
      setRefreshing(true);
      setDataNonce(n => n + 1);
    }
  }, [simStatus, loadedVersion, refreshing, selectedWeek]);

  // Handle URL location hash sync for navigation bookmarks and browser history support
  useEffect(() => {
    const handleHashChange = () => {
      const hash = window.location.hash.replace('#', '');
      // '#evaluation' was the single Evaluation tab before the 2026-09-29 split;
      // old bookmarks land on its first page instead of bouncing to Home.
      let baseHash = hash.split('?')[0] === 'evaluation' ? 'eval_games' : hash.split('?')[0];
      // The ETR optimizers were separate pages until 2026-12-08; old bookmarks
      // open the merged page with ETR selected.
      if (baseHash === 'optimizer_etr' || baseHash === 'showdown_optimizer_etr') {
        setProjectionSource('etr');
        baseHash = baseHash.replace('_etr', '');
        window.history.replaceState(null, '', `#${baseHash}`);
      }
      const validPages = PAGES.map(p => p.id);
      if (validPages.includes(baseHash)) {
        setCurrentPage(baseHash);
      } else {
        setCurrentPage('home');
      }
    };

    // Run on initial mount
    handleHashChange();

    window.addEventListener('hashchange', handleHashChange);
    return () => window.removeEventListener('hashchange', handleHashChange);
  }, []);

  // Determine active component to render
  const renderPageContent = () => {
    const page = PAGES.find(p => p.id === currentPage);
    if (!page) return <Home setCurrentPage={setCurrentPage} />;

    if (page.isDevelopment) {
      return <InDevelopment currentPage={currentPage} />;
    }

    switch (currentPage) {
      case 'home':
        return <Home setCurrentPage={setCurrentPage} />;
      case 'simulator':
        return (
          <Simulator 
            slateOverrides={slateOverrides} 
            setSlateOverrides={setSlateOverrides}
            selectedSlate={selectedSlate}
            setSelectedSlate={setSelectedSlate}
            weeks={weeks}
            setWeeks={setWeeks}
            selectedWeek={selectedWeek}
            setSelectedWeek={setSelectedWeek}
            games={games}
            setGames={setGames}
            weekProjections={weekProjections}
            setWeekProjections={setWeekProjections}
            selectedGame={selectedGame}
            setSelectedGame={setSelectedGame}
            hasSimResults={hasSimResults}
            setHasSimResults={setHasSimResults}
            allSimResults={allSimResults}
            setAllSimResults={setAllSimResults}
            simResults={simResults}
            setSimResults={setSimResults}
            generatedLineups={generatedLineups}
            setGeneratedLineups={setGeneratedLineups}
            setCurrentPage={setCurrentPage}
            simVersion={simStatus?.sims_updated_at ?? null}
          />
        );
      case 'dfs_summary':
        return (
          <DfsSummary
            selectedWeek={selectedWeek}
            selectedSlate={selectedSlate}
            weekProjections={weekProjections}
            allSimResults={allSimResults}
            simResults={simResults}
            generatedLineups={generatedLineups}
            setCurrentPage={setCurrentPage}
          />
        );
      case 'optimizer': {
        const isEtr = projectionSource === 'etr';
        return (
          <Optimizer
            key={projectionSource}
            projectionSource={projectionSource}
            setProjectionSource={setProjectionSource}
            allSimResults={allSimResults}
            simResults={simResults}
            weekProjections={weekProjections}
            games={games}
            weeks={weeks}
            selectedWeek={selectedWeek}
            setSelectedWeek={setSelectedWeek}
            optimizerLineups={isEtr ? etrOptimizerLineups : optimizerLineups}
            setOptimizerLineups={isEtr ? setEtrOptimizerLineups : setOptimizerLineups}
            optimizerSettings={isEtr ? etrOptimizerSettings : optimizerSettings}
            setOptimizerSettings={isEtr ? setEtrOptimizerSettings : setOptimizerSettings}
            dkSlates={dkSlates}
            selectedDraftGroupId={selectedDraftGroupId}
            slateLoad={slateLoad}
            setSelectedDraftGroupId={setSelectedDraftGroupId}
          />
        );
      }
      case 'showdown_optimizer':
        return (
          <ShowdownOptimizer
            key={projectionSource}
            dataFailed={slateLoad.failed}
            projectionSource={projectionSource}
            setProjectionSource={setProjectionSource}
            initialGameId={showdownGameId}
            onGameChange={setShowdownGameId}
            simVersion={simStatus?.sims_updated_at ?? null}
            allSimResults={allSimResults}
            games={games}
            weeks={weeks}
            selectedWeek={selectedWeek}
            setSelectedWeek={setSelectedWeek}
          />
        );
      case 'eval_postmortem':
        // Money and ETR figures: local only, like the Bankroll page.
        return import.meta.env.DEV ? <PostMortem /> : null;
      case 'eval_games':
      case 'eval_thinking':
      case 'eval_players':
      case 'eval_rankings':
      case 'eval_pool':
      case 'eval_structures':
        return (
          <EvaluationPage
            view={currentPage.replace('eval_', '')}
            weeks={weeks}
            selectedWeek={selectedWeek}
            setSelectedWeek={setSelectedWeek}
          />
        );
      case 'sim_replays':
        return (
          <SimReplays />
        );
      case 'slate_leaders':
        return <SlateLeaders />;
      case 'cash_lineups':
        return (
          <CashLineups
            key={projectionSource}
            projectionSource={projectionSource}
            setProjectionSource={setProjectionSource}
            weeks={weeks}
            selectedWeek={selectedWeek}
            setSelectedWeek={setSelectedWeek}
          />
        );
      case 'bankroll':
        // Local only (see pagesConfig): published builds drop the page entirely.
        return import.meta.env.DEV ? <Bankroll /> : null;
      case 'leverage':
        return (
          <Leverage
            weekProjections={weekProjections}
            allSimResults={allSimResults}
            dkSlates={dkSlates}
            selectedDraftGroupId={selectedDraftGroupId}
            slateLoad={slateLoad}
            setSelectedDraftGroupId={setSelectedDraftGroupId}
          />
        );
      case 'injury_report':
        return <InjuryReport />;
      case 'props':
        return <PropMarkets weeks={weeks} selectedWeek={selectedWeek} setSelectedWeek={setSelectedWeek} />;
      case 'pickem_lines':
        return <PickemLines weeks={weeks} selectedWeek={selectedWeek} setSelectedWeek={setSelectedWeek} />;
      case 'pickem_results':
        return <PickemResults weeks={weeks} selectedWeek={selectedWeek} setSelectedWeek={setSelectedWeek} />;
      case 'about':
        return <About />;
      case 'roadmap':
        return <Roadmap />;
      default:
        return <Home setCurrentPage={setCurrentPage} />;
    }
  };

  return (
    <div style={{
      display: 'flex',
      flexDirection: 'column',
      minHeight: '100vh',
      maxWidth: (currentPage === 'optimizer' || currentPage === 'showdown_optimizer' || currentPage === 'injury_report' || currentPage.startsWith('eval_')) ? '1680px' : '1280px',
      margin: '0 auto',
      padding: '20px',
      boxSizing: 'border-box'
    }}>
      {/* Global Header Navigation */}
      <Navbar
        currentPage={currentPage}
        setCurrentPage={setCurrentPage}
        selectedWeek={selectedWeek}
        selectedDraftGroupId={selectedDraftGroupId}
        setGames={setGames}
      />

      {/* Page Content viewport */}
      <main style={{ flexGrow: 1, display: 'flex', flexDirection: 'column' }}>
        <SimStatusBanner status={simStatus} week={selectedWeek}
                         rebuilding={refreshing || (loadedVersion == null && simStatus && !simStatus.results_ready)} />
        <LoadErrorBanner parts={failedParts} week={selectedWeek} onRetry={retryLoad} />
        {renderPageContent()}
      </main>

      {/* Progress tracking footer */}
      <ProgressFooter setCurrentPage={setCurrentPage} />
    </div>
  )
}

/**
 * Shown on every page when week data failed to load.
 * Inputs: parts (string[] of what failed; empty renders nothing), week
 *   (selected week), onRetry (fn -> refetches).
 */
function LoadErrorBanner({ parts, week, onRetry }) {
  if (!parts.length) return null;
  return (
    <div role="alert" style={{
      margin: '8px 16px', padding: '10px 14px', borderRadius: '8px', fontSize: '0.84rem',
      background: 'rgba(239,68,68,0.12)', border: '1px solid rgba(239,68,68,0.45)', color: '#ef4444',
      display: 'flex', alignItems: 'center', gap: '12px', flexWrap: 'wrap',
    }}>
      <span>⚠ Couldn’t load {parts.join(', ')} for Week {week}. Check that the API is running on port 8002.</span>
      <button onClick={onRetry} style={{
        padding: '5px 14px', borderRadius: '6px', cursor: 'pointer', fontWeight: 700,
        border: '1px solid rgba(239,68,68,0.5)', background: 'rgba(239,68,68,0.15)', color: '#ef4444',
      }}>Retry</button>
    </div>
  );
}

/**
 * One-line sim-run status strip (2026-09-23), shown on every page.
 * Inputs: status (GET /api/sim_status payload | null), week (selected week),
 * rebuilding (bool -- a finished run's projections are still being rebuilt).
 * Renders: "running" while a sim run is writing, "rebuilding" after it lands,
 * otherwise a quiet "N sims/game · updated <time>" line. Nothing when unknown.
 */
function SimStatusBanner({ status, week, rebuilding }) {
  if (!status || status.week !== week) return null;
  const t = (unix) => new Date(unix * 1000).toLocaleTimeString([], { hour: 'numeric', minute: '2-digit' });
  const iters = status.iterations ? `${status.iterations.toLocaleString()} sims/game` : null;
  const base = { margin: '8px 16px 0', padding: '6px 12px', borderRadius: '8px', fontSize: '0.78rem' };
  if (status.running) {
    const r = status.running;
    const what = r.games?.length ? `re-simming ${r.games.join(', ')}` : `running all Week ${week} games`;
    return (
      <div style={{ ...base, background: 'rgba(245,158,11,0.12)', border: '1px solid rgba(245,158,11,0.4)', color: 'var(--accent-gold)' }}>
        ⏳ New sims in progress — {what}{r.iterations ? ` at ${r.iterations.toLocaleString()} sims/game` : ''}, started {t(r.started_at)}.
        Pages will update automatically when it finishes.
      </div>
    );
  }
  if (rebuilding) {
    return (
      <div style={{ ...base, background: 'rgba(56,189,248,0.10)', border: '1px solid rgba(56,189,248,0.35)', color: 'var(--accent-primary)' }}>
        ✓ New sims finished{status.sims_updated_at ? ` at ${t(status.sims_updated_at)}` : ''}{iters ? ` (${iters})` : ''} — rebuilding projections, which can take several minutes.
        Score charts already show the new run; tables update when the rebuild finishes.
      </div>
    );
  }
  if (!status.sims_updated_at) return null;
  return (
    <div style={{ ...base, padding: '2px 12px', color: 'var(--text-muted)', fontSize: '0.72rem', textAlign: 'right' }}>
      Week {week} sims{iters ? `: ${iters}` : ''} · updated {t(status.sims_updated_at)}
    </div>
  );
}
