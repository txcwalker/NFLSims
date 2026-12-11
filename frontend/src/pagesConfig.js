// src/pagesConfig.js
// A page wrapped in `...(import.meta.env.DEV ? [ ... ] : [])` exists only when you
// run the site yourself (npm run dev); published builds (npm run build) drop it:
// no nav link, no home card, no route.
export const PAGES = [
  {
    id: 'home',
    label: 'Home',
    showInNavbar: false,
    category: 'core',
    description: 'Welcome portal for NFLSims'
  },
  {
    id: 'simulator',
    label: 'Game Explorer',
    showInNavbar: true,
    category: 'core',
    icon: '🏈',
    description: 'Run 10,000 parallel Monte Carlo simulations to find weekly game outcomes and player statistics.'
  },
  {
    id: 'slate_leaders',
    label: 'Weekly Summary',
    showInNavbar: true,
    category: 'core',
    icon: '📊',
    description: 'Weekly summary of simulation averages and percentiles across all games and slates.'
  },
  {
    id: 'dfs_summary',
    label: 'Slate DFS Summary',
    showInNavbar: false,
    category: 'core',
    icon: '📊',
    description: 'Projections & target summary for the slate.'
  },
  {
    id: 'optimizer',
    label: 'DFS Optimizer',
    showInNavbar: true,
    category: 'tool',
    icon: '⚡',
    description: 'Build optimal DraftKings and FanDuel lineups using mathematical constraints (knapsack solver) on our simulated projections or ETR\'s (DraftKings only).'
  },
  {
    id: 'showdown_optimizer',
    label: 'Showdown Optimizer',
    showInNavbar: true,
    category: 'tool',
    icon: '✧',
    description: 'Single-game Showdown (CPT + 5 FLEX) lineup builder with a leverage dial that trades ceiling for lower total lineup ownership. Runs on our sims or ETR projections.'
  },
  // Evaluation dropdown (2026-09-29): one page per model-accuracy grader,
  // all rendered by pages/EvaluationPage.jsx. DFS contest review lives on
  // Sim Replays; paper-trade results on Bankroll.
  ...(import.meta.env.DEV ? [
    {
      id: 'eval_postmortem',
      label: 'Post Mortem',
      showInNavbar: true,
      category: 'eval',
      icon: '🔬',
      description: 'How the latest slate went: your entries and paper lineups against the players you want to learn from, what was a mistake before lock and what was luck.'
    }
  ] : []),
  {
    id: 'eval_games',
    label: 'Game Lines',
    showInNavbar: true,
    category: 'eval',
    icon: '🎲',
    description: 'Sim spreads, totals and win probabilities graded against opening/closing Vegas lines and the actual results -- accuracy, ATS/total/moneyline records, calibration and CLV.'
  },
  {
    id: 'eval_thinking',
    label: 'What the Sims Think',
    showInNavbar: true,
    category: 'eval',
    icon: '🧠',
    description: "Why the sim likes each team: points of margin each unit (QB, catchers, blocking, pass rush...) is worth in a game, plus how much the engine reacts to each input in general."
  },
  {
    id: 'eval_players',
    label: 'Player Projections',
    showInNavbar: true,
    category: 'eval',
    icon: '🏃',
    description: 'Every QB/RB/WR/TE projection graded against the real stat line -- interval coverage, bias, error and where each player finished inside their own sim distribution.'
  },
  {
    id: 'eval_rankings',
    label: 'Rankings',
    showInNavbar: true,
    category: 'eval',
    icon: '🏆',
    description: 'Weekly positional rankings graded against actual finishes in season-long scoring formats -- rank correlation, top-12 hit rates and probability skill.'
  },
  {
    id: 'eval_pool',
    label: 'Lineup Pool',
    showInNavbar: true,
    category: 'eval',
    icon: '🎰',
    description: 'Every lineup the Optimizer generated pre-lock, played or not, graded against the real $1 First Down field -- calibration of predicted ITM/top-1%/EV, stale-lineup decay, exposure gaps and build-by-build results.'
  },
  {
    id: 'eval_structures',
    label: 'Contests',
    showInNavbar: true,
    category: 'eval',
    icon: '💰',
    description: 'Payout structure of every contest you download -- where the money sits by rank window, cash %, rake %, overlay and the share of the pool in the top 1, top 10 and top 1% of entries, pre-lock and post-lock.'
  },
  // Pickems dropdown (2026-10-03): Underdog Pick'em lines pasted by hand (their
  // ToS only allows manual access, so no scraper) and graded against our sims.
  {
    id: 'pickem_lines',
    label: 'Underdog Lines',
    showInNavbar: true,
    category: 'pickems',
    icon: '🐕',
    description: "Paste the Underdog Pick'em board and see which legs our sims say are +EV, with the minimum multiplier worth taking."
  },
  {
    id: 'pickem_results',
    label: 'Underdog Grading',
    showInNavbar: true,
    category: 'pickems',
    icon: '🧾',
    description: 'Underdog legs settled against real stat lines at the opening and closing multipliers -- do our +EV legs pay, and is our probability better than the market\'s?'
  },
  {
    id: 'sim_replays',
    label: 'Sim Replays',
    showInNavbar: true,
    category: 'tool',
    icon: '🔁',
    description: 'Pick a contest you actually entered and see your submitted lineup(s) -- real points and rank -- next to our sim\'s own pre-game projected distribution for that exact lineup. Also holds each showdown game\'s field analysis and field sim replay.'
  },
  ...(import.meta.env.DEV ? [
    {
      id: 'bankroll',
      label: 'Bankroll',
      showInNavbar: true,
      category: 'tool',
      icon: '🏦',
      description: 'Real-money bankroll from your DraftKings contest standings: net P&L, ROI and top-finish rates by week, expected vs actual, for Classic and Showdown.'
    }
  ] : []),
  {
    id: 'cash_lineups',
    label: 'Cash Lineups',
    showInNavbar: true,
    category: 'tool',
    icon: '💰',
    description: "This slate's own top cash-optimal (pure median, zero-variance) lineup builds -- also the consensus signal feeding ownership projections."
  },
  {
    id: 'leverage',
    label: 'Ownership Leverage',
    showInNavbar: true,
    category: 'tool',
    wip: true,   // real page, shown with a WIP tag (isDevelopment would swap in a preview)
    icon: '🎯',
    description: 'Median, ceiling, optimal-lineup rate, projected ownership, and box-score volume stats (attempts/yards/TDs/catches) for every player -- leverage = optimal% - own%.'
  },
  {
    id: 'injury_report',
    label: 'Injury Report',
    showInNavbar: true,
    category: 'tool',
    icon: '🩹',
    description: 'Every player DraftKings tags Q / D / OUT / IR, with the newest RotoWire blurbs read into one call (Out, In, Questionable trending In / Out) -- a research starting point; the official team reports stay the source of truth.'
  },
  {
    id: 'props',
    label: 'Prop Bet Finder',
    showInNavbar: true,
    category: 'tool',
    // Draft 2026-09-26: live Polymarket US prop ladders vs. our sims (pages/PropMarkets.jsx).
    // The old isDevelopment mock preview in InDevelopment.jsx no longer renders for this id.
    icon: '🎯',
    description: 'Compare our simulated player-stat probabilities with live prediction-market prop prices (Polymarket US first; Kalshi later).'
  },
  {
    id: 'about',
    label: 'Methodology',
    showInNavbar: true,
    category: 'meta',
    icon: '📚',
    description: 'Deep dive into the underlying physics of the simulation engine.'
  },
  {
    id: 'roadmap',
    label: 'Roadmap',
    showInNavbar: true,
    category: 'meta',
    icon: '🗺️',
    description: 'Living map and progress log of all project components.'
  }
];
