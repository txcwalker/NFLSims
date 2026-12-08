// fourthDownHelpers.js
// Shared display helpers for the 4th-down explorer (FourthDowns.jsx, GameSummary.jsx,
// components/FourthDownCard.jsx).
//
// Why this exists: /api/games/{id}/fourth-downs returns wp = null for an option
// the engine deliberately does not model (punt inside the opp 35, FG over the
// max kick distance). The UI used to receive 0 for these and drew a real-looking
// "0%" bar. These helpers keep "not modeled" visibly different from "0%".

/**
 * Inputs:  options (array of {name, wp, ...}) from a play's recharts_data.
 * Outputs: name ('GO' | 'PUNT' | 'FG') of the highest-WP option, ignoring
 *          options whose wp is null; undefined if none have a value.
 */
export function bestOptionName(options) {
  const live = (options || []).filter(o => o.wp !== null && o.wp !== undefined);
  if (live.length === 0) return undefined;
  return live.reduce((a, b) => (b.wp > a.wp ? b : a)).name;
}

/** Percent cell text: a number -> "36.8%", null/undefined -> an em dash. */
export function fmtPct(v) {
  return v === null || v === undefined ? '—' : `${v}%`;
}

// Verdict scale (the engine decides which option gets which; see decision_engine.grade_options):
//   best        the clear top option
//   toss_up     the model cannot separate these options (within the toss-up band of the best)
//   acceptable  behind the best but inside the acceptable band
//   wrong       far enough behind the best to cost real win probability
// Colors are used on bars, chips and the coach line so one glance reads the same everywhere.
export const GRADE_META = {
  best:       { label: 'Best',       color: '#10b981', bg: 'rgba(16, 185, 129, 0.14)' },
  toss_up:    { label: 'Toss-up',    color: '#f5b301', bg: 'rgba(245, 179, 1, 0.14)' },
  acceptable: { label: 'Acceptable', color: '#60a5fa', bg: 'rgba(96, 165, 250, 0.14)' },
  wrong:      { label: 'Wrong',      color: '#ef4444', bg: 'rgba(239, 68, 68, 0.14)' },
};

/** Meta for a grade key, or a neutral fallback for null/unknown (option not graded). */
export function gradeMeta(grade) {
  return GRADE_META[grade] || { label: '—', color: 'var(--text-muted)', bg: 'transparent' };
}

/** "GO" -> "Go", "FG" -> "Field goal" etc., for sentences. */
export function actionWord(name) {
  return { GO: 'Go for it', PUNT: 'Punt', FG: 'Field goal' }[name] || name || '';
}
