import { pillBtnBase } from '../optimizerShared';

const SOURCES = [
  ['sim', 'Our Sims', 'Projections from our Monte Carlo sims'],
  ['etr', 'ETR', 'Establish The Run projections (needs the weekly CSV in data/etr/)'],
];

/**
 * Two-button switch for which projections feed an optimizer.
 * Inputs: value ('sim' | 'etr', owned by App), onChange (fn(source)),
 *   disabled (bool -- true while a run is in flight, so its result can't land
 *   in a page that has already been swapped out).
 * Output: JSX -- a pill pair shared by the Classic and Showdown optimizers.
 * Purpose: one optimizer page per format. App re-keys the optimizer on the
 *   source, so each source keeps its own saved settings, edits and builds.
 */
export default function ProjectionSourceToggle({ value, onChange, disabled = false }) {
  return (
    <div style={{ display: 'flex', gap: '6px' }}>
      {SOURCES.map(([id, label, hint]) => (
        <button key={id}
          onClick={() => id !== value && onChange(id)}
          disabled={disabled}
          aria-pressed={value === id}
          title={hint}
          style={{
            ...pillBtnBase,
            padding: '6px 14px',
            cursor: disabled ? 'not-allowed' : 'pointer',
            opacity: disabled ? 0.5 : 1,
            background: value === id ? 'rgba(0,242,254,0.15)' : 'rgba(255,255,255,0.04)',
            color: value === id ? 'var(--accent-primary)' : 'var(--text-white)',
            borderColor: value === id ? 'rgba(0,242,254,0.4)' : 'rgba(255,255,255,0.1)',
          }}
        >{label}</button>
      ))}
    </div>
  );
}
