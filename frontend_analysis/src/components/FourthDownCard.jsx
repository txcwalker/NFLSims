// FourthDownCard.jsx
// Inputs : play (one item from GET /api/games/{id}/fourth-downs or POST /api/fourth-down-evaluate:
//          desc, recharts_data[], recommendation, verdict, break_even, bands, called_action,
//          coach_grade, coach_regret ...), flag props (flagged, onToggleFlag), optional `scoreLine`.
// Outputs: the "EV Decision Analytics" card shared by the Game Center tab, the 4th Down Explorer and
//          the Flagged review list, so a verdict reads the same everywhere.
// Purpose: show at a glance (1) the verdict -- clear call vs toss-up, (2) how the coach's actual
//          choice grades, (3) the conversion break-even gauge, (4) every option's win probability.
//          Bars are colored by VERDICT (best / toss-up / acceptable / wrong), not by option.
import { Flag, Cpu } from 'lucide-react';
import { BarChart, Bar, XAxis, YAxis, CartesianGrid, Tooltip, ResponsiveContainer, Cell, LabelList } from 'recharts';
import { actionWord, fmtPct, gradeMeta } from '../fourthDownHelpers';

/** Small colored verdict pill: "Best", "Toss-up", "Acceptable", "Wrong". */
export function GradeChip({ grade, children, title }) {
  const m = gradeMeta(grade);
  return (
    <span
      title={title}
      style={{
        display: 'inline-block', padding: '2px 8px', borderRadius: '10px', fontSize: '11px', fontWeight: 700,
        color: m.color, background: m.bg, border: `1px solid ${m.color}`, whiteSpace: 'nowrap',
      }}
    >
      {children || m.label}
    </span>
  );
}

/** "Coach: Punt · Acceptable (-2.1 pts)" -- null when the play has no graded real decision. */
export function CoachLine({ play }) {
  if (!play.called_action) return null;
  const graded = !!play.coach_grade;
  return (
    <span style={{ fontSize: '12px', color: 'var(--text-secondary)', display: 'inline-flex', gap: '6px', alignItems: 'center' }}>
      Coach: <strong style={{ color: 'var(--text-primary)' }}>{actionWord(play.called_action)}</strong>
      {graded ? (
        <>
          <GradeChip grade={play.coach_grade} />
          {play.coach_regret > 0 && <span style={{ color: 'var(--text-muted)' }}>(−{play.coach_regret.toFixed(1)} pts)</span>}
        </>
      ) : (
        <span style={{ color: 'var(--text-muted)' }}>(not rated: option not modeled here)</span>
      )}
    </span>
  );
}

/**
 * The conversion-rate gauge. Track = 0-100% conversion. Shaded band = conversion rates where Go and
 * the best kick are a toss-up; tick = break-even (Go equals the kick); diamond = the model's rate.
 * Diamond right of the band -> Go clearly better; left -> the kick clearly better.
 */
function BreakEvenGauge({ be, kickName }) {
  const pos = (v) => `${Math.min(100, Math.max(0, v))}%`;
  const inBand = be.model_pct >= be.band_low_pct && be.model_pct <= be.band_high_pct;
  const side = inBand ? 'toss-up' : be.model_pct > be.band_high_pct ? 'favors Go' : `favors ${actionWord(kickName).toLowerCase()}`;
  return (
    <div style={{ borderTop: '1px solid var(--border-color)', paddingTop: '12px' }}>
      <div style={{ fontSize: '12px', color: 'var(--text-secondary)', marginBottom: '8px' }}>
        Going matches the {actionWord(kickName).toLowerCase()} if the conversion works{' '}
        <strong style={{ color: 'var(--text-primary)' }}>{be.break_even_pct}%</strong> of the time. The model has{' '}
        <strong style={{ color: 'var(--text-primary)' }}>{be.model_pct}%</strong>{' '}
        ({be.cushion_pts >= 0 ? '+' : ''}{be.cushion_pts} pts of cushion, {side}).
      </div>
      <div style={{ position: 'relative', height: '22px', margin: '0 6px' }}>
        <div style={{ position: 'absolute', top: '9px', left: 0, right: 0, height: '4px', background: 'var(--border-color)', borderRadius: '2px' }} />
        <div
          title={`Toss-up if conversion is between ${be.band_low_pct}% and ${be.band_high_pct}%`}
          style={{
            position: 'absolute', top: '6px', height: '10px', borderRadius: '3px',
            left: pos(be.band_low_pct), width: `${Math.max(0, be.band_high_pct - be.band_low_pct)}%`,
            background: gradeMeta('toss_up').bg, border: `1px solid ${gradeMeta('toss_up').color}`,
          }}
        />
        <div title={`Break-even ${be.break_even_pct}%`} style={{ position: 'absolute', top: '2px', left: pos(be.break_even_pct), width: '2px', height: '18px', background: 'var(--text-secondary)' }} />
        <div
          title={`Model ${be.model_pct}%`}
          style={{
            position: 'absolute', top: '5px', left: pos(be.model_pct), width: '11px', height: '11px', marginLeft: '-5px',
            transform: 'rotate(45deg)', background: 'var(--accent-cyan)', border: '1px solid var(--bg-primary)',
          }}
        />
      </div>
      <div style={{ display: 'flex', justifyContent: 'space-between', fontSize: '10px', color: 'var(--text-muted)', margin: '2px 6px 0' }}>
        <span>0%</span>
        <span>toss-up band {be.band_low_pct}–{be.band_high_pct}%</span>
        <span>100% conversion</span>
      </div>
    </div>
  );
}

// `scroll`: for fixed-height parents (the Explorer's two-column workspace) -- the card scrolls inside its cell.
function FourthDownCard({ play, flagged = false, onToggleFlag, scoreLine, title = 'EV Decision Analytics', scroll = false }) {
  const options = play.recharts_data || [];
  const tossUp = (play.toss_up_options || []).length > 0 && play.verdict === 'toss_up';
  const kick = options.filter(o => o.name !== 'GO' && o.wp != null).sort((a, b) => b.wp - a.wp)[0];
  const bands = play.bands || { toss_up_pts: 1.5, acceptable_pts: 5 };

  return (
    <div className="panel" style={{ display: 'flex', flexDirection: 'column', flexShrink: 0, ...(scroll ? { maxHeight: '100%', overflowY: 'auto' } : {}) }}>
      <div className="panel-header">
        <span className="panel-title"><Cpu size={16} /> {title}</span>
        {onToggleFlag && (
          <button
            type="button"
            onClick={() => onToggleFlag(play)}
            title={flagged ? 'Flagged for review — click to remove' : 'Flag this 4th down for review'}
            aria-pressed={flagged}
            style={{
              display: 'inline-flex', alignItems: 'center', gap: '6px', cursor: 'pointer',
              background: flagged ? 'var(--accent-orange-bg)' : 'transparent',
              color: flagged ? 'var(--accent-orange)' : 'var(--text-muted)',
              border: `1px solid ${flagged ? 'var(--accent-orange)' : 'var(--border-color)'}`,
              borderRadius: '6px', padding: '3px 9px', fontSize: '11px', fontWeight: 700,
            }}
          >
            <Flag size={13} fill={flagged ? 'currentColor' : 'none'} /> {flagged ? 'Flagged' : 'Flag'}
          </button>
        )}
      </div>

      <div style={{ display: 'flex', flexDirection: 'column', gap: '14px', marginTop: '12px' }}>
        <div>
          <div style={{ fontWeight: 700, fontSize: '15px' }}>{play.desc}</div>
          {scoreLine && <div style={{ fontSize: '12px', color: 'var(--text-secondary)', marginTop: '4px' }}>{scoreLine}</div>}
        </div>

        {/* Verdict strip: the one-glance read */}
        {play.recommendation && (
          <div style={{ display: 'flex', flexWrap: 'wrap', gap: '10px', alignItems: 'center' }}>
            {tossUp ? (
              <GradeChip grade="toss_up" title={`Options within ${bands.toss_up_pts} win-prob points are indistinguishable for this model`}>
                TOSS-UP: {play.toss_up_options.map(actionWord).join(' / ')}
              </GradeChip>
            ) : (
              <GradeChip grade="best" title="The top option leads the runner-up by more than the toss-up band">
                CLEAR CALL: {actionWord(play.recommendation).toUpperCase()}
              </GradeChip>
            )}
            <CoachLine play={play} />
          </div>
        )}

        <div style={{ height: '190px', width: '100%' }}>
          <ResponsiveContainer width="100%" height="100%">
            <BarChart data={options} margin={{ top: 18, right: 10, left: -20, bottom: 0 }}>
              <CartesianGrid strokeDasharray="3 3" stroke="var(--border-color)" />
              <XAxis dataKey="label" stroke="var(--text-muted)" fontSize={11} />
              <YAxis domain={[0, 100]} stroke="var(--text-muted)" fontSize={11} />
              <Tooltip contentStyle={{ backgroundColor: 'var(--bg-secondary)', borderColor: 'var(--border-color)' }} />
              <Bar dataKey="wp" name="Win Probability %">
                {options.map((o, i) => <Cell key={i} fill={gradeMeta(o.grade).color} />)}
                <LabelList dataKey="wp" position="top" fontSize={11} fill="var(--text-primary)" formatter={(v) => (v == null ? '' : `${v}%`)} />
              </Bar>
            </BarChart>
          </ResponsiveContainer>
        </div>

        {play.break_even && kick && <BreakEvenGauge be={play.break_even} kickName={kick.name} />}

        <table className="tactical-table">
          <thead>
            <tr>
              <th>Option</th>
              <th>Success</th>
              <th>Win prob</th>
              <th>Behind best</th>
              <th>Verdict</th>
            </tr>
          </thead>
          <tbody>
            {options.map(opt => (
              <tr key={opt.name}>
                <td style={{ fontWeight: 600 }}>{opt.label}</td>
                <td>{opt.name === 'PUNT' ? '-' : fmtPct(opt.success_rate)}</td>
                <td style={{ color: opt.wp == null ? 'var(--text-muted)' : 'var(--text-primary)', fontWeight: 600 }}>
                  {fmtPct(opt.wp)}
                  {opt.note && <div style={{ fontSize: '10px', fontWeight: 400, color: 'var(--text-muted)' }}>{opt.note}</div>}
                </td>
                <td style={{ color: 'var(--text-secondary)' }}>
                  {opt.wp == null ? '—' : opt.regret > 0 ? `−${opt.regret.toFixed(1)} pts` : '—'}
                </td>
                <td>{opt.wp == null ? '—' : <GradeChip grade={opt.grade} />}</td>
              </tr>
            ))}
          </tbody>
        </table>

        <div style={{ fontSize: '10px', color: 'var(--text-muted)' }}>
          Verdict bands (win-probability points behind the best option): toss-up ≤ {bands.toss_up_pts}, acceptable ≤ {bands.acceptable_pts}, wrong beyond.
          Model error on a single option is about 1–1.5 pts, so a toss-up is a call the model cannot settle.
        </div>
      </div>
    </div>
  );
}

export default FourthDownCard;
