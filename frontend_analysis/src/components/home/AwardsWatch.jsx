import { Medal } from 'lucide-react';

/**
 * Awards watch (home page): MVP / OPOY / ROY favorites.
 *
 * Inputs:  `awards` prop -- null (no feed yet) or
 *          { source: 'Polymarket' | 'Kalshi' | ..., updated: ISO string,
 *            markets: [{ award: 'MVP', candidates: [{ name, team, prob }] }] }
 *          where `prob` is an implied probability 0..1.
 * Outputs: one card per award with the top 5 candidates; empty-state placeholder
 *          when `awards` is null.
 * Purpose: layout slot designed around live prediction-market odds (Polymarket /
 *          Kalshi) as the interim data source. The sim-based awards model is an
 *          offseason project; when it lands it can feed the same shape (set
 *          `source` to 'Deepthrow model').
 */
const AWARD_SLOTS = ['MVP', 'OPOY', 'ROY'];

function AwardCard({ award, market }) {
  const top = (market?.candidates || []).slice().sort((a, b) => b.prob - a.prob).slice(0, 5);
  return (
    <div className="panel" style={{ padding: '16px' }}>
      <div style={{ fontWeight: 700, fontSize: '14px', letterSpacing: '0.04em', marginBottom: '10px' }}>{award}</div>
      {top.length === 0 ? (
        <div style={{ color: 'var(--text-muted)', fontSize: '12px' }}>Odds feed not connected yet.</div>
      ) : (
        <div style={{ display: 'flex', flexDirection: 'column', gap: '8px' }}>
          {top.map(c => (
            <div key={c.name} style={{ fontSize: '12px' }}>
              <div style={{ display: 'flex', justifyContent: 'space-between' }}>
                <span style={{ fontWeight: 600 }}>{c.name} <span style={{ color: 'var(--text-muted)', fontSize: '10px' }}>{c.team}</span></span>
                <span style={{ color: 'var(--accent-cyan)', fontWeight: 700 }}>{(c.prob * 100).toFixed(c.prob < 0.1 ? 1 : 0)}%</span>
              </div>
              <div style={{ height: '3px', background: 'var(--bg-tertiary)', borderRadius: '2px', marginTop: '3px' }}>
                <div style={{ width: `${Math.min(100, c.prob * 100)}%`, height: '100%', background: 'var(--accent-cyan)', borderRadius: '2px' }} />
              </div>
            </div>
          ))}
        </div>
      )}
    </div>
  );
}

function AwardsWatch({ awards }) {
  const byName = Object.fromEntries((awards?.markets || []).map(m => [m.award, m]));
  return (
    <section style={{ marginTop: '32px' }}>
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'baseline', flexWrap: 'wrap', gap: '8px', marginBottom: '16px' }}>
        <h2 style={{ fontSize: '18px', textTransform: 'uppercase', letterSpacing: '0.05em', margin: 0, display: 'flex', alignItems: 'center', gap: '8px' }}>
          <Medal size={18} color="var(--accent-orange)" /> Awards Watch
        </h2>
        <span style={{ fontSize: '11px', color: 'var(--text-muted)' }}>
          {awards ? `Market odds via ${awards.source}${awards.updated ? ` · updated ${new Date(awards.updated).toLocaleString()}` : ''}` : 'Market odds coming soon'}
        </span>
      </div>
      <div className="games-grid" style={{ gridTemplateColumns: 'repeat(auto-fit, minmax(260px, 1fr))' }}>
        {AWARD_SLOTS.map(a => <AwardCard key={a} award={a} market={byName[a]} />)}
      </div>
    </section>
  );
}

export default AwardsWatch;
