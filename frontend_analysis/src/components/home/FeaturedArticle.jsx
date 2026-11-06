import { FileText } from 'lucide-react';

/**
 * Featured article of the week (home page).
 *
 * Inputs:  `article` prop -- null (nothing published yet) or
 *          { title, dek, author, date, week, tag, url? }.
 * Outputs: a card; empty-state placeholder when `article` is null.
 * Purpose: layout slot for the weekly hand-written piece (key decision / inflection
 *          point from a recent game). Phase 2 will add the markdown store + API
 *          endpoint that feeds this prop; the component contract is already final.
 */
function FeaturedArticle({ article }) {
  return (
    <section style={{ marginTop: '32px' }}>
      <h2 style={{ fontSize: '18px', marginBottom: '16px', textTransform: 'uppercase', letterSpacing: '0.05em' }}>Featured Article</h2>
      <div className="panel" style={{ display: 'flex', gap: '16px', alignItems: 'flex-start', minHeight: '110px' }}>
        <div style={{ color: 'var(--accent-orange)', flexShrink: 0 }}><FileText size={28} /></div>
        {article ? (
          <div>
            <div style={{ display: 'flex', gap: '8px', marginBottom: '6px', alignItems: 'center' }}>
              {article.tag && <span className="badge badge-orange">{article.tag}</span>}
              <span style={{ fontSize: '11px', color: 'var(--text-muted)' }}>
                {[article.week && `Week ${article.week}`, article.author, article.date].filter(Boolean).join(' · ')}
              </span>
            </div>
            <h3 style={{ fontSize: '20px', marginBottom: '6px' }}>{article.title}</h3>
            <p style={{ fontSize: '13px', color: 'var(--text-secondary)', maxWidth: '760px' }}>{article.dek}</p>
          </div>
        ) : (
          <div>
            <h3 style={{ fontSize: '16px', marginBottom: '6px', color: 'var(--text-secondary)' }}>This week's feature is on its way</h3>
            <p style={{ fontSize: '13px', color: 'var(--text-muted)', maxWidth: '620px' }}>
              A weekly breakdown of a key decision or inflection point from a recent game.
            </p>
          </div>
        )}
      </div>
    </section>
  );
}

export default FeaturedArticle;
