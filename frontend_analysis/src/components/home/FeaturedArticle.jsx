import { FileText } from 'lucide-react';

/**
 * Featured article of the week (home page).
 *
 * Inputs:  `article` prop -- null (nothing published yet) or
 *          { title, dek, author, date, week, tag, url? }.
 * Outputs: a full-width card. With an article: tag, byline, headline and dek.
 *          With null: a slim one-line placeholder, so an unfilled slot does not
 *          spend prime screen space.
 * Purpose: the weekly hand-written piece (key decision / inflection point from a
 *          recent game). Placed directly under the title banner so it is visible
 *          WITHOUT scrolling (Cam, 2026-11-06) -- keep it above the games grid.
 *          Phase 2 adds the markdown store + API endpoint that feeds this prop.
 */
function FeaturedArticle({ article }) {
  if (!article) {
    return (
      <div className="panel" style={{ marginBottom: '24px', padding: '12px 20px', display: 'flex', alignItems: 'center', gap: '12px' }}>
        <FileText size={18} color="var(--accent-orange)" />
        <span style={{ fontSize: '13px', color: 'var(--text-muted)' }}>
          <strong style={{ color: 'var(--text-secondary)' }}>Featured article</strong> · this week's feature is on its way
        </span>
      </div>
    );
  }
  return (
    <div className="panel" style={{ marginBottom: '24px', padding: '20px 24px', borderLeft: '3px solid var(--accent-orange)', cursor: article.url ? 'pointer' : 'default' }}
         onClick={article.url ? () => { window.location.href = article.url; } : undefined}>
      <div style={{ display: 'flex', gap: '10px', marginBottom: '8px', alignItems: 'center', flexWrap: 'wrap' }}>
        <span className="badge badge-orange">Featured</span>
        {article.tag && <span className="badge badge-cyan">{article.tag}</span>}
        <span style={{ fontSize: '11px', color: 'var(--text-muted)' }}>
          {[article.week && `Week ${article.week}`, article.author, article.date].filter(Boolean).join(' · ')}
        </span>
      </div>
      <h2 style={{ fontSize: '24px', marginBottom: '6px' }}>{article.title}</h2>
      <p style={{ fontSize: '14px', color: 'var(--text-secondary)', maxWidth: '820px' }}>{article.dek}</p>
    </div>
  );
}

export default FeaturedArticle;
