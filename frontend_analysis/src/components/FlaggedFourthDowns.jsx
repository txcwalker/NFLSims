// FlaggedFourthDowns.jsx
// Inputs : flagStore (the object returned by useFourthDownFlags()).
// Outputs: the "Flagged" review tab of the 4th Down Explorer: every 4th down flagged in ANY game or
//          week, newest first, with the saved card, an editable note and a "reviewed" checkbox.
// Purpose: flag a bunch while clicking through games, then investigate them together here. Each flag
//          holds a snapshot of the card as it looked when flagged, so this works even after the
//          game has dropped off the live feed.
import { useEffect, useState } from 'react';
import { Flag } from 'lucide-react';
import FourthDownCard, { CoachLine, GradeChip } from './FourthDownCard';
import { actionWord } from '../fourthDownHelpers';

function gameLabel(snap) {
  const teams = snap.away_team && snap.home_team ? `${snap.away_team} @ ${snap.home_team}` : 'Game';
  const d = snap.game_date ? new Date(snap.game_date) : null;
  return d && !isNaN(d) ? `${teams} · ${d.toLocaleDateString(undefined, { month: 'short', day: 'numeric' })}` : teams;
}

function FlaggedFourthDowns({ flagStore }) {
  const { flags, saveNote, setReviewed, remove, error } = flagStore;
  const [filter, setFilter] = useState('open');          // 'open' | 'reviewed' | 'all'
  const [selectedKey, setSelectedKey] = useState(null);
  const [draft, setDraft] = useState('');

  const shown = flags.filter(f => filter === 'all' || (filter === 'reviewed') === !!f.reviewed);
  const selected = shown.find(f => f.key === selectedKey) || shown[0] || null;

  // keep the note box in sync when switching between flags
  useEffect(() => { setDraft(selected ? selected.note || '' : ''); }, [selected?.key]);   // eslint-disable-line react-hooks/exhaustive-deps

  return (
    <div className="live-wp-workspace">
      <div className="panel feed-container" style={{ height: '100%' }}>
        <div className="panel-header">
          <span className="panel-title"><Flag size={16} /> Flagged 4th Downs ({flags.length})</span>
          <select className="form-select" value={filter} onChange={(e) => setFilter(e.target.value)} style={{ width: '130px', fontSize: '12px' }}>
            <option value="open">To review</option>
            <option value="reviewed">Reviewed</option>
            <option value="all">All</option>
          </select>
        </div>
        {error && <div style={{ color: 'var(--accent-red)', fontSize: '12px', marginTop: '8px' }}>{error}</div>}
        <div style={{ marginTop: '12px' }}>
          {shown.length === 0 ? (
            <div style={{ padding: '24px', textAlign: 'center', color: 'var(--text-muted)' }}>
              {flags.length === 0
                ? 'Nothing flagged yet. Use the Flag button on any 4th down card (Game Center or Live Decision Feed).'
                : 'Nothing in this filter.'}
            </div>
          ) : shown.map(f => {
            const s = f.snapshot || {};
            return (
              <div
                key={f.key}
                className={`play-card ${selected && selected.key === f.key ? 'active' : ''}`}
                onClick={() => setSelectedKey(f.key)}
              >
                <div style={{ display: 'flex', justifyContent: 'space-between', fontSize: '11px', color: 'var(--text-muted)', marginBottom: '4px' }}>
                  <span>{gameLabel(s)}</span>
                  <span>{f.reviewed ? '✓ reviewed' : ''}</span>
                </div>
                <div style={{ fontWeight: 600, color: 'var(--accent-orange)' }}>{s.desc || f.key}</div>
                <div style={{ marginTop: '6px', display: 'flex', flexWrap: 'wrap', gap: '8px', alignItems: 'center' }}>
                  {s.recommendation && (
                    <GradeChip grade={s.verdict === 'toss_up' ? 'toss_up' : 'best'}>
                      {s.verdict === 'toss_up' ? 'Toss-up' : actionWord(s.recommendation)}
                    </GradeChip>
                  )}
                  <CoachLine play={s} />
                </div>
                {f.note && <div style={{ fontSize: '11px', color: 'var(--text-secondary)', marginTop: '6px' }}>📝 {f.note}</div>}
              </div>
            );
          })}
        </div>
      </div>

      {selected ? (
        <div style={{ display: 'flex', flexDirection: 'column', gap: '12px', overflowY: 'auto' }}>
          <FourthDownCard
            play={selected.snapshot || {}}
            flagged
            onToggleFlag={() => remove(selected)}
            title={gameLabel(selected.snapshot || {})}
            scoreLine={selected.snapshot?.actual ? `Actual: ${selected.snapshot.actual}` : null}
          />
          <div className="panel" style={{ flexShrink: 0 }}>
            <div className="panel-header"><span className="panel-title">Review notes</span></div>
            <textarea
              className="form-input"
              rows={4}
              style={{ width: '100%', marginTop: '10px', resize: 'vertical' }}
              placeholder="Why does this one look off? What would you check?"
              value={draft}
              onChange={(e) => setDraft(e.target.value)}
              onBlur={() => { if (draft !== (selected.note || '')) saveNote(selected, draft); }}
            />
            <label style={{ display: 'flex', alignItems: 'center', gap: '8px', marginTop: '10px', fontSize: '13px' }}>
              <input
                type="checkbox"
                checked={!!selected.reviewed}
                onChange={(e) => setReviewed(selected, e.target.checked)}
              />
              Reviewed
            </label>
          </div>
        </div>
      ) : (
        <div className="panel" style={{ textAlign: 'center', padding: '40px', color: 'var(--text-muted)' }}>
          Select a flagged play to review it.
        </div>
      )}
    </div>
  );
}

export default FlaggedFourthDowns;
