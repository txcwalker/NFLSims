import { useState } from 'react';
import { ApiService } from '../api';
import { inputStyle } from '../optimizerShared';

/**
 * "Not listed?" box for the DK contest pickers: loads a contest by its link or
 * ID, which DraftKings still answers for after it fills and leaves the lobby.
 *
 * Inputs:  draftGroupId (number|null) -- slate the page is on; a contest from a
 *          different slate is refused. null skips that check.
 *          onFound(contest) -- called with the picker-shaped contest dict.
 * Output:  renders an input + button; no state outside the callback.
 */
export default function ContestIdLookup({ draftGroupId, onFound }) {
  const [text, setText] = useState('');
  const [message, setMessage] = useState('');

  const load = async () => {
    // Prefer the number after "contest/..." in a link; else the first long number.
    const id = (text.match(/(?:contest|gamecenter|draftteam)\/(\d+)/i) || text.match(/(\d{7,})/))?.[1];
    if (!id) { setMessage('Paste a contest link or its numeric ID.'); return; }
    setMessage('Looking up…');
    const res = await ApiService.lookupDkContest(id);
    if (!res?.contest) { setMessage(`Not found: ${res?.error || 'no response'}`); return; }
    if (draftGroupId && res.draft_group_id !== Number(draftGroupId)) {
      setMessage(`"${res.contest.name}" is on a different slate than this page.`);
      return;
    }
    setText('');
    setMessage(`Loaded ${res.contest.name}.`);
    onFound(res.contest);
  };

  return (
    <div style={{ marginBottom: '10px' }}>
      <div style={{ display: 'flex', gap: '4px' }}>
        <input type="text" placeholder="Full contest? Paste link or ID" value={text}
          onChange={e => setText(e.target.value)}
          onKeyDown={e => e.key === 'Enter' && load()}
          style={{ ...inputStyle, flex: 1, minWidth: 0 }} />
        <button type="button" onClick={load} style={{
          padding: '4px 10px', borderRadius: '7px', cursor: 'pointer', fontWeight: 700, fontSize: '0.75rem',
          background: 'rgba(0,242,254,0.14)', color: 'var(--accent-primary)', border: '1px solid rgba(0,242,254,0.3)',
        }}>Load</button>
      </div>
      {message && <div style={{ fontSize: '0.7rem', color: 'var(--text-muted)', marginTop: '3px' }}>{message}</div>}
    </div>
  );
}
