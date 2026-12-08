// useFourthDownFlags.js
// Inputs : none (talks to /api/fourth-down-flags through ApiService).
// Outputs: { flags, flagged(gameId, playId), toggle(play), saveNote, setReviewed, remove, error }.
// Purpose: one shared source of truth for "which 4th downs did I flag" so the Game Center tab,
//          the 4th Down Explorer and the Flagged review tab agree. Flags live on the server
//          (data/fourth_down_flags/flags.json), so they span every game and week.
import { useCallback, useEffect, useState } from 'react';
import { ApiService } from './api';

export function useFourthDownFlags() {
  const [flags, setFlags] = useState([]);
  const [error, setError] = useState('');

  const reload = useCallback(async () => {
    try {
      setFlags(await ApiService.getFourthDownFlags());
      setError('');
    } catch (e) {
      setError(e.message);
    }
  }, []);

  useEffect(() => { reload(); }, [reload]);

  const flagged = useCallback(
    (gameId, playId) => flags.some(f => f.game_id === String(gameId) && f.play_id === String(playId)),
    [flags],
  );

  // Replace (or add) one flag in local state from the server's response.
  const merge = (saved) => setFlags(prev => [saved, ...prev.filter(f => f.key !== saved.key)]);

  /** Flag the play if unflagged, un-flag it if flagged. `play` is the card object from the API. */
  const toggle = useCallback(async (play) => {
    const gameId = String(play.game_id);
    const playId = String(play.play_id);
    try {
      if (flags.some(f => f.game_id === gameId && f.play_id === playId)) {
        await ApiService.deleteFourthDownFlag(gameId, playId);
        setFlags(prev => prev.filter(f => !(f.game_id === gameId && f.play_id === playId)));
      } else {
        merge(await ApiService.saveFourthDownFlag({ game_id: gameId, play_id: playId, snapshot: play }));
      }
      setError('');
    } catch (e) {
      setError(e.message);
    }
  }, [flags]);

  const saveNote = useCallback(async (flag, note) => {
    try { merge(await ApiService.saveFourthDownFlag({ game_id: flag.game_id, play_id: flag.play_id, note })); setError(''); }
    catch (e) { setError(e.message); }
  }, []);

  const setReviewed = useCallback(async (flag, reviewed) => {
    try { merge(await ApiService.saveFourthDownFlag({ game_id: flag.game_id, play_id: flag.play_id, reviewed })); setError(''); }
    catch (e) { setError(e.message); }
  }, []);

  const remove = useCallback(async (flag) => {
    try {
      await ApiService.deleteFourthDownFlag(flag.game_id, flag.play_id);
      setFlags(prev => prev.filter(f => f.key !== flag.key));
      setError('');
    } catch (e) { setError(e.message); }
  }, []);

  return { flags, flagged, toggle, saveNote, setReviewed, remove, error, reload };
}
