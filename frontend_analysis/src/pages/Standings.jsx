import { useState, useEffect } from 'react';
import { ApiService } from '../api';
import StandingsTab from '../components/season2026/StandingsTab';
import LeadersTab from '../components/season2026/LeadersTab';
import TeamStatsTab from '../components/season2026/TeamStatsTab';
import MatchupsTab from '../components/season2026/MatchupsTab';
import TeamsTab from '../components/season2026/TeamsTab';
import PlayoffPictureTab from '../components/season2026/PlayoffPictureTab';
import DraftOrderTab from '../components/season2026/DraftOrderTab';

const TEAM_DIVISIONS = {
  BUF: ['AFC', 'East'], MIA: ['AFC', 'East'], NE: ['AFC', 'East'], NYJ: ['AFC', 'East'],
  BAL: ['AFC', 'North'], CIN: ['AFC', 'North'], CLE: ['AFC', 'North'], PIT: ['AFC', 'North'],
  HOU: ['AFC', 'South'], IND: ['AFC', 'South'], JAX: ['AFC', 'South'], TEN: ['AFC', 'South'],
  DEN: ['AFC', 'West'], KC: ['AFC', 'West'], LV: ['AFC', 'West'], LAC: ['AFC', 'West'],
  DAL: ['NFC', 'East'], NYG: ['NFC', 'East'], PHI: ['NFC', 'East'], WAS: ['NFC', 'East'],
  CHI: ['NFC', 'North'], DET: ['NFC', 'North'], GB: ['NFC', 'North'], MIN: ['NFC', 'North'],
  ATL: ['NFC', 'South'], CAR: ['NFC', 'South'], NO: ['NFC', 'South'], TB: ['NFC', 'South'],
  ARI: ['NFC', 'West'], LA: ['NFC', 'West'], SF: ['NFC', 'West'], SEA: ['NFC', 'West'],
};

const SUB_TABS = ['Standings', 'Playoff Picture', 'Draft Order', 'Leaders', 'Team Stats', 'Matchups', 'Teams'];

// Same 5-tab shell as the "2026 Rest of Season" page (Season2026.jsx), but
// showing real, actual 2026 stats to date instead of a simulated
// projection -- see ApiService.getSeason2026Current*() and
// build_actual_season_stats_2026.py. The Matchups tab shows just the
// current week's game(s), simmed via the same per-week DFS roster tree the
// DFS site uses (run_week_sim_2026.py), not the season-long file.
function Standings({ initialTab, initialPos, initialView, initialCat }) {
  const [subTab, setSubTab] = useState(SUB_TABS.includes(initialTab) ? initialTab : 'Standings');
  const [loading, setLoading] = useState(true);
  const [standings, setStandings] = useState([]);
  const [teamStats, setTeamStats] = useState([]);
  const [leaders, setLeaders] = useState(null);
  const [matchups, setMatchups] = useState(null);
  const [teams, setTeams] = useState(null);
  const [picture, setPicture] = useState(null);
  const [draft, setDraft] = useState(null);

  const [currentWeek, setCurrentWeek] = useState(null);
  const [updatedAt, setUpdatedAt] = useState(null);   // epoch seconds of the last report rebuild
  const [refreshing, setRefreshing] = useState(false);
  const [refreshError, setRefreshError] = useState(null);

  // Loads every report from the API into state (used on mount and after a refresh).
  const loadAll = async () => {
    {
      const [s, ts, l, m, t, pp, dr, st] = await Promise.all([
        ApiService.getSeason2026CurrentStandings(),
        ApiService.getSeason2026CurrentTeamStats(),
        ApiService.getSeason2026CurrentLeaders(),
        ApiService.getSeason2026CurrentMatchups(),
        ApiService.getSeason2026CurrentTeams(),
        ApiService.getSeason2026CurrentPlayoffPicture(),
        ApiService.getSeason2026CurrentDraftOrder(),
        ApiService.getSeason2026CurrentStatus(),
      ]);
      setUpdatedAt(st?.updated_at || null);
      setCurrentWeek(st?.current_week || null);
      setPicture(pp || { conferences: {} });
      setDraft(dr || { rows: [] });
      setStandings((s || []).map(t => ({ ...t, Conference: t.Conference || TEAM_DIVISIONS[t.Team]?.[0], Division: t.Division || TEAM_DIVISIONS[t.Team]?.[1] })));
      setTeamStats(ts || []);
      setLeaders(l || { overall: {}, rookies: {} });
      setMatchups(m || { weeks: {} });
      setTeams(t || {});
      setLoading(false);
    }
  };

  useEffect(() => { loadAll(); }, []); // eslint-disable-line react-hooks/exhaustive-deps

  // Rebuilds the real-results reports on the server (~5 s), then reloads everything.
  const refresh = async () => {
    setRefreshing(true);
    setRefreshError(null);
    try {
      await ApiService.refreshSeason2026Current();
      await loadAll();
    } catch (e) {
      setRefreshError(e.message || 'Refresh failed');
    } finally {
      setRefreshing(false);
    }
  };

  const updatedLabel = updatedAt
    ? new Date(updatedAt * 1000).toLocaleString([], { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit' })
    : null;

  return (
    <div>
      <div style={{ marginBottom: '20px' }}>
        <h1 style={{ fontSize: '24px' }}>Current Season (2026){currentWeek ? <span style={{ color: 'var(--accent-cyan)' }}> · Week {currentWeek}</span> : null}</h1>
        <p style={{ color: 'var(--text-secondary)', fontSize: '13px' }}>
          Real, actual stats to date -- not a projection. Matchups shows the current week's game(s) from the same
          per-week sim the DFS site uses.
        </p>
        <div style={{ display: 'flex', alignItems: 'center', gap: '10px', flexWrap: 'wrap', marginTop: '6px' }}>
          <button type="button" className="tab-btn" onClick={refresh} disabled={refreshing}
            title="Re-pull real results and rebuild standings, playoff picture, draft order, leaders and team stats">
            {refreshing ? 'Refreshing…' : '↻ Refresh data'}
          </button>
          <span style={{ fontSize: '12px', color: 'var(--text-secondary)' }}>
            {updatedLabel ? `Data last rebuilt ${updatedLabel}` : 'Data not built yet'}
          </span>
          {refreshError && <span style={{ fontSize: '12px', color: 'var(--accent-red)' }}>{refreshError}</span>}
        </div>
      </div>

      <div className="tabs-container">
        {SUB_TABS.map(t => (
          <button key={t} className={`tab-btn ${subTab === t ? 'active' : ''}`} onClick={() => setSubTab(t)}>{t}</button>
        ))}
      </div>

      {loading ? (
        <div style={{ textAlign: 'center', padding: '40px', color: 'var(--accent-cyan)' }}>COMPILING CURRENT SEASON DATA...</div>
      ) : (
        <>
          {subTab === 'Standings' && <StandingsTab standings={standings} showProjections={false} />}
          {subTab === 'Playoff Picture' && <PlayoffPictureTab picture={picture} />}
          {subTab === 'Draft Order' && <DraftOrderTab draft={draft} />}
          {subTab === 'Leaders' && <LeadersTab leaders={leaders} initialPos={initialPos} initialView={initialView} initialCat={initialCat} />}
          {subTab === 'Team Stats' && <TeamStatsTab teamStats={teamStats} />}
          {subTab === 'Matchups' && <MatchupsTab matchups={matchups} />}
          {subTab === 'Teams' && <TeamsTab teams={teams} showFullSchedule={false} />}
        </>
      )}
    </div>
  );
}

export default Standings;
