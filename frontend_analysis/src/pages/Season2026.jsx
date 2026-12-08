import { useState, useEffect } from 'react';
import { ApiService } from '../api';
import StandingsTab from '../components/season2026/StandingsTab';
import LeadersTab from '../components/season2026/LeadersTab';
import TeamStatsTab from '../components/season2026/TeamStatsTab';
import MatchupsTab from '../components/season2026/MatchupsTab';
import TeamsTab from '../components/season2026/TeamsTab';
import ProjectedPlayoffTab from '../components/season2026/ProjectedPlayoffTab';
import ProjectedDraftTab from '../components/season2026/ProjectedDraftTab';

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

// ---------------------------------------------------------------------------
// MAIN PAGE
// ---------------------------------------------------------------------------
function Season2026({ initialTab, initialPos, initialView, initialCat }) {
  const [subTab, setSubTab] = useState(SUB_TABS.includes(initialTab) ? initialTab : 'Standings');
  const [loading, setLoading] = useState(true);
  const [standings, setStandings] = useState([]);
  const [teamStats, setTeamStats] = useState([]);
  const [leaders, setLeaders] = useState(null);
  const [matchups, setMatchups] = useState(null);
  const [teams, setTeams] = useState(null);
  const [status, setStatus] = useState(null);   // { current_week, sim_updated_at }
  const [picture, setPicture] = useState(null); // projected seeding / draft odds (Playoff Picture, Draft Order)

  useEffect(() => {
    async function loadAll() {
      const [s, ts, l, m, t, st, pic] = await Promise.all([
        ApiService.getSeason2026Standings(),
        ApiService.getSeason2026TeamStats(),
        ApiService.getSeason2026Leaders(),
        ApiService.getSeason2026Matchups(),
        ApiService.getSeason2026Teams(),
        ApiService.getSeason2026CurrentStatus(),
        ApiService.getSeason2026Picture(),
      ]);
      setStatus(st || null);
      setPicture(pic || null);
      setStandings((s || []).map(t => ({ ...t, Conference: t.Conference || TEAM_DIVISIONS[t.Team]?.[0], Division: t.Division || TEAM_DIVISIONS[t.Team]?.[1] })));
      setTeamStats(ts || []);
      setLeaders(l || { overall: {}, rookies: {} });
      setMatchups(m || { weeks: {} });
      setTeams(t || {});
      setLoading(false);
    }
    loadAll();
  }, []);

  return (
    <div>
      <div style={{ marginBottom: '20px' }}>
        <h1 style={{ fontSize: '24px' }}>2026 Rest of Season{status?.current_week ? <span style={{ color: 'var(--accent-cyan)' }}> · Week {status.current_week}</span> : null}</h1>
        <p style={{ color: 'var(--text-secondary)', fontSize: '13px' }}>
          Additive: real results through the last completed week, plus simulated projections for the rest of the
          schedule -- 272 real matchups x 1,000 iterations, 3,000 simulated seasons (one random simulated game per matchup, NFL.com tiebreakers, full playoff bracket) for standings and playoff odds.
          {status?.sim_updated_at ? ` Sims last run ${new Date(status.sim_updated_at * 1000).toLocaleString([], { month: 'short', day: 'numeric', hour: 'numeric', minute: '2-digit' })}.` : ''}
        </p>
      </div>

      <div className="tabs-container">
        {SUB_TABS.map(t => (
          <button key={t} className={`tab-btn ${subTab === t ? 'active' : ''}`} onClick={() => setSubTab(t)}>{t}</button>
        ))}
      </div>

      {loading ? (
        <div style={{ textAlign: 'center', padding: '40px', color: 'var(--accent-cyan)' }}>LOADING 2026 SEASON DATA...</div>
      ) : (
        <>
          {subTab === 'Standings' && <StandingsTab standings={standings} />}
          {subTab === 'Playoff Picture' && <ProjectedPlayoffTab data={picture} />}
          {subTab === 'Draft Order' && <ProjectedDraftTab data={picture} />}
          {subTab === 'Leaders' && <LeadersTab leaders={leaders} initialPos={initialPos} initialView={initialView} initialCat={initialCat} />}
          {subTab === 'Team Stats' && <TeamStatsTab teamStats={teamStats} />}
          {subTab === 'Matchups' && <MatchupsTab matchups={matchups} />}
          {subTab === 'Teams' && <TeamsTab teams={teams} />}
        </>
      )}
    </div>
  );
}

export default Season2026;
