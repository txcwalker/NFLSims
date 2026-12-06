import { Trophy } from 'lucide-react';
import { fmtProjRecord } from './shared';

const DIVISIONS = ['East', 'North', 'South', 'West'];

// showProjections=false (Current Season) drops the Playoffs/SB columns,
// which don't exist for real, actual standings -- those are projections
// and live on the Rest of Season page instead.
function StandingsTab({ standings, showProjections = true }) {
  // Current Season (real results) also shows form columns -- Div record, last-4 record,
  // current streak, conference record -- when the data carries them (built by
  // build_actual_season_stats_2026.py). Priority order per Cam: division, L4/streak, conference.
  const showForm = !showProjections && standings.some(t => t.Div_Record !== undefined);
  const teamsByDiv = (conf, div) =>
    standings.filter(t => t.Conference === conf && t.Division === div).sort((a, b) => b.Wins_Expected - a.Wins_Expected);

  const renderConference = (conf) => (
    <div key={conf} className="standings-conf" style={{ display: 'flex', flexDirection: 'column', gap: '14px', marginBottom: '28px' }}>
      <h2 style={{ fontSize: '18px', borderBottom: '2px solid var(--border-color)', paddingBottom: '8px', color: 'var(--accent-cyan)', textTransform: 'uppercase', letterSpacing: '0.05em' }}>
        {conf} Conference
      </h2>
      {/* 4 divisions across (one row per conference) when there is room; see .standings-grid in App.css */}
      <div className={`standings-grid ${showProjections ? 'with-proj' : ''} ${showForm ? 'with-form' : ''}`}>
        {DIVISIONS.map(div => {
          const teams = teamsByDiv(conf, div);
          return (
            <div key={div} className="panel" style={{ padding: 0 }}>
              <div style={{ padding: '8px 12px', borderBottom: '1px solid var(--border-color)', fontWeight: 700, fontSize: '13px', textTransform: 'uppercase', color: 'var(--text-secondary)' }}>
                {div}
              </div>
              <div style={{ overflowX: 'auto' }}>
                <table className="tactical-table standings-table">
                  <thead>
                    <tr>
                      <th>Team</th>
                      <th title="Expected wins/losses: sum of each game's raw simulated win probability across the schedule">W-L</th>
                      {showForm && <th title="Division record">Div</th>}
                      {showForm && <th title="Record in the last 4 games">L4</th>}
                      {showForm && <th title="Current win/loss streak">Strk</th>}
                      {showForm && <th title="Conference record (games vs same-conference teams)">Conf</th>}
                      <th>PF/PA</th>
                      {showProjections && <th>Div %</th>}
                      {showProjections && <th>Playoffs</th>}
                      {showProjections && <th>SB</th>}
                    </tr>
                  </thead>
                  <tbody>
                    {teams.map((t, idx) => (
                      <tr key={t.Team}>
                        <td style={{ fontWeight: idx === 0 ? 700 : 400, color: idx === 0 ? 'var(--accent-cyan)' : 'var(--text-primary)' }}>
                          {t.Team} {idx === 0 && <Trophy size={10} style={{ color: 'var(--accent-orange)', marginLeft: '2px' }} />}
                        </td>
                        <td>{showForm && t.Record ? t.Record : fmtProjRecord(t.Wins_Expected, t.Losses_Expected, t.Ties_Real)}</td>
                        {showForm && <td>{t.Div_Record}</td>}
                        {showForm && <td>{t.L4_Record}</td>}
                        {showForm && (
                          <td style={{ fontWeight: 600, color: t.Streak?.startsWith('W') ? 'var(--accent-green)' : t.Streak?.startsWith('L') ? 'var(--accent-red)' : 'var(--text-secondary)' }}>
                            {t.Streak || '–'}
                          </td>
                        )}
                        {showForm && <td>{t.Conf_Record}</td>}
                        <td style={{ color: 'var(--text-secondary)' }}>{t.PF_Avg.toFixed(0)}/{t.PA_Avg.toFixed(0)}</td>
                        {showProjections && (
                          <td style={{ color: 'var(--text-secondary)' }}>{t['Division_%'].toFixed(0)}%</td>
                        )}
                        {showProjections && (
                          <td>
                            <span className={t['Playoffs_%'] > 50 ? 'badge badge-green' : 'badge badge-cyan'} style={{ fontSize: '10px', padding: '1px 6px' }}>{t['Playoffs_%'].toFixed(0)}%</span>
                          </td>
                        )}
                        {showProjections && (
                          <td style={{ color: 'var(--accent-orange)', fontWeight: 600 }}>{t['Champion_%'].toFixed(1)}%</td>
                        )}
                      </tr>
                    ))}
                  </tbody>
                </table>
              </div>
            </div>
          );
        })}
      </div>
    </div>
  );

  return <div>{renderConference('AFC')}{renderConference('NFC')}</div>;
}

export default StandingsTab;
