import { useState, useEffect } from 'react';
import { ApiService } from '../api';
import { ShieldAlert, Cpu, Calculator, Play, Flag, Table2 } from 'lucide-react';
import FourthDownCard, { CoachLine } from '../components/FourthDownCard';
import FlaggedFourthDowns from '../components/FlaggedFourthDowns';
import BrowseFourthDowns from '../components/BrowseFourthDowns';
import { useFourthDownFlags } from '../useFourthDownFlags';

function FourthDowns() {
  const [activeTab, setActiveTab] = useState('live'); // 'live' | 'browse' | 'manual' | 'flagged'
  const flagStore = useFourthDownFlags();             // persisted review flags, all games/weeks
  const [games, setGames] = useState([]);
  const [selectedGameId, setSelectedGameId] = useState('');
  const [fourthDowns, setFourthDowns] = useState([]);
  const [selectedPlay, setSelectedPlay] = useState(null);
  
  // Manual Calculator States
  const [calcParams, setCalcParams] = useState({
    distance: 2,
    yardline: 45, // Distance from opponent goal line
    offenseScore: 24,
    defenseScore: 27,
    quarter: 4,
    timeRemaining: '2:15',
    offenseTimeouts: 3,
    defenseTimeouts: 3,
    // First half only: does the offense get the 2nd-half kickoff? 'unknown' | 'yes' | 'no'
    secondHalfKick: 'unknown',
  });
  const [calcResult, setCalcResult] = useState(null);
  const [calcError, setCalcError] = useState('');
  const [calculating, setCalculating] = useState(false);

  useEffect(() => {
    async function loadGames() {
      try {
        const gameList = await ApiService.getLiveGames();
        setGames(gameList || []);
        if (gameList && gameList.length > 0) {
          setSelectedGameId(gameList[0].game_id);
        }
      } catch (err) {
        console.error('Failed to load games', err);
      }
    }
    loadGames();
  }, []);

  useEffect(() => {
    if (!selectedGameId || activeTab !== 'live') return;
    async function loadFourthDowns() {
      try {
        const plays = await ApiService.getFourthDowns(selectedGameId);
        setFourthDowns(plays || []);
        if (plays && plays.length > 0) {
          setSelectedPlay(plays[0]);
        } else {
          setSelectedPlay(null);
        }
      } catch (err) {
        console.error('Failed to load 4th downs', err);
      }
    }
    loadFourthDowns();
  }, [selectedGameId, activeTab]);

  const handleCalculate = async (e) => {
    e.preventDefault();
    setCalculating(true);
    setCalcError('');
    try {
      const { secondHalfKick, ...rest } = calcParams;
      const res = await ApiService.calculate4thDown({
        ...rest,
        // Only meaningful in the first half; the engine ignores it afterwards.
        receive2hKickoff: calcParams.quarter <= 2 && secondHalfKick !== 'unknown'
          ? secondHalfKick === 'yes'
          : null,
      });
      setCalcResult(res);
    } catch (err) {
      console.error('Failed to calculate manual scenario', err);
      setCalcResult(null);
      setCalcError(err.message || 'Calculation failed.');
    } finally {
      setCalculating(false);
    }
  };

  return (
    <div>
      {/* Page Header */}
      <div style={{ display: 'flex', justifyContent: 'space-between', alignItems: 'center', marginBottom: '20px' }}>
        <div>
          <h1 style={{ fontSize: '24px' }}>4th Down Decision Explorer</h1>
          <p style={{ color: 'var(--text-secondary)', fontSize: '13px' }}>Evaluate live fourth down decision analytics or run your own customized scenarios.</p>
        </div>
      </div>

      {/* Tabs */}
      <div className="tabs-container">
        <button 
          className={`tab-btn ${activeTab === 'live' ? 'active' : ''}`}
          onClick={() => setActiveTab('live')}
        >
          <Play size={14} style={{ marginRight: '6px', display: 'inline' }} /> Live Decision Feed
        </button>
        <button 
          className={`tab-btn ${activeTab === 'browse' ? 'active' : ''}`}
          onClick={() => setActiveTab('browse')}
        >
          <Table2 size={14} style={{ marginRight: '6px', display: 'inline' }} /> Browse All
        </button>
        <button 
          className={`tab-btn ${activeTab === 'manual' ? 'active' : ''}`}
          onClick={() => setActiveTab('manual')}
        >
          <Calculator size={14} style={{ marginRight: '6px', display: 'inline' }} /> Play Sandbox / Calculator
        </button>
        <button 
          className={`tab-btn ${activeTab === 'flagged' ? 'active' : ''}`}
          onClick={() => setActiveTab('flagged')}
        >
          <Flag size={14} style={{ marginRight: '6px', display: 'inline' }} /> Flagged ({flagStore.flags.length})
        </button>
      </div>

      {/* Tab 1: Live Decision Feed */}
      {activeTab === 'live' && (
        <div className="live-wp-workspace">
          {/* Left panel: 4th down list */}
          <div className="panel feed-container" style={{ height: '100%' }}>
            <div className="panel-header">
              <span className="panel-title"><ShieldAlert size={16} /> 4th Down Plays</span>
              <select 
                className="form-select" 
                value={selectedGameId} 
                onChange={(e) => setSelectedGameId(e.target.value)}
                style={{ width: '180px', fontSize: '12px' }}
              >
                {games.map(g => (
                  <option key={g.game_id} value={g.game_id}>{g.away_team} @ {g.home_team}</option>
                ))}
              </select>
            </div>

            <div style={{ marginTop: '12px' }}>
              {fourthDowns.length === 0 ? (
                <div style={{ padding: '24px', textAlign: 'center', color: 'var(--text-muted)' }}>
                  No 4th down occurrences logged in this game feed yet.
                </div>
              ) : (
                fourthDowns.map((play) => (
                  <div 
                    key={play.play_id}
                    className={`play-card ${selectedPlay?.play_id === play.play_id ? 'active' : ''}`}
                    onClick={() => setSelectedPlay(play)}
                  >
                    <div style={{ fontWeight: '600', color: 'var(--accent-orange)', marginBottom: '4px' }}>
                      {play.desc}
                    </div>
                    <div style={{ fontSize: '12px', color: 'var(--text-secondary)' }}>
                      Actual Choice: <strong style={{ color: 'var(--text-primary)' }}>{play.actual}</strong>
                    </div>
                    <div style={{ marginTop: '6px', display: 'flex', alignItems: 'center', gap: '8px' }}>
                      <CoachLine play={play} />
                      {flagStore.flagged(play.game_id, play.play_id) && (
                        <Flag size={13} fill="currentColor" style={{ color: 'var(--accent-orange)', marginLeft: 'auto' }} />
                      )}
                    </div>
                  </div>
                ))
              )}
            </div>
          </div>

          {/* Right panel: verdict card (shared with the Game Center tab) */}
          {selectedPlay ? (
            <FourthDownCard
              play={selectedPlay}
              flagged={flagStore.flagged(selectedPlay.game_id, selectedPlay.play_id)}
              onToggleFlag={flagStore.toggle}
              scroll
              title="Expected Value Utility"
              scoreLine={`${selectedPlay.possession} ball · ${selectedPlay.away_team} ${selectedPlay.away_score} — ${selectedPlay.home_team} ${selectedPlay.home_score}`}
            />
          ) : (
            <div className="panel" style={{ textAlign: 'center', padding: '40px', color: 'var(--text-muted)' }}>
              Select a fourth down play on the left to analyze numbers.
            </div>
          )}
        </div>
      )}

      {/* Tab 2: Manual Calculator */}
      {activeTab === 'manual' && (
        <div className="live-wp-workspace">
          {/* Left panel: Input parameters */}
          <form className="panel" onSubmit={handleCalculate} style={{ height: '100%', overflowY: 'auto' }}>
            <div className="panel-header">
              <span className="panel-title"><Calculator size={16} /> Parameters</span>
            </div>

            <div style={{ display: 'grid', gridTemplateColumns: '1fr 1fr', gap: '12px', marginTop: '12px' }}>
              <div className="form-group">
                <label className="form-label">Quarter</label>
                <select 
                  className="form-select"
                  value={calcParams.quarter}
                  onChange={(e) => setCalcParams({ ...calcParams, quarter: parseInt(e.target.value) })}
                >
                  <option value={1}>1st</option>
                  <option value={2}>2nd</option>
                  <option value={3}>3rd</option>
                  <option value={4}>4th</option>
                </select>
              </div>

              <div className="form-group">
                <label className="form-label">Time Remaining</label>
                <input 
                  type="text" 
                  className="form-input" 
                  value={calcParams.timeRemaining}
                  onChange={(e) => setCalcParams({ ...calcParams, timeRemaining: e.target.value })}
                  placeholder="e.g. 2:15"
                />
              </div>
            </div>

            <div style={{ display: 'grid', gridTemplateColumns: '1fr 1fr', gap: '12px' }}>
              <div className="form-group">
                <label className="form-label">Offense Score</label>
                <input 
                  type="number" 
                  className="form-input" 
                  value={calcParams.offenseScore}
                  min={0}
                  onChange={(e) => setCalcParams({ ...calcParams, offenseScore: parseInt(e.target.value) || 0 })}
                />
              </div>

              <div className="form-group">
                <label className="form-label">Defense Score</label>
                <input
                  type="number"
                  className="form-input"
                  value={calcParams.defenseScore}
                  min={0}
                  onChange={(e) => setCalcParams({ ...calcParams, defenseScore: parseInt(e.target.value) || 0 })}
                />
              </div>
            </div>

            <div style={{ display: 'grid', gridTemplateColumns: '1fr 1fr', gap: '12px' }}>
              <div className="form-group">
                <label className="form-label">Offense Timeouts</label>
                <select
                  className="form-select"
                  value={calcParams.offenseTimeouts}
                  onChange={(e) => setCalcParams({ ...calcParams, offenseTimeouts: parseInt(e.target.value) })}
                >
                  {[3, 2, 1, 0].map(n => <option key={n} value={n}>{n}</option>)}
                </select>
              </div>

              <div className="form-group">
                <label className="form-label">Defense Timeouts</label>
                <select
                  className="form-select"
                  value={calcParams.defenseTimeouts}
                  onChange={(e) => setCalcParams({ ...calcParams, defenseTimeouts: parseInt(e.target.value) })}
                >
                  {[3, 2, 1, 0].map(n => <option key={n} value={n}>{n}</option>)}
                </select>
              </div>
            </div>

            {calcParams.quarter <= 2 && (
              <div className="form-group">
                <label className="form-label">Offense gets the 2nd-half kickoff?</label>
                <select
                  className="form-select"
                  value={calcParams.secondHalfKick}
                  onChange={(e) => setCalcParams({ ...calcParams, secondHalfKick: e.target.value })}
                >
                  <option value="unknown">Unknown (average both)</option>
                  <option value="yes">Yes (they deferred / lost the toss)</option>
                  <option value="no">No (they received the opening kick)</option>
                </select>
                <span style={{ fontSize: '10px', color: 'var(--text-muted)' }}>
                  Can move win prob by several points in the first half; the live feed fills this in automatically.
                </span>
              </div>
            )}

            <div style={{ display: 'grid', gridTemplateColumns: '1fr 1fr', gap: '12px' }}>
              <div className="form-group">
                <label className="form-label">Yards to Go</label>
                <input 
                  type="number" 
                  className="form-input" 
                  value={calcParams.distance}
                  onChange={(e) => setCalcParams({ ...calcParams, distance: parseInt(e.target.value) })}
                  min={1}
                  max={20}
                />
              </div>

              <div className="form-group">
                <label className="form-label">Yard Line (Dist to Goal)</label>
                <input 
                  type="number" 
                  className="form-input" 
                  value={calcParams.yardline}
                  onChange={(e) => setCalcParams({ ...calcParams, yardline: parseInt(e.target.value) })}
                  min={1}
                  max={99}
                />
                <span style={{ fontSize: '10px', color: 'var(--text-muted)' }}>1 = Opp 1-yd line, 99 = Own 1-yd line</span>
              </div>
            </div>

            <button type="submit" className="btn btn-cyan" style={{ width: '100%', marginTop: '16px' }} disabled={calculating}>
              {calculating ? 'CALCULATING UTILITY...' : 'SOLVE STRATEGIC UTILITY'}
            </button>
          </form>

          {/* Right panel: Calculation output (same verdict card, no flag: nothing to revisit) */}
          {calcResult ? (
            <FourthDownCard
              play={{ ...calcResult, desc: `4th & ${calcParams.distance} at Opp ${calcParams.yardline}` }}
              scroll
              title="Simulated EV Results"
              scoreLine={`Win prob now ${calcResult.base_wp}%. If the conversion works: ${calcResult.go_success_wp}% (${calcResult.go_td_prob}% of conversions are touchdowns). If it fails: ${calcResult.go_failure_wp}%.`}
            />
          ) : (
            <div className="panel" style={{ display: 'flex', flexDirection: 'column' }}>
              <div className="panel-header">
                <span className="panel-title"><Cpu size={16} /> Simulated EV Results</span>
              </div>
              <div style={{ textAlign: 'center', padding: '40px', color: calcError ? 'var(--accent-red)' : 'var(--text-muted)', margin: 'auto' }}>
                {calcError || 'Fill out the situation details on the left and click Solve to verify expected win probabilities.'}
              </div>
            </div>
          )}
        </div>
      )}

      {/* Browse all: every 4th down of the season, sortable / filterable */}
      {activeTab === 'browse' && <BrowseFourthDowns flagStore={flagStore} />}

      {/* Tab 3: Flagged review (all games / weeks) */}
      {activeTab === 'flagged' && <FlaggedFourthDowns flagStore={flagStore} />}
    </div>
  );
}

export default FourthDowns;
