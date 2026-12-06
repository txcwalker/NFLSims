import { useMemo, useState } from 'react';
import { buildBracket } from './playoffBracket';

/**
 * Current Season > Playoff Picture
 *
 * Inputs:  picture -- ApiService.getSeason2026CurrentPlayoffPicture(): { as_of_week,
 *          conferences: { AFC|NFC: { rows: [...] } } }. Each row carries seed, team, record,
 *          conf/div records, division_winner, in_playoffs, reason (tiebreaker that placed the
 *          club), coin_toss, gb_last_seed. Seeding itself is computed server-side from the
 *          NFL.com tiebreak procedures (src/standings/tiebreakers.py); nothing is re-ranked here.
 * Outputs: three views behind an inner toggle -- Conference (full seed list), Wild Card
 *          (division leaders + the race for the last three spots), Bracket (click-to-advance
 *          what-if built with playoffBracket.js).
 * Purpose: "if the season ended today" playoff picture. 7 clubs per conference, #1 seed bye.
 */
const VIEWS = ['Conference', 'Wild Card', 'Bracket'];
const CONFS = ['AFC', 'NFC'];

const fmtGb = (gb) => {
  if (gb === 0) return '—';
  const v = Math.abs(gb);
  return `${gb < 0 ? '+' : ''}${Number.isInteger(v) ? v : v.toFixed(1)}`;
};

function TiebreakNote({ row }) {
  if (!row.reason) return null;
  return (
    <span title={row.coin_toss ? 'Net touchdowns are not modeled, so this tie would go to a coin toss' : 'Tiebreaker that placed this club ahead of the clubs it was tied with'}
      style={{ fontSize: '10px', color: row.coin_toss ? 'var(--accent-orange)' : 'var(--text-secondary)' }}>
      {row.coin_toss ? '⚠ ' : ''}{row.reason}
    </span>
  );
}

function ConferenceView({ conf, rows }) {
  const lastSeed = rows.filter(r => r.in_playoffs).length;
  return (
    <div className="panel" style={{ padding: 0 }}>
      <div style={{ padding: '8px 12px', borderBottom: '1px solid var(--border-color)', fontWeight: 700, color: 'var(--accent-cyan)', textTransform: 'uppercase', letterSpacing: '0.05em' }}>
        {conf} Conference
      </div>
      <div style={{ overflowX: 'auto' }}>
        <table className="tactical-table standings-table">
          <thead>
            <tr><th>#</th><th>Team</th><th>W-L</th><th>Conf</th><th>Div</th><th>GB*</th><th>Placed by</th></tr>
          </thead>
          <tbody>
            {rows.map(r => (
              <tr key={r.team} style={{
                opacity: r.in_playoffs ? 1 : 0.65,
                borderBottom: r.seed === lastSeed ? '2px dashed var(--accent-cyan)' : undefined,
              }}>
                <td style={{ fontWeight: 700, color: r.in_playoffs ? 'var(--accent-cyan)' : 'var(--text-secondary)' }}>{r.seed}</td>
                <td style={{ fontWeight: r.in_playoffs ? 700 : 400 }}>
                  {r.team}{' '}
                  {r.division_winner && <span className="badge badge-green" style={{ fontSize: '9px', padding: '0 5px' }} title={`${r.division} champion`}>DIV</span>}
                </td>
                <td>{r.record}</td>
                <td>{r.conf_record}</td>
                <td>{r.div_record}</td>
                <td style={{ color: 'var(--text-secondary)' }}>{fmtGb(r.gb_last_seed)}</td>
                <td><TiebreakNote row={r} /></td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
      <div style={{ padding: '6px 12px', fontSize: '10px', color: 'var(--text-secondary)' }}>
        Dashed line = playoff cutoff. *Games ahead (+) or behind of the last seed.
      </div>
    </div>
  );
}

function WildCardView({ conf, rows }) {
  const leaders = rows.filter(r => r.division_winner);
  const race = rows.filter(r => !r.division_winner);
  const wildSlots = race.filter(r => r.in_playoffs).length;
  const table = (list, title, showSeed) => (
    <div className="panel" style={{ padding: 0 }}>
      <div style={{ padding: '8px 12px', borderBottom: '1px solid var(--border-color)', fontWeight: 700, fontSize: '13px', textTransform: 'uppercase', color: 'var(--text-secondary)' }}>
        {conf} {title}
      </div>
      <div style={{ overflowX: 'auto' }}>
        <table className="tactical-table standings-table">
          <thead><tr><th>{showSeed ? 'Seed' : 'Rank'}</th><th>Team</th><th>Div</th><th>W-L</th><th>Conf</th>{!showSeed && <th>GB*</th>}<th>Placed by</th></tr></thead>
          <tbody>
            {list.map((r, i) => (
              <tr key={r.team} style={{
                opacity: r.in_playoffs ? 1 : 0.65,
                borderBottom: !showSeed && i + 1 === wildSlots ? '2px dashed var(--accent-cyan)' : undefined,
              }}>
                <td style={{ fontWeight: 700, color: r.in_playoffs ? 'var(--accent-cyan)' : 'var(--text-secondary)' }}>
                  {showSeed ? r.seed : r.in_playoffs ? `WC${i + 1}` : i + 1}
                </td>
                <td style={{ fontWeight: r.in_playoffs ? 700 : 400 }}>{r.team}</td>
                <td style={{ color: 'var(--text-secondary)' }}>{r.division}</td>
                <td>{r.record}</td>
                <td>{r.conf_record}</td>
                {!showSeed && <td style={{ color: 'var(--text-secondary)' }}>{fmtGb(r.gb_last_seed)}</td>}
                <td><TiebreakNote row={r} /></td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    </div>
  );
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: '12px' }}>
      {table(leaders, 'Division Leaders (seeds 1-4)', true)}
      {table(race, 'Wild Card Race (top 3 advance)', false)}
    </div>
  );
}

function GameBox({ game, onPick, neutral = false }) {
  const slot = (entry, host) => {
    if (!entry) return <div className="bracket-slot empty">TBD</div>;
    const won = game.winner === entry.team;
    const lost = game.winner && !won;
    return (
      <button type="button" className={`bracket-slot ${won ? 'won' : ''} ${lost ? 'lost' : ''}`}
        onClick={() => onPick(game.id, won ? null : entry.team)}
        title={won ? 'Click to clear this pick' : `Advance ${entry.team}`}>
        <span className="bracket-seed">{entry.seed != null ? entry.seed : ''}</span>
        <span className="bracket-team">{entry.team}</span>
        {host && !neutral && <span className="bracket-host" title="Home team">H</span>}
      </button>
    );
  };
  return (
    <div className="bracket-game">
      {slot(game.home, true)}
      {slot(game.away, false)}
    </div>
  );
}

export function BracketView({ seedsByConf }) {
  const [picks, setPicks] = useState({});
  const bracket = useMemo(() => buildBracket(seedsByConf, picks), [seedsByConf, picks]);
  // Keep stored picks equal to the cleaned map so stale winners disappear for good.
  const onPick = (id, team) => {
    setPicks(prev => {
      const next = { ...bracket.picks, ...prev };
      if (team) next[id] = team; else delete next[id];
      return buildBracket(seedsByConf, next).picks;
    });
  };
  const col = (title, games) => (
    <div className="bracket-col">
      <div className="bracket-col-title">{title}</div>
      <div className="bracket-col-games">{games.map(g => <GameBox key={g.id} game={g} onPick={onPick} />)}</div>
    </div>
  );
  const renderConf = (conf) => {
    const b = bracket[conf];
    return (
      <div className="bracket-conf" key={conf}>
        <div className="bracket-conf-title">{conf}</div>
        <div className="bracket-rounds">
          {col('Wild Card', b.wildCard)}
          {col('Divisional', b.divisional)}
          {col('Conf. Championship', [b.championship])}
        </div>
        <div className="bracket-bye">
          #1 seed bye: <strong>{seedsByConf[conf]?.find(s => s.seed === 1)?.team || '—'}</strong>
        </div>
      </div>
    );
  };
  const sb = bracket.superBowl;
  return (
    <div>
      <div style={{ display: 'flex', alignItems: 'center', gap: '12px', marginBottom: '12px', flexWrap: 'wrap' }}>
        <span style={{ fontSize: '12px', color: 'var(--text-secondary)' }}>
          Click a team to advance it. Rounds reseed automatically (#1 plays the lowest remaining seed; higher seed hosts).
        </span>
        <button type="button" className="tab-btn" onClick={() => setPicks({})} disabled={!Object.keys(bracket.picks).length}>Reset</button>
      </div>
      <div className="bracket-layout">
        {renderConf('AFC')}
        <div className="bracket-center">
          <div className="bracket-col-title">Super Bowl</div>
          <GameBox game={sb} onPick={onPick} neutral />
          {bracket.superBowl.winner && (
            <div className="bracket-champ">🏆 {bracket.superBowl.winner}</div>
          )}
        </div>
        {renderConf('NFC')}
      </div>
    </div>
  );
}

function PlayoffPictureTab({ picture }) {
  const [view, setView] = useState('Conference');
  const confRows = (conf) => picture?.conferences?.[conf]?.rows || [];
  const seedsByConf = useMemo(() => {
    const out = {};
    CONFS.forEach(c => { out[c] = confRows(c).filter(r => r.in_playoffs).map(r => ({ seed: r.seed, team: r.team })); });
    return out;
  }, [picture]); // eslint-disable-line react-hooks/exhaustive-deps

  if (!confRows('AFC').length) {
    return <div className="panel" style={{ padding: '20px', color: 'var(--text-secondary)' }}>
      No playoff picture yet — run build_actual_season_stats_2026.py after games have been played.
    </div>;
  }

  return (
    <div>
      <div style={{ display: 'flex', gap: '8px', alignItems: 'center', marginBottom: '12px', flexWrap: 'wrap' }}>
        {VIEWS.map(v => (
          <button key={v} className={`tab-btn ${view === v ? 'active' : ''}`} onClick={() => setView(v)}>{v}</button>
        ))}
        <span style={{ fontSize: '12px', color: 'var(--text-secondary)', marginLeft: '8px' }}>
          If the season ended today{picture.as_of_week ? ` · through week ${picture.as_of_week - 1 > 0 ? picture.as_of_week - 1 : picture.as_of_week}` : ''} · NFL.com tiebreakers
        </span>
      </div>
      {view === 'Bracket' ? (
        <BracketView seedsByConf={seedsByConf} />
      ) : (
        <div className="picture-grid">
          {CONFS.map(c => view === 'Conference'
            ? <ConferenceView key={c} conf={c} rows={confRows(c)} />
            : <WildCardView key={c} conf={c} rows={confRows(c)} />)}
        </div>
      )}
    </div>
  );
}

export default PlayoffPictureTab;
