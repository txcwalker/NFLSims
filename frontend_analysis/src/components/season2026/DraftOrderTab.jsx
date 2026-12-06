/**
 * Current Season > Draft Order
 *
 * Inputs:  draft -- ApiService.getSeason2026CurrentDraftOrder(): { as_of_week, rows: [{ pick,
 *          team, record, pct, sos, tiebreak, in_playoffs, coin_toss, conf_record, div_record }] }
 *          (src/standings/tiebreakers.py via build_actual_season_stats_2026.py).
 * Outputs: the #1-pick race header plus the full 1-32 order.
 * Purpose: draft order "if the season ended today": clubs outside the playoff field pick
 *          first (worst record first), then the clubs currently holding a playoff seed.
 *          Playoff clubs' real slots depend on playoff results, so 19-32 are provisional.
 *          Ties on record -> lower strength of schedule picks first, then the NFL.com
 *          division / conference / interconference procedures.
 */
function DraftOrderTab({ draft }) {
  const rows = draft?.rows || [];
  if (!rows.length) {
    return <div className="panel" style={{ padding: '20px', color: 'var(--text-secondary)' }}>
      No draft order yet — run build_actual_season_stats_2026.py after games have been played.
    </div>;
  }
  const top = rows[0];
  // Clubs within one win-equivalent of the leader's record are "still in the race" for #1.
  const topWinEq = top.w + top.t / 2;
  const race = rows.filter(r => r.pick > 1 && !r.in_playoffs && (r.w + r.t / 2) - topWinEq <= 1);

  return (
    <div>
      <div className="panel" style={{ padding: '14px 16px', marginBottom: '14px', display: 'flex', gap: '24px', flexWrap: 'wrap', alignItems: 'center' }}>
        <div>
          <div style={{ fontSize: '11px', color: 'var(--text-secondary)', textTransform: 'uppercase', letterSpacing: '0.05em' }}>Current #1 pick</div>
          <div style={{ fontSize: '28px', fontWeight: 800, color: 'var(--accent-cyan)' }}>{top.team}</div>
          <div style={{ fontSize: '12px', color: 'var(--text-secondary)' }}>{top.record} · SOS {top.sos != null ? top.sos.toFixed(3) : '–'}</div>
        </div>
        <div style={{ fontSize: '12px', color: 'var(--text-secondary)', maxWidth: '520px' }}>
          {race.length
            ? <>Within a win of the top spot: {race.map(r => `${r.team} (${r.record})`).join(', ')}.</>
            : <>No other club is within a win of the top spot.</>}
          <div style={{ marginTop: '4px' }}>
            If the season ended today. Picks 19-32 (playoff clubs) are provisional — their real order depends on the playoffs.
            Ties on record: lower strength of schedule picks first, then NFL.com tiebreakers.
          </div>
        </div>
      </div>

      <div className="panel" style={{ padding: 0 }}>
        <div style={{ overflowX: 'auto' }}>
          <table className="tactical-table standings-table">
            <thead>
              <tr><th>Pick</th><th>Team</th><th>W-L</th><th>Conf</th><th>Div</th><th title="Strength of schedule: combined win pct of opponents played">SOS</th><th>Status</th><th>Tiebreak</th></tr>
            </thead>
            <tbody>
              {rows.map(r => (
                <tr key={r.team} style={{
                  opacity: r.in_playoffs ? 0.6 : 1,
                  borderTop: r.pick === rows.filter(x => !x.in_playoffs).length + 1 ? '2px dashed var(--accent-cyan)' : undefined,
                }}>
                  <td style={{ fontWeight: 700, color: r.pick === 1 ? 'var(--accent-orange)' : 'var(--accent-cyan)' }}>{r.pick}</td>
                  <td style={{ fontWeight: 600 }}>{r.team}</td>
                  <td>{r.record}</td>
                  <td>{r.conf_record}</td>
                  <td>{r.div_record}</td>
                  <td style={{ color: 'var(--text-secondary)' }}>{r.sos != null ? r.sos.toFixed(3) : '–'}</td>
                  <td>{r.in_playoffs ? <span className="badge badge-green" style={{ fontSize: '9px', padding: '0 5px' }}>PLAYOFF SEED</span> : ''}</td>
                  <td style={{ fontSize: '10px', color: r.coin_toss ? 'var(--accent-orange)' : 'var(--text-secondary)' }}>
                    {r.coin_toss ? '⚠ ' : ''}{r.tiebreak || ''}
                  </td>
                </tr>
              ))}
            </tbody>
          </table>
        </div>
      </div>
    </div>
  );
}

export default DraftOrderTab;
