import { useEffect, useState } from 'react';
import { ApiService } from '../api';

/**
 * Roster check notices (2026-11-24): where DraftKings' rosters disagree with ours,
 * and which games' cached sims no longer match our week sheets.
 *
 * Data: GET /api/roster_check (src/data_pipeline/dk_roster_check.py). Read-only.
 * Only QB order is compared (DK's starter = highest-salary healthy QB); other
 * positions are membership and availability only.
 *
 * Inputs (props): refreshKey (any) -- refetches when it changes, e.g. after a run.
 */

const card = { background: 'rgba(255,255,255,0.02)', border: '1px solid var(--border-glass)', borderRadius: '14px', padding: '14px 16px' };
const muted = { color: 'var(--text-muted)' };

function Section({ title, items, color, render, defaultOpen = false, hint }) {
  if (!items.length) return null;
  return (
    <details open={defaultOpen} style={{ marginTop: '8px' }}>
      <summary style={{ cursor: 'pointer', fontWeight: 600, color }}>{title} ({items.length})</summary>
      {hint && <div style={{ ...muted, fontSize: '0.76rem', margin: '4px 0 0 16px' }}>{hint}</div>}
      <ul style={{ margin: '6px 0 0 16px', paddingLeft: '14px', lineHeight: 1.6, maxHeight: '320px', overflowY: 'auto' }}>
        {items.map((x, i) => <li key={i}>{render(x)}</li>)}
      </ul>
    </details>
  );
}

export default function RosterCheckPanel({ refreshKey }) {
  const [data, setData] = useState(null);
  const [error, setError] = useState('');

  useEffect(() => {
    let live = true;
    ApiService.getRosterCheck()
      .then((d) => { if (live) { setData(d); setError(''); } })
      .catch((e) => { if (live) { setData(null); setError(e.message || 'Could not reach the API'); } });
    return () => { live = false; };
  }, [refreshKey]);

  if (error) return <div style={{ ...card, color: '#fca5a5', fontSize: '0.85rem' }}>Roster check unavailable: {error}</div>;
  if (!data) return <div style={{ ...card, ...muted, fontSize: '0.85rem' }} role="status">Checking DraftKings rosters against ours...</div>;

  const stale = (data.stale_sims || []).filter((s) => s.material);
  const dkNew = data.dk_only.filter((x) => x.above_min);
  const alerts = stale.length + data.qb.length + data.should_be_out.length;

  return (
    <div style={{ ...card, fontSize: '0.84rem', borderColor: alerts ? '#fbbf24' : 'var(--border-glass)' }} data-testid="roster-check">
      <b>Roster check</b>
      <span style={muted}> · week {data.week} · {data.teams_checked.length} teams on DK</span>
      {!data.has_dk_rosters && <div style={{ color: '#fbbf24' }}>The last report has no full DK rosters -- run the injury report again.</div>}
      {data.teams_missing.length > 0 && <div style={muted}>Not posted on DK, so not checked: {data.teams_missing.join(', ')}</div>}
      {data.has_dk_rosters && alerts === 0 && <div style={{ color: '#4ade80' }}>No stale sims, QB disagreements or missed injuries.</div>}

      <Section title="Sims out of date" items={stale} color="#f87171" defaultOpen
        hint="The cached sim still uses an out player or starts the wrong QB. Run the injury report to resim."
        render={(s) => (
          <><b>{s.away} @ {s.home}</b>: {[
            ...s.qb.map((q) => `${q.team} sim starts ${q.sim}, roster says ${q.roster}`),
            ...s.ghosts.map((g) => `${g.name} (${g.team}) is out but simmed`),
          ].join('; ')}</>
        )} />
      <Section title="Starting QB disagreements" items={data.qb} color="#fbbf24" defaultOpen
        hint="DraftKings has no depth chart: its starter here is the highest-salary QB it does not tag Out, IR or Doubtful. Set ours in data/overrides/2026/qb_starters.csv."
        render={(q) => (
          <><b>{q.team}</b>: we start {q.ours || 'nobody'} (DK: {q.ours_dk_status || 'no tag'}); DK {q.dk ? <>prices <b>{q.dk}</b> top</> : 'has no clear top QB'}
            <span style={muted}> [{q.candidates.map((c) => `${c.name} $${c.salary}`).join(', ')}]</span></>
        )} />
      <Section title="DK says out, we still play him" items={data.should_be_out} color="#f87171" defaultOpen
        render={(x) => <><b>{x.team}</b> {x.name} ({x.pos}) -- DK {x.dk_status}</>} />
      <Section title="On our active roster, not on DK" items={data.not_on_dk} color="#fbbf24"
        render={(x) => <><b>{x.team}</b> {x.name} ({x.pos}){x.dk_team ? <> -- DK has him on <b>{x.dk_team}</b></> : ''}</>} />
      <Section title="We hold out, DK shows no tag" items={data.held_out} color="#a5b4fc"
        hint="May be a stale toggle or a real return. DK does not tag every injured player, so nothing is changed automatically."
        render={(x) => <><b>{x.team}</b> {x.name} ({x.pos}) -- {x.why}</>} />
      <Section title="On DK above minimum salary, not on our roster" items={dkNew} color="#a5b4fc"
        hint={`${data.dk_only.length - dkNew.length} more at minimum salary (mostly practice squad) are not listed.`}
        render={(x) => <><b>{x.team}</b> {x.name} ({x.pos}) ${x.salary}</>} />
    </div>
  );
}
