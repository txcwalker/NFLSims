"""Sim-vs-Vegas disagreement screen + per-team input/output diagnostic.

Purpose: flag every game in a week where the sim's mean spread differs from the
Vegas spread by more than SPREAD_THRESH points, or the sim's mean total differs
from the Vegas total by more than TOTAL_THRESH, then print for each flagged
team the inputs the sim consumed (QB, trench, coach, pace) next to what the sim
produced (comp%, YPA, sacks, rush YPC, plays) and what actually happened this
season, each with a league rank, so the source of a gap is visible at a glance.

Inputs : data/interim/dfs_week_{W}_games.parquet / _players.parquet (sim output),
         data/external/schedule_2026.csv (Vegas lines + real results to date),
         data/current_rosters/dfs/{TEAM}_traits_2026.json, data/dna/trench_dna.json,
         data/dna/team_pace_2026.json, data/dna/proe_live_2026.json
Outputs: text report on stdout only (nothing is written).
Usage  : venv/Scripts/python.exe scripts/evaluation/sim_vegas_disagreement.py <week> [--spread 7] [--total 10]

Sign convention: everything is HOME-perspective margin (home - away). nflverse
spread_line > 0 means HOME favored, so the Vegas margin == spread_line.
"""
import argparse
import json
import sys
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
YEAR = 2026


def load(week):
    """Return (games_df, players_df, schedule_df) for the week + schedule for all weeks."""
    g = pd.read_parquet(ROOT / f"data/interim/dfs_week_{week}_games.parquet")
    p = pd.read_parquet(ROOT / f"data/interim/dfs_week_{week}_players.parquet")
    s = pd.read_csv(ROOT / "data/external/schedule_2026.csv")
    return g, p, s


def screen(g, s, week, spread_thresh, total_thresh):
    """Per-game sim means vs Vegas; returns the table with gap columns + flag column."""
    a = g.groupby(["away_team", "home_team"]).agg(
        away=("away_score", "mean"), home=("home_score", "mean"), tot=("total", "mean")).reset_index()
    a["sim_margin"] = a.home - a.away
    sw = s[s.week == week][["away_team", "home_team", "spread_line", "total_line", "away_qb_name", "home_qb_name"]]
    m = a.merge(sw, on=["away_team", "home_team"])
    m["spread_gap"] = m.sim_margin - m.spread_line
    m["total_gap"] = m.tot - m.total_line
    m["flag"] = (m.spread_gap.abs() > spread_thresh) | (m.total_gap.abs() > total_thresh)
    return m


def team_sim_stats(p, g):
    """Per-team sim output means per game: pts for/against, pass/rush efficiency, sacks, plays."""
    rows = []
    for team, d in p.groupby("Team"):
        if team == "" or d.Pos.eq("DST").all():
            continue
        n_games = d.groupby(["game_id", "iteration"]).ngroups
        sums = d.sum(numeric_only=True)
        att = sums.pAtt
        rows.append(dict(
            team=team, comp_pct=100 * sums.pCmp / att, ypa=sums.pYds / att,
            pass_att=att / n_games, sacks_taken=sums.sacks_taken / n_games,
            rush_att=sums.rAtt / n_games, ypc=sums.rYds / max(sums.rAtt, 1),
            ints=sums["int"] / n_games, def_sacks=sums.def_sack / n_games,
        ))
    t = pd.DataFrame(rows).set_index("team")
    pf = pd.concat([g.groupby("home_team").home_score.mean(), g.groupby("away_team").away_score.mean()])
    pa = pd.concat([g.groupby("home_team").away_score.mean(), g.groupby("away_team").home_score.mean()])
    t["sim_pf"] = pf.reindex(t.index)
    t["sim_pa"] = pa.reindex(t.index)
    return t


def real_to_date(s, week):
    """Real points for/against per game for completed weeks (< week)."""
    d = s[(s.week < week) & s.home_score.notna()]
    pf = pd.concat([d.groupby("home_team").home_score.sum(), d.groupby("away_team").away_score.sum()])
    pa = pd.concat([d.groupby("home_team").away_score.sum(), d.groupby("away_team").home_score.sum()])
    n = pd.concat([d.groupby("home_team").size(), d.groupby("away_team").size()])
    out = pd.DataFrame({"pf": pf, "pa": pa, "n": n}).groupby(level=0).sum()
    return pd.DataFrame({"real_pf": out.pf / out.n, "real_pa": out.pa / out.n, "real_n": out.n})


def team_inputs(team, p, pace, proe, trench):
    """Inputs the sim read for a team: sim-starting QB's DNA + trench z's + proe/pace."""
    traits = json.load(open(ROOT / f"data/current_rosters/dfs/{team}_traits_{YEAR}.json"))["traits"]
    qbs = p[(p.Team == team) & (p.Pos == "QB")].groupby("Player").pAtt.sum().sort_values()
    qb = qbs.index[-1]
    q = traits.get(qb, {})
    tr = trench.get(team, {})
    return dict(
        team=team, qb=qb, qb_share=qbs.iloc[-1] / max(qbs.sum(), 1),
        cpoe=q.get("cpoe"), aay=q.get("avg_air_yards_per_att"), sack_rate=q.get("sack_rate"),
        scramble=q.get("scramble_rate"), qb_status=("override" if q.get("starter_override") else ""),
        pass_block_z=tr.get("pass_block_off_z"), pass_def_z=tr.get("pass_def_z"),
        run_block_z=tr.get("run_block_off_z"), run_def_z=tr.get("run_def_z"),
        off_sack_allowed=tr.get("sack_rate_allowed"), def_sack=tr.get("def_sack_rate"),
        pass_oe=proe.get(team, {}).get("pass_oe"),
    )


def rank_str(series, team, hi_good=True):
    """'value (rank/N)' for a team inside a league-wide series."""
    s = series.dropna()
    if team not in s.index:
        return "n/a"
    r = int(s.rank(ascending=not hi_good)[team])
    return f"{s[team]:.2f} (#{r}/{len(s)})"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("week", type=int)
    ap.add_argument("--spread", type=float, default=7.0)
    ap.add_argument("--total", type=float, default=10.0)
    a = ap.parse_args()

    g, p, s = load(a.week)
    m = screen(g, s, a.week, a.spread, a.total)
    pd.set_option("display.width", 250)
    print(f"=== Week {a.week}: sim vs Vegas (home-perspective margin; + = home favored) ===")
    print(m.round(1).drop(columns=["away", "home"]).to_string(index=False))

    sim = team_sim_stats(p, g).join(real_to_date(s, a.week))
    trench = json.load(open(ROOT / "data/dna/trench_dna.json")).get(str(YEAR), {})
    proe = json.load(open(ROOT / "data/dna/proe_live_2026.json"))["teams"]
    inp = pd.DataFrame([team_inputs(t, p, None, proe, trench) for t in sim.index]).set_index("team")

    flagged = m[m.flag]
    print(f"\n=== {len(flagged)} flagged game(s) ===")
    for _, r in flagged.iterrows():
        print(f"\n##### {r.away_team} @ {r.home_team}   sim margin {r.sim_margin:+.1f} vs Vegas {r.spread_line:+.1f} "
              f"(gap {r.spread_gap:+.1f}) | sim total {r.tot:.1f} vs {r.total_line:.1f} (gap {r.total_gap:+.1f})")
        for t in (r.away_team, r.home_team):
            i, o = inp.loc[t], sim.loc[t]
            print(f"  [{t}] QB {i.qb} ({i.qb_share:.0%} of sim attempts) {i.qb_status}")
            print(f"     QB inputs : cpoe {i.cpoe}  aay {i.aay}  sack {i.sack_rate}  scr {i.scramble}")
            print(f"     trench z  : pass_blk {rank_str(inp.pass_block_z, t)}  pass_def {rank_str(inp.pass_def_z, t)}  "
                  f"run_blk {rank_str(inp.run_block_z, t)}  run_def {rank_str(inp.run_def_z, t)}")
            print(f"     proe      : {rank_str(inp.pass_oe, t)}")
            print(f"     sim output: comp% {rank_str(sim.comp_pct, t)}  ypa {rank_str(sim.ypa, t)}  "
                  f"ypc {rank_str(sim.ypc, t)}  sacks_taken {rank_str(sim.sacks_taken, t, False)}")
            print(f"     points    : sim PF {o.sim_pf:.1f} / PA {o.sim_pa:.1f}   |  REAL 2026 PF {o.real_pf:.1f} / PA {o.real_pa:.1f} "
                  f"({int(o.real_n)} g)   [league avg PF {sim.real_pf.mean():.1f}]")


if __name__ == "__main__":
    sys.exit(main())
