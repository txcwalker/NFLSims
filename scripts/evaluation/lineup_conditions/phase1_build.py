"""Phase 1 build: nflverse player/team-games 2021-2025 -> DK points -> shape pools + TD tables + K/DST checks.

Inputs : data/interim/nflverse_history/stats_player_week_{2021..2025}.csv, stats_team_week_{2021..2025}.csv
         (nflverse-data releases `stats_player` / `stats_team`, already the repo's source for 2026 player actuals;
         ~8.4 MB per player file, 0.23 MB per team file; gitignored cache), plus 2026 files for the kicker check.
Outputs: src/nfl_sim/models/lineup_conditions_v_0_1_0/{shapes.npz,metadata.json},
         data/interim/nflverse_history/player_games.parquet, docs/eda_outputs/lineup_conditions/phase1_build.md
Purpose: gives the tipping-point engine (src/api/lineup_conditions.py) a history-based SHAPE per position and projection level,
         and answers "what does a 20-point / 30-point game usually contain" (TD counts by DK points).
Checks : kicker formula variants vs real showdown standings FPTS (decides the missed-kick penalty); DST formula distribution vs real.
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase1_build.py
"""
import re, sys, json, datetime
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
from src.api.etr_projections import norm_name  # noqa: E402

H = ROOT / "data" / "interim" / "nflverse_history"
OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
YEARS = [2021, 2022, 2023, 2024, 2025]


def load(kind, years):
    fr = [pd.read_csv(H / f"stats_{kind}_week_{y}.csv", low_memory=False) for y in years]
    d = pd.concat(fr, ignore_index=True)
    return d[d.season_type == "REG"].copy()


def kicker_check():
    """Which missed-kick penalty reproduces real DK kicker points? Uses 2026 stats and the showdown standings player blocks."""
    k = pd.read_csv(H / "stats_player_week_2026.csv", low_memory=False)
    k = k[(k.season_type == "REG") & (k.position == "K")].copy()
    k["key"] = k.player_display_name.map(norm_name) + "|" + k.week.astype(int).astype(str)
    pl = pd.read_parquet(ROOT / "data/interim/showdown_field_study/players.parquet")
    pl = pl[pl.slot.astype(str).str.upper().isin(["FLEX", "CPT"])].copy()
    pl["week"] = pl.contest.str[:2].astype(int)
    pl["real"] = np.where(pl.slot.astype(str).str.upper() == "CPT", pl.fpts / 1.5, pl.fpts)
    pl["key"] = pl.player.map(norm_name) + "|" + pl.week.astype(str)
    pl = pl.drop_duplicates("key")
    m = k.merge(pl[["key", "real"]], on="key")
    rows = []
    for pen in (0.0, 1.0):
        m["f"] = lc.dk_points_kicker(m, pen)
        rows.append((pen, len(m), (np.abs(m.f - m.real) < 0.01).mean(), np.abs(m.f - m.real).mean()))
    return rows, m


def dst_frame(team):
    """Team defense rows with points allowed approximated from the OPPONENT's offense (7 x (pass+rush TD) + 3 x FG made)."""
    opp = team[["game_id", "team", "passing_tds", "rushing_tds", "fg_made"]].copy()
    opp["pts"] = 7 * (opp.passing_tds.fillna(0) + opp.rushing_tds.fillna(0)) + 3 * opp.fg_made.fillna(0)
    t = team.merge(opp[["game_id", "team", "pts"]].rename(columns={"team": "opponent_team", "pts": "pa"}),
                   on=["game_id", "opponent_team"], how="left")
    t["dk"] = lc.dk_points_dst(t, t.pa.fillna(21))
    t["pid"] = t.team
    return t


def main():
    pl = load("player", YEARS); tm = load("team", YEARS)
    skill = pl[pl.position.isin(["QB", "RB", "WR", "TE"])].copy()
    skill["dk"] = lc.dk_points_player(skill); skill["pos"] = skill.position; skill["pid"] = skill.player_id
    kick = pl[pl.position == "K"].copy(); kick["dk"] = lc.dk_points_kicker(kick, 0.0); kick["pos"] = "K"; kick["pid"] = kick.player_id
    dst = dst_frame(tm); dst["pos"] = "DST"
    cols = ["pid", "pos", "season", "week", "dk", "team"]
    games = pd.concat([skill[cols], kick[cols], dst[cols]], ignore_index=True)
    games = lc.with_trailing_projection(games, "pid")
    games.to_parquet(H / "player_games.parquet")
    pools = lc.build_shape_pools(games.dropna(subset=["proj"]), {"QB": 8, "RB": 3, "WR": 3, "TE": 3, "K": 3, "DST": 2})
    rep = ["# Phase 1 build (nflverse 2021-2025)\n", f"- player-games: skill {len(skill):,}, K {len(kick):,}, DST {len(dst):,}; with a trailing projection {games.proj.notna().sum():,}"]
    rep.append("\n## Shape pools (mean-1 actual/trailing-mean ratios)\n```")
    for k, v in sorted(pools.items()):
        rep.append(f"{k:7s} n={len(v):6d}  q10={np.quantile(v,.1):.2f} q50={np.quantile(v,.5):.2f} q87={np.quantile(v,.87):.2f} q95={np.quantile(v,.95):.2f}  share<=0.05: {(v<=0.05).mean():.3f}")
    rep.append("```")
    lc.save_pools(pools, dict(built=str(datetime.date.today()), seasons=YEARS, ceiling_quantile=lc.ETR_CEILING_QUANTILE,
                              bucket_edges=lc.BUCKET_EDGES, pool_sizes={k: int(len(v)) for k, v in pools.items()},
                              note="ratio = DK points / trailing mean of previous <=8 games (>=4); pools mean-1 normalised"))
    # ---- TD tables
    s = skill.copy()
    s["td"] = np.where(s.pos == "QB", s.passing_tds.fillna(0) + s.rushing_tds.fillna(0), s.rushing_tds.fillna(0) + s.receiving_tds.fillna(0))
    s["yds"] = np.where(s.pos == "QB", s.passing_yards.fillna(0) + s.rushing_yards.fillna(0), s.rushing_yards.fillna(0) + s.receiving_yards.fillna(0))
    s["bin"] = pd.cut(s.dk, [-100, 5, 10, 15, 20, 25, 30, 40, 200], right=False,
                      labels=["<5", "5-10", "10-15", "15-20", "20-25", "25-30", "30-40", "40+"])
    rep.append("\n## TD counts by DK points (QB: passing + rushing TDs; others: rushing + receiving TDs). Share of games with 0 / 1 / 2 / 3+ TDs\n")
    for pos in ("QB", "RB", "WR", "TE"):
        g = s[s.pos == pos]
        t = g.groupby("bin", observed=True).agg(n=("td", "size"), td0=("td", lambda x: (x == 0).mean()), td1=("td", lambda x: (x == 1).mean()),
                                                td2=("td", lambda x: (x == 2).mean()), td3p=("td", lambda x: (x >= 3).mean()),
                                                med_yds=("yds", "median"))
        rep.append(f"**{pos}**\n```\n{t.round(3).to_string()}\n```")
    rep.append("\n## Cam's rule: '20+ almost always has a TD, 30+ is 2+ TDs'\n```")
    for pos in ("QB", "RB", "WR", "TE"):
        g = s[s.pos == pos]
        a, b = g[g.dk >= 20], g[g.dk >= 30]
        rep.append(f"{pos}: 20+ pts n={len(a):5d} any TD {100*(a.td>=1).mean():5.1f}%  2+ TD {100*(a.td>=2).mean():5.1f}%   |  30+ pts n={len(b):4d} any TD {100*(b.td>=1).mean():5.1f}%  2+ TD {100*(b.td>=2).mean():5.1f}%")
    rep.append("```")
    # ---- K / DST checks
    krows, km = kicker_check()
    rep.append("\n## Kicker formula vs real showdown standings FPTS (2026, matched player-weeks)\n```")
    for pen, n, exact, mae in krows: rep.append(f"miss penalty {pen:+.0f}: n={n}, exact match {100*exact:.0f}%, mean abs diff {mae:.2f}")
    rep.append("```")
    real_dst = pd.read_parquet(ROOT / "data/interim/showdown_field_study/players.parquet")
    NICK = {"49ers","Bears","Bengals","Bills","Broncos","Browns","Buccaneers","Cardinals","Chargers","Chiefs","Colts","Commanders","Cowboys","Dolphins","Eagles","Falcons","Giants","Jaguars","Jets","Lions","Packers","Panthers","Patriots","Raiders","Rams","Ravens","Saints","Seahawks","Steelers","Texans","Titans","Vikings"}
    real_dst = real_dst[real_dst.player.str.strip().isin(NICK)].drop_duplicates(["contest", "player"])
    rd = np.where(real_dst.slot.astype(str).str.upper() == "CPT", real_dst.fpts / 1.5, real_dst.fpts)
    mine = dst.dk.dropna()
    rep.append(f"\n## DST: nflverse-derived (2021-2025, approx points allowed) vs real 2026 showdown DST FPTS\n```\n"
               f"derived : mean {mine.mean():.2f} sd {mine.std():.2f} q10 {mine.quantile(.1):.1f} q50 {mine.quantile(.5):.1f} q90 {mine.quantile(.9):.1f} P(>=15) {(mine>=15).mean():.3f}\n"
               f"real DK : mean {rd.mean():.2f} sd {rd.std():.2f} q10 {np.quantile(rd,.1):.1f} q50 {np.quantile(rd,.5):.1f} q90 {np.quantile(rd,.9):.1f} P(>=15) {(rd>=15).mean():.3f}  (n={len(rd)})\n```")

    # per-game DST formula check: same team-week, derived (nflverse 2026 team file) vs real standings FPTS
    ABBR = {"49ers":"SF","Bears":"CHI","Bengals":"CIN","Bills":"BUF","Broncos":"DEN","Browns":"CLE","Buccaneers":"TB","Cardinals":"ARI","Chargers":"LAC","Chiefs":"KC","Colts":"IND","Commanders":"WAS","Cowboys":"DAL","Dolphins":"MIA","Eagles":"PHI","Falcons":"ATL","Giants":"NYG","Jaguars":"JAX","Jets":"NYJ","Lions":"DET","Packers":"GB","Panthers":"CAR","Patriots":"NE","Raiders":"LV","Rams":"LA","Ravens":"BAL","Saints":"NO","Seahawks":"SEA","Steelers":"PIT","Texans":"HOU","Titans":"TEN","Vikings":"MIN"}
    t26 = pd.read_csv(H / "stats_team_week_2026.csv", low_memory=False); t26 = t26[t26.season_type == "REG"]
    d26 = dst_frame(t26); d26["team"] = d26.team.replace({"LAR": "LA"})
    rr = real_dst.copy(); rr["team"] = rr.player.str.strip().map(ABBR); rr["week"] = rr.contest.str[:2].astype(int)
    rr["real"] = np.where(rr.slot.astype(str).str.upper() == "CPT", rr.fpts / 1.5, rr.fpts)
    rr = rr.drop_duplicates(["week", "team"])
    mm = rr.merge(d26[["team", "week", "dk"]], on=["team", "week"])
    rep.append(f"\nDST per team-week (n={len(mm)}): exact match {100*(np.abs(mm.dk-mm.real)<0.01).mean():.0f}%, within 2 pts {100*(np.abs(mm.dk-mm.real)<=2).mean():.0f}%, "
               f"mean abs diff {np.abs(mm.dk-mm.real).mean():.2f}, mean derived {mm.dk.mean():.2f} vs real {mm.real.mean():.2f}")
    (OUT / "phase1_build.md").write_text("\n".join(rep), encoding="utf-8"); print("\n".join(rep))


if __name__ == "__main__":
    for f in ("stats_player_week_2026.csv", "stats_team_week_2026.csv"):
        if not (H / f).exists():
            import urllib.request
            kind = f.split("_")[1]
            urllib.request.urlretrieve(f"https://github.com/nflverse/nflverse-data/releases/download/stats_{kind}/{f}", H / f)
    main()
