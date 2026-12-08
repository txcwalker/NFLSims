"""
validate_espn_context.py -- check the ESPN parser's score / timeouts / receive_2h_ko against nflverse.

Inputs : ESPN summaries of completed 2025 games (network), data/interim/_fd_audit_pbp.parquet (nflverse truth).
Outputs: stdout (-> docs/audit/fourth_down_audit/espn_context_validation.txt).
Purpose: nflverse knows the true pre-snap score and timeouts remaining; the ESPN feed only gives
         text. For every real 4th-down snap, compare what parse_plays_to_fd_rows reports with truth.
"""
import sys, numpy as np, pandas as pd, requests, logging
sys.path.insert(0, ".")
logging.disable(logging.WARNING)
from src.live.espn_adapter import parse_plays_to_fd_rows
from src.live.main import get_game_pbp

ABBR = {"WSH": "WAS", "LAR": "LA", "JAX": "JAX"}
DATES = ["20251102", "20251109", "20251214", "20251207"]
nv = pd.read_parquet("data/interim/_fd_audit_pbp.parquet")
nv = nv[(nv.season == 2025) & (nv.down == 4) & nv.play_type.isin(["run", "pass", "punt", "field_goal"])]
rows = []
for dt in DATES:
    ev = requests.get("https://site.api.espn.com/apis/site/v2/sports/football/nfl/scoreboard", params={"dates": dt}, timeout=30).json()["events"]
    for e in ev:
        if e["status"]["type"]["name"] != "STATUS_FINAL": continue
        comp = e["competitions"][0]["competitors"]
        home = next(c for c in comp if c["homeAway"] == "home")["team"]["abbreviation"].upper()
        away = next(c for c in comp if c["homeAway"] == "away")["team"]["abbreviation"].upper()
        pbp = get_game_pbp(e["id"])
        if not pbp: continue
        drives = pbp.get("drives", {}) or {}
        plays = []
        for d in drives.get("previous", []) or []: plays += d.get("plays", []) or []
        # team id map (same trick the API uses)
        idmap = {str(c["team"]["id"]): c["team"]["abbreviation"].upper() for c in comp}
        fd = parse_plays_to_fd_rows(e["id"], plays, {"home": home, "away": away}, team_id_map=idmap)
        h, a = ABBR.get(home, home), ABBR.get(away, away)
        gid_candidates = nv[(nv.home_team == h) & (nv.away_team == a) & (nv.week == int(pd.Timestamp(dt).isocalendar().week) - 35) | ((nv.home_team == h) & (nv.away_team == a))]
        g = nv[(nv.home_team == h) & (nv.away_team == a)]
        # pick the game by date proximity: week unknown, so use the one whose final score matches ESPN's
        sc = {c["homeAway"]: int(c["score"]) for c in comp}
        g = g[(g.total_home_score.groupby(g.game_id).transform("max") == sc["home"])] if len(g) else g
        for r in fd:
            # Administrative entries (Timeout #N, No Play penalties) are 4th-down rows that are not
            # snaps; only real kicks / runs / passes are comparable to an nflverse play.
            if r["called_action"] is None or "timeout" in (r["play_type"] or "").lower() or "no play" in (r["text"] or "").lower():
                continue
            m = g[(g.qtr == r["qtr"]) & (g.game_seconds_remaining == r["game_seconds_remaining"])]
            if r["qtr"] > 4: m = g[(g.qtr == r["qtr"]) & (g.game_seconds_remaining == r["game_seconds_remaining"])]
            if len(m) != 1: continue
            m = m.iloc[0]
            if ABBR.get(r["off"], r["off"]) != m.posteam: continue
            rows.append(dict(game=e["shortName"], qtr=r["qtr"], action=m.play_type,
                             sd_parsed=r["score_differential"], sd_true=m.score_differential,
                             to_pos_parsed=r["posteam_timeouts_remaining"], to_pos_true=m.posteam_timeouts_remaining,
                             to_def_parsed=r["defteam_timeouts_remaining"], to_def_true=m.defteam_timeouts_remaining))
df = pd.DataFrame(rows)
print("matched 4th-down snaps:", len(df), "from", df.game.nunique(), "games")
print("score differential exact:", round((df.sd_parsed == df.sd_true).mean(), 4))
for k in ["pos", "def"]:
    print(f"{k} timeouts exact: {(df['to_'+k+'_parsed'] == df['to_'+k+'_true']).mean():.4f} | mean abs err {np.abs(df['to_'+k+'_parsed'] - df['to_'+k+'_true']).mean():.3f}")
print("\nby quarter, timeouts exact (pos):")
print(df.groupby("qtr").apply(lambda s: pd.Series({"n": len(s), "pos_exact": (s.to_pos_parsed == s.to_pos_true).mean(), "def_exact": (s.to_def_parsed == s.to_def_true).mean()}), include_groups=False).round(3))
bad = df[(df.to_pos_parsed != df.to_pos_true) | (df.to_def_parsed != df.to_def_true)]
print("\nmismatch sample:"); print(bad.head(15).to_string())
fgs = df[df.action == "field_goal"]
print("\nFG snaps score differential exact (this is where the old code counted the kick's own +3):", round((fgs.sd_parsed == fgs.sd_true).mean(), 4), "n =", len(fgs))
