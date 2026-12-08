"""Move one skill player to a new team after a trade (2026-11-15).

Usage:
  python scripts/roster_management/move_player_team_v_0_1_0.py "Keenan Allen" IND SF \
      --target 0.165 --rz-target 0.175 --gl-target 0.12 [--carry 0 --rz-carry 0 --gl-carry 0] [--note "..."]

Inputs : the player's row in data/overrides/2026/season_long/{FROM}.csv, his entry in
         data/current_rosters/{FROM}_traits_2026.json and .../dfs_base/{FROM}_traits_2026.json,
         and his row in data/overrides/2026/_nfl_com_roster.csv.
Outputs: the same four places, now under {TO}. The season_long row is hand-set
         (hand_edit=LOCK, the shares given on the command line -- a new team's share is NOT
         inferable from old-team data, same rule as add_2026_missing_skill_players.py);
         his career/blended efficiency fields travel with him unchanged.
Purpose: nfl.com's roster scrape lags real trades, and nothing else moves a player between
         teams. After running it, rebuild the week sheets for BOTH teams
         (build_week_overrides_v_0_1_0.py <W> <TEAM>) and recompile (apply_team_week_overrides).
         The DFS compiled tree (data/current_rosters/dfs) is NOT edited here -- the compile
         rebuilds it from the two stores above.
"""
import argparse
import json
import os
import shutil
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..")))

from roster_feed_v_0_1_0 import read_rows, write_rows, match_key  # noqa: E402

SEASON_DIR = os.path.join("data", "overrides", "2026", "season_long")
STORES = [os.path.join("data", "current_rosters"), os.path.join("data", "current_rosters", "dfs_base")]
FEED = os.path.join("data", "overrides", "2026", "_nfl_com_roster.csv")


def _backup(path, backup_dir):
    """Copy `path` into backup_dir (flattened name) before it is edited."""
    os.makedirs(backup_dir, exist_ok=True)
    shutil.copy2(path, os.path.join(backup_dir, path.replace(os.sep, "__").replace("/", "__")))


def move_sheet_row(name, src, dst, shares, note, backup_dir):
    """Remove `name` from season_long/{src}.csv and add him (LOCKed, given shares) to {dst}.csv,
    just before the Totals row. Returns the new row dict."""
    sp, dp = os.path.join(SEASON_DIR, f"{src}.csv"), os.path.join(SEASON_DIR, f"{dst}.csv")
    _backup(sp, backup_dir)
    _backup(dp, backup_dir)
    scols, srows = read_rows(sp)
    dcols, drows = read_rows(dp)
    key = match_key(name)
    hit = [r for r in srows if match_key(r.get("player_name", "")) == key]
    if len(hit) != 1:
        raise SystemExit(f"{name}: expected exactly 1 row in {src} season_long, found {len(hit)}")
    row = dict(hit[0])
    srows = [r for r in srows if r is not hit[0]]
    if any(match_key(r.get("player_name", "")) == key for r in drows):
        raise SystemExit(f"{name} is already on {dst}'s sheet")
    row.update({"team": dst, "roster_slot": "active", "return_week": "", "hand_edit": "LOCK", "note": note})
    row.update({k: str(v) for k, v in shares.items()})
    # season_long sheets have no dfs_status/starter_override columns (week sheets add them);
    # keep only columns the destination sheet actually has so the CSV write cannot fail midway.
    row = {k: row.get(k, "") for k in dcols}
    # insert after the last player row of the same position, else before Totals
    idx = max([i for i, r in enumerate(drows) if r.get("pos") == row["pos"]], default=None)
    if idx is None:
        idx = next((i - 1 for i, r in enumerate(drows) if not r.get("pos")), len(drows) - 1)
    drows.insert(idx + 1, row)
    # destination first: a failure here leaves the source sheet (and the player) intact
    write_rows(dp, dcols, drows)
    write_rows(sp, scols, srows)
    return row


def move_traits(name, src, dst, backup_dir):
    """Move his full traits entry from {src} to {dst} in both stores (season-long + dfs_base)."""
    for store in STORES:
        sp = os.path.join(store, f"{src}_traits_2026.json")
        dp = os.path.join(store, f"{dst}_traits_2026.json")
        if not (os.path.exists(sp) and os.path.exists(dp)):
            print(f"  skip {store}: missing file")
            continue
        _backup(sp, backup_dir)
        _backup(dp, backup_dir)
        sj, dj = json.load(open(sp)), json.load(open(dp))
        if name not in sj["traits"]:
            print(f"  {store}: {name} not in {src} traits -- skipped")
            continue
        p = sj["traits"].pop(name)
        p["status"] = "active"
        dj["traits"][name] = p
        # keep position ordering (QB, RB, WR, TE) like the other writers
        order = {"QB": 0, "RB": 1, "WR": 2, "TE": 3}
        dj["traits"] = dict(sorted(dj["traits"].items(), key=lambda kv: order.get(kv[1].get("pos"), 9)))
        json.dump(sj, open(sp, "w"), indent=4)
        json.dump(dj, open(dp, "w"), indent=4)
        print(f"  {store}: moved {name} {src} -> {dst}")


def move_feed_row(name, src, dst, backup_dir):
    """Re-team his row in the cached nfl.com roster feed so a later export doesn't undo the trade."""
    cols, rows = read_rows(FEED)
    _backup(FEED, backup_dir)
    n = 0
    for r in rows:
        if r.get("team") == src and match_key(r.get("player_name", "")) == match_key(name):
            r["team"] = dst
            n += 1
    write_rows(FEED, cols, rows)
    print(f"  feed rows re-teamed: {n}")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("player")
    ap.add_argument("src")
    ap.add_argument("dst")
    ap.add_argument("--target", type=float, required=True)
    ap.add_argument("--rz-target", type=float, required=True)
    ap.add_argument("--gl-target", type=float, required=True)
    ap.add_argument("--carry", type=float, default=0.0)
    ap.add_argument("--rz-carry", type=float, default=0.0)
    ap.add_argument("--gl-carry", type=float, default=0.0)
    ap.add_argument("--note", default="")
    a = ap.parse_args()
    backup_dir = os.path.join("data", "interim", "_trade_backups", time.strftime("%Y%m%d_%H%M%S") + f"_{time.time_ns() % 10**6:06d}")
    note = a.note or f"traded {a.src}->{a.dst} (Cam); share hand-set, efficiency = career DNA"
    shares = {"target_share": a.target, "carry_share": a.carry, "rz_target_share": a.rz_target,
              "rz_carry_share": a.rz_carry, "gl_target_share": a.gl_target, "gl_carry_share": a.gl_carry}
    row = move_sheet_row(a.player, a.src.upper(), a.dst.upper(), shares, note, backup_dir)
    move_traits(a.player, a.src.upper(), a.dst.upper(), backup_dir)
    move_feed_row(a.player, a.src.upper(), a.dst.upper(), backup_dir)
    print(f"Moved {a.player}: {a.src} -> {a.dst}; backups in {backup_dir}")


if __name__ == "__main__":
    main()
