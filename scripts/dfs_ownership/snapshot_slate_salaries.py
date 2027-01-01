"""Pre-lock salary + Vegas snapshot for the DFS ownership archive.

DraftKings drops a slate from its feed the moment the game kicks off, so the
salary pool (the #1 ownership driver -- value = proj/salary) has to be written
to disk while the slate is still live. Run this in the hours before lock.

    venv\\Scripts\\python.exe scripts/dfs_ownership/snapshot_slate_salaries.py --week 1
    ... --week 1 --game SF_LA           # just one game
    ... --week 1 --no-classic           # showdown slates only

One run covers every slate: each showdown below, the classic Main Slate
(main_slate/) and the week's smaller Classic slates (classic_<name>/),
found automatically. --main is no longer needed (still accepted). --game limits
the run to that one showdown. A Classic slate that has locked keeps its saved
snapshot; --backfill recovers one that was never saved.

Every run first makes the week's empty ETR projection folders,
data/etr/week N/{main_slate,TNF,SNF,MNF}/ (existing folders and files are left
alone), so the hand-downloaded ETR exports have somewhere to go.

For every week-N game that currently has a live DK "Showdown Captain Mode"
slate it writes:

    data/dfs_ownership/2026/week_01/showdown_SF_LA/
        salaries_prelock.csv   name,team,pos,salary,cpt_salary,dk_flex_id,dk_cpt_id,snapshot_ts
        manifest.json          teams, draft group, Vegas lines, snapshot log

and appends every run to data/dfs_ownership/_processed/salary_history.parquet
(one row per player per snapshot -- keeps intra-week salary movement).

Downstream: after the contests settle, drop each contest's DK "Export Full
Standings" CSV into the matching slate folder (naming: name_price_xmax.csv,
e.g. hardcount_20_5max.csv) and run build_ownership_dataset.py.
"""
from __future__ import annotations

import argparse
import json
import os
import sys
import time
from datetime import datetime, timezone

import pandas as pd

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..")))

from src.api.etr_projections import ETR_DIR  # noqa: E402
from src.api.week_freeze import lock_ts  # noqa: E402
from src.scrapers import dk_classic_slates  # noqa: E402
from src.scrapers.dk_scraper import (  # noqa: E402
    get_dk_showdown_slates, get_dk_showdown_salaries, get_dk_salaries,
    get_dk_slates, resolve_main_slate_draft_group_id,
)

BASE = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
SCHEDULE = os.path.join(BASE, "data", "external", "schedule_2026.csv")
ARCHIVE = os.path.join(BASE, "data", "dfs_ownership")
# One drop folder per ETR export: the Classic file and the three island games.
ETR_SLATE_FOLDERS = ("main_slate", "TNF", "SNF", "MNF")


def create_etr_folders(week: int, etr_dir: str = ETR_DIR) -> list:
    """Make the week's ETR drop folders.

    Inputs: week number (int); etr_dir (str), the gitignored data/etr root.
    Output: names (list of str) of the folders created by this call, empty if
    they all existed.
    Purpose: ETR exports are downloaded by hand into
    data/etr/week N/<slate>/. The "week N" folder name is what keeps a file
    from being used in any other week (etr_projections.list_csvs)."""
    made = []
    for name in ETR_SLATE_FOLDERS:
        path = os.path.join(etr_dir, f"week {week}", name)
        if not os.path.isdir(path):
            os.makedirs(path)
            made.append(name)
    return made


def _vegas_for_game(row) -> dict:
    """Implied team totals from the schedule's home-favored spread_line
    (matches src/api/app.py's convention)."""
    total = float(row["total_line"])
    spread = float(row["spread_line"])  # home favored by
    return {
        "total_line": total,
        "spread_line_home": spread,
        "home_implied": round((total + spread) / 2.0, 2),
        "away_implied": round((total - spread) / 2.0, 2),
    }


def _write_manifest(folder: str, base: dict, snap_entry: dict) -> None:
    path = os.path.join(folder, "manifest.json")
    if os.path.exists(path):
        with open(path) as f:
            m = json.load(f)
    else:
        m = {**base, "salary_snapshots": [], "contests": []}
    m.update({k: v for k, v in base.items() if k != "salary_snapshots"})
    m.setdefault("salary_snapshots", []).append(snap_entry)
    m.setdefault("contests", [])
    with open(path, "w") as f:
        json.dump(m, f, indent=2)


def _append_history(rows: list) -> None:
    if not rows:
        return
    out_dir = os.path.join(ARCHIVE, "_processed")
    os.makedirs(out_dir, exist_ok=True)
    path = os.path.join(out_dir, "salary_history.parquet")
    df = pd.DataFrame(rows)
    if os.path.exists(path):
        df = pd.concat([pd.read_parquet(path), df], ignore_index=True)
    df.to_parquet(path, index=False)


def _write_showdown_slate(folder: str, away: str, home: str, week: int, year: int,
                          dg: int, players: list, row, ts: str, late: bool, hist: list) -> None:
    """Write salaries_prelock.csv + merge manifest for one showdown slate."""
    os.makedirs(folder, exist_ok=True)
    pd.DataFrame([{
        "name": p["name"], "team": p["team"], "pos": p["pos"],
        "salary": p["salary"], "cpt_salary": p.get("cpt_salary"),
        "dk_flex_id": p.get("flex_id"), "dk_cpt_id": p.get("cpt_id"),
        "snapshot_ts": ts,
    } for p in players]).to_csv(os.path.join(folder, "salaries_prelock.csv"), index=False)

    base = {"year": year, "week": week, "slate_format": "showdown",
            "away_team": away, "home_team": home, "dk_draft_group_id": dg}
    if row is not None:
        base.update({"gameday": str(row.get("gameday", "")),
                     "gametime": str(row.get("gametime", "")),
                     "vegas": _vegas_for_game(row)})
    _write_manifest(folder, base, {
        "ts": ts, "n_players": len(players), "dk_draft_group_id": dg,
        "late_snapshot": late,  # True = pulled after kickoff; DK freezes salaries at final, ~= lock
    })
    for p in players:
        hist.append({"year": year, "week": week, "slate": f"showdown_{away}_{home}",
                     "name": p["name"], "team": p["team"], "pos": p["pos"],
                     "salary": p["salary"], "cpt_salary": p.get("cpt_salary"), "snapshot_ts": ts})


def snapshot_showdown(week: int, year: int, only_game: str | None, backfill: bool) -> int:
    """Snapshot every week-N showdown slate that's live in the DK lobby.

    backfill=True also (re)fetches slates that have already dropped from the
    lobby, by the dk_draft_group_id already recorded in that slate's
    manifest.json -- DK's *draftables* endpoint keeps serving a locked slate's
    pool long after the *lobby* listing is gone, so a game we missed can still
    be reconstructed (flagged late_snapshot=true).
    """
    sched = pd.read_csv(SCHEDULE)
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    games = {f"{r.away_team}_{r.home_team}": r for _, r in wk.iterrows()}

    live = {tuple(sorted(s["teams"])): s for s in get_dk_showdown_slates().get("slates", []) if s.get("teams")}
    ts = datetime.now(timezone.utc).isoformat()
    n_done, hist = 0, []

    for key, row in games.items():
        if only_game and key.upper() != only_game.upper():
            continue
        away, home = row["away_team"], row["home_team"]
        folder = os.path.join(ARCHIVE, str(year), f"week_{week:02d}", f"showdown_{away}_{home}")
        slate = live.get(tuple(sorted([away, home])))
        late = False
        dg = slate["draft_group_id"] if slate else None

        if dg is None and backfill:
            man = os.path.join(folder, "manifest.json")
            if os.path.exists(man):
                dg = json.load(open(man)).get("dk_draft_group_id")
                late = True

        if dg is None:
            print(f"  {key}: no live DK Showdown slate"
                  f"{' and no draft group in manifest to backfill' if backfill else ' (already locked, or not posted yet)'}"
                  " -- skipped")
            continue

        sd = get_dk_showdown_salaries(draft_group_id=dg)
        if not sd.get("found"):
            print(f"  {key}: showdown salary fetch (draft group {dg}) returned nothing -- skipped")
            continue

        players = list(sd["players"]) + list(sd["defense"])
        _write_showdown_slate(folder, away, home, week, year, dg, players, row, ts, late, hist)
        tag = " (LATE / post-kickoff backfill)" if late else ""
        print(f"  {key}: {len(players)} players -> {os.path.relpath(folder, BASE)}{tag}")
        n_done += 1

    _append_history(hist)
    return n_done


def _locked_skip(label: str, folder: str, start_ts, backfill: bool) -> bool:
    """Inputs: slate label, its archive folder, lock time (unix seconds, None =
    unknown, treated as open), --backfill flag.
    Output: True if this Classic slate must NOT be fetched now.
    Purpose: after lock, a saved snapshot is never overwritten (the app trusts
    it over DK's live feed), and a missed one is only refetched on request."""
    if start_ts is None or time.time() < start_ts:
        return False
    if os.path.exists(os.path.join(folder, "salaries_prelock.csv")):
        print(f"  {label}: locked -- keeping the saved snapshot")
        return True
    if not backfill:
        print(f"  {label}: locked and never saved -- rerun with --backfill to try to recover it")
        return True
    return False


def _classic_rows(dk: dict, teams, ts: str) -> list:
    """Inputs: get_dk_salaries()-shaped dict, the teams to keep, snapshot time.
    Output: salaries_prelock.csv rows (offense players + one DST per team) for
    the teams that are both in `teams` and in DK's pool."""
    rows = []
    for team in teams:
        if team not in dk["main_slate_teams"]:
            continue
        for (nname, tm), sal in dk["players"].items():
            if tm != team:
                continue
            did = dk["player_ids"].get((nname, tm))
            # dk["player_pos"] added 2026-09-22 -- get_dk_salaries() used
            # to discard position entirely (see dk_scraper.py's
            # _refresh_slate fix), which is why every classic main-slate
            # snapshot since week 1 has pos="" for every non-DST player.
            pos = dk.get("player_pos", {}).get((nname, tm), "")
            rows.append({"name": nname, "team": tm, "pos": pos, "salary": sal,
                         "dk_id": did, "snapshot_ts": ts})
        if team in dk["defense"]:
            # Real DK display name (e.g. "Buccaneers") when the live feed had
            # one, else the old "{team} DST" placeholder -- kept so a
            # lineup-upload CSV built off this snapshot shows DK's actual
            # name instead of the sim engine's generic "Defense" (see
            # dk_scraper.load_prelock_salary_snapshot / app.py's
            # get_week_dk_names()).
            dst_name = dk.get("defense_names", {}).get(team) or f"{team} DST"
            rows.append({"name": dst_name, "team": team, "pos": "DST",
                         "salary": dk["defense"][team],
                         "dk_id": dk["defense_ids"].get(team), "snapshot_ts": ts})
    return rows


def _write_classic_slate(folder: str, rows: list, base: dict, snap_entry: dict) -> None:
    """Inputs: archive folder, _classic_rows() output, manifest base fields and
    this run's snapshot log entry. Writes salaries_prelock.csv + manifest.json
    and appends the rows to salary_history.parquet under the folder's name."""
    os.makedirs(folder, exist_ok=True)
    pd.DataFrame(rows).drop_duplicates(subset=["name", "team"]).to_csv(
        os.path.join(folder, "salaries_prelock.csv"), index=False)
    _write_manifest(folder, base, snap_entry)
    _append_history([{"year": base["year"], "week": base["week"], "slate": os.path.basename(folder),
                      **x, "cpt_salary": None} for x in rows])


def _week_teams(week: int) -> set:
    """Output: every team with a REG game in `week` (internal abbreviations)."""
    sched = pd.read_csv(SCHEDULE)
    wk = sched[(sched["week"] == week) & (sched["game_type"] == "REG")]
    return set(wk["away_team"]) | set(wk["home_team"])


def snapshot_main(week: int, year: int, backfill: bool = False) -> int:
    """Snapshot the classic Main Slate. Output: 1 if written, else 0."""
    folder = os.path.join(ARCHIVE, str(year), f"week_{week:02d}", "main_slate")
    start = lock_ts(week, year, SCHEDULE)
    if _locked_skip("Main Slate", folder, start, backfill):
        return 0
    # Sticky per-week pin (see dk_scraper.resolve_main_slate_draft_group_id),
    # NOT an unpinned get_dk_salaries() -- that falls back to DK's raw live
    # "most open contests" default, which silently flips to a small leftover
    # slate once the real main slate's contests lock (confirmed live
    # 2026-09-14: it briefly pointed at a 2-team Monday-night slate instead
    # of the real 700+-player week-1 main slate). The pinned draft group's
    # draftables data stays fetchable long after it drops out of the lobby.
    dg = resolve_main_slate_draft_group_id(year, week)
    dk = get_dk_salaries(draft_group_id=dg)
    if not dk.get("is_live"):
        print("  Main Slate: DK salary feed not live -- skipped")
        return 0
    ts = datetime.now(timezone.utc).isoformat()
    rows = _classic_rows(dk, sorted(_week_teams(week)), ts)
    if not rows:
        print("  Main Slate: no priced players for this week's teams -- skipped")
        return 0
    late = start is not None and time.time() >= start
    _write_classic_slate(folder, rows, {
        "year": year, "week": week, "slate_format": "classic",
        "dk_draft_group_id": dk.get("draft_group_id"),
    }, {"ts": ts, "n_players": len(rows), "late_snapshot": late})
    tag = " (LATE / post-lock backfill)" if late else ""
    print(f"  Main Slate: {len(rows)} priced players -> {os.path.relpath(folder, BASE)}{tag}")
    return 1


def snapshot_small_slates(week: int, year: int, backfill: bool = False) -> int:
    """Snapshot every smaller Classic slate of the week (Thanksgiving,
    Afternoon, Early Only...), each into its own classic_<name>/ folder
    (e.g. classic_thursday_friday/).
    The slate list is the Classic optimizer's own (dk_classic_slates), found
    automatically. Output: number of slates written."""
    main_dg = resolve_main_slate_draft_group_id(year, week)
    slates = dk_classic_slates.list_for_week(year, week, get_dk_slates().get("slates", []), main_dg)
    if not slates:
        print("  No smaller Classic slates found for this week")
    week_teams = _week_teams(week)
    n_done = 0
    for s in slates:
        dg = s["draft_group_id"]
        label = s["label"].replace(" (locked)", "")
        folder = os.path.join(ARCHIVE, str(year), f"week_{week:02d}",
                              dk_classic_slates.folder_name(year, week, dg))
        try:  # DK's slate start times are Eastern
            start = pd.Timestamp((s.get("start_est") or "")[:19]).tz_localize("America/New_York").timestamp()
        except (ValueError, TypeError):
            start = None
        if _locked_skip(label, folder, start, backfill):
            continue
        dk = dk_classic_slates.slate_salaries(year, week, dg)
        teams = set(dk.get("main_slate_teams") or ())
        if not dk.get("is_live") or not teams:
            print(f"  {label}: DK isn't returning prices -- skipped")
            continue
        n_games = s.get("game_count")
        if not teams <= week_teams or (n_games and len(teams) != 2 * n_games):
            # DK reuses old draft group ids and still answers 200 OK
            print(f"  {label}: DK's player pool doesn't match this slate ({len(teams)} teams) -- skipped")
            continue
        ts = datetime.now(timezone.utc).isoformat()
        rows = _classic_rows(dk, sorted(teams), ts)
        if not rows:
            print(f"  {label}: no priced players -- skipped")
            continue
        late = start is not None and time.time() >= start
        _write_classic_slate(folder, rows, {
            "year": year, "week": week, "slate_format": "classic", "dk_draft_group_id": dg,
            "classic_slate": label, "start_est": s.get("start_est"), "teams": sorted(teams),
        }, {"ts": ts, "n_players": len(rows), "late_snapshot": late})
        tag = " (LATE / post-lock backfill)" if late else ""
        print(f"  {label}: {len(rows)} players -> {os.path.relpath(folder, BASE)}{tag}")
        n_done += 1
    return n_done


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--week", type=int, required=True)
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--game", help="limit to one showdown game, e.g. SF_LA")
    ap.add_argument("--main", action="store_true",
                    help="no longer needed (Classic slates are automatic); with --game, adds the Main Slate")
    ap.add_argument("--no-classic", action="store_true", help="skip the main and smaller Classic slates")
    ap.add_argument("--no-showdown", action="store_true", help="skip showdown slates")
    ap.add_argument("--backfill", action="store_true",
                    help="also recover missed slates: showdowns gone from the lobby (via the draft "
                         "group id in manifest.json) and locked Classic slates with no saved "
                         "snapshot (flagged late_snapshot)")
    args = ap.parse_args()

    print(f"Snapshotting week {args.week} ({datetime.now():%Y-%m-%d %H:%M})")
    # Before any DK call, so a DK outage still leaves somewhere to put the files.
    made = create_etr_folders(args.week)
    print(f"ETR folders (data/etr/week {args.week}): "
          f"{'created ' + ', '.join(made) if made else 'already there'}")
    if not args.no_showdown:
        n = snapshot_showdown(args.week, args.year, args.game, args.backfill)
        print(f"Showdown: {n} slate(s) snapshotted")
    classic = not args.no_classic and not args.game
    if classic or args.main:
        snapshot_main(args.week, args.year, args.backfill)
    if classic:
        n = snapshot_small_slates(args.week, args.year, args.backfill)
        print(f"Smaller Classic: {n} slate(s) snapshotted")
    print("Done. After the contests settle, drop each 'Export Full Standings' CSV into the "
          "matching slate folder (name_price_xmax.csv) and run build_ownership_dataset.py.")


if __name__ == "__main__":
    main()
