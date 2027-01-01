# DK contest watch + standings importer (2026-12-14)

**Problem.** DK serves a contest's "Export Full Standings" CSV only for about 10 days after it settles (help article via a third-party mirror, not confirmed on DK's own page), and the lobby forgets a contest when it fills or locks. The pros' money is in the big tournaments, so we keep a durable list of those contests and file each download automatically. Nothing here logs in to DK or clicks Export: that click stays manual (DK's terms, as summarized by third parties, bar automated tools, and the export sits behind the account that holds the money).

**Pieces**
| File | Job |
|---|---|
| [src/scrapers/contest_watch.py](../../src/scrapers/contest_watch.py) | `is_watched()` rules, the watchlist store, `file_lock` / `atomic_write_json` / `load_json_lenient` |
| [scripts/dfs_ownership/watch_contests.py](../../scripts/dfs_ownership/watch_contests.py) | `snapshot` (pull lobby now), `seed` (back-fill from the ledger + payouts.json), `list` |
| [scripts/dfs_ownership/export_worklist.py](../../scripts/dfs_ownership/export_worklist.py) | builds `data/postmortem/export_worklist.html`: links, days left, grouped by week and slate |
| [scripts/dfs_ownership/import_downloads.py](../../scripts/dfs_ownership/import_downloads.py) | files `contest-standings-<id>.zip` from Downloads |
| [scripts/dfs_ownership/contest_filing.py](../../scripts/dfs_ownership/contest_filing.py) | week/slate/stem logic shared by the two scripts above |

**What is watched** (edit the constants in `contest_watch.py`): entry fee $0.50-$1,500; Luxury Box / Thunderdome / Game Changer at any fee; King of the Desert, Pocket Cup, Fantasy Championship, Ultimate Main Event qualifiers and finals (matched by text, the "#97" changes every time). Out: cash games, small leagues, satellites/tickets, Best Ball, Snake, Tiers, Single Stat, Madden, In-Game, Pick6, Battle Royale.

**The watchlist** (`data/contest_watch/watchlist.json`, untracked) grows on every lobby pull: `dk_scraper._refresh_lobby` calls `contest_watch.record_lobby`. Lobby rows now carry the real `start_ms` and `game_type`; older ledger rows only had a day label, so their start is derived and flagged `start_approx` (can be a day off).

**Filing rules.** Week from the contest's start time. Slate: showdown folder from "(A @ H)", else the folder whose `manifest.json` holds the draft group (main_slate, classic_*), else the classic registry's folder, else `classic_dg<id>`. File name `<slug>_<price>_<N>max.csv`. A file already on disk with the same price/max-entries tail AND the same field size counts as the same contest (hand-named files like `millionaire_4444_19max` match DK's "MEGA Millionaire"). A different contest with the same stem gets a prize tag (`powersweep200_150_3max`), then the last 4 digits of the id. Payout tables go to that slate's payouts.json; a contest with only seat/ticket prizes imports the CSV with no table (the leaderboard counts money only with one).

**Contest ledger fix.** `data/dk_contest_ledger.json` kept 1 day instead of 28: two processes wrote the same `.tmp` name, the file gained trailing bytes, `json.load` failed, the loader returned `{}`, and the next write replaced everything. Now: locked read-merge-write, unique temp names, and a lenient loader that keeps the first complete document.

**Routine (Monday morning after final scoring):** `export_worklist.py` -> open the page -> export the contests you want -> `import_downloads.py --archive-zips`. `--min-prize` / `--min-fee` shrink a 1,000-row list to the contests that matter. Tests: `tests/test_contest_watch.py`.

## Daily command (2026-12-15)

`scripts/dfs_ownership/contest_watch_daily.py` runs the routine (RUNBOOK D4/D5): no flag = pull the lobby, seed, and
rebuild the shortlist page for every week inside the window; `--import` = file the Downloads zips first
(`--archive-zips` moves them), then rebuild. A locked page (open in Word) is written as a time-stamped copy.

`--dedupe --open` (RUNBOOK D5) checks Downloads against the shortlist before the import (D6) and writes
`data/postmortem/download_check.html`; `--skip <id>` is remembered in `data/contest_watch/skipped.json`.

## Export shortlist (2026-12-14)

`export_worklist.py` lists only Cam's shortlist by default; `--all` shows everything the watchlist holds.
The rules are `contest_watch.is_wanted` (constants `WANTED_NAMES`, `WANTED_ANY_PRIZE`, `UNWANTED_NAMES`,
`WANTED_PRIZE_FLOOR` = $20K, `SATELLITE_MAX_FEE` = $15). Matching is by *brand* (`contest_brand`: the name
without prize, size tags, "NFL" and "Showdown"), so one entry covers every size and slate of a contest family,
Showdown copies included. Qualifiers (King of the Desert, Pocket Cup) skip the prize floor. To add or drop a
contest family, edit those tuples and rerun the page.
