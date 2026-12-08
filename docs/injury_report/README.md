# DraftKings injury report

Research aid for slate day: every player DK tags **Q / D / OUT / IR**, with the
newest RotoWire blurbs boiled down to one of Cam's four calls. The official team
injury reports stay the source of truth (teams sometimes keep them vague on
purpose); this is where to start digging.

Code: [src/scrapers/dk_injury_report.py](../../src/scrapers/dk_injury_report.py) (fetch + report),
[src/scrapers/dk_injury_classifier.py](../../src/scrapers/dk_injury_classifier.py) (pure rules).
Tests: [tests/test_dk_injury_classifier.py](../../tests/test_dk_injury_classifier.py)
(uses a real blurb history in `tests/fixtures/dk_robinson_news.json`).
Run: `venv\Scripts\python.exe -m src.scrapers.dk_injury_report` (~2 min, ~65 player pages).
Output: `data/injury_report/dk_injury_report_latest.json` + `history/` (gitignored, regenerable).

## Where the data comes from (found 2026-11-05, no login needed)

| Need | Source |
|---|---|
| Tag (`status` Q/D/OUT/IR) and `newsStatus` (the orange dot) | draftables feed, same call `dk_scraper.py` already makes, per draft group |
| Blurbs | `https://www.draftkings.com/playercard/<playerDkId>?competitionId=..&draftGroupId=..&rosterPositionId=..` -- the page embeds `"news":[{date,summary,detail}]`. `playerDkId` is the draftables field of the same name (NOT `playerId`). |

Same WAF note as `dk_scraper.py`: send no custom headers. These are unofficial
endpoints; if DK changes the page, `extract_news` returns None and the run records
"layout changed" per player instead of silently returning nothing.

## The calls

| Code | Label | When |
|---|---|---|
| `OUT` | Out | DK tag OUT or **IR** (always wins), or newest blurb says ruled out |
| `IN` | In | newest blurb: full participant / expected to play / no designation |
| `Q_IN` | Questionable - trending In | limited participant |
| `Q_OUT` | Questionable - trending Out | did not practice, doubtful, "not expected to play/practice" |
| `REVIEW` | Needs review | no usable evidence (not one of Cam's four -- we do not guess a direction) |

Design decisions worth remembering:

* **Only the blurb headline is classified**, never the analysis text. Analyses routinely
  mention other states ("ruled out" headline, analysis says "non-participant on five straight reports").
* **Earliest phrase in the headline wins** ("full participant after being limited" = FULL).
* **Game-week window.** Only blurbs since Monday 00:00 ET of the player's game week count.
  First live run showed Q-tagged players labelled Out from "ruled out for Sunday's game" -- last
  Sunday's. Older blurbs are still used for "last ruled out <date>" context.
* **IR players are not fetched** (always Out); OUT-tagged players only if DK shows recent news.
* **Flags -> `low_confidence`:** newest blurb unparsed (fell back to the previous), stale (> 4 days),
  from before the game week, no blurbs, DK tag disagrees with the newest blurb (e.g. tag Q but blurb
  says ruled out -- DK may lag; tag OUT but blurb says expected to play).
* Practice-day chain in the summary ("DNP Wed -> Limited Thu") comes from the same parsed headlines.

## The page and API

* Page: Tools > **Injury Report** ([frontend/src/pages/InjuryReport.jsx](../../frontend/src/pages/InjuryReport.jsx)).
  Run button (starts a ~2 min background run, progress bar, page refreshes itself), call-count chips that filter,
  search, Slate / Game filters, Group by game / team / none, click a header to sort, click a row for the blurbs
  and flags, "Only rows to check", "Show IR" (IR rows are in the data but hidden by default).
* API (src/api/app.py -> [src/api/injury_report_job.py](../../src/api/injury_report_job.py)):
  `GET /api/injury_report` -> `{report, run}`; `POST /api/injury_report/refresh` starts a run (a second click
  while running is a no-op). A failed run reports an error and leaves the previous report in place.
* No scheduled run: press the button (suggested: before showdown slates, and Friday for the main slate).

## IR tracking, stale sims and the roster check (2026-11-24)

**What went wrong.** The 14:36 apply updated the ledger and week sheets, then resimmed games inside the API
process. `uvicorn --reload` restarted it mid-run (files under `src/` were being saved). The sync only
resimmed games whose **sheets changed during that run**, so a rerun would never retry: 12 of 16 week 12
games kept simming out players, Drake Maye included. Separately, IR was only a one-week hold, and DK's
"Joshua Palmer" (IR) never matched our "Josh Palmer".

| Piece | What it does |
|---|---|
| [ir_tracker.py](../../scripts/roster_management/ir_tracker.py) | DK tag IR -> season sheet `roster_slot=ir`, `return_week=99`, held **until released**. DK dropping the tag only raises "possible return" (DK shows some IR players untagged). Rows already held past this week are left alone. A manual Game Explorer "active" wins. History: `data/overrides/2026/ir_tracker.json` (tracked). |
| `stale_sims()` in [dk_roster_check.py](../../src/data_pipeline/dk_roster_check.py) | Compares the cached sim **output** with the week sheets: an out player with usage, or a starting QB that differs from the compiled roster. `injury_apply` resims every material, unkicked hit, so an interrupted run is retried by the next one. |
| Roster check (same module) | DK rosters vs ours: starting QB, availability, who is on each team. Non-QB order is ignored. Page panel on Injury Report, `GET /api/roster_check`, or `scripts/roster_management/roster_check.py`. |
| [player_match.py](../../src/data_pipeline/player_match.py) | Explicit nickname table for DK vs sheet spellings. No initial-based fuzzy matching. Add pairs as the check reports them. |
| `data/overrides/2026/qb_starters.csv` | Standing starter ("until further notice"); applied on every week-sheet build, wins over a week-only UI pick on the next rebuild. |

Commands (PowerShell, repo root):

* See the notices: `venv\Scripts\python.exe scripts/roster_management/roster_check.py`
* Who is held: `venv\Scripts\python.exe scripts/roster_management/ir_tracker.py list`
* Bring a player back: `venv\Scripts\python.exe scripts/roster_management/ir_tracker.py release NE "Romeo Doubs"`, then
  `venv\Scripts\python.exe scripts/roster_management/injury_apply.py`

**DK limits.** DK publishes no depth chart. "DK's starter" is the highest Classic salary among QBs not tagged
OUT / IR / Doubtful; a tie is reported as unclear. Salaries lag news, so treat a QB notice as a prompt to
check, not as truth. Teams DK has not posted are listed as unchecked.

## Stale gameday outs, and the IR return watch (2026-11-24, later the same day)

**Stale outs.** A Game Explorer "Inactive" is sticky by design (2026-09-22 request): the latest ledger entry
wins until someone flips it back. A one-game inactive therefore held a player out for every later week. 30
players with no DK tag were still out; checked against nflverse snap counts and weekly roster status, 22 had
played or been active since and were released, and 8 stayed out (healthy scratches in the latest game, or
practice squad). The week 6-11 DFS sims ran without several starters, so grading of those weeks is affected.
The roster check's "we hold out, DK shows no tag" list is the guard: clear it every week.

**Auto-out bug fixed.** Dropping this week's auto "out" also deleted the auto "active" that released last week's,
which made last week's out permanent (`apply_plan` now restores it).

**IR return watch.** [ir_return_watch.py](../../src/data_pipeline/ir_return_watch.py) adds `ir_watch` to every IR
row of the report, shown under the page's **IR** and **IR return watch** chips. Rule tracked: miss at least four
team games (byes do not count); once designated to return, a 21-day practice window opens; activate inside it
or stay on IR for the season. No source found requiring a game appearance after activation.

| State | Evidence |
|---|---|
| Activated | newest headline says activated / reinstated from IR (negated and future wording excluded) |
| Practice window open | "designated for return" / "opened 21-day window", or an IR player practising / getting a game status, or nflverse code switching to `R48` |
| Done for season | season-ending wording |
| Eligible, not designated | 4+ games missed by nflverse weekly rosters, no signal above |
| Not eligible yet | otherwise, with the first eligible week |

The activation deadline shows only when the designation headline itself is still in the news feed. Blurbs are
fetched for IR players only when DK marks their news Recent or Breaking, so an older designation can be missed.
Eligibility is computed from nflverse weekly rosters and can be off by a game around same-week moves. Nothing
here releases a player: use `ir_tracker.py release`.

## Not built yet

* WIRED 2026-11-12 (still manual, not automatic): `scripts/roster_management/injury_ledger_sync.py <week> [--games AWAY@HOME] [--dry-run]`
  writes high-confidence OUT/IR skill players into `dfs_status_ledger.json` (tagged `"auto": "injury_report"`, with an auto
  "active" at week+1 so a one-game OUT never sticks), rebuilds the week sheets, then you compile + resim (it prints the commands).
  Manual Game Explorer toggles always win. Q_OUT / REVIEW are never applied. The Classic and Showdown pools read the same
  week sheets via `src/data_pipeline/week_availability.py`, so a player the sim does not play can no longer be priced.
  AUTOMATIC since 2026-11-12: when the page's Run finishes, `scripts/roster_management/injury_apply.py` runs the sync for the
  current slate week, recompiles touched teams, and resims only games that are unkicked AND whose out-set changed materially
  (a QB, or a skill player with >= 5% target+carry share; either direction, out or ruled back in). Result in
  `data/injury_report/last_apply.json`, shown on the page ("Applied to the sims"). Resim re-rolls the game, which is why bench-level
  changes are skipped. By hand: `python scripts/roster_management/injury_apply.py [--week N] [--no-resim]`.
  Still not wired: `manual_overrides.json` (team-status monitor); no schedule (Run is still a button press).
* Phrase list is tuned on one week of blurbs (Week 9); expect to add phrases. Rows landing in
  `REVIEW` are the to-do list for that.
