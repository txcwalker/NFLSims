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

## Not built yet

* Not wired into `dfs_status_ledger`, `manual_overrides.json` or the roster sheets -- report only.
* Phrase list is tuned on one week of blurbs (Week 9); expect to add phrases. Rows landing in
  `REVIEW` are the to-do list for that.
