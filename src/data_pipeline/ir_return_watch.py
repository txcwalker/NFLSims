"""IR return watch: which players on injured reserve could be back this week.

# Status: live | 2026-11-24

The rule being tracked (verify against the league if it changes): a player on IR
must miss at least four of his team's games (byes do not count). The team may
then "designate him to return", which opens a 21-day practice window; he must be
activated to the 53-man roster inside it or he stays on IR for the season.

Inputs : DK/RotoWire news blurbs for one IR player (newest evidence wins), his
         weekly roster codes from nflverse, and the weeks his team plays.
Outputs: one dict per player (see build_watch) shown on the Injury Report page.
Purpose: research aid only. Nothing here releases a player: IR holds are
         released by hand (scripts/roster_management/ir_tracker.py release).

Pure functions; no network or file I/O (tests/test_ir_return_watch.py).
"""
import re
from datetime import timedelta
from typing import Any, Dict, Iterable, List, Optional, Tuple

from src.scrapers.dk_injury_classifier import parse_blurb_date

MIN_GAMES_MISSED = 4
WINDOW_DAYS = 21
# nflverse weekly-roster code seen on reserve players who were designated to return.
DESIGNATED_CODE = "R48"

ACTIVATED, WINDOW, SEASON, ELIGIBLE, WAITING = "activated", "window", "season", "eligible", "waiting"
LABELS = {ACTIVATED: "Activated", WINDOW: "Practice window open", SEASON: "Done for season",
          ELIGIBLE: "Eligible, not designated", WAITING: "Not eligible yet"}
# states a human should look at this week, most urgent first
WATCH_ORDER = [ACTIVATED, WINDOW, ELIGIBLE, WAITING, SEASON]

_PLACED = re.compile(r"\bplaced\b.{0,60}\b(?:on (?:the )?(?:injured reserve|ir\b|reserve/injured)|on the reserve/injured)")
_ACTIVATED = re.compile(r"\b(?:activated|reinstated)\b.{0,50}?\bfrom (?:the )?(?:injured reserve|ir\b|reserve/injured)")
# "could be reinstated", "not expected to be activated", "plan to have him activated"
_NOT_YET = re.compile(r"\b(?:be|to|not|won'?t|isn'?t)\s+(?:\w+\s+)?(?:activated|reinstated)\b")
_SEASON = re.compile(
    r"season-ending|\bout for the (?:rest of the |remainder of the )?season\b"
    r"|\b(?:miss|sit out) the (?:rest|remainder) of the season\b"
    r"|\bwon'?t (?:be activated|return|play)\b.{0,40}\bthis season\b|\bwon'?t be on track to return\b")
_UNDECIDED = re.compile(r"\b(?:haven'?t|hasn'?t|not)\s+(?:yet\s+)?(?:been\s+)?ruled out\b")
_DESIGNATED = re.compile(r"\bdesignated\b.{0,60}\b(?:for|to) return\b|\b(?:opened|opens|opening)\b.{0,60}\b21-day\b")
# An IR player only practices or gets a game status once his window is open.
_PRACTICING = re.compile(
    r"\bfull participant\b|\bpracticed fully\b|\blimited (?:participant|practice|in)\b|\bwas limited\b"
    r"|\breturned to practice\b|\bdowngraded to out\b|\blisted as (?:questionable|doubtful|out) for\b"
    r"|\bruled out (?:ahead of|for) (?:sunday|monday|thursday|friday|saturday)\b")


def scan_news(blurbs: Iterable[Dict[str, Any]]) -> Dict[str, Any]:
    """Inputs: blurbs [{date, summary}] in any order.
    Output: {signal: ACTIVATED | WINDOW | SEASON | None, signal_blurb, designated_blurb,
    latest_blurb}.
    Purpose: walk newest to oldest and stop at the first headline that settles the
    question. A "placed on IR" headline ends the walk: anything older (a Friday
    "limited") describes him before this IR stint. Only headlines are read (the
    analysis text mentions other states)."""
    ordered = sorted(blurbs or [], key=lambda b: str(b.get("date") or ""), reverse=True)
    signal = signal_blurb = designated = None
    for b in ordered:
        text = (b.get("summary") or "").lower()
        if _PLACED.search(text):
            break
        found = None
        if _ACTIVATED.search(text) and not _NOT_YET.search(text):
            found = ACTIVATED
        elif _SEASON.search(text) and not _UNDECIDED.search(text):
            found = SEASON
        elif _DESIGNATED.search(text):
            found, designated = WINDOW, designated or b
        elif _PRACTICING.search(text):
            found = WINDOW
        if found and signal is None:
            signal, signal_blurb = found, b
    return {"signal": signal, "signal_blurb": signal_blurb, "designated_blurb": designated,
            "latest_blurb": ordered[0] if ordered else None}


def reserve_stint(codes: Iterable[Tuple[int, str, str]]) -> Tuple[Optional[int], Optional[int]]:
    """Inputs: codes [(week, status, status_code)] from nflverse weekly rosters.
    Output: (first week of the current reserve run, first week the run switched to
    DESIGNATED_CODE) -- either may be None. A run that carried the code from its
    first week returns None for the second: that is how a designation made at final
    cuts looks, and it says nothing about when his practice window opens.
    Purpose: how long he has been out, and a second source for a new designation.
    Bye weeks may be missing from the input; they do not break a run."""
    run: List[Tuple[int, str]] = []
    for week, status, code in sorted(codes):
        if status == "RES":
            run.append((int(week), code))
        else:
            run = []
    if not run:
        return None, None
    switched = None
    if run[0][1] != DESIGNATED_CODE:
        switched = next((w for w, c in run if c == DESIGNATED_CODE), None)
    return run[0][0], switched


def eligible_week(stint_start: int, team_weeks: Iterable[int]) -> Optional[int]:
    """Inputs: first week he sat on reserve; the weeks his team plays (byes absent).
    Output: the first game week he may play (after MIN_GAMES_MISSED missed games),
    or None if the regular season runs out first."""
    games = sorted(w for w in team_weeks if w >= stint_start)
    return games[MIN_GAMES_MISSED] if len(games) > MIN_GAMES_MISSED else None


def build_watch(blurbs: Iterable[Dict[str, Any]], codes: Iterable[Tuple[int, str, str]],
                team_weeks: Iterable[int], current_week: int) -> Dict[str, Any]:
    """Inputs: his blurbs, his nflverse weekly codes, his team's game weeks, the
    week being prepared.
    Output: {state, label, rank, since_week, games_missed, eligible_week,
    window_deadline, headline, headline_date}. games_missed / eligible_week are None
    when no weekly-roster data was available.
    Purpose: one verdict per IR player. News outranks the roster feed (the feed lags
    same-day moves); the feed only adds a designation the news no longer shows."""
    team_weeks = sorted(set(team_weeks or []))
    codes = list(codes or [])
    news = scan_news(blurbs)
    start, switched = reserve_stint(codes)
    if start is None and codes:       # on DK's IR before the feed shows it: placed this week
        start = current_week
    missed = eligible = None
    if start is not None and team_weeks:
        missed = sum(1 for w in team_weeks if start <= w < current_week)
        eligible = eligible_week(start, team_weeks)

    state = news["signal"]
    if state is None and switched is not None:
        state = WINDOW
    if state is None:
        state = ELIGIBLE if eligible is not None and current_week >= eligible else WAITING

    deadline = None
    if state == WINDOW and news["designated_blurb"]:
        opened = parse_blurb_date(news["designated_blurb"].get("date", ""))
        if opened:
            deadline = (opened + timedelta(days=WINDOW_DAYS)).date().isoformat()
    shown = news["signal_blurb"] or news["latest_blurb"]
    return {"state": state, "label": LABELS[state], "rank": WATCH_ORDER.index(state),
            "since_week": start, "games_missed": missed, "eligible_week": eligible,
            "window_deadline": deadline,
            "headline": shown.get("summary") if shown else None,
            "headline_date": (shown.get("date") or "")[:10] if shown else None}
