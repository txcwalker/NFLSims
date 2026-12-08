"""Rule-based injury designation from DraftKings' RotoWire news blurbs.

Entry point: classify_player(dk_status, blurbs, now=None) -> dict
Companion scraper: src/scrapers/dk_injury_report.py (fetches the blurbs).
Design notes: docs/injury_report/README.md

Pure functions only -- no network, no file I/O -- so every rule is unit-tested
against real blurb text (tests/test_dk_injury_classifier.py).

Cam's four labels (plus an honest "Needs review" bucket for blurbs we cannot
parse -- we never guess a direction without evidence):

    OUT    ruled out / DK tag OUT or IR
    IN     full participant / expected to play
    Q_IN   questionable, leaning toward playing (limited participant)
    Q_OUT  questionable, leaning toward sitting (did not practice, doubtful)
    REVIEW no usable evidence -- a human looks at the blurbs

Rules (Cam, 2026-11-05):
  * Key off the MOST RECENT blurb.
  * "Ruled out" is OUT. "Full participant" means he plays (IN).
  * DNP leans out but is still questionable; limited leans in but is still
    questionable.
  * If DK has a player on IR, so do we (DK tag IR / OUT always wins).
  * The official team injury reports remain the source of truth; this is a
    research starting point, so every row carries its evidence.

Only each blurb's HEADLINE ("summary") is classified. The longer "detail"
(RotoWire's analysis) routinely mentions OTHER states -- e.g. the headline
"ruled out" has analysis text saying "listed as a non-participant on five
straight reports" -- so classifying it would produce wrong answers.
"""

import re
from datetime import datetime, timedelta, timezone
from typing import Any, Dict, List, Optional, Tuple

try:  # Windows needs the tzdata wheel for ZoneInfo; fall back to a fixed EST offset.
    from zoneinfo import ZoneInfo
    _ET = ZoneInfo("America/New_York")
except Exception:  # pragma: no cover - environment dependent
    _ET = timezone(timedelta(hours=-5))

# ---- designations --------------------------------------------------------------
OUT, IN, Q_IN, Q_OUT, REVIEW = "OUT", "IN", "Q_IN", "Q_OUT", "REVIEW"
LABELS = {
    OUT: "Out",
    IN: "In",
    Q_IN: "Questionable - trending In",
    Q_OUT: "Questionable - trending Out",
    REVIEW: "Needs review",
}

# ---- per-blurb states ----------------------------------------------------------
S_OUT, S_DOUBTFUL, S_DNP, S_LIMITED, S_FULL, S_PLAY, S_QUESTIONABLE = (
    "OUT", "DOUBTFUL", "DNP", "LIMITED", "FULL", "PLAY", "QUESTIONABLE",
)
# Lower index wins a tie when two patterns start at the same character.
_SEVERITY = [S_OUT, S_DOUBTFUL, S_DNP, S_LIMITED, S_FULL, S_PLAY, S_QUESTIONABLE]

_STATE_PATTERNS: List[Tuple[str, re.Pattern]] = [
    (S_OUT, re.compile(
        r"\bruled out\b|\bdeclared out\b|\bwill not play\b|\bwon'?t play\b|\bwill miss\b"
        r"|\bplaced on (?:injured reserve|ir)\b|\bwill be inactive\b|\blisted as out\b"
        r"|\bis inactive\b|\binactive for\b"
        r"|\bout for (?:sunday|monday|thursday|saturday|the)\b|\bout for the season\b")),
    (S_DOUBTFUL, re.compile(
        r"\bdoubtful\b|\bunlikely to play\b|\bnot expected to play\b|\bexpected to (?:sit|miss)\b"
        r"|\b(?:isn|aren|wasn)'?t expected to play\b|\bdoesn'?t appear likely to play\b")),
    (S_DNP, re.compile(
        r"\bdid not practice\b|\bdidn'?t practice\b|\bnon-?participa\w*|\bdid not participate\b"
        r"|\bdidn'?t participate\b|\bsat out\b|\bsidelined\b|\babsent from practice\b|\bnot practicing\b"
        r"|\bdnp\b|\bwasn'?t spotted\b|\bnot spotted\b|\bwasn'?t present\b|\bnot present\b"
        r"|\bwon'?t (?:practice|participate)\b|\bwill not (?:practice|participate)\b"
        r"|\bnot expected to practice\b|\bisn'?t expected to practice\b"
        r"|\bmissed (?:wednesday|thursday|friday)'?s? practice\b")),
    (S_LIMITED, re.compile(r"\blimited\b|\bnon-contact jersey\b")),
    (S_FULL, re.compile(
        r"\bfull participant\b|\bfull practice\b|\bpracticed fully\b|\bfull-go\b"
        r"|\bfully participated\b|\bparticipated fully\b|\bfull participation\b")),
    (S_PLAY, re.compile(
        r"\bexpected to play\b|\bwill play\b|\bis active\b|\bcleared to play\b|\bgood to go\b"
        r"|\bwill suit up\b|\bno injury designation\b|\boff the injury report\b"
        r"|\bremoved from the injury report\b|\bactive for\b|\bdoes not have any injury designation\b"
        r"|\bshould be\W{0,3}available\b|\bexpected to be available\b")),
    (S_QUESTIONABLE, re.compile(r"\bquestionable\b|\bgame-?time decision\b")),
]

_PRACTICE_STATES = {S_DNP, S_LIMITED, S_FULL}
_DAYS = ("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")
_DAY_RE = re.compile(r"\b(" + "|".join(_DAYS) + r")(?:'s)?\s+(?:practice|estimated|injury report|session)")
_INJURY_RE = re.compile(r"\(([A-Za-z][A-Za-z /-]{2,30})\)")
# Parentheticals in blurbs that are not injuries ("Lloyd (on two targets)", "(coach's decision)").
_NOT_INJURY_RE = re.compile(r"target|carr|snap|yard|touch|rush|catch|pass|play|decision|\bon\b|\bto\b", re.I)

STALE_DAYS = 4          # newest blurb older than this => low confidence
CHAIN_WINDOW_DAYS = 4   # practice-state chain only spans this far back from the newest blurb
OUT_LOOKBACK_DAYS = 14  # "last ruled out" lookback


def parse_blurb_date(raw: str) -> Optional[datetime]:
    """Input: DK/RotoWire timestamp such as '2026-11-05T16:27:18.0000000Z'.
    Output: timezone-aware UTC datetime, or None if unparseable (Python's
    fromisoformat chokes on 7-digit fractions, so they are stripped first)."""
    if not raw:
        return None
    try:
        cleaned = re.sub(r"\.\d+", "", raw.strip()).replace("Z", "+00:00")
        dt = datetime.fromisoformat(cleaned)
        return dt if dt.tzinfo else dt.replace(tzinfo=timezone.utc)
    except ValueError:
        return None


def classify_headline(headline: str) -> Optional[str]:
    """Input: one blurb headline. Output: a per-blurb state (S_*) or None.

    The pattern that STARTS earliest in the sentence wins, because headlines
    state the current fact first and history second ("full participant after
    being limited Wednesday" is FULL; "limited ... after sitting out" is
    LIMITED). Ties go to the more severe state."""
    text = (headline or "").lower()
    best: Optional[Tuple[int, int, str]] = None
    for state, pat in _STATE_PATTERNS:
        m = pat.search(text)
        if not m:
            continue
        key = (m.start(), _SEVERITY.index(state), state)
        if best is None or key[:2] < best[:2]:
            best = key
    return best[2] if best else None


def _practice_day(headline: str, when: Optional[datetime]) -> str:
    """Three-letter weekday of the practice a blurb describes: the day the
    headline names ("Thursday's practice") else the weekday it was posted (ET)."""
    m = _DAY_RE.search((headline or "").lower())
    if m:
        return m.group(1)[:3].title()
    if when is not None:
        return when.astimezone(_ET).strftime("%a")
    return "?"


def _fmt_date(when: Optional[datetime]) -> str:
    return when.astimezone(_ET).strftime("%b %d").replace(" 0", " ") if when else "?"


def _injury_type(headlines: List[str]) -> Optional[str]:
    """First '(hamstring)'-style parenthetical found, newest headline first."""
    for h in headlines:
        m = _INJURY_RE.search(h or "")
        if m and not _NOT_INJURY_RE.search(m.group(1)):
            return m.group(1).strip().capitalize()
    return None


def _annotate(blurbs: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Adds parsed date + state to each blurb dict and sorts newest first."""
    out = []
    for b in blurbs or []:
        when = parse_blurb_date(b.get("date", ""))
        out.append({**b, "_when": when, "state": classify_headline(b.get("summary", ""))})
    out.sort(key=lambda b: b["_when"] or datetime.min.replace(tzinfo=timezone.utc), reverse=True)
    return out


def _practice_chain(blurbs: List[Dict[str, Any]], anchor: datetime) -> List[Tuple[str, str]]:
    """Oldest-to-newest [(day, state)] of practice-state blurbs within
    CHAIN_WINDOW_DAYS of `anchor` (the newest classified blurb)."""
    chain = []
    for b in blurbs:
        if b["state"] in _PRACTICE_STATES and b["_when"] and anchor - b["_when"] <= timedelta(days=CHAIN_WINDOW_DAYS):
            chain.append((_practice_day(b.get("summary", ""), b["_when"]), b["state"], b["_when"]))
    chain.sort(key=lambda t: t[2])
    # Same day + same state reported twice (e.g. a headline and a follow-up) -> keep one.
    dedup: List[Tuple[str, str]] = []
    for day, state, _ in chain:
        if not dedup or dedup[-1] != (day, state):
            dedup.append((day, state))
    return dedup


_STATE_WORD = {S_DNP: "DNP", S_LIMITED: "Limited", S_FULL: "Full"}


def _window_start(game_start: Optional[datetime]) -> Optional[datetime]:
    """Input: the player's game kickoff (UTC). Output: Monday 00:00 ET of that game's
    week (a Monday-night game uses the Monday a week earlier), as UTC; None if no kickoff.

    Why: a blurb like "ruled out for Sunday's game" or "is inactive for Sunday's
    game" is about the PREVIOUS game, and must not decide this week's call
    (found live 2026-11-05: Q-tagged players showing Out from last Sunday's
    news). Monday keeps the Monday-night "won't practice Wednesday" reports."""
    if game_start is None:
        return None
    d = game_start.astimezone(_ET).date()
    monday = d - timedelta(days=d.weekday())
    if d.weekday() == 0:
        monday -= timedelta(days=7)
    return datetime(monday.year, monday.month, monday.day, tzinfo=_ET).astimezone(timezone.utc)


def classify_player(
    dk_status: Optional[str],
    blurbs: List[Dict[str, Any]],
    now: Optional[datetime] = None,
    game_start: Optional[datetime] = None,
) -> Dict[str, Any]:
    """Inputs
        dk_status:  DraftKings tag -- 'Q', 'D', 'OUT', 'IR' (None / 'None' = untagged).
        blurbs:     [{date, summary, detail}, ...] as scraped (any order).
        now:        override for tests; default utcnow.
        game_start: kickoff of the player's game (UTC). When given, only blurbs
                    from that game's week count as evidence (see _window_start);
                    older ones still feed the "last ruled out" context.
    Output (dict)
        designation  OUT | IN | Q_IN | Q_OUT | REVIEW
        label        human label for the designation
        low_confidence  bool;  flags  [why-it-is-low-confidence strings]
        summary      one-line story of the recent blurbs
        evidence     {date, headline, state} of the blurb the call keyed off
    Purpose: turn the tag + newest blurbs into Cam's four-way call with its
    evidence attached, so a human can audit any row in seconds."""
    now = now or datetime.now(timezone.utc)
    status = (dk_status or "").strip().upper()
    if status == "NONE":
        status = ""
    all_blurbs = _annotate(blurbs)
    cutoff = _window_start(game_start)
    annotated = [b for b in all_blurbs if cutoff is None or (b["_when"] is not None and b["_when"] >= cutoff)]
    flags: List[str] = []

    # --- which blurb do we key off? the newest CLASSIFIED one (newest overall if it parses)
    newest_overall = annotated[0] if annotated else None
    key = next((b for b in annotated if b["state"]), None)
    if key is not None and newest_overall is not None and key is not newest_overall:
        # The very newest blurb didn't parse; only fall back to an older one if it is recent.
        if newest_overall["_when"] and key["_when"] and newest_overall["_when"] - key["_when"] <= timedelta(days=3):
            flags.append("newest blurb not classified; used the previous one")
        else:
            key = None
    state = key["state"] if key else None

    # --- base designation from the keyed blurb
    designation = REVIEW
    if state == S_OUT:
        designation = OUT
    elif state in (S_DOUBTFUL, S_DNP):
        designation = Q_OUT
    elif state == S_LIMITED:
        designation = Q_IN
    elif state in (S_FULL, S_PLAY):
        designation = IN
    elif state == S_QUESTIONABLE:
        # Bare "listed as questionable" -- infer direction from the latest practice state.
        chain = _practice_chain(annotated, key["_when"]) if key and key["_when"] else []
        last = chain[-1][1] if chain else None
        designation = {S_LIMITED: Q_IN, S_FULL: Q_IN, S_DNP: Q_OUT}.get(last, REVIEW)

    # --- DK's own tag has the last word on Out / IR
    tag_reason = None
    if status in ("IR", "OUT"):
        tag_reason = "IR" if status == "IR" else "DK tag OUT"
        if designation in (IN, Q_IN) and key is not None:
            flags.append(f"DK tag {status} but newest blurb ({_fmt_date(key['_when'])}) reads '{state.lower()}' -- check the official report")
        designation = OUT
    elif status == "D" and designation in (IN, Q_IN):
        flags.append("DK tag Doubtful but newest blurb reads positive")
    elif status in ("Q", "D") and designation == OUT and key is not None:
        flags.append(f"DK tag still {status} but newest blurb says ruled out ({_fmt_date(key['_when'])}) -- DK may lag")

    # --- confidence flags
    if status in ("Q", "D"):
        if not all_blurbs:
            flags.append("no news blurbs found")
        elif not annotated:
            flags.append(f"latest blurb ({_fmt_date(all_blurbs[0]['_when'])}) is from before this game week")
        elif designation == REVIEW:
            flags.append("blurbs did not match any known phrase")
    if (status in ("Q", "D") and newest_overall is not None and newest_overall["_when"]
            and now - newest_overall["_when"] > timedelta(days=STALE_DAYS)):
        days = (now - newest_overall["_when"]).days
        flags.append(f"newest blurb is {days} days old")

    summary = _summarize(annotated, all_blurbs, key, tag_reason)
    evidence = None
    if key is not None:
        evidence = {"date": key.get("date"), "headline": key.get("summary"), "state": key["state"]}
    return {
        "designation": designation,
        "label": LABELS[designation],
        "low_confidence": bool(flags),
        "flags": flags,
        "summary": summary,
        "evidence": evidence,
    }


_STATE_PHRASE = {S_OUT: "Ruled out", S_DOUBTFUL: "Doubtful", S_PLAY: "Expected to play",
                 S_QUESTIONABLE: "Questionable"}


def _summarize(annotated: List[Dict[str, Any]], all_blurbs: List[Dict[str, Any]],
               key: Optional[Dict[str, Any]], tag_reason: Optional[str]) -> str:
    """One line, ASCII only (Windows consoles):
    injury | practice chain | game-status phrase | last ruled out | newest date.
    `annotated` = this game week's blurbs; `all_blurbs` adds older context."""
    parts: List[str] = []
    injury = _injury_type([b.get("summary", "") for b in all_blurbs])
    if injury:
        parts.append(injury)
    if tag_reason == "IR":
        parts.append("on IR (DK)")
    if key is not None and key["_when"]:
        chain = _practice_chain(annotated, key["_when"]) if key["state"] != S_OUT else []
        if chain:
            parts.append(" -> ".join(f"{_STATE_WORD[s]} {d}" for d, s in chain))
        if key["state"] in _STATE_PHRASE:
            parts.append(f"{_STATE_PHRASE[key['state']]} ({_fmt_date(key['_when'])})")
        # An earlier "ruled out" within two weeks is context for a player coming back.
        if key["state"] != S_OUT:
            prior = next((b for b in all_blurbs if b["state"] == S_OUT and b["_when"]
                          and b["_when"] < key["_when"]
                          and key["_when"] - b["_when"] <= timedelta(days=OUT_LOOKBACK_DAYS)), None)
            if prior:
                parts.append(f"last ruled out {_fmt_date(prior['_when'])}")
        parts.append(f"newest {_fmt_date(key['_when'])}")
    elif tag_reason == "DK tag OUT":
        parts.append("DK tag OUT")
    elif all_blurbs and not annotated:
        parts.append(f"nothing this game week (last blurb {_fmt_date(all_blurbs[0]['_when'])})")
    elif not all_blurbs and not tag_reason:
        parts.append("no blurbs")
    return " | ".join(parts)
