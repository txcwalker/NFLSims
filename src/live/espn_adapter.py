# src/live/espn_adapter.py
# ESPN Scoreboard and Play-by-Play Scraper and Parser for 4th Down Bot.
# References: docs/database_guide.md, R/live/espn_adapter.R
# ------------------------------------------------------------------------------

import logging
import re
from typing import Dict, Any, List, Tuple, Optional

logger = logging.getLogger("4thDownBot.EspnAdapter")


def parse_possession_text(text: str, default_team: Optional[str] = None) -> Tuple[Optional[str], Optional[int]]:
    """
    Parses ESPN possession text (e.g. 'KC 45', '50', 'MID 50', 'MIDFIELD') to extract
    the possession team abbreviation and the yardline location.
    """
    if not text:
        return None, None
        
    text = text.strip()
    parts = text.split()
    
    if len(parts) >= 2:
        # Check for midfield variants like "MID 50" or "MIDFIELD 50"
        if parts[0].upper() in ("MID", "MIDFIELD"):
            digits = "".join(c for c in parts[1] if c.isdigit())
            yard = int(digits) if digits else 50
            return default_team, yard
            
        # Standard format: KC 45
        team = parts[0].upper()
        digits = "".join(c for c in parts[1] if c.isdigit())
        yard = int(digits) if digits else None
        return team, yard
        
    elif len(parts) == 1:
        val = parts[0].upper()
        if val.isdigit():
            # e.g., '50'
            return default_team, int(val)
        elif val in ("50", "MIDFIELD", "MID"):
            return default_team, 50
        else:
            # Single team string (e.g., 'KC')
            return val, None
            
    return None, None


def compute_yardline_100(posteam: Optional[str], poss_team: Optional[str], poss_yard: Optional[int]) -> Optional[int]:
    """
    Translates field spot (KC 45) to yards from opponent endzone (yardline_100).
    """
    if poss_yard is None:
        return None
        
    if not posteam or not poss_team:
        # Fallback to assuming it's opponent yardline
        return poss_yard
        
    if posteam.upper() == poss_team.upper():
        # Marked on our side of the field -> we are 100 - yard yards away from opponent endzone
        return 100 - poss_yard
    else:
        # Marked on defteam's side -> we are yard yards away
        return poss_yard


def get_game_seconds_remaining(period: int, clock_display: str) -> int:
    """
    Converts quarter clock (MM:SS) and quarter number to total game seconds remaining.
    """
    if not clock_display or ":" not in clock_display:
        return 0
        
    try:
        parts = clock_display.split(":")
        mm = int(parts[0])
        ss = int(parts[1])
        qtr_seconds = mm * 60 + ss
        
        if period <= 4:
            return (4 - period) * 900 + qtr_seconds
        else:
            return qtr_seconds
    except Exception as e:
        logger.warning(f"Error parsing clock {clock_display} for period {period}: {e}")
        return 0


def infer_down_from_text(text: str) -> Optional[int]:
    """
    Fallback parser to extract down number from text description when missing in metadata.
    """
    if not text:
        return None
    text = text.lower()
    if "1st" in text or "first down" in text:
        return 1
    if "2nd" in text or "second down" in text:
        return 2
    if "3rd" in text or "third down" in text:
        return 3
    if "4th" in text or "fourth down" in text:
        return 4
    return None


def infer_called_action(play_type: str) -> Optional[str]:
    """
    Infers the actual called action on the 4th down play.
    """
    pt = play_type.lower()
    if "punt" in pt:
        return "punt"
    if "field_goal" in pt or "field goal" in pt or "kick" in pt:
        return "fg"
    # "rush": ESPN types a designed run as "Rush"/"Rushing Touchdown", which contains none of the
    # other words ("run" is not a substring of "rush"), so every rushing go-for-it used to come back
    # None (found 2026-11-09 via the season-wide 4th-down index: ~150 rushes ungraded).
    if any(action in pt for action in ("run", "rush", "pass", "kneel", "spike", "sack", "scramble")):
        return "go"
    return None


def fix_posteam_for_fg(posteam: str, home_abbr: str, away_abbr: str, play_type_text: str) -> str:
    """
    Corrects a known ESPN data quirk: on FIELD GOAL plays specifically,
    the play-level `team` field reports the DEFENSE, not the kicking team.

    Confirmed empirically 2026-08-22 by cross-referencing real kickers against
    the `off` field this pipeline was producing -- e.g. Jake Bates (Lions
    kicker) and Evan McPherson (Bengals kicker) both showed up with `off` set
    to the OPPONENT's abbreviation on their own field goal attempts. Left
    uncorrected, this flips which side of compute_yardline_100's branch runs,
    turning a real ~20-56 yard field goal into an "impossible" ~79-102 yard
    kick distance -- which silently makes evaluate_fourth_down() suppress FG
    as a candidate on essentially every real 4th down (verified: 354/354 in a
    354-play, 21-game sample had fg_suppressed=True). Punts and run/pass plays
    were checked against the same games and are NOT affected -- this flip is
    FG-specific. Applied AFTER normal posteam resolution, so it doesn't need
    to touch (or trust) any of the raw text-parsing that fed into it.
    """
    if infer_called_action(play_type_text) == "fg":
        if posteam == home_abbr:
            return away_abbr
        if posteam == away_abbr:
            return home_abbr
    return posteam


def resolve_posteam_id(start: Dict[str, Any], team_id_map: Optional[Dict[str, str]]) -> Optional[str]:
    """
    Resolves the offense's abbreviation from `start.team.id` via a numeric
    ESPN team-id -> abbreviation map (see `build_team_id_map`), when the
    play-level `team.abbreviation` field is absent.

    Why this matters: administrative "no-snap" play entries (Timeout,
    Field Goal Good, Extra Point Good, penalty-enforcement markers, etc.)
    have no top-level `team` field, so callers used to fall back to
    guessing possession from `start.possessionText`/`downDistanceText`
    (e.g. "TB 1", "4th & Goal at TB 2"). That text names whichever team's
    END ZONE the ball is near -- standard football field-position notation
    -- which is the DEFENSE whenever the offense is driving deep into
    enemy territory. Confirmed empirically 2026-09-16 (CIN @ TB,
    game 401872925, play 4018729252075/4018729252087): both a mid-drive
    timeout and the ensuing chip-shot field goal read "TB" from that text
    while CIN held the ball the entire time, which flipped `posteam` to
    the DEFENSE for one play and produced a false possession change (and,
    for the 4th-down bot, an extra/duplicate 4th-down entry) seconds
    apart with the actual down never resetting. `start.team.id` is
    present on both entries and correctly identifies CIN throughout --
    use it as the fallback signal instead of the field-position guess.
    """
    if not team_id_map:
        return None
    start_team = start.get("team")
    if not isinstance(start_team, dict):
        return None
    team_id = start_team.get("id")
    if team_id is None:
        return None
    return team_id_map.get(str(team_id))


def build_team_id_map(header_competitors: List[Dict[str, Any]]) -> Dict[str, str]:
    """{ESPN numeric team id (as str): abbreviation}, from the summary
    payload's header.competitions[0].competitors list (each entry has
    `id`/`team.id` and `team.abbreviation`). Empty dict on malformed input."""
    id_map: Dict[str, str] = {}
    for c in header_competitors or []:
        team_id = c.get("id") or (c.get("team") or {}).get("id")
        abbr = (c.get("team") or {}).get("abbreviation")
        if team_id is not None and abbr:
            id_map[str(team_id)] = abbr.upper()
    return id_map


# --- Game context the 4th-down engine needs but ESPN never hands over directly ---------
# Verified 2026-11-07 against a real completed game (CHI @ CIN, 2025 wk 9; see
# docs/audit/fourth_down_audit/README.md):
#   * Every play's homeScore/awayScore is the score AFTER that play. A "Field Goal Good"
#     entry already includes its own +3, so using the entry's own score hands the engine the
#     post-kick margin. The correct pre-snap score is the previous entry's score.
#   * There is no timeouts-remaining field. Team timeouts show up as separate plays whose
#     text reads "Timeout #N by CIN at 01:47." ("Official Timeout" = TV/injury, not charged).
#     Remaining = 3 per half (2 per overtime period) minus the number that team has called.
#   * Nothing says who receives the second-half kickoff; it is the team that kicked off the game.
_TIMEOUT_RE = re.compile(r"Timeout #(\d+) by ([A-Za-z]{2,4})\b", re.I)
# ESPN spells some teams differently in play TEXT than in the game header (e.g. text says
# "Timeout #1 by HST" for a game whose header calls the team HOU). Map every variant to one key.
_ABBR_ALIASES = {"HST": "HOU", "BLT": "BAL", "CLV": "CLE", "ARZ": "ARI", "JAC": "JAX", "WAS": "WSH", "LA": "LAR", "LVR": "LV"}


def _canon_abbr(abbr: str) -> str:
    """Upper-cased team abbreviation with ESPN's text-vs-header variants folded together."""
    a = (abbr or "").upper()
    return _ABBR_ALIASES.get(a, a)
_KICKOFF_FROM_RE = re.compile(r"kicks\b.*?\bfrom\s+([A-Za-z]{2,4})\s+\d+", re.I)


def _period_of(p: Dict[str, Any]) -> int:
    """Quarter number (1-4, 5+ = overtime) of an ESPN play dict; 1 if absent."""
    period_obj = p.get("period")
    if isinstance(period_obj, dict):
        return int(period_obj.get("number") or 1)
    if period_obj is not None:
        return int(period_obj)
    return 1


def _half_key(period: int):
    """Timeouts reset each half and each overtime period."""
    if period <= 2:
        return 1
    if period <= 4:
        return 2
    return ("ot", period)


def _sort_plays_chronologically(plays: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Orders plays by ESPN's sequenceNumber when EVERY play has a numeric one; otherwise leaves
    the given order alone (the drive-by-drive feed is already chronological)."""
    try:
        keyed = [(int(p["sequenceNumber"]), i, p) for i, p in enumerate(plays)]
    except (KeyError, TypeError, ValueError):
        return list(plays)
    keyed.sort(key=lambda t: (t[0], t[1]))
    return [p for _, _, p in keyed]


def annotate_game_context(plays: List[Dict[str, Any]], home_abbr: str, away_abbr: str) -> List[Dict[str, Any]]:
    """
    Inputs : plays (ESPN play dicts, chronological), home/away abbreviations (str).
    Outputs: list aligned with `plays`; each entry is the game context IMMEDIATELY BEFORE that
             entry happened: home_score, away_score (int), timeouts_used_home / _away (int, within
             that entry's half or OT period), opening_kicker (str|None, who kicked off the game).
    Purpose: lets the parser report the true pre-snap score, real timeouts and the second-half
             kickoff receiver for a 4th-down decision (see the module note above).
    """
    home_abbr, away_abbr = _canon_abbr(home_abbr), _canon_abbr(away_abbr)
    out: List[Dict[str, Any]] = []
    home_score = away_score = 0
    used: Dict[Any, int] = {}
    opener: Optional[str] = None
    for p in plays:
        key = _half_key(_period_of(p))
        out.append({
            "home_score": home_score,
            "away_score": away_score,
            "timeouts_used_home": used.get((home_abbr, key), 0),
            "timeouts_used_away": used.get((away_abbr, key), 0),
            "opening_kicker": opener,
        })
        text = p.get("text") or p.get("description") or ""
        type_text = (p.get("type") or {}).get("text") or ""
        if opener is None and "kickoff" in type_text.lower():
            m = _KICKOFF_FROM_RE.search(text)
            if m:
                opener = _canon_abbr(m.group(1))
        if "timeout" in type_text.lower():
            m = _TIMEOUT_RE.search(text)
            if m:
                team = _canon_abbr(m.group(2))
                used[(team, key)] = used.get((team, key), 0) + 1
        hs, as_ = p.get("homeScore"), p.get("awayScore")
        if hs is not None and as_ is not None:
            # Scores never go down. Some administrative entries (e.g. "Official Timeout" at the
            # two-minute warning / TV timeouts) carry a bogus 0-0 -- LV@SF 2026 wk9 showed a 38-17
            # game as 0-0 for the next snap. Ignore any update that would lower either score.
            try:
                new_h, new_a = int(hs), int(as_)
            except (TypeError, ValueError):
                new_h, new_a = home_score, away_score
            if new_h >= home_score and new_a >= away_score:
                home_score, away_score = new_h, new_a
    return out


def parse_plays_to_fd_rows(game_id: str, plays: List[Dict[str, Any]], team_map: Dict[str, str], season: Optional[int] = None, week: Optional[int] = None, team_id_map: Optional[Dict[str, str]] = None) -> List[Dict[str, Any]]:
    """
    Normalizes ESPN play-by-play data to a standardized 4th down schema.

    team_id_map: optional {ESPN numeric team id: abbreviation} (see
    `build_team_id_map`) -- used to correctly resolve possession on
    no-snap administrative plays instead of guessing from field-position
    text (see `resolve_posteam_id`). Falls back to the pre-existing
    field-position guess when not supplied, for backward compatibility.
    """
    home_abbr = team_map.get("home", "").upper()
    away_abbr = team_map.get("away", "").upper()

    normalized_rows = []

    # Context BEFORE each entry (true pre-snap score, timeouts, opening kicker) -- see
    # annotate_game_context. Computed over every play, not just 4th downs.
    plays = _sort_plays_chronologically(plays)
    contexts = annotate_game_context(plays, home_abbr, away_abbr)

    for p, ctx in zip(plays, contexts):
        play_id = str(p.get("id"))
        if not play_id:
            continue

        # Parse text and description
        text = p.get("text") or p.get("description") or ""

        # Parse period / quarter
        period = 1
        period_obj = p.get("period")
        if isinstance(period_obj, dict):
            period = int(period_obj.get("number") or 1)
        elif period_obj is not None:
            period = int(period_obj)

        # Parse clock
        clock_display = ""
        clock_obj = p.get("clock")
        if isinstance(clock_obj, dict):
            clock_display = clock_obj.get("displayValue") or ""
        elif clock_obj is not None:
            clock_display = str(clock_obj)

        # Extract down
        down = None
        start = p.get("start") or {}
        if "down" in start:
            down = start.get("down")
        elif "shortDownDistanceText" in start:
            sddt = str(start.get("shortDownDistanceText") or "").lower()
            if sddt.startswith("1"): down = 1
            elif sddt.startswith("2"): down = 2
            elif sddt.startswith("3"): down = 3
            elif sddt.startswith("4"): down = 4

        if down is None:
            down = infer_down_from_text(text)

        # We only keep 4th down plays for the decision bot
        if down != 4:
            continue

        # Parse possession text
        team_abbr = (p.get("team", {}).get("abbreviation") or "").upper()
        id_mapped_abbr = resolve_posteam_id(start, team_id_map) or ""

        start_poss_text = (
            start.get("possessionText") or
            start.get("possession", {}).get("displayValue") or
            start.get("team", {}).get("abbreviation") or
            team_abbr
        )

        # Resolve possession team and yardline using midfield adapter.
        # poss_team/poss_yard still feed compute_yardline_100 below (field
        # position is legitimately described relative to a side of the
        # field) -- only `posteam` itself prefers the real team_abbr, then
        # the id-mapped abbreviation, over that field-position guess.
        poss_team, poss_yard = parse_possession_text(start_poss_text, default_team=team_abbr or id_mapped_abbr)
        posteam = team_abbr or id_mapped_abbr or poss_team
        if not posteam:
            continue

        posteam = posteam.upper()

        # Called play type (computed early: fix_posteam_for_fg needs it)
        play_type_text = p.get("type", {}).get("text") or ""
        called_action = infer_called_action(play_type_text)
        # fix_posteam_for_fg compensates for the field-position-text guess's
        # known defense-side bias on FG plays (see resolve_posteam_id) --
        # skip it when posteam was already resolved reliably via
        # start.team.id, which doesn't have that bias and would otherwise
        # get double-flipped back to the wrong team (confirmed empirically
        # 2026-09-16, CIN @ TB game 401872925 play 4018729252087).
        if not (not team_abbr and id_mapped_abbr):
            posteam = fix_posteam_for_fg(posteam, home_abbr, away_abbr, play_type_text)
        defteam = away_abbr if posteam == home_abbr else home_abbr

        yardline_100 = compute_yardline_100(posteam, poss_team, poss_yard)
        if yardline_100 is None:
            continue

        ydstogo = start.get("distance")
        if ydstogo is None:
            continue

        # Scores: the PRE-snap score from the previous entry. The play's own
        # homeScore/awayScore (which live on the play object, not nested in "start" --
        # confirmed 2026-08-14) are the score AFTER the play, so a made FG or a TD on a
        # 4th-down try would otherwise be evaluated with its own points already counted.
        start_home = ctx["home_score"]
        start_away = ctx["away_score"]

        posteam_score = start_home if posteam == home_abbr else start_away
        defteam_score = start_away if posteam == home_abbr else start_home

        score_diff = int(posteam_score) - int(defteam_score)

        # Timeouts remaining: 3 per half (2 per OT period) minus those already called.
        allowed = 2 if period >= 5 else 3
        used_home, used_away = ctx["timeouts_used_home"], ctx["timeouts_used_away"]
        used_pos, used_def = (used_home, used_away) if _canon_abbr(posteam) == _canon_abbr(home_abbr) else (used_away, used_home)
        posteam_tos = max(0, allowed - used_pos)
        defteam_tos = max(0, allowed - used_def)

        # Second-half kickoff receiver = the team that kicked off the game. Only meaningful
        # (and only nonzero) in the first half; matches nflfastR's receive_2h_ko.
        opener = ctx["opening_kicker"]
        receive_2h_ko = 1.0 if (period <= 2 and opener and _canon_abbr(posteam) == opener) else 0.0

        # Quarter seconds clock derivation
        sec_left = get_game_seconds_remaining(period, clock_display)

        normalized_row = {
            "game_id": game_id,
            "drive_id": p.get("driveId") or f"d_{play_id}",
            "play_id": play_id,
            "season": season,
            "week": week,
            "qtr": period,
            "game_seconds_remaining": sec_left,
            "clock": clock_display,
            "off": posteam,
            "def": defteam,
            "off_score": posteam_score,
            "def_score": defteam_score,
            "margin": abs(score_diff),
            "score_differential": score_diff,
            "posteam_timeouts_remaining": posteam_tos,
            "defteam_timeouts_remaining": defteam_tos,
            "receive_2h_ko": receive_2h_ko,
            "down": 4,
            "ydstogo": int(ydstogo),
            "yardline_100": float(yardline_100),
            "called_action": called_action,
            "play_type": play_type_text,
            "text": text
        }
        normalized_rows.append(normalized_row)

    return normalized_rows


def parse_plays_to_states(plays: List[Dict[str, Any]], home_abbr: str, away_abbr: str, team_id_map: Optional[Dict[str, str]] = None) -> List[Dict[str, Any]]:
    """
    Inputs:
        plays      : list of raw ESPN play dicts (from drives.previous/current[].plays)
        home_abbr  : home team abbreviation (e.g. "KC")
        away_abbr  : away team abbreviation (e.g. "BUF")
        team_id_map: optional {ESPN numeric team id: abbreviation} (see
                     `build_team_id_map`) -- resolves possession correctly
                     on no-snap administrative plays instead of guessing
                     from field-position text (see `resolve_posteam_id`).

    Outputs:
        list of per-play game-state dicts, one per valid scrimmage play, each with:
          play_id, qtr, clock, game_seconds_remaining, off, def, down, ydstogo,
          yardline_100, score_differential (offense perspective), text

    Purpose:
        Sibling of parse_plays_to_fd_rows that keeps ALL scrimmage plays (downs 1-4),
        not just 4th downs. Feeds the positional evaluator's per-play KEP/EP sequence
        for the in-game evaluation bar. Reuses the same field/clock/possession primitives.
        Plays with unresolvable down, yardline, or distance are skipped.
    """
    home_abbr = (home_abbr or "").upper()
    away_abbr = (away_abbr or "").upper()
    states = []

    for p in plays:
        play_id = str(p.get("id") or "")
        text = p.get("text") or p.get("description") or ""

        # Period / quarter
        period = 1
        period_obj = p.get("period")
        if isinstance(period_obj, dict):
            period = int(period_obj.get("number") or 1)
        elif period_obj is not None:
            period = int(period_obj)

        # Clock
        clock_display = ""
        clock_obj = p.get("clock")
        if isinstance(clock_obj, dict):
            clock_display = clock_obj.get("displayValue") or ""
        elif clock_obj is not None:
            clock_display = str(clock_obj)

        start = p.get("start") or {}

        # Down (metadata, then short-text, then narrative fallback)
        down = start.get("down")
        if down is None and "shortDownDistanceText" in start:
            sddt = str(start.get("shortDownDistanceText") or "").lower()
            for d in (1, 2, 3, 4):
                if sddt.startswith(str(d)):
                    down = d
                    break
        if down is None:
            down = infer_down_from_text(text)
        if down not in (1, 2, 3, 4):
            continue

        # Possession + field position
        team_abbr = (p.get("team", {}).get("abbreviation") or "").upper()
        id_mapped_abbr = resolve_posteam_id(start, team_id_map) or ""
        start_poss_text = (
            start.get("possessionText") or
            start.get("possession", {}).get("displayValue") or
            start.get("team", {}).get("abbreviation") or
            team_abbr
        )
        poss_team, poss_yard = parse_possession_text(start_poss_text, default_team=team_abbr or id_mapped_abbr)
        posteam = (team_abbr or id_mapped_abbr or poss_team or "").upper()
        if not posteam:
            continue
        play_type_text = p.get("type", {}).get("text") or ""
        # See the matching comment in parse_plays_to_fd_rows: skip the FG
        # defense-side compensation when posteam already came reliably
        # from start.team.id, or it gets double-flipped back to wrong.
        if not (not team_abbr and id_mapped_abbr):
            posteam = fix_posteam_for_fg(posteam, home_abbr, away_abbr, play_type_text)
        defteam = away_abbr if posteam == home_abbr else home_abbr

        yardline_100 = compute_yardline_100(posteam, poss_team, poss_yard)
        if yardline_100 is None:
            continue

        ydstogo = start.get("distance")
        if ydstogo is None:
            continue

        # Scores (offense perspective)
        # homeScore/awayScore live on the play object itself, not nested in
        # "start" -- confirmed 2026-08-14 against real ESPN /summary payloads
        # (every post was showing "Score N/A" before this fix).
        start_home = p.get("homeScore")
        start_away = p.get("awayScore")
        posteam_score = start_home if posteam == home_abbr else start_away
        defteam_score = start_away if posteam == home_abbr else start_home
        score_diff = 0
        if posteam_score is not None and defteam_score is not None:
            score_diff = int(posteam_score) - int(defteam_score)

        sec_left = get_game_seconds_remaining(period, clock_display)

        states.append({
            "play_id": play_id,
            "qtr": period,
            "clock": clock_display,
            "game_seconds_remaining": sec_left,
            "off": posteam,
            "def": defteam,
            "down": int(down),
            "ydstogo": int(ydstogo),
            "yardline_100": float(yardline_100),
            "score_differential": score_diff,
            "text": text,
        })

    return states
