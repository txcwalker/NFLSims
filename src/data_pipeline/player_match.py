"""Match a DraftKings display name to a name in our roster sheets.

Why this exists (2026-11-24): DK listed "Joshua Palmer" on IR while BUF's
sheet said "Josh Palmer", so the injury sync called him "unmatched" and left
him active. Exact name keys are not enough for a feed we do not control.

Inputs : display names (str).
Outputs: match keys / the matching sheet name.
Purpose: exact name_key first, then a small, explicit nickname table on the
         FIRST name only. Deliberately no last-name-plus-initial fuzzing: two
         different "J. Miller"s must never merge, because a match here can
         hold a player out of the sims.
"""
import unicodedata
from typing import Iterable, Optional

from src.data_pipeline.week_availability import name_key

# nickname -> canonical first name. Add pairs as the roster check reports them.
_NICKNAMES = {
    "josh": "joshua", "matt": "matthew", "drew": "andrew", "scotty": "scott",
    "kenny": "kenneth", "nick": "nicholas", "cam": "cameron", "mike": "michael",
    "chris": "christopher", "will": "william", "dan": "daniel", "danny": "daniel",
    "rob": "robert", "ben": "benjamin", "zach": "zachary", "sam": "samuel",
    "mitch": "mitchell", "greg": "gregory", "tony": "anthony", "joe": "joseph",
}


def alias_key(name: str) -> str:
    """Input: display name. Output: name_key with the first name canonicalised
    ('Josh Palmer' and 'Joshua Palmer' -> 'joshuapalmer'). A one-word name is
    returned as its plain name_key."""
    # Fold accents first: DK and nflverse write "Estime", one of our sheets had "Estimé".
    name = unicodedata.normalize("NFKD", str(name)).encode("ascii", "ignore").decode()
    words = name.split()
    if len(words) < 2:
        return name_key(name)
    first = name_key(words[0])
    return _NICKNAMES.get(first, first) + name_key(" ".join(words[1:]))


def find_name(name: str, candidates: Iterable[str]) -> Optional[str]:
    """Inputs: name (the feed's spelling), candidates (our spellings).
    Output: the matching candidate, or None. Exact name_key wins; otherwise a
    nickname match, but only if exactly one candidate fits."""
    candidates = [c for c in candidates if c]
    key = name_key(name)
    for c in candidates:
        if name_key(c) == key:
            return c
    akey = alias_key(name)
    hits = [c for c in candidates if alias_key(c) == akey]
    return hits[0] if len(hits) == 1 else None
