"""NFL tiebreaker procedures, playoff seeding and draft order from game results.

Source of the rules: https://www.nfl.com/standings/tie-breaking-procedures (read
2026-11-06). This module is the single implementation; the Current Season
"Playoff Picture" and "Draft Order" tabs are built from it (see
scripts/simulation_runners/build_actual_season_stats_2026.py) and the tests in
tests/test_standings_tiebreakers.py check each rule on hand-built leagues.

Design
------
* `League` holds every played game and answers record / strength / points
  questions. All percentages are exact `Fraction`s (a tie counts as half a win
  and half a loss), so "tied" never depends on floating-point noise.
* A *step* looks at the clubs still tied and returns the subset that survives
  (those with the best value), or None when the step does not apply (for
  example no common opponents yet). `rank_group` runs the steps in order; as
  soon as any step shrinks the group it RESTARTS at step 1 for what is left,
  and when one club is identified it is removed and the rest restart -- the
  NFL's "only one club advances in any step, remaining clubs revert to step 1"
  rule.
* Division ties, conference (wild-card / home-field) ties and interconference
  (draft only) ties each have their own step list.

Known simplifications (all surfaced, never silent)
-------------------------------------------------
* "Best net touchdowns" (the step before the coin toss) is not modeled -- no
  touchdown-by-team source is wired in. A tie that survives every other step is
  flagged `coin_toss=True`; clubs are then ordered alphabetically.
* Strength of victory counts opponents BEATEN (wins only; a tie game does not
  add the opponent to the beaten list).
* The 3-club draft interconference reduction ("lowest-ranked club in a
  division, then conference, then league") is implemented as: rank the clubs
  with the applicable procedure and take the lowest-ranked.
* Results are whatever games are passed in, so mid-season "ties" use partial
  schedules (common-games minimums, empty division records, ...); steps that
  cannot apply yet are skipped, exactly as the rules' "if applicable" wording
  intends.
"""
from collections import defaultdict
from fractions import Fraction

WILD_CARD_MIN_COMMON_GAMES = 4   # "common games, minimum of four" (wild card and interconference)


# ---------------------------------------------------------------------------
# League data
# ---------------------------------------------------------------------------
class League:
    """All played games plus the division structure.

    Inputs:  games -- iterable of (away, home, away_score, home_score), final games only.
             divisions -- {team: (conference, division)}.
    Outputs: query methods (record, pct, strength of victory/schedule, points ranks).
    Purpose: one place that answers every question the tiebreak steps ask.
    """

    def __init__(self, games, divisions):
        self.divisions = dict(divisions)
        self.teams = sorted(self.divisions)
        # log[team] = [(opponent, points_for, points_against), ...]
        self.log = {t: [] for t in self.teams}
        for away, home, away_score, home_score in games:
            self.log[away].append((home, away_score, home_score))
            self.log[home].append((away, home_score, away_score))
        self._rank_cache = {}

    # -- structure ---------------------------------------------------------
    def conf(self, team):
        return self.divisions[team][0]

    def div(self, team):
        return self.divisions[team]  # (conference, division) uniquely names a division

    # -- records -----------------------------------------------------------
    def record(self, team, opponents=None):
        """(wins, losses, ties) for `team`, optionally only vs the given opponent set."""
        w = l = t = 0
        for opp, pf, pa in self.log[team]:
            if opponents is not None and opp not in opponents:
                continue
            if pf > pa:
                w += 1
            elif pf < pa:
                l += 1
            else:
                t += 1
        return w, l, t

    @staticmethod
    def pct_of(w, l, t):
        """Won-lost-tied percentage as a Fraction (ties = half a win); None with no games."""
        games = w + l + t
        return Fraction(2 * w + t, 2 * games) if games else None

    def pct(self, team, opponents=None):
        return self.pct_of(*self.record(team, opponents))

    def games_played(self, team):
        return len(self.log[team])

    def net_points(self, team, opponents=None):
        return sum(pf - pa for opp, pf, pa in self.log[team] if opponents is None or opp in opponents)

    def points_for(self, team):
        return sum(pf for _, pf, _ in self.log[team])

    def points_against(self, team):
        return sum(pa for _, _, pa in self.log[team])

    # -- strength ----------------------------------------------------------
    def _win_equiv(self, team):
        w, l, t = self.record(team)
        return 2 * w + t, 2 * (w + l + t)          # (2*wins-equivalent, 2*games)

    def strength_of_victory(self, team):
        """Combined won-lost-tied pct of the opponents `team` has beaten (None if no wins)."""
        num = den = 0
        for opp, pf, pa in self.log[team]:
            if pf > pa:
                n, d = self._win_equiv(opp)
                num, den = num + n, den + d
        return Fraction(num, den) if den else None

    def strength_of_schedule(self, team):
        """Combined won-lost-tied pct of all opponents played (None with no games)."""
        num = den = 0
        for opp, _pf, _pa in self.log[team]:
            n, d = self._win_equiv(opp)
            num, den = num + n, den + d
        return Fraction(num, den) if den else None

    # -- points rankings ---------------------------------------------------
    def combined_rank(self, team, scope_teams):
        """Rank in points scored (more is better) + rank in points allowed (fewer is
        better) among `scope_teams`; ties share the better rank (e.g. 1, 1, 3). The
        lowest total wins the tiebreak."""
        key = tuple(sorted(scope_teams))
        if key not in self._rank_cache:
            pf = {t: self.points_for(t) for t in key}
            pa = {t: self.points_against(t) for t in key}
            self._rank_cache[key] = {
                t: (1 + sum(1 for u in key if pf[u] > pf[t])) + (1 + sum(1 for u in key if pa[u] < pa[t]))
                for t in key
            }
        return self._rank_cache[key][team]

    def conference_teams(self, conf):
        return [t for t in self.teams if self.conf(t) == conf]


# ---------------------------------------------------------------------------
# Tiebreak steps. Each: (league, group) -> surviving subset, or None if N/A.
# ---------------------------------------------------------------------------
def _best(group, value, higher_is_better=True):
    """Clubs holding the best `value`; None if any value is missing or all are equal."""
    vals = {t: value(t) for t in group}
    if any(v is None for v in vals.values()):
        return None
    target = max(vals.values()) if higher_is_better else min(vals.values())
    kept = [t for t in group if vals[t] == target]
    return kept if len(kept) < len(group) else None


def _h2h_pct(lg, group):
    """Head-to-head / games among the tied clubs (division procedure, any group size;
    also the 2-club conference procedure)."""
    others = {t: set(group) - {t} for t in group}
    if not any(lg.record(t, others[t]) != (0, 0, 0) for t in group):
        return None
    return _best(group, lambda t: lg.pct(t, others[t]) if lg.pct(t, others[t]) is not None else Fraction(0))


def _h2h_sweep(lg, group):
    """3+ club conference tiebreak: applies only if one club beat every other, or one club
    lost to every other. The sweeper wins; the club that lost to all is eliminated."""
    for t in group:
        others = [u for u in group if u != t]
        recs = [lg.record(t, {u}) for u in others]
        if all(w > l for w, l, _t in recs):
            return [t]
    for t in group:
        others = [u for u in group if u != t]
        recs = [lg.record(t, {u}) for u in others]
        if all(w < l for w, l, _t in recs):
            return [u for u in group if u != t]
    return None


def _head_to_head(lg, group, kind):
    if len(group) == 2 or kind == "division":
        return _h2h_pct(lg, group)
    return _h2h_sweep(lg, group)


def _common_opponents(lg, group):
    opp_sets = [{o for o, _pf, _pa in lg.log[t]} for t in group]
    return set.intersection(*opp_sets)


def _common_pct(min_games):
    def step(lg, group, kind=None):
        common = _common_opponents(lg, group)
        if not common:
            return None
        if min_games and any(len([1 for o, _a, _b in lg.log[t] if o in common]) < min_games for t in group):
            return None
        return _best(group, lambda t: lg.pct(t, common))
    return step


def _common_net_points(lg, group, kind=None):
    common = _common_opponents(lg, group)
    return _best(group, lambda t: lg.net_points(t, common)) if common else None


def _conf_pct(lg, group, kind=None):
    return _best(group, lambda t: lg.pct(t, set(lg.conference_teams(lg.conf(t)))) or Fraction(0))


def _div_pct(lg, group, kind=None):
    return _best(group, lambda t: lg.pct(t, {u for u in lg.teams if lg.div(u) == lg.div(t)}) or Fraction(0))


def _conf_net_points(lg, group, kind=None):
    return _best(group, lambda t: lg.net_points(t, set(lg.conference_teams(lg.conf(t)))))


def _combined_conf(lg, group, kind=None):
    return _best(group, lambda t: lg.combined_rank(t, lg.conference_teams(lg.conf(t))), higher_is_better=False)


def _combined_all(lg, group, kind=None):
    return _best(group, lambda t: lg.combined_rank(t, lg.teams), higher_is_better=False)


def _all_net_points(lg, group, kind=None):
    return _best(group, lambda t: lg.net_points(t))


# (label, function) lists; every function is called as fn(league, group) except h2h (needs `kind`).
def _steps(kind):
    h2h = lambda lg, g: _head_to_head(lg, g, kind)  # noqa: E731
    sov = lambda lg, g: _best(g, lg.strength_of_victory)  # noqa: E731
    sos = lambda lg, g: _best(g, lg.strength_of_schedule)  # noqa: E731
    if kind == "division":
        return [
            ("head-to-head", h2h),
            ("division record", _div_pct),
            ("common games", _common_pct(0)),
            ("conference record", _conf_pct),
            ("strength of victory", sov),
            ("strength of schedule", sos),
            ("points ranking (conference)", _combined_conf),
            ("points ranking (all teams)", _combined_all),
            ("net points in common games", _common_net_points),
            ("net points in all games", _all_net_points),
        ]
    if kind == "conference":     # wild card / home-field priority, clubs from different divisions
        return [
            ("head-to-head", h2h),
            ("conference record", _conf_pct),
            ("common games (min 4)", _common_pct(WILD_CARD_MIN_COMMON_GAMES)),
            ("strength of victory", sov),
            ("strength of schedule", sos),
            ("points ranking (conference)", _combined_conf),
            ("points ranking (all teams)", _combined_all),
            ("net points in conference games", _conf_net_points),
            ("net points in all games", _all_net_points),
        ]
    if kind == "interconference":   # draft only: clubs from different conferences
        return [
            ("head-to-head", h2h),
            ("common games (min 4)", _common_pct(WILD_CARD_MIN_COMMON_GAMES)),
            ("strength of victory", sov),
            ("points ranking (all teams)", _combined_all),
            ("net points in all games", _all_net_points),
        ]
    raise ValueError(f"unknown tiebreak kind {kind!r}")


# ---------------------------------------------------------------------------
# Ranking a tied group
# ---------------------------------------------------------------------------
def rank_group(lg, group, kind):
    """Order a group of clubs that are tied on record, best first.

    Inputs:  lg -- League; group -- list of team abbreviations; kind -- 'division',
             'conference' or 'interconference' (which step list applies).
    Outputs: (order, info) -- `order` best to worst; info[team] = {'reason': str|None,
             'coin_toss': bool}. `reason` names the step that put this club AHEAD of
             the clubs still tied with it when it was identified (None for the last club).
    Purpose: the NFL rule that when any step shrinks the group, the tiebreaker restarts
             at step 1 for the clubs left; when one club is identified it is removed and
             the rest restart.
    """
    remaining = list(group)
    order, info = [], {}
    steps = _steps(kind)
    while remaining:
        if len(remaining) == 1:
            order.append(remaining[0])
            info[remaining[0]] = {"reason": None, "coin_toss": False}
            break
        survivors, reason = list(remaining), None
        while len(survivors) > 1:
            for label, fn in steps:
                kept = fn(lg, survivors)
                if kept and len(kept) < len(survivors):
                    survivors, reason = kept, label
                    break
            else:
                break   # no step shrinks the group any further
        if len(survivors) == 1:
            top, coin = survivors[0], False
        else:
            top, coin = sorted(survivors)[0], True      # net touchdowns not modeled -> coin toss
            reason = "coin toss (unresolved after all modeled steps)"
        order.append(top)
        info[top] = {"reason": reason, "coin_toss": coin}
        remaining.remove(top)
    return order, info


def _sort_by_pct(lg, teams, descending=True):
    """Group teams by identical overall pct, best (or worst) pct group first."""
    groups = defaultdict(list)
    for t in teams:
        groups[lg.pct(t) if lg.pct(t) is not None else Fraction(0)].append(t)
    return [groups[p] for p in sorted(groups, reverse=descending)]


# ---------------------------------------------------------------------------
# Divisions, conference seeding
# ---------------------------------------------------------------------------
def division_order(lg, teams):
    """Order the clubs of ONE division: win pct, then the division tiebreaker.
    Returns (order, info) as rank_group does (info only for clubs that needed a tiebreak)."""
    order, info = [], {}
    for grp in _sort_by_pct(lg, teams):
        if len(grp) == 1:
            order += grp
        else:
            o, i = rank_group(lg, grp, "division")
            order += o
            info.update({t: i[t] for t in o})
    return order, info


def conference_picture(lg, conf, n_wild_cards=3):
    """Playoff seeding and full conference ordering "if the season ended today".

    Inputs:  lg -- League; conf -- 'AFC'/'NFC'; n_wild_cards -- 3 in the 14-team format.
    Outputs: dict with
        'seeds'  -- list of rows for seeds 1..(divisions + n_wild_cards): {seed, team,
                    division_winner, reason}
        'others' -- remaining clubs in order (seed numbers continue past the last seed)
        'division_orders' -- {division: [teams in division order]}
    Purpose: seeds 1-4 are the division winners ranked by record (ties: conference/wild-
             card procedure, which is also the home-field rule); seeds 5-7 are the best
             remaining clubs regardless of division. For wild-card ties, only the
             highest-ranked club of each division (by its ORIGINAL division order) enters
             the conference tiebreaker; the procedure repeats after each club is placed.
    """
    teams = lg.conference_teams(conf)
    by_div = defaultdict(list)
    for t in teams:
        by_div[lg.div(t)[1]].append(t)
    division_orders, div_info = {}, {}
    for d, ts in by_div.items():
        division_orders[d], info = division_order(lg, ts)
        div_info.update(info)
    winners = [o[0] for o in division_orders.values()]

    rows = []
    for grp in _sort_by_pct(lg, winners):
        if len(grp) == 1:
            order, info = grp, {grp[0]: {"reason": None}}
        else:
            order, info = rank_group(lg, grp, "conference")
        for t in order:
            rows.append({"team": t, "division_winner": True, "reason": info[t]["reason"]})

    # Division winners first; everyone else is ranked by the wild-card procedure.
    rest = [t for t in teams if t not in winners]
    division_rank = {t: i for o in division_orders.values() for i, t in enumerate(o)}
    while rest:
        best = max((lg.pct(t) if lg.pct(t) is not None else Fraction(0)) for t in rest)
        tied = [t for t in rest if (lg.pct(t) if lg.pct(t) is not None else Fraction(0)) == best]
        # keep only the highest-ranked club of each division (original division order)
        keep = {}
        for t in tied:
            d = lg.div(t)
            if d not in keep or division_rank[t] < division_rank[keep[d]]:
                keep[d] = t
        cand = list(keep.values())
        if len(cand) == 1:
            pick, reason = cand[0], None
            if len(tied) > 1:
                reason = div_info.get(pick, {}).get("reason") or "division order"
        else:
            order, info = rank_group(lg, cand, "conference")
            pick, reason = order[0], info[order[0]]["reason"]
        rows.append({"team": pick, "division_winner": False, "reason": reason})
        rest.remove(pick)

    seeded = len(winners) + n_wild_cards
    for i, r in enumerate(rows, start=1):
        r["seed"] = i
    return {"seeds": rows[:seeded], "others": rows[seeded:], "division_orders": division_orders}


# ---------------------------------------------------------------------------
# Draft order
# ---------------------------------------------------------------------------
def _group_kind(lg, group):
    """Which procedure applies to a tied group: 'division' if all share a division,
    'conference' if all share a conference, else 'interconference'."""
    if len({lg.div(t) for t in group}) == 1:
        return "division"
    if len({lg.conf(t) for t in group}) == 1:
        return "conference"
    return "interconference"


def _lowest_ranked(lg, group):
    """The club that fares WORST by the procedure that applies to `group`; it picks first."""
    order, _info = rank_group(lg, group, _group_kind(lg, group))
    return order[-1]


def _draft_tiebreak(lg, group):
    """Order clubs tied on record AND strength of schedule for the draft (picks first to last).

    Implements the selection-meeting rule for 3+ clubs from several divisions/conferences:
    find the lowest-ranked club within each division, then within each conference, then
    in the league; it picks first; repeat. Returns [(team, label)], label naming the
    procedure that applied to the clubs still tied at that pick.
    """
    remaining, out = list(group), []
    while remaining:
        if len(remaining) == 1:
            out.append((remaining[0], None))
            break
        label = f"{_group_kind(lg, remaining)} tiebreaker"
        cand = list(remaining)
        for key in (lg.div, lg.conf):
            buckets = defaultdict(list)
            for t in cand:
                buckets[key(t)].append(t)
            cand = [_lowest_ranked(lg, g) if len(g) > 1 else g[0] for g in buckets.values()]
        pick = _lowest_ranked(lg, cand) if len(cand) > 1 else cand[0]
        out.append((pick, label))
        remaining.remove(pick)
    return out


def draft_order(lg, playoff_teams=()):
    """Draft order "if the season ended today", picks first to last.

    Inputs:  lg -- League; playoff_teams -- clubs currently holding a playoff seed.
    Outputs: list of dicts {pick, team, tiebreak, sos}; `tiebreak` says how a club tied
             on record was separated ('lower strength of schedule', or a
             division/conference/interconference tiebreaker).
    Purpose: clubs NOT in the playoffs pick 1..N in reverse-standings order; the playoff
             clubs follow (their real order depends on playoff results, so here they are
             simply ordered by regular-season record, worst first, same tiebreaks).
             Ties on record: lowest aggregate opponent pct (strength of schedule) picks
             first; remaining ties use the division / conference / interconference
             procedures (the club that fares worst picks first).
    """
    playoff = set(playoff_teams)

    def order_bucket(teams):
        out = []
        for grp in _sort_by_pct(lg, teams, descending=False):   # worst record first
            if len(grp) == 1:
                out.append({"team": grp[0], "tiebreak": None})
                continue
            by_sos = defaultdict(list)
            for t in grp:
                by_sos[lg.strength_of_schedule(t) if lg.strength_of_schedule(t) is not None else Fraction(0)].append(t)
            for sos in sorted(by_sos):                          # lowest SOS picks first
                sub = by_sos[sos]
                if len(sub) == 1:
                    out.append({"team": sub[0], "tiebreak": "lower strength of schedule"})
                else:
                    for t, why in _draft_tiebreak(lg, sub):
                        out.append({"team": t, "tiebreak": (f"{why} (" if why else "") + "tied on record and strength of schedule" + (")" if why else "")})
        return out

    rows = order_bucket([t for t in lg.teams if t not in playoff]) + order_bucket([t for t in lg.teams if t in playoff])
    for i, r in enumerate(rows, start=1):
        r["pick"] = i
        sos = lg.strength_of_schedule(r["team"])
        r["sos"] = float(sos) if sos is not None else None
    return rows
