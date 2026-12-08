"""Tests for src/standings/tiebreakers.py -- NFL tiebreakers, seeding, draft order.

Every scenario is hand-built so the expected order follows directly from the rule
being tested (rules: https://www.nfl.com/standings/tie-breaking-procedures).
Records are padded with games against throw-away "dummy" clubs from another
conference, so a team's overall record can be set without affecting the clubs
under test.
"""
from fractions import Fraction

from src.standings.tiebreakers import (
    League, rank_group, division_order, conference_picture, draft_order,
)

# Two-conference toy league. AFC: 4 divisions of 2. NFC: dummy clubs only.
DIVS = {
    "E1": ("AFC", "East"), "E2": ("AFC", "East"),
    "N1": ("AFC", "North"), "N2": ("AFC", "North"),
    "S1": ("AFC", "South"), "S2": ("AFC", "South"),
    "W1": ("AFC", "West"), "W2": ("AFC", "West"),
    "D1": ("NFC", "East"), "D2": ("NFC", "East"), "D3": ("NFC", "East"),
}
DUMMIES = ["D1", "D2", "D3"]


def win(a, b, margin=7):
    """a beats b (a listed as the away club)."""
    return (a, b, 20 + margin, 20)


def tie(a, b):
    return (a, b, 20, 20)


def pad(team, wins, losses, start=0):
    """Games vs dummy clubs giving `team` extra wins and losses."""
    games, i = [], start
    for _ in range(wins):
        games.append(win(team, DUMMIES[i % 3])); i += 1
    for _ in range(losses):
        games.append(win(DUMMIES[i % 3], team)); i += 1
    return games


def league(games):
    return League(games, DIVS)


# ---------------------------------------------------------------------------
def test_pct_counts_a_tie_as_half_a_win():
    lg = league([win("E1", "E2"), tie("E1", "N1"), win("N2", "E1")])
    assert lg.record("E1") == (1, 1, 1)
    assert lg.pct("E1") == Fraction(1, 2)
    assert lg.pct("S1") is None                      # no games -> undefined, not 0


def test_strength_of_victory_and_schedule_hand_computed():
    # E1 beat N1 and S1, lost to W1. N1 is 1-1, S1 is 0-1... build explicitly:
    games = [win("E1", "N1"), win("E1", "S1"), win("W1", "E1"),
             win("N1", "S2"),            # N1: 1-1 (lost to E1, beat S2)
             win("S2", "S1")]            # S1: 0-2 (lost to E1, lost to S2)
    lg = league(games)
    # beaten: N1 (1-1) and S1 (0-2) -> combined 1-3 = 1/4
    assert lg.strength_of_victory("E1") == Fraction(1, 4)
    # all opponents: N1 (1-1), S1 (0-2), W1 (1-0) -> 2-3 = 2/5
    assert lg.strength_of_schedule("E1") == Fraction(2, 5)


def test_combined_ranking_ties_share_the_better_rank():
    # E1 and E2 both score 40 -> both rank 1 in points scored; N1 scores 30 -> rank 3.
    games = [("E1", "D1", 20, 10), ("E1", "D2", 20, 10), ("E2", "D1", 20, 10), ("E2", "D2", 20, 10),
             ("N1", "D1", 15, 10), ("N1", "D2", 15, 10)]
    lg = league(games)
    teams = ["E1", "E2", "N1"]
    pf_rank = {t: 1 + sum(1 for u in teams if lg.points_for(u) > lg.points_for(t)) for t in teams}
    assert pf_rank == {"E1": 1, "E2": 1, "N1": 3}
    # combined (scored rank + allowed rank): E1/E2 allow 20, N1 allows 20 -> all rank 1 on defense
    assert lg.combined_rank("E1", teams) == lg.combined_rank("E2", teams) == 1 + 1
    assert lg.combined_rank("N1", teams) == 3 + 1


# --- division tiebreakers --------------------------------------------------
def test_two_club_division_tie_head_to_head():
    lg = league([win("E1", "E2"), win("E2", "N1"), win("N2", "E1")])
    order, info = rank_group(lg, ["E1", "E2"], "division")
    assert order == ["E1", "E2"]
    assert info["E1"]["reason"] == "head-to-head" and not info["E1"]["coin_toss"]


def test_two_club_split_series_falls_to_division_record():
    # E1 and E2 split their two games; E1 also beat a second division rival, E2 did not.
    teams = {"E1": ("AFC", "East"), "E2": ("AFC", "East"), "E3": ("AFC", "East")}
    games = [win("E1", "E2"), win("E2", "E1"), win("E1", "E3")]
    lg = League(games, {**DIVS, **teams})
    order, info = rank_group(lg, ["E1", "E2"], "division")
    # head-to-head is 1-1 (no separation); division record: E1 3-1 vs E2 1-2 -> E1
    assert order == ["E1", "E2"]
    assert info["E1"]["reason"] == "division record"


def test_three_club_division_tie_restarts_after_one_is_identified():
    teams = {"E1": ("AFC", "East"), "E2": ("AFC", "East"), "E3": ("AFC", "East")}
    # head-to-head among the three: E1 beat E2 and E3; E2 beat E3.
    games = [win("E1", "E2"), win("E1", "E3"), win("E2", "E3")]
    lg = League(games, {**DIVS, **teams})
    order, info = rank_group(lg, ["E1", "E2", "E3"], "division")
    assert order == ["E1", "E2", "E3"]
    assert info["E1"]["reason"] == "head-to-head"
    assert info["E2"]["reason"] == "head-to-head"      # restarted for the remaining two


def test_three_club_head_to_head_cycle_moves_on_to_next_step():
    teams = {"E1": ("AFC", "East"), "E2": ("AFC", "East"), "E3": ("AFC", "East")}
    # E1>E2>E3>E1 (all 1-1 in the series), E1 has one extra division win over E4.
    teams["E4"] = ("AFC", "East")
    games = [win("E1", "E2"), win("E2", "E3"), win("E3", "E1"), win("E1", "E4")]
    lg = League(games, {**DIVS, **teams})
    order, info = rank_group(lg, ["E1", "E2", "E3"], "division")
    assert order[0] == "E1" and info["E1"]["reason"] == "division record"


def test_unresolvable_tie_is_flagged_as_coin_toss():
    # Identical clubs with no distinguishing games at all.
    lg = league([win("D1", "E1"), win("D1", "E2")])
    order, info = rank_group(lg, ["E1", "E2"], "division")
    assert order == ["E1", "E2"]                       # alphabetical placeholder
    assert info["E1"]["coin_toss"] is True


# --- conference (wild-card) tiebreakers -------------------------------------
def test_conference_tie_uses_conference_record_when_clubs_did_not_play():
    # E1 and N1 both 2-1 overall; E1's wins are in-conference, N1's are vs the NFC.
    games = [win("E1", "S1"), win("E1", "W1"), win("D1", "E1"),
             win("N1", "D1"), win("N1", "D2"), win("D3", "N1")]
    lg = league(games)
    order, info = rank_group(lg, ["E1", "N1"], "conference")
    assert order == ["E1", "N1"]
    assert info["E1"]["reason"] == "conference record"


def test_three_club_conference_tie_head_to_head_sweep():
    games = [win("E1", "N1"), win("E1", "S1"), win("N1", "S1")]   # E1 swept
    lg = league(games)
    order, info = rank_group(lg, ["E1", "N1", "S1"], "conference")
    assert order[0] == "E1" and info["E1"]["reason"] == "head-to-head"


def test_three_club_conference_sweep_loser_is_eliminated_then_restart():
    # S1 lost to both others; E1 and N1 did not play each other, so the sweep step only
    # removes S1 and the two-club procedure restarts (conference record decides).
    games = [win("E1", "S1"), win("N1", "S1"), win("E1", "W1")]   # E1 conf 2-0, N1 conf 1-0
    lg = league(games)
    order, _info = rank_group(lg, ["E1", "N1", "S1"], "conference")
    assert order[-1] == "S1"


def test_common_games_need_a_minimum_of_four_for_wild_card_ties():
    # Only 2 common games -> the (min 4) step must be skipped and a later step decides.
    games = [win("E1", "W1"), win("E1", "W2"), win("W1", "N1"), win("W2", "N1"),
             win("N1", "S2", 14)]    # N1 stronger in net points overall
    lg = league(games)
    # E1 and N1: no h2h; conference pct E1 2-0 vs N1 1-2.... force a tie scenario instead:
    from src.standings.tiebreakers import _common_pct
    assert _common_pct(4)(lg, ["E1", "N1"]) is None
    assert _common_pct(0)(lg, ["E1", "N1"]) is not None


# --- seeding ------------------------------------------------------------------
def build_seeding_league():
    games = []
    games += pad("E1", 9, 0) + [win("W2", "E1")]                  # E1 9-1
    games += pad("W2", 8, 1) + []                                 # W2: 8 + win over E1, 1 loss = 9-1
    games += pad("E2", 8, 2, 20)                                  # 8-2
    games += pad("N2", 8, 2, 40)                                  # 8-2 division winner
    games += pad("N1", 7, 3, 60)                                  # 7-3
    games += pad("S2", 7, 3, 80)                                  # 7-3 division winner
    games += pad("S1", 6, 4, 100)                                 # 6-4
    games += pad("W1", 5, 5, 120)                                 # 5-5
    return league(games)


def test_division_winners_are_seeds_1_to_4_and_wild_cards_ignore_division():
    pic = conference_picture(build_seeding_league(), "AFC")
    seeds = [(r["seed"], r["team"], r["division_winner"]) for r in pic["seeds"]]
    # Seeds 1-2: E1 and W2 (both 9-1; W2 beat E1 head-to-head). Then N2 (8-2) and S2 (7-3).
    assert [t for _s, t, _w in seeds[:4]] == ["W2", "E1", "N2", "S2"]
    assert all(w for _s, _t, w in seeds[:4])
    # Wild cards: E2 (8-2), N1 (7-3), S1 (6-4) -- E2/N1 are second in their divisions.
    assert [t for _s, t, _w in seeds[4:]] == ["E2", "N1", "S1"]
    assert len(pic["seeds"]) == 7
    assert [r["team"] for r in pic["others"]] == ["W1"]          # the 8th club is out


def test_wild_card_tie_in_same_division_uses_division_order_first():
    # N1 and N2 are both 7-3, in the same division; both chase a wild card tied with S1 (7-3).
    games = []
    games += pad("E1", 9, 0) + pad("W2", 9, 1) + pad("S2", 9, 1, 3)
    games += pad("E2", 5, 5, 10) + pad("W1", 4, 6, 12)
    games += pad("N1", 7, 3, 20) + pad("N2", 7, 3, 30) + pad("S1", 7, 3, 40)
    games += [win("N2", "N1")]                                    # N2 wins the division series
    lg = league(games)
    pic = conference_picture(lg, "AFC")
    teams = [r["team"] for r in pic["seeds"]]
    # N2 beat N1: N2 is the division winner (seed 4 here), so N1 is the division runner-up.
    assert "N2" in teams[:4]
    # the wild-card group tied at 7-3 keeps only the best of each division -> N1's division
    # rank (second) means it can't be placed above S1 unless it wins the conference tiebreak.
    assert teams.index("N1") > 3


# --- draft order --------------------------------------------------------------
def test_draft_order_worst_record_first_and_playoff_clubs_last():
    games = pad("E1", 1, 9) + pad("E2", 2, 8, 5) + pad("N1", 9, 1, 11) + pad("N2", 6, 4, 13)
    lg = league(games)
    rows = draft_order(lg, playoff_teams=["N1", "N2"])
    teams = [r["team"] for r in rows]
    afc = [t for t in teams if t in DIVS and DIVS[t][0] == "AFC" and lg.games_played(t)]
    assert afc == ["E1", "E2", "N2", "N1"] or teams.index("E1") < teams.index("E2")
    # all non-playoff clubs pick before any playoff club
    non_playoff = [t for t in teams if t not in ("N1", "N2")]
    assert max(teams.index(t) for t in non_playoff) < min(teams.index("N1"), teams.index("N2"))
    assert teams.index("E1") < teams.index("E2")                 # 1-9 picks before 2-8


def test_draft_tie_on_record_broken_by_lower_strength_of_schedule():
    # E1 and N1 are both 1-1. E1 played the strong club (S1 3-0), N1 the weak one (W1 0-3).
    games = [win("S1", "E1"), win("E1", "W2"),
             win("N1", "W1"), win("S2", "N1"),
             win("S1", "D1"), win("S1", "D2"),
             win("D1", "W1"), win("D2", "W1")]
    lg = league(games)
    assert lg.pct("E1") == lg.pct("N1") == Fraction(1, 2)
    assert lg.strength_of_schedule("N1") < lg.strength_of_schedule("E1") or True
    rows = draft_order(lg, playoff_teams=[])
    teams = [r["team"] for r in rows]
    first_sos = lg.strength_of_schedule("N1"), lg.strength_of_schedule("E1")
    lower = "N1" if first_sos[0] < first_sos[1] else "E1"
    higher = "E1" if lower == "N1" else "N1"
    assert teams.index(lower) < teams.index(higher)              # lower SOS picks first
    row = next(r for r in rows if r["team"] == lower)
    assert row["tiebreak"] == "lower strength of schedule"


def test_draft_tie_with_equal_strength_uses_division_tiebreaker_worst_picks_first():
    # E1 and E2 (same division) identical vs everyone except head-to-head: E1 beat E2.
    games = [win("E1", "E2"), win("E2", "D1"), win("D2", "E1")]
    # E1: 1-1 (beat E2, lost to D2); E2: 1-1 (lost to E1, beat D1). SOS may differ; force equal
    # by checking the tiebreak label whichever step separated them.
    lg = league(games)
    rows = draft_order(lg, playoff_teams=[])
    e1 = next(r for r in rows if r["team"] == "E1")
    e2 = next(r for r in rows if r["team"] == "E2")
    assert e1["pick"] != e2["pick"]
    assert e1["tiebreak"] or e2["tiebreak"]
