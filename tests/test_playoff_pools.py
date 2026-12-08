"""Tests for the single-draw playoff bracket (playoff_pools_2026.py) and the summaries merge."""
import os
import sys

import numpy as np
import pandas as pd

ROOT = os.path.join(os.path.dirname(__file__), "..")
sys.path.insert(0, os.path.join(ROOT, "scripts", "simulation_runners"))
import playoff_pools_2026 as P  # noqa: E402
import build_rest_of_season_picture_2026 as B  # noqa: E402

AFC = ["BUF", "KC", "CIN", "HOU", "JAX", "DEN", "NE"]      # seeds 1..7
NFC = ["SF", "DET", "DAL", "TB", "MIN", "CHI", "LA"]


class FakePools(P.PairPools):
    """Pools built from a function team-strength -> margin, no engine, nothing written to disk."""

    def __init__(self, strength, n_iter=400, sd=13.0):
        self.path, self.n_iter, self.pools, self.new_pairs, self.signature = "unused", n_iter, {}, 0, 0
        self.strength, self.sd = strength, sd
        self.rng = np.random.default_rng(5)

    def save(self):
        pass

    def _simulate(self, a, b):
        return np.round(self.strength[a] - self.strength[b] + self.rng.normal(0, self.sd, self.n_iter)).astype(np.int16)


def _strength(**over):
    base = {t: 0.0 for t in AFC + NFC}
    base.update(over)
    return base


def test_round_counts_are_consistent():
    n = 200
    seeds = [{"AFC": AFC, "NFC": NFC}] * n
    tal, skipped = P.play_bracket(seeds, FakePools(_strength()), np.random.default_rng(1))
    assert skipped == []
    total = lambda k: sum(v[k] for v in tal.values())  # noqa: E731
    assert total("div_round") == 8 * n and total("conf_game") == 4 * n
    assert total("super_bowl") == 2 * n and total("champion") == n
    assert tal["BUF"]["div_round"] == n and tal["SF"]["div_round"] == n      # #1 seeds always have the bye


def test_game_is_one_draw_not_a_majority_vote():
    """A team with a ~65% single-game edge must win a game ~65% of the time (a majority of 11 draws would give 85%)."""
    margin_sd = 13.0
    edge = 0.385 * margin_sd             # P(margin > 0) = Phi(0.385) ~ 65%
    pools = FakePools(_strength(KC=edge), n_iter=4000, sd=margin_sd)
    pools.pools["KC|NE"] = pools._simulate("KC", "NE")
    rng = np.random.default_rng(2)
    wins = sum(P._winner(pools, "KC", "NE", rng) == "KC" for _ in range(20000)) / 20000
    assert abs(wins - 0.65) < 0.03


def test_much_stronger_team_wins_title_more_but_not_always():
    n = 600
    seeds = [{"AFC": AFC, "NFC": NFC}] * n
    tal, _ = P.play_bracket(seeds, FakePools(_strength(BUF=9.0)), np.random.default_rng(3))
    champ = tal["BUF"]["champion"] / n
    assert 0.15 < champ < 0.55           # strong favorite, but never the ~80% the 11-draw vote produced


def test_pair_cap_reports_skipped_pairs():
    seeds = [{"AFC": AFC, "NFC": NFC}] * 5
    tal, skipped = P.play_bracket(seeds, FakePools(_strength()), np.random.default_rng(4), max_new=2)
    assert len(skipped) > 0 and sum(v["champion"] for v in tal.values()) == 5


def test_merge_into_summaries_overwrites_odds_and_adds_ties(tmp_path):
    csv = tmp_path / "s.csv"
    pd.DataFrame({"Team": ["NYG", "CIN"], "Wins_Expected": [1.0, 1.0], "Losses_Expected": [1.0, 1.0],
                  "Division_%": [0.0, 0.0], "Playoffs_%": [0.0, 0.0], "Divional_%": [0.0, 0.0],
                  "Conference_%": [0.0, 0.0], "SuperBowl_%": [0.0, 0.0], "Champion_%": [0.0, 0.0]}).to_csv(csv, index=False)
    st = {"seed_counts": np.array([0, 3000, 0, 0, 0, 0, 0, 0]), "div_wins": 0, "picks": np.zeros(32), "w": 0, "l": 0, "t": 0}
    summaries = [
        B.team_summary("NYG", st, 3000, "3-4-1", {"w": 7.2, "l": 8.8, "t": 1.0}, {"champion": 30}, 1),
        B.team_summary("CIN", st, 3000, "5-2", {"w": 13.6, "l": 3.4, "t": 0.0}, {"champion": 900, "super_bowl": 1500}, 0),
    ]
    B.merge_into_summaries(summaries, {"NYG": 1}, path=str(csv))
    out = pd.read_csv(csv).set_index("Team")
    assert out.loc["NYG", "Ties_Real"] == 1 and out.loc["CIN", "Ties_Real"] == 0
    assert abs(out.loc["NYG", "Wins_Expected"] - 7.7) < 1e-9 and abs(out.loc["NYG", "Losses_Expected"] - 9.3) < 1e-9
    assert out.loc["CIN", "Champion_%"] == 30.0 and out.loc["CIN", "SuperBowl_%"] == 50.0
