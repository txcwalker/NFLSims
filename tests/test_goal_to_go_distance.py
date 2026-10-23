"""
tests/test_goal_to_go_distance.py
=================================
# Status: live | 2026-10-23

Regression tests for the goal-to-go distance cap in game_engine.py.

Bug (found 2026-10-23, docs/eda_outputs/touchdown_lengths/README.md): the engine set
`distance = 10` after every first down / kickoff / possession change regardless of field
position, so 69.5% of sim snaps inside the opponent's 10 had a distance-to-go larger than
the yards remaining (real NFL: 0%). Play selection, the completion/air-yards/YAC/rush
models and the 4th-down decision all read that distance. The invariant now enforced is
`1 <= distance <= max(yardline_100, 1)` for every live lane at the start of each play.

Run from repo root:
    venv\\Scripts\\python.exe -m pytest tests/test_goal_to_go_distance.py -v
"""

import os
import sys
import unittest

import numpy as np

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from src.nfl_sim.batch import BatchSimulator
from src.nfl_sim.game_engine import NFLGameEngine


def _make_engine(n=100):
    """Inputs: n lanes. Output: a 2025 DAL @ PHI engine built exactly like the audit scripts do."""
    batch = BatchSimulator("DAL", "PHI", year=2025)
    return NFLGameEngine("DAL", "PHI", year=2025, dna=batch.dna, team_coaches=batch.team_coaches,
                         rosters=batch.rosters, trench_tiers=batch.trench_tiers, N=n)


class TestGoalToGoDistance(unittest.TestCase):
    """Purpose: lock in that distance-to-go can never exceed the yards to the goal line."""

    @classmethod
    def setUpClass(cls):
        np.random.seed(7)
        cls.eng = _make_engine(100)

    def test_cap_helper_unit(self):
        """First down at the 3 -> goal-to-go (distance 3); distance already smaller is untouched."""
        e = self.eng
        e.yardline_100[:6] = [3, 10, 50, 1, 0, 8]
        e.distance[:6] = [10, 10, 10, 10, 10, 2]
        e._cap_distance_to_goal()
        self.assertEqual(e.distance[:6].tolist(), [3, 10, 10, 1, 1, 2])

    def test_invariant_holds_every_step(self):
        """Simulate full games; after every play step distance <= max(yardline_100, 1) on live lanes."""
        e = _make_engine(100)
        goal_line_snaps = 0
        for _ in range(450):
            if np.all(e.game_over):
                break
            e.simulate_play_step()
            live = ~e.game_over
            limit = np.maximum(e.yardline_100, 1)
            bad = live & ((e.distance > limit) | (e.distance < 1))
            self.assertFalse(bad.any(),
                             f"{int(bad.sum())} lanes violate distance<=yardline: "
                             f"yl={e.yardline_100[bad][:5]} dist={e.distance[bad][:5]}")
            goal_line_snaps += int((live & (e.yardline_100 <= 10)).sum())
        self.assertGreater(goal_line_snaps, 0, "test never reached the goal line; invariant untested")


if __name__ == "__main__":
    unittest.main()
