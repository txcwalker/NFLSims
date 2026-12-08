"""Engine-simulated head-to-head pools for hypothetical PLAYOFF matchups, plus the bracket itself.

Inputs:  team pairs (any two of the 32 clubs) requested by the season Monte Carlo in
         build_rest_of_season_picture_2026.py; the season-long roster tree (data/current_rosters) via
         BatchSimulator, exactly like every regular-season game in run_full_season_sim_2026.py.
Outputs: PairPools -- a disk-cached set of per-pair score-margin pools (data/interim/playoff_pair_pools_2026.npz);
         play_bracket() -- who reaches/wins each round of one simulated postseason.
Purpose: Cam's rule (2026-11-07): a playoff game is decided the SAME way a regular-season game is -- ONE random
         draw from the engine's simulated iterations of that matchup (the draw's winner wins), so the favorite
         wins at exactly its simulated win probability. (The retired method took the majority of 11 draws,
         which turns a 65% favorite into 85% and gave Cincinnati an 81% title chance.)

Notes:   * The engine has essentially no home-field advantage (a least-squares fit over the season's 272 simulated
           games gives ~ -0.1 pts), so one pool per UNORDERED pair serves either venue; the pool is simulated with the
           alphabetically-first team as "away". If the engine ever gains a real home edge, key pools by (away, home).
         * Pools are rebuilt from scratch when any roster / DNA / engine input is newer than the cache (same inputs
           the regular-season cache watches), and saved after every new pair so an interrupted run resumes.
         * Playoff games never tie: a tied draw is decided by a coin flip (overtime is not simulated separately).
"""
import glob
import os
import sys
import time
from collections import Counter

import numpy as np

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
SIM_YEAR = 2026
POOL_PATH = os.path.join(ROOT, "data", "interim", f"playoff_pair_pools_{SIM_YEAR}.npz")
N_PAIR_ITER = 500   # engine iterations per pair: ~8 s each (about 4.5 s is fixed engine start-up)


def _inputs_signature():
    """Newest modification time (ns) among everything a simulated game depends on."""
    globs = [
        os.path.join(ROOT, "data", "current_rosters", f"*_traits_{SIM_YEAR}.json"),
        os.path.join(ROOT, "data", "dna", "*.json"),
        os.path.join(ROOT, "data", "dna", "*.csv"),
        os.path.join(ROOT, "src", "nfl_sim", "game_engine.py"),
    ]
    return max((os.stat(p).st_mtime_ns for g in globs for p in glob.glob(g)), default=0)


class PairPools:
    """Disk-cached margin pools: margin[a, b] = (a's score - b's score) per engine iteration.

    Inputs:  path -- npz cache file; n_iter -- engine iterations per new pair.
    Outputs: .margins(a, b) -> np.ndarray (a minus b), simulating the pair on first request.
    Purpose: lets the season Monte Carlo ask "who wins A vs B?" thousands of times while the engine only runs
             once per distinct pair.
    """

    def __init__(self, path=POOL_PATH, n_iter=N_PAIR_ITER):
        self.path, self.n_iter = path, n_iter
        self.signature = _inputs_signature()
        self.pools = {}      # "A|B" (A < B alphabetically) -> int16 array of (A - B) margins
        self.new_pairs = 0
        if os.path.exists(path):
            with np.load(path, allow_pickle=False) as z:
                if int(z["signature"]) == self.signature and int(z["n_iter"]) == n_iter:
                    self.pools = {k: z[k] for k in z.files if "|" in k}
                else:
                    print("  playoff pair pools are older than the roster/DNA/engine inputs -- rebuilding.", flush=True)

    def save(self):
        tmp = self.path + ".tmp.npz"
        np.savez_compressed(tmp, signature=np.int64(self.signature), n_iter=np.int64(self.n_iter), **self.pools)
        os.replace(tmp, self.path)

    def _simulate(self, a, b):
        """Run the real engine for a (away) at b (home) and return (a - b) margins."""
        sys.path.insert(0, ROOT)
        from src.nfl_sim.batch import BatchSimulator  # heavy import, only when a pair is actually missing
        batch = BatchSimulator(a, b, year=SIM_YEAR)
        game_df, _ = batch.run_batch(iterations=self.n_iter, vectorized=True)
        return (game_df["away_score"] - game_df["home_score"]).to_numpy(dtype=np.int16)

    def ensure(self, pair_counts, max_new=None):
        """Simulate the pairs in `pair_counts` (Counter of (A, B) with A < B) that are not cached yet,
        most-requested first. Returns the list of pairs that were skipped because `max_new` was reached."""
        missing = [p for p, _ in pair_counts.most_common() if f"{p[0]}|{p[1]}" not in self.pools]
        skipped = []
        t0 = time.time()
        for i, (a, b) in enumerate(missing):
            if max_new is not None and self.new_pairs >= max_new:
                skipped = missing[i:]
                break
            self.pools[f"{a}|{b}"] = self._simulate(a, b)
            self.new_pairs += 1
            self.save()
            print(f"  playoff pair {self.new_pairs}: {a} vs {b}  ({i + 1}/{len(missing)} needed, "
                  f"{time.time() - t0:.0f}s)", flush=True)
        return skipped

    def margins(self, a, b):
        """(a - b) margins for any ordered pair; the pair must already be cached."""
        if a < b:
            return self.pools[f"{a}|{b}"]
        return -self.pools[f"{b}|{a}"]


def seed_pairs(seeds_by_season):
    """Round-1 (wild card) pairs for every season -- known from the seeds alone, before any playoff game."""
    c = Counter()
    for seasons in seeds_by_season:
        for conf in ("AFC", "NFC"):
            s = seasons[conf]
            for hi, lo in ((1, 6), (2, 5), (3, 4)):     # 0-indexed: seed 2 v 7, 3 v 6, 4 v 5
                c[tuple(sorted((s[hi], s[lo])))] += 1
    return c


def _winner(pools, a, b, rng):
    """One random draw from the (a, b) pool decides the game; a tied draw is a coin flip."""
    m = pools.margins(a, b)
    d = m[rng.integers(0, len(m))]
    if d > 0:
        return a
    if d < 0:
        return b
    return a if rng.random() < 0.5 else b


def play_bracket(seeds_by_season, pools, rng, max_new=None):
    """Play every simulated season's postseason round by round.

    Inputs:  seeds_by_season -- list (one per season) of {"AFC": [team of seed 1..7], "NFC": [...]};
             pools -- PairPools; rng -- numpy Generator; max_new -- cap on engine pair simulations (None = no cap).
    Outputs: (tallies, skipped) -- tallies[team] = {"div_round", "conf_game", "super_bowl", "champion"} season
             counts (div_round = reached the divisional round, i.e. won the wild card or had the bye);
             skipped = pairs left unsimulated by the cap (their games fall back to a 50/50 coin and the
             caller should warn).
    Purpose: wild card (2v7, 3v6, 4v5; #1 bye) -> divisional (#1 vs lowest remaining, other two meet) ->
             conference championship -> Super Bowl, each a single draw per game. All of a round's pairs are
             requested together so the engine only simulates each pair once.
    """
    tallies = {}

    def bump(team, key):
        tallies.setdefault(team, {"div_round": 0, "conf_game": 0, "super_bowl": 0, "champion": 0})[key] += 1

    skipped_all = set(pools.ensure(seed_pairs(seeds_by_season), max_new))

    def safe_winner(a, b):
        if f"{min(a, b)}|{max(a, b)}" not in pools.pools:        # skipped by the cap
            skipped_all.add((min(a, b), max(a, b)))
            return a if rng.random() < 0.5 else b
        return _winner(pools, a, b, rng)

    # Round 1 for every season / conference; collect round-2 pairs as we go.
    survivors = []     # per season: {"AFC": [teams ordered by seed, bye first], ...}
    for seasons in seeds_by_season:
        cur = {}
        for conf in ("AFC", "NFC"):
            s = seasons[conf]
            alive = [s[0]] + [safe_winner(s[hi], s[lo]) for hi, lo in ((1, 6), (2, 5), (3, 4))]
            alive.sort(key=s.index)
            cur[conf] = alive
            for t in alive:
                bump(t, "div_round")
        survivors.append(cur)

    # Divisional round: needs pairs that depend on round 1, so request them now.
    div_pairs = Counter()
    for cur in survivors:
        for conf in ("AFC", "NFC"):
            a = cur[conf]
            div_pairs[tuple(sorted((a[0], a[3])))] += 1
            div_pairs[tuple(sorted((a[1], a[2])))] += 1
    skipped_all |= set(pools.ensure(div_pairs, max_new))
    conf_games = []
    for cur in survivors:
        nxt = {}
        for conf in ("AFC", "NFC"):
            a = cur[conf]
            w = sorted([safe_winner(a[0], a[3]), safe_winner(a[1], a[2])], key=a.index)
            nxt[conf] = w
            for t in w:
                bump(t, "conf_game")
        conf_games.append(nxt)

    conf_pairs = Counter(tuple(sorted(n[c])) for n in conf_games for c in ("AFC", "NFC"))
    skipped_all |= set(pools.ensure(conf_pairs, max_new))
    champs = []
    for n in conf_games:
        ch = {c: safe_winner(n[c][0], n[c][1]) for c in ("AFC", "NFC")}
        for c in ("AFC", "NFC"):
            bump(ch[c], "super_bowl")
        champs.append(ch)

    sb_pairs = Counter(tuple(sorted((c["AFC"], c["NFC"]))) for c in champs)
    skipped_all |= set(pools.ensure(sb_pairs, max_new))
    for c in champs:
        bump(safe_winner(c["AFC"], c["NFC"]), "champion")
    return tallies, sorted(skipped_all)
