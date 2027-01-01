"""Cache for the ETR-mode contest field (the 5,000 public lineups /api/optimize
ranks your lineups against).

Why this exists (2026-12-20 profile): building the matched field costs ~26 s,
and the old cache key included every player's PROJECTION, so any projection
edit -- or any `uvicorn --reload` restart -- paid the 26 s again.

Design: the field is stored as WHO is in each lineup ((name, team) pairs), not
as player dicts. On every request the pairs are re-attached to that request's
own player dicts (`hydrate`), so a projection edit still flows into how the
field is SCORED (trial draws are rescaled by the dict's projection) while the
lineup membership is reused. The key therefore contains only what shapes
membership: the pool (name, team, salary, target ownership), the cap, K, and a
signature of the builder code + archetype params, so editing field_simulator.py
or the params JSON invalidates every stored field automatically.

Known approximation: `_team_environment_scores` (stack-worthiness) reads
projections, so a reused field keeps the environment ranking it was first built
with. Edits of a few points move it negligibly; a changed pool (someone
added/zeroed) or a changed ownership/salary builds a new field.

Entry points: EtrFieldCache.key / get / put, to_keys, hydrate.
Disk location (gitignored, regenerable; carries ETR-derived ownership, never
commit it): data/interim/etr_field_cache/<key>.json.
"""
import hashlib
import json
import os
from typing import Dict, List, Optional, Sequence, Tuple

PlayerKey = Tuple[str, str]


def code_signature(builder_source_path: str, arch_params: dict) -> str:
    """Inputs: path of the field-builder source file; the archetype params dict.
    Output: short hex digest (str).
    Purpose: any change to the builder code or its tunable params must make old
    stored fields unreachable, since they would no longer be what the code builds.
    """
    h = hashlib.md5()
    try:
        with open(builder_source_path, "rb") as f:
            h.update(f.read())
    except OSError:
        h.update(b"no-source")
    h.update(json.dumps(arch_params, sort_keys=True, default=str).encode())
    return h.hexdigest()[:12]


def to_keys(lineups: Sequence[Sequence[dict]]) -> List[List[PlayerKey]]:
    """Inputs: field lineups (lists of player dicts). Output: the same shape as
    [[(name, team), ...], ...]. Purpose: the compact, JSON-able form we store."""
    return [[(p["name"], p["team"]) for p in lu] for lu in lineups]


def hydrate(key_lineups: Sequence[Sequence[PlayerKey]], by_key: Dict[PlayerKey, dict]) -> List[List[dict]]:
    """Inputs: stored lineups of (name, team); {(name, team): current player dict}.
    Output: lineups of the CURRENT player dicts, in stored order.
    Purpose: re-attach this request's projections/percentile curves to a reused
    field. A lineup naming someone no longer in the pool is dropped (cannot
    happen while the key matches; guards against a hand-edited file)."""
    out = []
    for lu in key_lineups:
        row = [by_key.get((n, t)) for n, t in lu]
        if all(p is not None for p in row):
            out.append(row)
    return out


class EtrFieldCache:
    """Two-level (memory, then disk) store of field lineups as player keys.

    Inputs: disk_dir (str|None; None = memory only); memory_size and disk_keep
    (how many entries each level holds, oldest evicted first).
    Purpose: survive projection edits (key excludes projection) and server
    restarts (disk), keeping the 26 s field build to once per pool.
    """

    def __init__(self, disk_dir: Optional[str], memory_size: int = 4, disk_keep: int = 8):
        self.disk_dir = disk_dir
        self.memory_size = memory_size
        self.disk_keep = disk_keep
        self._mem: Dict[str, List[List[PlayerKey]]] = {}

    @staticmethod
    def key(week, salary_cap: int, K: int, members: Sequence[Tuple[str, str, int, float]], code_sig: str) -> str:
        """Inputs: week; cap; field size K; members = (name, team, salary,
        target ownership) for every pool player; code signature.
        Output: md5 hex key. Order of `members` does not matter."""
        sig = "|".join(f"{n}:{t}:{s}:{o}" for n, t, s, o in sorted(members, key=lambda m: (m[0], m[1])))
        return hashlib.md5(f"{week}|{salary_cap}|{K}|{code_sig}|{sig}".encode()).hexdigest()

    def _path(self, key: str) -> Optional[str]:
        return os.path.join(self.disk_dir, f"{key}.json") if self.disk_dir else None

    def get(self, key: str) -> Optional[List[List[PlayerKey]]]:
        """Output: stored lineups of (name, team), or None. Reads memory first,
        then disk (and promotes a disk hit into memory). A bad file is a miss."""
        if key in self._mem:
            return self._mem[key]
        path = self._path(key)
        if path and os.path.exists(path):
            try:
                with open(path, "r", encoding="utf-8") as f:
                    data = json.load(f)
                lineups = [[(n, t) for n, t in lu] for lu in data["lineups"]]
            except (OSError, ValueError, KeyError, TypeError) as e:
                print(f"etr_field_cache: unreadable {path}, rebuilding: {e}")
                return None
            self._remember(key, lineups)
            try:
                os.utime(path)  # recently used -> survives pruning
            except OSError:
                pass
            return lineups
        return None

    def put(self, key: str, lineups: List[List[PlayerKey]]) -> None:
        """Stores in memory and (atomically) on disk; prunes disk to disk_keep
        newest files. Disk failures are reported and ignored: the cache is an
        optimization, never a reason to fail a request."""
        self._remember(key, lineups)
        path = self._path(key)
        if not path:
            return
        try:
            os.makedirs(self.disk_dir, exist_ok=True)
            tmp = f"{path}.{os.getpid()}.tmp"
            with open(tmp, "w", encoding="utf-8") as f:
                json.dump({"lineups": lineups}, f)
            os.replace(tmp, path)
            # The file just written always stays (coarse filesystem timestamps can
            # tie); the rest are kept newest-first up to the limit.
            others = sorted((os.path.join(self.disk_dir, n) for n in os.listdir(self.disk_dir)
                             if n.endswith(".json") and os.path.join(self.disk_dir, n) != path),
                            key=os.path.getmtime, reverse=True)
            for old in others[max(self.disk_keep - 1, 0):]:
                os.remove(old)
        except OSError as e:
            print(f"etr_field_cache: could not write {path}: {e}")

    def _remember(self, key: str, lineups: List[List[PlayerKey]]) -> None:
        while len(self._mem) >= self.memory_size and key not in self._mem:
            self._mem.pop(next(iter(self._mem)))
        self._mem[key] = lineups
