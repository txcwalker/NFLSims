"""Player leaderboard and season history for the Post Mortem page.

Every standings export holds the WHOLE field, so anyone who played a contest
we downloaded can be totalled up: entries, buy-ins, winnings (from DK's saved
payout table for that contest), best finish. No sims are needed, so this works
for every username, not just the ones in config.json.

Two signals, kept apart (money is noisy, points are steadier):

  results   the "random-entry" test. For each contest a player is in, draw the
            same NUMBER of entries at random places of that contest's field,
            pay them from the real payout table, add up the contests, and
            repeat 1,000+ times. `luck_pct` is the share of those draws the
            player's real winnings beat; a random entrant beats ~50%. With
            thousands of players a few always sit at the top by chance, so
            this alone never says "skill". Top-heavy contests (Millionaire)
            are handled naturally -- their big prizes are in the draws too --
            and two filters take the edge off one huge result: leave
            Millionaire contests out, and ignore each player's biggest cash.
  scoring   `beat_t`: how far the average lineup beats the field in points,
            week after week, as a t-statistic across weeks (weeks are the
            independent unit). Points are far steadier than prizes.

`read()` combines them into Playing well / Likely lucky / No edge showing ...
a heuristic to start the conversation, not a ruling: the sample is only the
contests we downloaded.

Store (gitignored: public repo, money figures):

    data/postmortem/leaderboard/index.json    one record per standings file
    data/postmortem/leaderboard/<sha1>.parquet  per-user totals for that file
    data/postmortem/tracked.json              players added from the leaderboard

A file is re-read only when it, or its slate's payouts.json, changes. The
first build reads about 5 GB of standings and takes several minutes; it runs
in a background thread and the page shows progress.
"""
import glob
import hashlib
import json
import os
import re
import threading
import zlib
from typing import Any, Dict, List, Optional, Tuple

import numpy as np
import pandas as pd

from src.api import actual_bankroll as ab
from src.api.sim_replay_store import _ENTRY_NAME_SUFFIX_RE, saved_payout_table
from scripts.dfs_ownership.standings_parser import parse_filename

_REPO_ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
_PM_DIR = os.path.join(_REPO_ROOT, "data", "postmortem")
_LB_DIR = os.path.join(_PM_DIR, "leaderboard")
_ARCHIVE = os.path.join(_REPO_ROOT, "data", "dfs_ownership")
_TRACKED = os.path.join(_PM_DIR, "tracked.json")

# Bump to rebuild every file's totals after changing what they hold.
LB_VERSION = 1
SIMS = 1000                  # random-entry draws per player
CHART_SIMS = 2000            # draws behind the history chart's luck band
TOP1_SHARE = 0.01            # "top 1%" of a contest's field
TABLE_COLUMNS = ["user", "label", "n", "won", "best", "best_place", "beat_sum", "n_cash", "n_top1"]

_SCAN_LOCK = threading.Lock()
_SCAN = {"state": "idle", "done": 0, "total": 0, "error": None}
_MEM: Dict[str, Any] = {"stamp": None, "table": None, "contests": None}
_PAYOUT_VECTORS: Dict[str, np.ndarray] = {}


# ── per-contest totals ──────────────────────────────────────────────────────

def squash(name: str) -> str:
    """Contest name without digits or punctuation ("bubblescreen35" and
    "bubble_screen" are the same family)."""
    return re.sub(r"[^a-z]", "", str(name).lower())


def is_millionaire(name: str) -> bool:
    """Millionaire, Mini-Millionaire, Mega-Millionaire: the one-huge-prize contests."""
    return "millionaire" in squash(name)


def _base_username(entry_name: Any) -> str:
    return _ENTRY_NAME_SUFFIX_RE.sub("", str(entry_name or "")).strip()


def place_payouts(tiers: List[Dict[str, Any]]) -> np.ndarray:
    """Payout table -> array indexed by finishing place (index 0 unused = 0)."""
    last = max(int(t["rank_end"]) for t in tiers)
    out = np.zeros(last + 1)
    for t in tiers:
        out[int(t["rank_start"]): int(t["rank_end"]) + 1] = float(t["payout"])
    return out


def entry_winnings(ranks: np.ndarray, tiers: List[Dict[str, Any]]) -> np.ndarray:
    """What each entry is paid, ties splitting the pooled prizes (same rule as
    lineup_stats.split_tied_payout, done for the whole field at once).

    Inputs: ranks (int array, DK's place per entry), tiers (payout table).
    Output: dollars per entry (float array)."""
    per_place = place_payouts(tiers)
    size = max(int(ranks.max()), len(per_place)) + 2
    cum = np.cumsum(np.concatenate([per_place, np.zeros(size - len(per_place))]))
    shared = np.bincount(ranks, minlength=size)[ranks]
    last = np.minimum(ranks + shared - 1, len(cum) - 1)
    return (cum[last] - cum[ranks - 1]) / shared


def scan_file(path: str) -> Tuple[Dict[str, Any], pd.DataFrame]:
    """One standings file -> (meta, per-user totals).

    Output meta: where/what the contest is and whether money could be worked
    out (`has_payout` = a saved table matched, `final` = places are settled)."""
    folder = os.path.dirname(path)
    stem = os.path.splitext(os.path.basename(path))[0]
    parsed = parse_filename(stem)
    df = pd.read_csv(
        path, dtype=str, keep_default_na=False, encoding="utf-8-sig",
        usecols=lambda c: c.strip().lstrip("﻿").lower() in ("entryid", "entryname", "rank", "timeremaining"))
    df.columns = [c.strip().lstrip("﻿").lower() for c in df.columns]
    df = df[df["entryid"].str.strip() != ""].reset_index(drop=True)
    field = len(df)
    final = not (pd.to_numeric(df.get("timeremaining", pd.Series(dtype=str)), errors="coerce") > 0).any()
    rank = pd.to_numeric(df["rank"], errors="coerce")
    ok = rank.notna().to_numpy()
    ranks = rank[ok].astype(int).to_numpy()

    tiers = saved_payout_table(folder, stem, field) if field else None
    has_payout = bool(tiers) and final
    won = entry_winnings(ranks, tiers) if has_payout and len(ranks) else np.zeros(len(ranks))
    names = df["entryname"][ok]
    entries = pd.DataFrame({
        "label": names.map(_base_username).to_numpy(),
        "rank": ranks, "won": won,
        "beat": np.clip((field - ranks) / max(field - 1, 1), 0.0, 1.0),
        "cash": won > 0, "top1": ranks <= max(1, int(field * TOP1_SHARE)),
    })
    entries["user"] = entries["label"].str.lower()
    by_user = entries.groupby("user", sort=False)
    table = pd.DataFrame({
        "label": by_user["label"].first(), "n": by_user.size(), "won": by_user["won"].sum(),
        "best": by_user["won"].max(), "best_place": by_user["rank"].min(),
        "beat_sum": by_user["beat"].sum(), "n_cash": by_user["cash"].sum(), "n_top1": by_user["top1"].sum(),
    }).reset_index()
    prize = float(place_payouts(tiers).sum()) if tiers else None
    meta = {
        "name": parsed["contest_name"] if parsed else stem,
        "stem": stem, "fee": parsed["entry_fee"] if parsed else None,
        "max_entries": parsed["max_entries"] if parsed else None,
        "field": field, "has_payout": has_payout, "final": final, "prize_pool": prize,
        "first_prize": float(place_payouts(tiers)[1]) if tiers else None,
    }
    return meta, table[TABLE_COLUMNS]


# ── the cache: index + one parquet per file ─────────────────────────────────

def standings_paths(season: int) -> List[str]:
    """Every gradeable standings export (no salary snapshots, no battle royales)."""
    out = []
    for path in sorted(glob.glob(os.path.join(_ARCHIVE, str(season), "week_*", "*", "*.csv"))):
        stem = os.path.splitext(os.path.basename(path))[0]
        if stem != "salaries_prelock" and not stem.upper().startswith("BR_") and parse_filename(stem):
            out.append(path)
    return out


def _key(path: str) -> str:
    return os.path.relpath(path, _ARCHIVE).replace(os.sep, "/")


def _signature(path: str) -> list:
    return [LB_VERSION, ab._mtime(path), os.path.getsize(path),
            ab._mtime(os.path.join(os.path.dirname(path), "payouts.json"))]


def _table_path(key: str) -> str:
    return os.path.join(_LB_DIR, hashlib.sha1(key.encode()).hexdigest()[:20] + ".parquet")


def _index_path() -> str:
    return os.path.join(_LB_DIR, "index.json")


def load_index() -> Dict[str, Any]:
    if not os.path.exists(_index_path()):
        return {}
    try:
        with open(_index_path(), "r", encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return {}  # derived data: rebuild


def pending(season: int) -> List[str]:
    """Standings files whose totals are missing or out of date."""
    index = load_index()
    out = []
    for path in standings_paths(season):
        rec = index.get(_key(path))
        if not rec or rec["signature"] != _signature(path) or not os.path.exists(_table_path(_key(path))):
            out.append(path)
    return out


def _scan_all(season: int) -> None:
    """Background job: bring every file's totals up to date (index saved as it goes)."""
    try:
        todo = pending(season)
        with _SCAN_LOCK:
            _SCAN.update(state="running", done=0, total=len(todo), error=None)
        index = load_index()
        for i, path in enumerate(todo, 1):
            key = _key(path)
            meta, table = scan_file(path)
            os.makedirs(_LB_DIR, exist_ok=True)
            table.to_parquet(_table_path(key), index=False)
            week = int(key.split("/")[1].split("_")[1])
            slate = key.split("/")[2]
            index[key] = {"signature": _signature(path), "week": week, "slate": slate,
                          "format": "showdown" if slate.startswith("showdown_") else "classic", **meta}
            if i % 10 == 0 or i == len(todo):
                ab._atomic_write(_index_path(), json.dumps(index))
            with _SCAN_LOCK:
                _SCAN["done"] = i
        # Drop files that no longer exist.
        live = {_key(p) for p in standings_paths(season)}
        index = {k: v for k, v in index.items() if k in live}
        ab._atomic_write(_index_path(), json.dumps(index))
        with _SCAN_LOCK:
            _SCAN["state"] = "done"
    except Exception as exc:  # shown on the page instead of a silent stall
        with _SCAN_LOCK:
            _SCAN.update(state="error", error=f"{type(exc).__name__}: {exc}")


def ensure_scan(season: int) -> Dict[str, Any]:
    """Start the background scan when anything is out of date; return its status."""
    with _SCAN_LOCK:
        running = _SCAN["state"] == "running"
    if not running and pending(season):
        with _SCAN_LOCK:
            _SCAN.update(state="running", done=0, total=len(pending(season)), error=None)
        threading.Thread(target=_scan_all, args=(season,), daemon=True, name="leaderboard-scan").start()
    with _SCAN_LOCK:
        return dict(_SCAN)


def _frames(season: int) -> Tuple[Optional[pd.DataFrame], Optional[pd.DataFrame]]:
    """(contests, table): the index as a frame and every file's totals stacked,
    each row carrying its contest's integer id `c`. Cached until the index changes."""
    stamp = ab._mtime(_index_path())
    if _MEM["stamp"] != stamp or _MEM.get("season") != season:
        index = load_index()
        rows, tables = [], []
        for c, (key, rec) in enumerate(sorted(index.items())):
            if not os.path.exists(_table_path(key)):
                continue
            t = pd.read_parquet(_table_path(key))
            t["c"] = len(rows)
            tables.append(t)
            rows.append({"c": len(rows), "key": key, **{k: v for k, v in rec.items() if k != "signature"}})
        contests = pd.DataFrame(rows)
        if len(contests):
            contests["family"] = contests["name"].map(squash)
            contests["millionaire"] = contests["name"].map(is_millionaire)
        _MEM.update(stamp=stamp, season=season, contests=contests if len(rows) else None,
                    table=pd.concat(tables, ignore_index=True) if tables else None)
    return _MEM["contests"], _MEM["table"]


# ── filters and totals ──────────────────────────────────────────────────────

def select_contests(contests: pd.DataFrame, fmt: str = "all", min_fee: float = 0.0,
                    exclude_millionaire: bool = False, exclude: Optional[List[str]] = None,
                    week_from: int = 1, week_to: int = 99) -> pd.DataFrame:
    """The contests that count: money known (saved payout table, settled places)
    and passing the page's filters."""
    keep = contests["has_payout"] & contests["final"]
    keep &= contests["week"].between(week_from, week_to)
    if fmt in ("classic", "showdown"):
        keep &= contests["format"] == fmt
    keep &= contests["fee"].fillna(0) + 1e-9 >= min_fee
    if exclude_millionaire:
        keep &= ~contests["millionaire"]
    if exclude:
        keep &= ~contests["family"].isin([squash(x) for x in exclude])
    return contests[keep]


def _vector(contest: pd.Series) -> np.ndarray:
    """Place -> payout for one contest (cached; empty array if the table is gone)."""
    key = contest["key"]
    if key not in _PAYOUT_VECTORS:
        folder = os.path.join(_ARCHIVE, os.path.dirname(key))
        tiers = saved_payout_table(folder, contest["stem"], int(contest["field"]))
        _PAYOUT_VECTORS[key] = place_payouts(tiers) if tiers else np.zeros(1)
    return _PAYOUT_VECTORS[key]


def random_entry_draws(rows: List[Tuple[int, pd.Series, int]], sims: int,
                       seed: str) -> Tuple[np.ndarray, List[int], np.ndarray]:
    """Winnings a RANDOM entrant would have made from the same entries.

    Inputs: rows [(week, contest, n_entries)], sims, seed text (stable per
    player).
    Output: (matrix sims x weeks of winnings, the weeks in column order, each
    draw's single biggest cash -- subtract it to mirror "ignore the biggest cash").
    Each entry lands on a uniformly random place of the contest's field and is
    paid the table's amount for it (ties are rare enough to ignore here)."""
    rng = np.random.default_rng(zlib.crc32(seed.encode()))
    weeks = sorted({w for w, _c, _n in rows})
    col = {w: i for i, w in enumerate(weeks)}
    out = np.zeros((sims, len(weeks)))
    biggest = np.zeros(sims)
    for week, contest, n in rows:
        vec = _vector(contest)
        field = int(contest["field"])
        padded = np.append(vec, 0.0)
        places = rng.integers(1, field + 1, size=(sims, int(n)))
        paid = padded[np.minimum(places, len(vec))]
        out[:, col[week]] += paid.sum(axis=1)
        biggest = np.maximum(biggest, paid.max(axis=1))
    return out, weeks, biggest


def _percentile(draws: np.ndarray, value: float) -> float:
    return float((draws < value - 1e-6).mean() + 0.5 * (np.abs(draws - value) <= 1e-6).mean())


def verdict(luck_pct: Optional[float]) -> str:
    """Words for the random-entry percentile alone (see the module docstring).
    With thousands of players a few always land at the top by chance, so this
    never says "skill": read() combines it with the points signal."""
    if luck_pct is None:
        return ""
    if luck_pct >= 0.99:
        return "Top of the luck range"
    if luck_pct >= 0.95:
        return "Above the luck range"
    if luck_pct >= 0.80:
        return "Inside the luck range, high"
    if luck_pct >= 0.20:
        return "About average"
    return "Below a random entrant"


MIN_WEEKS_FOR_READ = 4   # fewer paid weeks than this: no verdict
SKILL_T = 2.0            # points signal: weekly average beat is this many standard errors above 50%
WEAK_T = 1.0             # below this there is no consistent scoring edge


def weekly_beat_t(week_beats: List[float]) -> Optional[float]:
    """t-statistic of a player's weekly average beat against 50%.

    Inputs: one average-beat figure (0..1, share of the field a lineup beat)
    per week played. Output: (mean - 0.5) / standard error across weeks, or
    None with fewer than 3 weeks or no spread. Weeks are the independent unit
    (a week's contests share games and a player pool), so this is deliberately
    stricter than treating every entry as independent."""
    if len(week_beats) < 3:
        return None
    arr = np.asarray(week_beats, dtype=float)
    spread = arr.std(ddof=1)
    if spread <= 0:
        return None
    return float((arr.mean() - 0.5) / (spread / np.sqrt(len(arr))))


def read(luck_pct: Optional[float], net: Optional[float], avg_beat: Optional[float],
         beat_t: Optional[float], weeks: int) -> str:
    """Lucky or playing well? Two separate signals:

    results   net profit and where it sits among random-entry outcomes (money
              is dominated by a few top-heavy prizes, so it is noisy)
    scoring   how far the average lineup beats the field, week after week
              (points, so far steadier than money)
    A heuristic to start the conversation, not a ruling: the sample is only
    the contests downloaded."""
    if weeks < MIN_WEEKS_FOR_READ or beat_t is None or avg_beat is None or luck_pct is None or net is None:
        return "Too few weeks"
    skilled = beat_t >= SKILL_T and avg_beat > 0.5
    no_edge = beat_t < WEAK_T
    paid = net > 0 and luck_pct >= 0.95
    if skilled and paid:
        return "Playing well"
    if skilled:
        return "Playing well, results behind" if net <= 0 else "Playing well, modest results"
    if paid and no_edge:
        return "Likely lucky"
    if paid:
        return "Mixed: good results, some edge"
    if net <= 0 and no_edge:
        return "No edge showing"
    return "Unclear"


def tracked_extra() -> List[str]:
    """Players added from the leaderboard (on top of config.json's tracked_users)."""
    if not os.path.exists(_TRACKED):
        return []
    with open(_TRACKED, "r", encoding="utf-8") as f:
        return [str(u) for u in (json.load(f) or [])]


def set_tracked(user: str, on: bool) -> List[str]:
    names = [u for u in tracked_extra() if u.lower() != user.lower()]
    if on:
        names.append(user)
    ab._atomic_write(_TRACKED, json.dumps(names, indent=2))
    return names


def _totals(table: pd.DataFrame, contests: pd.DataFrame, drop_best: bool) -> pd.DataFrame:
    """Per-player totals over the already-filtered contests."""
    sub = table[table["c"].isin(contests["c"])]
    fee = contests.set_index("c")["fee"]
    week = contests.set_index("c")["week"]
    sub = sub.assign(spent=sub["n"] * sub["c"].map(fee), week=sub["c"].map(week))
    sub["row_net"] = sub["won"] - sub["spent"]
    grouped = sub.groupby("user", sort=False)
    out = pd.DataFrame({
        "label": grouped["label"].first(), "contests": grouped.size(), "weeks": grouped["week"].nunique(),
        "entries": grouped["n"].sum(), "spent": grouped["spent"].sum(), "won": grouped["won"].sum(),
        "best_cash": grouped["best"].max(), "cashes": grouped["n_cash"].sum(), "top1": grouped["n_top1"].sum(),
        "beat_sum": grouped["beat_sum"].sum(),
    })
    out["won_counted"] = out["won"] - (out["best_cash"] if drop_best else 0.0)
    out["net"] = out["won_counted"] - out["spent"]
    out["roi"] = out["net"] / out["spent"].where(out["spent"] > 0)
    out["avg_beat"] = out["beat_sum"] / out["entries"]
    out["cash_rate"] = out["cashes"] / out["entries"]
    out["best_share"] = out["best_cash"] / out["won"].where(out["won"] > 0)
    weekly = sub.groupby(["user", "week"])["row_net"].sum()
    out["weeks_profit"] = (weekly > 0).groupby(level=0).sum().reindex(out.index).fillna(0).astype(int)
    by_week = sub.groupby(["user", "week"]).agg(beat=("beat_sum", "sum"), n=("n", "sum"))
    by_week["avg"] = by_week["beat"] / by_week["n"]
    stats = by_week.groupby(level=0)["avg"].agg(["mean", "std", "count"])
    stats["t"] = (stats["mean"] - 0.5) / (stats["std"] / np.sqrt(stats["count"]))
    out["beat_t"] = stats["t"].where((stats["count"] >= 3) & (stats["std"] > 0)).reindex(out.index)
    return out.reset_index()


def _status(season: int, contests: Optional[pd.DataFrame]) -> Dict[str, Any]:
    scan = ensure_scan(season)
    total = len(standings_paths(season))
    counted = int((contests["has_payout"] & contests["final"]).sum()) if contests is not None else 0
    return {"scan": scan, "files": total, "pending": len(pending(season)), "files_with_money": counted}


def leaderboard(season: int = 2026, fmt: str = "all", min_fee: float = 0.0, exclude_millionaire: bool = False,
                exclude: Optional[List[str]] = None, drop_best: bool = False, min_contests: int = 5,
                min_spent: float = 100.0, week_from: int = 1, week_to: int = 99, sort: str = "net",
                descending: bool = True, limit: int = 100, query: str = "",
                known: Optional[Dict[str, str]] = None) -> Dict[str, Any]:
    """The leaderboard rows plus what the filters left out.

    `known` {username lower: "me" | "pro"} marks the people the page cares about.
    Luck percentiles are worked out only for the rows returned."""
    contests, table = _frames(season)
    status = _status(season, contests)
    if contests is None or table is None:
        return {"status": status, "rows": [], "families": [], "n_players": 0}
    chosen = select_contests(contests, fmt, min_fee, exclude_millionaire, exclude, week_from, week_to)
    families = (contests[contests["has_payout"] & contests["final"]].groupby("family")
                .agg(contests=("c", "size"), name=("name", "first"), fee_low=("fee", "min"), fee_high=("fee", "max"))
                .reset_index().sort_values("contests", ascending=False))
    base = {"status": status, "n_contests": int(len(chosen)),
            "families": families.to_dict("records"), "known": known or {}}
    if chosen.empty:
        return {**base, "rows": [], "n_players": 0}
    totals = _totals(table, chosen, drop_best)
    totals = totals[(totals["contests"] >= min_contests) & (totals["spent"] >= min_spent)]
    if query:
        totals = totals[totals["user"].str.contains(query.lower(), regex=False)]
    base["n_players"] = int(len(totals))
    if sort not in totals.columns:
        sort = "net"
    totals = totals.sort_values(sort, ascending=not descending, na_position="last").head(limit)

    by_contest = chosen.set_index("c")
    sub = table[table["c"].isin(chosen["c"]) & table["user"].isin(totals["user"])]
    rows = []
    for rec in totals.to_dict("records"):
        mine = sub[sub["user"] == rec["user"]]
        draws, _weeks, biggest = random_entry_draws(_draw_rows(mine, by_contest), SIMS, rec["user"])
        total = draws.sum(axis=1) - (biggest if drop_best else 0.0)
        pct = _percentile(total, rec["won_counted"])
        rows.append({**{k: (None if (isinstance(v, float) and np.isnan(v)) else v) for k, v in rec.items()
                        if k not in ("beat_sum",)},
                     "luck_pct": pct, "verdict": verdict(pct),
                     "read": read(pct, rec["net"], rec["avg_beat"],
                                  None if pd.isna(rec["beat_t"]) else float(rec["beat_t"]), int(rec["weeks"])),
                     "random_net": float(total.mean() - rec["spent"]),
                     "who": (known or {}).get(rec["user"])})
    return {**base, "rows": rows}


def _draw_rows(mine: pd.DataFrame, by_contest: pd.DataFrame) -> List[Tuple[int, pd.Series, int]]:
    """[(week, contest row, n entries)] for one player's rows."""
    out = []
    for r in mine.itertuples():
        contest = by_contest.loc[r.c]
        out.append((int(contest["week"]), contest, int(r.n)))
    return out


def player_history(user: str, season: int = 2026, fmt: str = "all", min_fee: float = 0.0,
                   exclude_millionaire: bool = False, exclude: Optional[List[str]] = None,
                   drop_best: bool = False, week_from: int = 1, week_to: int = 99) -> Dict[str, Any]:
    """One player's season: week by week and contest by contest.

    Output: {found, label, summary, weeks[{week, ...}], contests[...], band}
    where band is the random-entry range of cumulative winnings after each
    week (10th / 50th / 90th percentile) for the chart's luck shading."""
    contests, table = _frames(season)
    status = _status(season, contests)
    if contests is None or table is None:
        return {"status": status, "found": False}
    user = user.strip().lower()
    mine = table[table["user"] == user]
    if mine.empty:
        return {"status": status, "found": False, "user": user}
    by_contest = contests.set_index("c")
    allowed = set(select_contests(contests, fmt, min_fee, exclude_millionaire, exclude, week_from, week_to)["c"])
    shown = by_contest.loc[mine["c"].unique()]
    if fmt != "all":
        shown = shown[shown["format"] == fmt]
    shown = shown[shown["week"].between(week_from, week_to) & (shown["fee"].fillna(0) + 1e-9 >= min_fee)]
    if exclude_millionaire:
        shown = shown[~shown["millionaire"]]
    if exclude:
        shown = shown[~shown["family"].isin([squash(x) for x in exclude])]

    contest_rows, money_rows = [], []
    for r in mine.itertuples():
        if r.c not in shown.index:
            continue
        c = by_contest.loc[r.c]
        counted = r.c in allowed
        fee = None if pd.isna(c["fee"]) else float(c["fee"])
        spent = r.n * (fee or 0)
        row = {"week": int(c["week"]), "slate": c["slate"], "name": c["name"], "stem": c["stem"], "fee": fee,
               "field": int(c["field"]), "max_entries": None if pd.isna(c["max_entries"]) else int(c["max_entries"]),
               "entries": int(r.n), "spent": float(spent),
               "won": float(r.won) if counted else None, "best_cash": float(r.best) if counted else None,
               "best_place": int(r.best_place), "avg_beat": float(r.beat_sum / r.n), "top1": int(r.n_top1),
               "cashes": int(r.n_cash) if counted else None, "counted": counted,
               "millionaire": bool(c["millionaire"])}
        contest_rows.append(row)
        if counted:
            money_rows.append((int(c["week"]), c, int(r.n)))
    contest_rows.sort(key=lambda x: (x["week"], x["slate"], -(x["fee"] or 0), x["name"]))

    weeks = []
    for week in sorted({r["week"] for r in contest_rows}):
        rs = [r for r in contest_rows if r["week"] == week]
        paid = [r for r in rs if r["counted"]]
        spent = sum(r["spent"] for r in paid)
        won = sum(r["won"] for r in paid)
        entries = sum(r["entries"] for r in rs)
        weeks.append({"week": week, "contests": len(rs), "counted": len(paid), "entries": entries,
                      "spent": spent, "won": won, "net": won - spent, "roi": (won - spent) / spent if spent else None,
                      "avg_beat": sum(r["avg_beat"] * r["entries"] for r in rs) / entries if entries else None,
                      "top1": sum(r["top1"] for r in rs), "best_cash": max((r["best_cash"] for r in paid), default=0.0)})
    best_cash = max((r["best_cash"] for r in contest_rows if r["counted"]), default=0.0)

    summary: Dict[str, Any] = {}
    band = None
    if money_rows:
        spent = sum(w["spent"] for w in weeks)
        won = sum(w["won"] for w in weeks)
        counted_won = won - (best_cash if drop_best else 0.0)
        draws, wk, biggest = random_entry_draws(money_rows, CHART_SIMS, user)
        total = draws.sum(axis=1) - (biggest if drop_best else 0.0)
        pct = _percentile(total, counted_won)
        cum = np.cumsum(draws, axis=1)
        spent_cum = np.cumsum([next((w["spent"] for w in weeks if w["week"] == k), 0.0) for k in wk])
        net_cum = cum - spent_cum
        band = {"weeks": wk, "p10": np.percentile(net_cum, 10, axis=0).tolist(),
                "p50": np.percentile(net_cum, 50, axis=0).tolist(), "p90": np.percentile(net_cum, 90, axis=0).tolist()}
        entries = sum(w["entries"] for w in weeks)
        summary = {"spent": spent, "won": won, "net": counted_won - spent, "roi": (counted_won - spent) / spent if spent else None,
                   "best_cash": best_cash, "best_share": best_cash / won if won > 0 else None,
                   "random_net": float(total.mean() - spent), "luck_pct": pct, "verdict": verdict(pct),
                   "weeks_profit": sum(1 for w in weeks if w["net"] > 0), "weeks_played": sum(1 for w in weeks if w["counted"]),
                   "entries": entries}
        # Net without the single biggest cash, always shown next to the headline.
        summary["net_without_best"] = won - best_cash - spent
        paid_weeks = [[r for r in contest_rows if r["week"] == w["week"] and r["counted"]]
                      for w in weeks if w["counted"]]
        week_beats = [sum(r["avg_beat"] * r["entries"] for r in rs) / sum(r["entries"] for r in rs) for rs in paid_weeks]
        summary["avg_beat"] = (sum(b * sum(r["entries"] for r in rs) for b, rs in zip(week_beats, paid_weeks))
                               / sum(r["entries"] for rs in paid_weeks for r in rs))
        summary["beat_t"] = weekly_beat_t(week_beats)
        summary["read"] = read(pct, counted_won - spent, summary["avg_beat"], summary["beat_t"], len(week_beats))
    label = str(mine["label"].iloc[0])
    return {"status": status, "found": True, "user": user, "label": label, "summary": summary, "weeks": weeks,
            "contests": contest_rows, "band": band, "drop_best": drop_best}
