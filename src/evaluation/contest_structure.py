"""Contest payout-structure analytics (2026-10-14): what a DK contest's saved
payout table says about the contest BEFORE any lineup is scored -- where the
money sits, how many cash, what DK keeps.

Feeds Evaluation > Contests (GET /api/eval/contest_structures ->
frontend/src/components/ContestStructuresEval.jsx). Input is the real DK payout
tables that scripts/dfs_ownership/snapshot_contest_payouts.py saves to
data/dfs_ownership/<year>/week_<NN>/<slate>/payouts.json (rank-by-rank
tiers + prize pool + capacity), plus -- for the "post-lock" view -- the real
field size read from the slate's downloaded standings CSV.

Two views per contest, both always labeled:
  PRE-LOCK  field = DK's capacity ("max entries"), the contest as listed.
  POST-LOCK field = entries that actually existed (standings CSV rows). A
            guaranteed contest that didn't fill (Wk5 Wildcat: 3,832 of 4,170)
            keeps the same payout table, so its cash %, top-1% cutoff and rake
            all move. None when there is no standings file for the contest.

Definitions (all on the field of that view):
  cash_pct         paying positions / field.
  top1_share       share of the paid pool going to rank 1;  top10_share: ranks
                   1-10;  top1pct_share: the top ceil(1% of field) entries.
  rake_pct         DK's cut = (fees collected - pool) / fees collected, floored
                   at 0. Fees collected = entry fee x field.
  overlay          when the pool exceeds the fees collected, DK is paying out of
                   its own pocket: overlay_usd = pool - fees, shown separately,
                   and expressed as overlay_entries (= overlay / fee), the
                   number of entries' worth of fees missing. Per Cam, the
                   overlay is treated as unfilled entries paying the rake --
                   so rake_pct is never negative and the shortfall is not
                   hidden.
  min_cash_x       the lowest cash / entry fee (1.0x = min cash only returns
                   the fee; 2.0x = a "2x min cash" structure).

Pure functions + one directory loader; no FastAPI imports.
"""
from __future__ import annotations

import glob
import json
import math
import os
import re
from typing import Any, Optional

import pandas as pd

BASE_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
ARCHIVE = os.path.join(BASE_DIR, "data", "dfs_ownership")


def tier_rows(tiers: list, pool: float, cap_n: int, actual_n: Optional[int]) -> list:
    """Payout tiers -> display rows with the money-per-window columns.

    Inputs:  tiers [{rank_start, rank_end, payout}] (payout per entry),
             pool (prize pool, $), cap_n (capacity), actual_n (real field or None).
    Output:  [{rank_start, rank_end, spots, payout, total, pct_pool,
             cum_pct_pool, cum_pct_field_pre, cum_pct_field_post}]. pct_pool is
             over the table's own total so it always sums to 100 even if DK's
             headline pool differs slightly (reported separately as table_total).
    """
    total = sum(t["payout"] * (t["rank_end"] - t["rank_start"] + 1) for t in tiers) or 1.0
    rows, cum = [], 0.0
    for t in sorted(tiers, key=lambda x: x["rank_start"]):
        spots = t["rank_end"] - t["rank_start"] + 1
        amt = t["payout"] * spots
        cum += amt
        rows.append({
            "rank_start": t["rank_start"], "rank_end": t["rank_end"], "spots": spots,
            "payout": t["payout"], "total": round(amt, 2),
            "pct_pool": round(100 * amt / total, 2), "cum_pct_pool": round(100 * cum / total, 2),
            "cum_pct_field_pre": round(100 * t["rank_end"] / cap_n, 2) if cap_n else None,
            "cum_pct_field_post": round(100 * t["rank_end"] / actual_n, 2) if actual_n else None,
        })
    return rows


def paid_through(tiers: list, k: int) -> float:
    """Total dollars paid to ranks 1..k (k may fall inside a tier)."""
    out = 0.0
    for t in tiers:
        lo, hi = t["rank_start"], min(t["rank_end"], k)
        if hi >= lo:
            out += (hi - lo + 1) * t["payout"]
    return out


def view_stats(tiers: list, prize_pool: float, entry_fee: float, field_n: int) -> dict:
    """Structure stats of one contest on one field size (see module docstring).

    Inputs:  tiers, prize_pool ($), entry_fee ($), field_n (entries in this view).
    Output:  dict -- field, paying, cash_pct, top1_share/top10_share/top1pct_share
             (% of the paid pool), top1pct_entries, fees_collected, rake_pct,
             rake_usd, overlay_usd, overlay_entries, min_cash_x.
    """
    total = sum(t["payout"] * (t["rank_end"] - t["rank_start"] + 1) for t in tiers) or 1.0
    paying = max(t["rank_end"] for t in tiers)
    k1 = max(1, math.ceil(0.01 * field_n))
    fees = entry_fee * field_n
    gap = fees - prize_pool
    return {
        "field": field_n, "paying": paying,
        "cash_pct": round(100 * paying / field_n, 2) if field_n else None,
        "top1_share": round(100 * paid_through(tiers, 1) / total, 2),
        "top10_share": round(100 * paid_through(tiers, 10) / total, 2),
        "top1pct_entries": k1,
        "top1pct_share": round(100 * paid_through(tiers, k1) / total, 2),
        "fees_collected": round(fees, 2),
        "rake_usd": round(max(0.0, gap), 2),
        "rake_pct": round(100 * max(0.0, gap) / fees, 2) if fees else None,
        "overlay_usd": round(max(0.0, -gap), 2),
        "overlay_entries": round(max(0.0, -gap) / entry_fee, 1) if entry_fee else None,
        "min_cash_x": round(min(t["payout"] for t in tiers) / entry_fee, 2) if entry_fee else None,
    }


def standings_field_sizes(year: int, week: int, slate_dir: str, base_dir: str = BASE_DIR) -> dict:
    """{csv stem: number of entries} for every standings CSV in a slate folder.

    Reads only the Rank column (the 85MB mini-MAX file would otherwise be slow)
    and caches the counts by file mtime in data/eval/<year>/contest_field_sizes.json,
    so only new/changed files are ever re-read."""
    cache_path = os.path.join(base_dir, "data", "eval", str(year), "contest_field_sizes.json")
    try:
        cache = json.load(open(cache_path))
    except (OSError, json.JSONDecodeError):
        cache = {}
    out, dirty = {}, False
    for p in glob.glob(os.path.join(slate_dir, "*.csv")):
        name = os.path.basename(p)
        if name == "salaries_prelock.csv":
            continue
        key = os.path.relpath(p, base_dir).replace("\\", "/")
        mt = os.path.getmtime(p)
        hit = cache.get(key)
        if not hit or hit.get("mtime") != mt:
            try:
                col = pd.read_csv(p, usecols=lambda c: c.strip().lstrip("﻿").lower() == "rank",
                                  dtype=str, keep_default_na=False, encoding="utf-8-sig")
                n = int(pd.to_numeric(col.iloc[:, 0], errors="coerce").notna().sum())
            except (ValueError, pd.errors.ParserError, OSError):
                continue
            hit = cache[key] = {"mtime": mt, "n": n}
            dirty = True
        out[os.path.splitext(name)[0]] = hit["n"]
    if dirty:
        os.makedirs(os.path.dirname(cache_path), exist_ok=True)
        json.dump(cache, open(cache_path, "w"))
    return out


def _csv_for_contest(stem: str, csv_stems: list) -> Optional[str]:
    """Same matching ladder as sim_replay_store.saved_payout_table, reversed:
    exact stem, then same price+xmax with a punctuation-insensitive name."""
    if stem in csv_stems:
        return stem
    squash = lambda s: re.sub(r"[^a-z0-9]", "", s.lower())  # noqa: E731
    name, _, xmax = stem.rpartition("_")
    name, _, price = name.rpartition("_")
    tail = f"_{price}_{xmax}"
    for c in csv_stems:
        if c.endswith(tail) and squash(c[: -len(tail)]) == squash(name):
            return c
    return None


def contest_record(c: dict, actual_n: Optional[int]) -> dict:
    """One saved contest + (optional) real field size -> the page's card payload."""
    cap_n = int(c.get("max_entries") or 0)
    fee, pool, tiers = float(c["entry_fee"]), float(c["prize_pool"]), c["tiers"]
    return {
        "contest_id": c.get("contest_id"), "name": c.get("name"), "stem": c.get("stem"),
        "entry_fee": fee, "prize_pool": pool, "capacity": cap_n,
        "entries_per_user": c.get("max_entries_per_user"),
        "table_total": round(sum(t["payout"] * (t["rank_end"] - t["rank_start"] + 1) for t in tiers), 2),
        "actual_field": actual_n,
        "pre": view_stats(tiers, pool, fee, cap_n) if cap_n else None,
        "post": view_stats(tiers, pool, fee, actual_n) if actual_n else None,
        "tiers": tier_rows(tiers, pool, cap_n, actual_n),
    }


def load_week(year: int, week: int, base_dir: str = BASE_DIR) -> dict:
    """Every saved contest for a week, grouped by slate, with pre/post stats.

    Output: {"year", "week", "slates": [{"slate_id", "contests": [...]}]}. A
    contest gets its post-lock view only when a standings CSV maps to it; when
    two saved contests share a stem, the CSV goes to the one whose capacity is
    closest to the CSV's entry count (the other keeps pre-lock only)."""
    wk_dir = os.path.join(base_dir, "data", "dfs_ownership", str(year), f"week_{week:02d}")
    slates = []
    for path in sorted(glob.glob(os.path.join(wk_dir, "*", "payouts.json"))):
        slate_dir = os.path.dirname(path)
        doc = json.load(open(path))
        sizes = standings_field_sizes(year, week, slate_dir, base_dir)
        by_csv: dict = {}
        for c in doc.get("contests", []):
            csv = _csv_for_contest(c.get("stem", ""), list(sizes))
            if csv:
                by_csv.setdefault(csv, []).append(c)
        owner = {}  # contest_id -> real field size, for the best-matching contest per CSV
        for csv, cands in by_csv.items():
            best = min(cands, key=lambda c: abs(int(c.get("max_entries") or 0) - sizes[csv]))
            owner[best["contest_id"]] = sizes[csv]
        contests = [contest_record(c, owner.get(c["contest_id"])) for c in doc.get("contests", [])]
        contests.sort(key=lambda r: (-r["prize_pool"], r["name"] or ""))
        slates.append({"slate_id": doc.get("slate_id") or os.path.basename(slate_dir),
                       "n_contests": len(contests), "contests": contests})
    # main slate first, then showdowns alphabetically
    slates.sort(key=lambda s: (s["slate_id"] != "main_slate", s["slate_id"]))
    return {"year": year, "week": week, "slates": slates}


def available_weeks(year: int, base_dir: str = BASE_DIR) -> list:
    """Weeks that have at least one payouts.json saved."""
    out = set()
    for p in glob.glob(os.path.join(base_dir, "data", "dfs_ownership", str(year), "week_*", "*", "payouts.json")):
        out.add(int(os.path.basename(os.path.dirname(os.path.dirname(p))).split("_")[1]))
    return sorted(out)


def main_slate_history(year: int, base_dir: str = BASE_DIR) -> dict:
    """{stem: [{week, name, entry_fee, prize_pool, capacity, + pre-lock stats}]}
    for the main slate across all saved weeks -- the same recurring contest
    week to week, to see how its structure moves. Pre-lock stats only (the
    comparable, always-available view). Contests sharing a stem in one week
    (e.g. a $60K and a $40K Screen Pass) each get their own row."""
    hist: dict = {}
    for p in sorted(glob.glob(os.path.join(base_dir, "data", "dfs_ownership", str(year), "week_*", "main_slate", "payouts.json"))):
        wk = int(os.path.basename(os.path.dirname(os.path.dirname(p))).split("_")[1])
        for c in json.load(open(p)).get("contests", []):
            cap = int(c.get("max_entries") or 0)
            if not cap:
                continue
            s = view_stats(c["tiers"], float(c["prize_pool"]), float(c["entry_fee"]), cap)
            hist.setdefault(c["stem"], []).append({
                "week": wk, "name": c["name"], "entry_fee": c["entry_fee"], "prize_pool": c["prize_pool"],
                "capacity": cap, **{k: s[k] for k in ("cash_pct", "rake_pct", "top1_share", "top10_share",
                                                      "top1pct_share", "overlay_usd", "min_cash_x")}})
    return hist


def web_payload(year: int, week: int, base_dir: str = BASE_DIR) -> dict:
    """Everything the Contests page needs for one week."""
    data = load_week(year, week, base_dir)
    data["available_weeks"] = available_weeks(year, base_dir)
    data["history"] = main_slate_history(year, base_dir)
    return data
