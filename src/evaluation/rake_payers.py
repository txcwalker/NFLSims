"""Rake payers (2026-10-14): how much of a contest's field is "dead money" by
our own sims -- entries so weak they essentially never compete for the top.

Question (Cam): what share of a contest's entries sim so poorly that they pay
the rake every time and make it easier for everyone else to make money -- and
how does that share compare with the contest's actual rake % as stakes rise?
Expectation to test: higher than the rake at low stakes, falling at higher stakes.

Method. For one settled classic contest:
  1. Read the real field from its standings CSV (every entry's Lineup string).
  2. Score EVERY field lineup in EVERY one of the week's 10,000 sim iterations
     (data/interim/dfs_week_N_players.parquet, dk_score per player x iteration;
     iteration i is one self-contained simulated slate, so a lineup's players
     stay correlated and all entries are ranked within the SAME iteration).
  3. In each iteration, find the score that ranks at the edge of a "competing
     for the top" zone: the top 0.1% of the field (and, looser, the top 1%).
  4. For each entry count the iterations in which it reached that zone.
  RAKE PAYER = zero such iterations out of 10,000 (strict zone: top 0.1%).
  An average entry reaches the 0.1% zone ~10 times in 10,000 (by construction),
  so zero is a real signal, not noise. The looser top-1% version is reported
  alongside, plus the share holding under 10% of a fair share, and the
  histogram of hit rates relative to a fair share.

Practical choices (all reported in the output so nothing is hidden):
  - Large fields are sampled: up to `sample_n` entries are drawn (seeded) and
    the zone thresholds + shares are computed within the sample. Quantile
    thresholds and shares from a 40K random sample are unbiased estimates of
    the full field's; `sampled` says whether that happened.
  - A lineup containing a player the sim doesn't have (inactive, bye, kicker)
    can't be scored fairly -- scoring that slot 0 would fake a rake payer. Those
    entries are EXCLUDED from the shares and counted in `n_unscorable`.
  - Classic main-slate contests only for now: showdown lineups hold kickers,
    which the sim doesn't carry per-iteration.
  - "Rake payer" is a statement about OUR sim's view of a lineup, not about
    the real result; it is only as trustworthy as the sim.

Output per contest feeds Evaluation > Contests (GET /api/eval/rake_payers ->
data/eval/<year>/rake_payers/week_NN.json, produced by
scripts/evaluation/run_rake_payers.py; the API only reads the file because the
compute is heavy).
"""
from __future__ import annotations

import json
import math
import os
import re
import time
from typing import Optional

import numpy as np
import pandas as pd

from src.evaluation import contest_structure
from src.evaluation.line_history import BASE_DIR

# zone name -> fraction of the field that counts as "competing for the top"
ZONES = {"top_0.1pct": 0.001, "top_1pct": 0.01}
STRICT_ZONE = "top_0.1pct"
# bins for hit rate relative to a fair share (fair = the zone fraction itself)
REL_BINS = [("0 (never)", 0.0, 0.0), ("0–0.1x", 0.0, 0.1), ("0.1–0.5x", 0.1, 0.5),
            ("0.5–1x", 0.5, 1.0), ("1–2x", 1.0, 2.0), ("2–5x", 2.0, 5.0), ("5x+", 5.0, 1e9)]


def out_path(year: int, week: int, base_dir: str = BASE_DIR) -> str:
    return os.path.join(base_dir, "data", "eval", str(year), "rake_payers", f"week_{int(week):02d}.json")


def analyze_field(lineups: list, sim_scores: dict, n_iter: int, fracs: dict = None,
                  chunk: int = 250) -> dict:
    """Zone-hit counts for every scorable lineup in a field.

    Inputs:
      lineups    list of lineups, each a tuple of (player_key, multiplier)
                 (same shape sim_replay_field._lineup_keys returns); duplicates
                 are fine and count once each (one per real entry).
      sim_scores {player_key: float array (n_iter,)} -- per-iteration DK score.
      n_iter     number of sim iterations (len of each array).
      fracs      {zone name: fraction of field} (default ZONES).
      chunk      iterations processed at a time (bounds memory at
                 n_entries x chunk floats).
    Output: {"n_scored", "n_unscorable", "hits": {zone: int array (n_scored,)},
             "k": {zone: entries counted as the zone}, "n_iter"}.
    Purpose: per iteration, rank all scorable entries, find the score at the
    zone edge (the k-th highest), and add 1 to every entry scoring >= it.
    """
    fracs = fracs or ZONES
    # Name-spelling aliases: DK writes "Tre' Harris" where the sim has "Tre Harris"
    # (that one apostrophe made 18% of Wk5 lineups look unscorable).
    loose = {(str(k[0]).replace("'", ""), k[1]): k for k in sim_scores}
    alias = {}
    for lu in lineups:
        for k, _ in lu:
            if k not in sim_scores and k not in alias:
                hit = loose.get((str(k[0]).replace("'", ""), k[1]))
                if hit is not None:
                    alias[k] = hit
    if alias:
        lineups = [tuple((alias.get(k, k), m) for k, m in lu) for lu in lineups]
    keys = sorted({k for lu in lineups for k, _ in lu}, key=str)
    row_of = {k: i for i, k in enumerate(k for k in keys if k in sim_scores)}
    width = max((len(lu) for lu in lineups), default=0)
    ok = [i for i, lu in enumerate(lineups) if len(lu) == width and all(k in row_of for k, _ in lu)]
    out = {"n_scored": len(ok), "n_unscorable": len(lineups) - len(ok), "n_iter": n_iter, "hits": {}, "k": {}}
    if not ok:
        return out
    A = np.zeros((len(row_of), n_iter), dtype=np.float32)
    for k, i in row_of.items():
        A[i] = sim_scores[k]
    P = np.array([[row_of[k] for k, _ in lineups[i]] for i in ok], dtype=np.int32)
    M = np.array([[m for _, m in lineups[i]] for i in ok], dtype=np.float32)
    S = len(ok)
    kz = {z: max(1, math.ceil(f * S)) for z, f in fracs.items()}
    hits = {z: np.zeros(S, dtype=np.int32) for z in fracs}
    for lo in range(0, n_iter, chunk):
        Ach = A[:, lo:lo + chunk]
        sc = np.zeros((S, Ach.shape[1]), dtype=np.float32)
        for s in range(width):
            sc += M[:, s:s + 1] * Ach[P[:, s]]
        for z, k in kz.items():
            thr = np.partition(sc, S - k, axis=0)[S - k]          # k-th highest score, per iteration
            hits[z] += (sc >= thr[None, :]).sum(axis=1).astype(np.int32)
    out["hits"], out["k"] = hits, kz
    return out


def summarize(res: dict, fracs: dict = None) -> dict:
    """analyze_field output -> the numbers the page shows, per zone.

    For each zone: share of scorable entries with ZERO hits (the rake payers),
    share under 10% of a fair share, mean hit rate (sanity check: ~= the zone
    fraction by construction), share of all zone hits held by the best 10% of
    entries (concentration), and the relative-hit-rate histogram."""
    fracs = fracs or ZONES
    n, n_iter = res["n_scored"], res["n_iter"]
    zones = {}
    for z, f in fracs.items():
        if not n:
            zones[z] = None
            continue
        h = res["hits"][z].astype(float)
        rate = h / n_iter
        rel = rate / f
        order = np.sort(h)[::-1]
        top10 = order[: max(1, int(0.10 * n))].sum() / h.sum() if h.sum() else None
        hist = []
        for label, lo, hi in REL_BINS:
            m = (rel == 0) if hi == 0.0 else ((rel > lo) & (rel <= hi)) if lo == 0.0 else ((rel > lo) & (rel <= hi))
            hist.append({"bin": label, "pct": round(100 * float(m.mean()), 2)})
        zones[z] = {
            "zone_fraction_pct": round(100 * f, 3), "zone_entries": int(res["k"][z]),
            "rake_payer_pct": round(100 * float((h == 0).mean()), 2),
            "under_10pct_of_fair_pct": round(100 * float((rel < 0.1).mean()), 2),
            "mean_hit_rate_pct": round(100 * float(rate.mean()), 4),
            "best_10pct_hold_pct": round(100 * float(top10), 1) if top10 is not None else None,
            "hist": hist,
        }
    return zones


def _field_from_standings(csv_path: str, slate_format: str, sample_n: int, seed: int):
    """Standings CSV -> (n_entries, [lineup tuples of (player_key, mult)], sampled).

    Reads only Rank + Lineup, draws the seeded sample BEFORE parsing (parsing
    416K lineup strings would dominate the runtime), then parses with the same
    memoized resolver the sim-replay script uses."""
    from scripts.dfs_ownership.sim_replay_field import _lineup_keys
    df = pd.read_csv(csv_path, usecols=lambda c: c.strip().lstrip("﻿").lower() in ("rank", "lineup"),
                     dtype=str, keep_default_na=False, encoding="utf-8-sig")
    df.columns = [c.strip().lstrip("﻿").lower() for c in df.columns]
    df = df[(df["lineup"].str.strip() != "") & (pd.to_numeric(df["rank"], errors="coerce").notna())]
    n = len(df)
    sampled = n > sample_n
    if sampled:
        df = df.sample(n=sample_n, random_state=seed)
    return n, [_lineup_keys(lu, slate_format) for lu in df["lineup"]], sampled


def analyze_contest(year: int, week: int, record: dict, csv_path: str, sample_n: int = 40000,
                    seed: int = 2026, sim_cache: Optional[dict] = None) -> dict:
    """One contest -> its rake-payer row (see module docstring for the method).

    Inputs: year/week, record (a contest_structure.contest_record: fee, pool,
    pre/post rake), csv_path (its standings CSV), sample_n, seed.
    Output: dict with contest facts (name, fee, field, sampled, n_scorable,
    n_unscorable, n_sims), the contest's own rake % (pre/post-lock) and the
    per-zone summary."""
    from scripts.dfs_ownership.sim_replay_field import _load_sim_scores
    t0 = time.time()
    n_field, lineups, sampled = _field_from_standings(csv_path, "classic", sample_n, seed)
    needed = {k for lu in lineups for k, _ in lu}
    needed |= {(str(k[0]).replace("'", ""), k[1]) for k in needed}   # apostrophe-free spellings (see analyze_field)
    sim_scores, n_iter = _load_sim_scores(int(week), needed)
    if not n_iter:
        return {"name": record["name"], "error": f"no week-{week} sim found"}
    res = analyze_field(lineups, sim_scores, n_iter)
    return {
        "contest_id": record.get("contest_id"), "name": record["name"], "stem": record["stem"],
        "entry_fee": record["entry_fee"], "prize_pool": record["prize_pool"],
        "field_entries": n_field, "sampled": sampled, "n_sampled": len(lineups),
        "n_scorable": res["n_scored"], "n_unscorable": res["n_unscorable"],
        "unscorable_pct": round(100 * res["n_unscorable"] / max(1, len(lineups)), 2),
        "n_sims": n_iter,
        "rake_pct_pre": (record.get("pre") or {}).get("rake_pct"),
        "rake_pct_post": (record.get("post") or {}).get("rake_pct"),
        "zones": summarize(res),
        "seconds": round(time.time() - t0, 1),
    }


def run_week(year: int, week: int, only_stems: list = None, sample_n: int = 40000,
             base_dir: str = BASE_DIR, write: bool = True) -> dict:
    """Analyze every classic main-slate contest that has both a saved payout
    table and a standings CSV, and (by default) write the week's JSON.

    Inputs: year, week, only_stems (restrict, e.g. ["firstdown_1_20max"]),
    sample_n (max entries scored per contest). Output: the payload written to
    data/eval/<year>/rake_payers/week_NN.json."""
    data = contest_structure.load_week(year, week, base_dir)
    slate = next((s for s in data["slates"] if s["slate_id"] == "main_slate"), None)
    slate_dir = os.path.join(base_dir, "data", "dfs_ownership", str(year), f"week_{week:02d}", "main_slate")
    rows = []
    if slate:
        csvs = [os.path.splitext(os.path.basename(p))[0] for p in
                __import__("glob").glob(os.path.join(slate_dir, "*.csv")) if not p.endswith("salaries_prelock.csv")]
        for rec in slate["contests"]:
            if only_stems and rec["stem"] not in only_stems:
                continue
            stem = contest_structure._csv_for_contest(rec["stem"], csvs)
            # only the contest that actually owns the CSV (post view present)
            if not stem or rec.get("actual_field") is None:
                continue
            print(f"  week {week} {rec['name']} ...", flush=True)
            rows.append(analyze_contest(year, week, rec, os.path.join(slate_dir, stem + ".csv"), sample_n))
    payload = {"year": year, "week": week, "generated_at": time.strftime("%Y-%m-%d %H:%M"),
               "method": {"zones": {z: f"top {100 * f:g}% of the field" for z, f in ZONES.items()},
                          "rake_payer": f"zero iterations in the {STRICT_ZONE} zone out of the week's sims",
                          "sample_n": sample_n, "slates": "classic main slate only"},
               "contests": rows}
    if write:
        p = out_path(year, week, base_dir)
        os.makedirs(os.path.dirname(p), exist_ok=True)
        with open(p, "w", encoding="utf-8") as f:
            json.dump(payload, f, indent=1)
    return payload


def web_payload_all(year: int, base_dir: str = BASE_DIR) -> dict:
    """Every computed week's contests in one list (each row tagged with its
    week) -- the across-stakes view needs all of them at once."""
    d = os.path.join(base_dir, "data", "eval", str(year), "rake_payers")
    rows, weeks = [], []
    for fn in sorted(os.listdir(d)) if os.path.isdir(d) else []:
        m = re.match(r"week_(\d+)\.json$", fn)
        if not m:
            continue
        wk = int(m.group(1))
        weeks.append(wk)
        with open(os.path.join(d, fn), encoding="utf-8") as f:
            for c in json.load(f).get("contests", []):
                rows.append({**c, "week": wk})
    return {"year": year, "weeks": weeks, "computed": bool(rows), "contests": rows}


def web_payload(year: int, week: int, base_dir: str = BASE_DIR) -> dict:
    """What the API serves: the precomputed week file, or {"computed": False}."""
    p = out_path(year, week, base_dir)
    if not os.path.exists(p):
        return {"year": year, "week": week, "computed": False, "contests": []}
    with open(p, encoding="utf-8") as f:
        return {**json.load(f), "computed": True}
