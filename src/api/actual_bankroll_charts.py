"""Figures behind the Bankroll page's charts, from the grades actual_bankroll.py
caches. Everything here covers one selection: a format and some weeks.

    timeline  cumulative net P&L by week, actual and expected, with the range
              the middle 80% of simulations fell in
    luck      where the actual result sits among those simulations
    groups    expected vs actual ROI by format, slate, contest and buy-in
    finishes  how much of the field each lineup beat, actual vs expected
    ranges    where players' real scores landed inside their own projected range
"""
import os
import re
from typing import Any, Dict, List, Optional

import numpy as np

from src.api import actual_bankroll as ab

# The shaded luck range: the 10th to the 90th percentile of simulated outcomes.
LOW_PCT, HIGH_PCT = 10, 90
RANGE_BINS = 5


def _slate_label(slate: str) -> str:
    if slate == "main_slate":
        return "Main slate"
    if slate.startswith("showdown_"):
        return " @ ".join(slate.split("_")[1:3])
    return "Short: " + slate.replace("classic_", "").replace("_", " ")


def _family(detail: Dict[str, Any]) -> str:
    """A contest's recurring name ("NFL $35K Screen Pass [3 Entry Max]" ->
    "Screen Pass"), so the same contest groups across weeks and slates."""
    name = re.sub(r"\[.*?\]|\(.*?\)|\$[\d.,]+[KMkm]?|\bNFL\b|\bShowdown\b", " ", detail["title"])
    name = " ".join(name.split()) or detail["contest"]
    return f"{name} (showdown)" if detail["format"] == "showdown" else name


def _groups(files: List[Dict[str, Any]], label_of, sort_key) -> List[Dict[str, Any]]:
    """Add graded entries up under label_of(file detail). Output rows:
    {label, n, cost, roi, exp_roi}; ROIs are fractions."""
    totals: Dict[str, Dict[str, float]] = {}
    for f in files:
        t = totals.setdefault(label_of(f["detail"]), {"n": 0, "cost": 0.0, "winnings": 0.0,
                                                      "exp_cost": 0.0, "exp_return": 0.0})
        for e in f["entries"]:
            if not e["graded"]:
                continue
            t["n"] += 1
            t["cost"] += e["fee"]
            t["winnings"] += e["winnings"]
            if "exp_return" in e:
                t["exp_cost"] += e["fee"]
                t["exp_return"] += e["exp_return"]
    rows = [{"label": label, "n": t["n"], "cost": t["cost"],
             "roi": t["winnings"] / t["cost"] - 1 if t["cost"] else None,
             "exp_roi": t["exp_return"] / t["exp_cost"] - 1 if t["exp_cost"] else None}
            for label, t in totals.items() if t["n"]]
    return sorted(rows, key=sort_key)


def _timeline(files: List[Dict[str, Any]], store: str) -> tuple:
    """Cumulative net P&L week by week, and the luck summary for the last point.

    Only contests with both a final result and an expectation are drawn, so the
    two lines always describe the same lineups. Simulated outcomes are summed
    across a week's contests iteration by iteration (they share the same games);
    weeks are shuffled against each other because they are independent."""
    by_week: Dict[int, List[Dict[str, Any]]] = {}
    for f in files:
        if f.get("sim_file") and all(e["graded"] and "exp_return" in e for e in f["entries"]):
            by_week.setdefault(f["detail"]["week"], []).append(f)

    points, running = [], None
    cost = won = expected = 0.0
    n = 0
    for week in sorted(by_week):
        week_cost = sum(e["fee"] for f in by_week[week] for e in f["entries"])
        week_won = sum(e["winnings"] for f in by_week[week] for e in f["entries"])
        cost += week_cost
        won += week_won
        expected += sum(e["exp_return"] for f in by_week[week] for e in f["entries"])
        n += sum(len(f["entries"]) for f in by_week[week])
        draws = [np.load(os.path.join(store, f["sim_file"])) for f in by_week[week]]
        size = min(len(d) for d in draws)
        net = sum(d[:size].astype(np.float64) for d in draws) - week_cost
        net = np.random.default_rng(week).permutation(net)
        running = net if running is None else running[:min(len(running), size)] + net[:min(len(running), size)]
        low, median, high = np.percentile(running, [LOW_PCT, 50, HIGH_PCT])
        points.append({"week": week, "cost": week_cost, "net": week_won - week_cost, "cum_net": won - cost,
                       "cum_exp": expected - cost, "low": float(low), "median": float(median),
                       "high": float(high)})

    luck = None
    if running is not None:
        actual = won - cost
        beaten = (running < actual - 0.005).mean() + 0.5 * (np.abs(running - actual) <= 0.005).mean()
        luck = {"beat": float(beaten), "median": points[-1]["median"], "iterations": int(len(running)),
                "n": n, "weeks": len(points)}
    return points, luck


def load_charts(fmt: str = "all", weeks: Optional[List[int]] = None) -> Dict[str, Any]:
    """Inputs: format ('all' | 'classic' | 'showdown') and week numbers (empty =
    every week). Output: the payload described in the module docstring."""
    with ab._LOCK:
        settings = ab.load_settings()
        results = ab._grade_all(settings["season"], settings["start_week"])
    files = [r for r in results.values()
             if r.get("detail") and r["detail"]["format"] != "battle_royale"
             and (fmt == "all" or r["detail"]["format"] == fmt)
             and (not weeks or r["detail"]["week"] in weeks)]

    timeline, luck = _timeline(files, ab._DIR)

    entries = [e for f in files for e in f["entries"] if e["graded"] and "exp_finish" in e]
    actual = np.zeros(ab.FINISH_BINS)
    for e in entries:
        actual[min(int(e["beat"] * ab.FINISH_BINS), ab.FINISH_BINS - 1)] += 1
    finishes = None
    if entries:
        finishes = {
            "n": len(entries),
            "actual": [float(v) for v in actual / len(entries)],
            "expected": [float(v) for v in np.mean([e["exp_finish"] for e in entries], axis=0)],
            "cashed": sum(bool(e["cash"]) for e in entries),
            "exp_cashed": float(sum(e["exp_cash"] for e in entries)),
        }

    # One result per player per week, however many contests he appears in.
    seen: Dict[tuple, float] = {}
    for f in files:
        for name, pct in f["detail"].get("ranges", []):
            seen.setdefault((f["detail"]["week"], name), pct)
    ranges = None
    if seen:
        counts = np.zeros(RANGE_BINS)
        for pct in seen.values():
            counts[min(int(pct * RANGE_BINS), RANGE_BINS - 1)] += 1
        ranges = {"n": len(seen), "shares": [float(v) for v in counts / len(seen)],
                  "min_proj": ab.RANGE_MIN_PROJ}

    return {
        "timeline": timeline,
        "luck": luck,
        "low_pct": LOW_PCT, "high_pct": HIGH_PCT,
        "groups": {
            "format": _groups(files, lambda d: d["format"].title(), lambda r: r["label"]),
            "slate": _groups(files, lambda d: _slate_label(d["slate"]), lambda r: -r["cost"]),
            "contest": _groups(files, _family, lambda r: -r["cost"]),
            "buy_in": _groups(files, lambda d: f"${d['fee']:g}", lambda r: float(r["label"][1:])),
        },
        "finishes": finishes,
        "ranges": ranges,
    }
