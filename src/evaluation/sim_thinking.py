"""'What the sims are thinking' -- data layer for Evaluation > What the Sims Think (2026-10-28).

Purpose
    Packages two existing result sets into one JSON payload for the website:
      1. GAME VIEW   -- per-game unit attribution (scripts/evaluation/sim_attribution.py ->
                        data/eval/{year}/attribution/week_NN.json): how many points of margin each unit
                        (QB, catchers, OL/DL pass+run, RB, coach) gives its team vs a league-average replacement.
      2. ENGINE VIEW -- tornado of the engine's sensitivity to each input (scripts/evaluation/sim_sensitivity.py ->
                        data/eval/{year}/sensitivity/reduced.json): margin change when one input moves -1 / +1 step.
    Plus real-games reference marks (Phase 4, data/eval/{year}/sensitivity/phase4_real.json) for the few inputs that
    have a trustworthy real-data analog.

Inputs : the JSON files above (all optional -- a missing file yields an empty section, never an error).
Outputs: build_payload(year, week) -> dict (JSON-able) served by GET /api/sim_thinking in src/api/app.py.
"""
import glob
import json
import os
import re
from typing import Any, Dict, List, Optional

BASE_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))

# Sensitivity spec -> Phase-4 real-game feature with the same meaning (corrected margin pts per sim-sigma).
# Only inputs whose real analog is sound: pass-rate-over-expected is confounded with team quality and defensive sack
# rate is too noisy (calibration c = 0.23), so neither is mapped.
REAL_REF_SPECS = {"QB cpoe": "off_cpoe", "Trench sack_rate_allowed": "off_sack_rate_allowed"}

# Specs the sim is KNOWN to over-weight vs real games (Phase 4: ~2x on QB accuracy). Shown as a badge.
KNOWN_OVERWEIGHT = {"QB cpoe", "Dial QB_CPOE_COMPLETION_GAIN"}

UNIT_LABELS = {"QB": "Quarterback", "PASS_CATCHERS": "Pass catchers", "RB": "Running backs", "OL_PASS": "Pass blocking",
               "OL_RUN": "Run blocking", "DL_PASS": "Pass rush", "DL_RUN": "Run defense", "COACH": "Coaching"}


def _read(path: str) -> Optional[Any]:
    """Load a JSON file. Input: path. Output: parsed object, or None if missing/unreadable (file may be mid-write)."""
    try:
        with open(path, "r", encoding="utf-8") as f:
            return json.load(f)
    except (OSError, ValueError):
        return None


def attribution_weeks(year: int) -> List[int]:
    """Weeks that have an attribution file. Output: sorted list of ints."""
    out = []
    for p in glob.glob(os.path.join(BASE_DIR, "data", "eval", str(year), "attribution", "week_*.json")):
        m = re.search(r"week_(\d+)\.json$", p)
        if m:
            out.append(int(m.group(1)))
    return sorted(out)


def game_view(year: int, week: Optional[int]) -> Dict[str, Any]:
    """Per-game unit attribution for one week. Inputs: season, week (None = latest available).
    Output: {week, n_iter, games:[{away, home, sim_margin, sim_total, noise_margin, residual, run_at (unix s, None for
    files from before 2026-10-28), units:[...]}]}.
    Each unit row: team, unit, label, margin (pts of spread for its own team), total (pts of combined score)."""
    weeks = attribution_weeks(year)
    if not weeks:
        return {"week": None, "n_iter": None, "games": []}
    wk = week if week in weeks else weeks[-1]
    d = _read(os.path.join(BASE_DIR, "data", "eval", str(year), "attribution", f"week_{wk:02d}.json")) or {}
    games = []
    for g in d.get("games", []):
        units = [{"team": e["team"], "unit": e["unit"], "label": UNIT_LABELS.get(e["unit"], e["unit"]),
                  "margin": round(e["margin"], 2), "total": round(e["total"], 2)} for e in g.get("effects", [])]
        games.append({"away": g["away"], "home": g["home"],
                      "sim_margin": round(g["real"]["margin"], 2), "sim_total": round(g["real"]["total"], 2),
                      "noise_margin": round(g["noise_floor"]["margin"], 2),
                      "residual": round(g.get("interaction_residual_margin", 0.0), 2), "run_at": g.get("run_at"),
                      "units": units})
    return {"week": wk, "n_iter": d.get("n_iter"), "games": games}


def engine_view(year: int) -> Dict[str, Any]:
    """Tornado rows from the sensitivity run. Output: {rows:[{spec, group, down, up, se, step, overweight, real_ref}],
    config, done, n_specs, complete}. down/up = mean margin change (pts, perturbed team's view) at -1 / +1 step across the sampled sides.
    `complete` is False while the run is still writing results (partial files are usable); done/n_specs give progress."""
    sdir = os.path.join(BASE_DIR, "data", "eval", str(year), "sensitivity")
    d = _read(os.path.join(sdir, "reduced.json"))
    if not d or not d.get("rows"):
        return {"rows": [], "config": None, "complete": False}
    real = _read(os.path.join(sdir, "phase4_real.json")) or {}
    real_by = {r["feature"]: r for r in real.get("rows", [])}
    agg: Dict[str, Dict[str, Any]] = {}
    for r in d["rows"]:
        a = agg.setdefault(r["spec"], {"spec": r["spec"], "group": r["group"], "down": [], "up": [], "se": [], "step": r["step"]})
        (a["down"] if r["k"] < 0 else a["up"]).append(r["margin"])
        a["se"].append(r["margin_se"])
    rows = []
    for name, a in agg.items():
        if not a["down"] or not a["up"]:
            continue    # run still in progress: only one direction written so far
        ref_key = REAL_REF_SPECS.get(name)
        rr = real_by.get(ref_key) if ref_key else None
        rows.append({"spec": name, "group": a["group"], "step": a["step"],
                     "down": round(sum(a["down"]) / len(a["down"]), 2), "up": round(sum(a["up"]) / len(a["up"]), 2),
                     "se": round(sum(a["se"]) / len(a["se"]), 2), "overweight": name in KNOWN_OVERWEIGHT,
                     "real_ref": None if not rr or rr.get("margin_per_simsigma_corrected") is None
                     else round(rr["margin_per_simsigma_corrected"], 2)})
    rows.sort(key=lambda r: -abs(r["up"] - r["down"]))
    cfg = d.get("config") or {}
    n_specs = cfg.get("n_specs") or len(rows)
    return {"rows": rows, "config": cfg, "done": len(rows), "n_specs": n_specs, "complete": len(rows) >= n_specs}


def build_payload(year: int = 2026, week: Optional[int] = None) -> Dict[str, Any]:
    """Whole page payload. Inputs: season, week. Output: {weeks, game_view, engine_view}."""
    return {"weeks": attribution_weeks(year), "game_view": game_view(year, week), "engine_view": engine_view(year)}
