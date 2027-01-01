"""The "actual" bankroll account: the lineups really entered, graded from DK's
"Export Full Standings" CSVs in data/dfs_ownership/ (rows whose EntryName is one
of config.json's usernames), with what the system expected of the same lineups.

Per entry:
  actual    -- DK's own finishing rank, priced on that contest's saved payout
               table (payouts.json, scripts/dfs_ownership/snapshot_contest_payouts.py),
               ties splitting prizes.
  expected  -- the same lineup scored over every sim iteration against the
               contest's real field (a sample of it when large), same payout
               table. Projections are the ones lineups were built with: where an
               ETR export covers the slate each player's sim draws are rescaled
               to ETR's mean (what the ETR optimizer does), otherwise raw sim.

Battle Royale files (BR_*) are counted but not graded yet.

Store (gitignored -- real money amounts, public repo)::

    data/bankroll/actual/settings.json   season, start_week, starting_bankroll
    data/bankroll/actual/graded.json     per-file results cache (regenerable)
    data/bankroll/actual/sim_won/*.npy   dollars won per sim iteration, per file
"""
import csv
import datetime
import glob
import json
import math
import os
import re
import tempfile
import threading
import zlib
from collections import Counter
from typing import Any, Dict, List, Optional

import numpy as np
import pandas as pd

from src.api import etr_projections
from src.api.lineup_stats import compute_lineup_field_stats_batch, split_tied_payout
from src.api.sim_replay_store import _is_mine, load_my_usernames, saved_payout_table
from src.scrapers.dk_scraper import normalize_player_name
from scripts.dfs_ownership.sim_replay_field import _WEEK_PARQUET_CACHE, _load_sim_scores
from scripts.dfs_ownership.standings_parser import (parse_filename, player_key, resolve_lineup_name,
                                                    slot_re_for)

_REPO_ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
_DIR = os.path.join(_REPO_ROOT, "data", "bankroll", "actual")
_ARCHIVE = os.path.join(_REPO_ROOT, "data", "dfs_ownership")
_INTERIM = os.path.join(_REPO_ROOT, "data", "interim")
_SCHEDULE = os.path.join(_REPO_ROOT, "data", "external", "schedule_{season}.csv")

# starting_bankroll defaults to 0 on purpose: the real figure lives only in the
# gitignored settings.json.
DEFAULT_SETTINGS = {"season": 2026, "start_week": 13, "starting_bankroll": 0.0}
# Bump to regrade everything after changing how an entry is graded.
GRADING_VERSION = 7
# Fields bigger than this are represented by a random sample of this many lineups.
FIELD_SAMPLE = 5000

_LOCK = threading.Lock()  # one grading pass at a time (the page can ask twice at once)


def _atomic_write(path: str, text: str) -> None:
    """Write `text` to `path` through a temp file so a crash can't truncate it."""
    os.makedirs(os.path.dirname(path), exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="") as f:
            f.write(text)
        os.replace(tmp, path)
    except Exception:
        if os.path.exists(tmp):
            os.unlink(tmp)
        raise


def load_settings() -> Dict[str, Any]:
    """settings.json over the defaults. A damaged file raises -- showing the
    defaults instead would look like a real (wrong) bankroll."""
    path = os.path.join(_DIR, "settings.json")
    if not os.path.exists(path):
        return dict(DEFAULT_SETTINGS)
    with open(path, "r", encoding="utf-8") as f:
        return {**DEFAULT_SETTINGS, **json.load(f)}


def save_starting_bankroll(value: float) -> Dict[str, Any]:
    """Input: new starting bankroll (dollars, >= 0). Output: saved settings."""
    value = float(value)
    if not math.isfinite(value) or value < 0:
        raise ValueError("starting_bankroll must be a number of 0 or more")
    settings = {**load_settings(), "starting_bankroll": value}
    _atomic_write(os.path.join(_DIR, "settings.json"), json.dumps(settings, indent=2))
    return settings


def _mtime(path: str) -> float:
    return os.path.getmtime(path) if os.path.exists(path) else 0.0


# ── projections ─────────────────────────────────────────────────────────────

def _slate_pool(folder: str) -> List[Dict[str, Any]]:
    """Everyone DK priced on the slate (salaries_prelock.csv): name/team/pos/salary."""
    path = os.path.join(folder, "salaries_prelock.csv")
    if not os.path.exists(path):
        return []
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        return [{"name": r["name"], "team": r["team"], "pos": r["pos"], "salary": r.get("salary"),
                 "cpt_salary": r.get("cpt_salary")} for r in csv.DictReader(f)]


def _etr_payload(week: int, season: int, slate: str, pool: List[Dict[str, Any]]) -> Optional[Dict[str, Any]]:
    """The ETR export's matches for this slate, or None if no file covers it."""
    if not pool:
        return None
    if slate.startswith("showdown_"):
        away, home = slate.split("_")[1:3]
        payload = etr_projections.build_showdown_payload(away, home, pool, week=week)
        return payload if payload["available"] else None
    with open(_SCHEDULE.format(season=season), "r", encoding="utf-8-sig", newline="") as f:
        games = [(r["away_team"], r["home_team"]) for r in csv.DictReader(f) if int(r["week"]) == week]
    payload = etr_projections.build_payload(week, pool, games)
    if not payload["available"] or payload["week_check"]["share"] < etr_projections.WEEK_OK_SHARE:
        return None
    return payload


def _synthetic_draws(key: tuple, mean: float, ceiling: Optional[float], n: int) -> np.ndarray:
    """Independent draws for a player ETR projects but the sim doesn't carry
    (kickers, mostly): normal around the mean, ceiling read as the 95th
    percentile, floored at 0. Seeded by the key so a regrade repeats."""
    sd = (ceiling - mean) / 1.645 if ceiling and ceiling > mean else 0.6 * mean
    rng = np.random.default_rng(zlib.crc32(repr(key).encode()))
    return np.clip(rng.normal(mean, sd, n), 0.0, None)


def player_draws(keys: set, pool: List[Dict[str, Any]], etr: Optional[Dict[str, Any]],
                 sim: Dict[tuple, np.ndarray], n: int) -> tuple:
    """Per-iteration scores for every player key in `keys`.

    Inputs:  keys (player_key tuples), pool (_slate_pool), etr (payload or
             None), sim ({key: draws}), n (iterations).
    Outputs: ({key: draws}, {keys with no projection at all}).
    With ETR: a matched player's draws are scaled to ETR's mean; a player ETR
    leaves out on a team it covers is a 0 (it says he won't play)."""
    # norm_team: salary files may say LAR where the sim and DST nicknames say LA.
    by_key = {player_key(p["name"], etr_projections.norm_team(p["team"]), p["pos"], normalize_player_name): p
              for p in pool}
    draws: Dict[tuple, np.ndarray] = {}
    unprojected = set()
    for key in keys:
        p = by_key.get(key)
        own = sim.get(key)
        team = etr_projections.norm_team(p["team"]) if p else ""
        covered = bool(etr and team in etr["teams"])
        # A showdown file with no kicker/DST row for a team never zeroes them.
        if covered and p["pos"] in ("K", "DST") and "team_positions" in etr:
            covered = f"{team}|{p['pos']}" in etr["team_positions"]
        if covered:
            match = etr["matches"].get(f"{p['name']}_{p['team']}")
            if match is None:
                draws[key] = np.zeros(n)
            elif own is not None and own.mean() > 0:
                draws[key] = own * (match["mean"] / own.mean())
            else:
                draws[key] = _synthetic_draws(key, match["mean"], match.get("ceiling"), n)
        elif own is not None:
            draws[key] = own
        else:
            draws[key] = np.zeros(n)
            unprojected.add(key)
    return draws, unprojected


# ── grading ─────────────────────────────────────────────────────────────────

def _expected(lineups: List[list], mine: np.ndarray, others: np.ndarray, draws: Dict[tuple, np.ndarray],
              n_iter: int, tiers: list, fee: float, field_size: int) -> tuple:
    """Expected payout / cash / top-finish odds for each of my rows.

    Inputs:  lineups (per field row, [(key, multiplier), ...] -- only the rows
             in `mine` and `others` are read), mine/others (row indices).
    Outputs: (per-entry expectation dicts, total dollars my entries won in each
             iteration -- the spread of that is the contest's luck range).
    A field that fits in the sample is ranked exactly; a larger one is
    represented by `others` and scaled to `field_size`."""
    def score(rows):
        out = np.zeros((len(rows), n_iter), dtype=np.float32)
        for i, row in enumerate(rows):
            for key, mult in lineups[row]:
                out[i] += mult * draws[key]
        return out

    mine_scores = score(mine)
    if field_size <= FIELD_SAMPLE:
        everyone = np.arange(len(lineups))
        field, own_rows = score(everyone), mine
    else:
        field, own_rows = score(others), None
    paying = max(int(t["rank_end"]) for t in tiers)
    stats, payouts = compute_lineup_field_stats_batch(
        [row.astype(np.float64) for row in mine_scores], field, tiers, fee, field_size, paying,
        own_rows=own_rows, return_payouts=True,
        draw_seed=zlib.crc32(repr((fee, field_size, tiers)).encode()))
    values = []
    for s in stats:
        # The stats histogram counts iterations by share of the field beaten.
        counts = np.asarray(s["histogram"]["counts"], dtype=float)
        shares = counts.reshape(FINISH_BINS, -1).sum(axis=1) / max(counts.sum(), 1)
        values.append({"exp_return": fee * (1 + s["ev_pct"] / 100), "exp_cash": s["itm_pct"] / 100,
                       "exp_top1": s["top1_pct"] / 100, "exp_top01": s["top01_pct"] / 100,
                       "exp_finish": [round(float(v), 5) for v in shares]})
    return values, payouts.sum(axis=0)


_BR_SLOT_RE = re.compile(r"\b(QB|RB|WR|TE|FLEX|BENCH)\s+(.+?)(?=\s+(?:QB|RB|WR|TE|FLEX|BENCH)\b|$)")

# A player "booms" / "busts" when his real score lands in the top / bottom fifth
# of his own pre-lock range, and a call on him only counts when my exposure was
# this far from the field's.
BOOM_PCT, BUST_PCT, MIN_LEVERAGE = 0.80, 0.20, 0.05
# Finishing-position bands (share of the field beaten) used by the charts.
FINISH_BINS = 10
# Players projected at least this much are used to check the projection ranges.
RANGE_MIN_PROJ = 5.0
# Players I didn't roster are still listed when at least this share of the field did.
CHALK_OWN = 0.10


def _parse_lineups(texts, slot_re) -> List[list]:
    """DK Lineup strings -> one [(SLOT, player_key), ...] per row ([] if blank)."""
    seen: Dict[str, tuple] = {}
    out = []
    for text in texts:
        row = []
        for slot, raw in slot_re.findall(text):
            name = raw.strip()
            if name not in seen:
                seen[name] = resolve_lineup_name(name, normalize_player_name)
            row.append((slot.upper(), seen[name]))
        out.append(row)
    return out


def _summary(df: pd.DataFrame) -> Dict[tuple, tuple]:
    """{player_key: (display name, real base DK points)} from the standings
    file's own per-player block. A captain row shows 1.5x, so it is divided out."""
    out: Dict[tuple, tuple] = {}
    if "player" not in df.columns or "fpts" not in df.columns:
        return out
    slots = df["roster position"] if "roster position" in df.columns else [""] * len(df)
    for name, slot, fpts in zip(df["player"], slots, df["fpts"]):
        name = name.strip()
        if not name:
            continue
        key = resolve_lineup_name(name, normalize_player_name)
        captain = slot.strip().upper() == "CPT"
        if key not in out or not captain:
            value = float(fpts or 0)
            out[key] = (name, value / 1.5 if captain else value)
    return out


def _mult(slot: str) -> float:
    return 1.5 if slot == "CPT" else 1.0


def _flag(pct: Optional[float], leverage: float) -> Optional[str]:
    """How a call on a player turned out: hit (overweight and boomed), miss
    (overweight and busted), good_fade (underweight a bust), missed
    (underweight a boom)."""
    if pct is None or abs(leverage) < MIN_LEVERAGE:
        return None
    if pct >= BOOM_PCT:
        return "hit" if leverage > 0 else "missed"
    if pct <= BUST_PCT:
        return "miss" if leverage > 0 else "good_fade"
    return None


def _contest_detail(df, parsed, mine, entries, summary, pool, draws, unprojected, tiers,
                    n_real=None) -> Dict[str, Any]:
    """Everything the page shows for one contest: my lineups and the players.

    Inputs:  df (standings rows), parsed (_parse_lineups of every row), mine
             (my row indices), entries (their graded dicts, same order),
             summary (_summary), pool (salaries), draws/unprojected
             (player_draws, or None/empty when there is no sim), tiers,
             n_real (rows past this one are lineups that were never really
             entered: they are left out of ownership, dupes and field size).
    Output:  {field_size, field_avg, my_avg, proj_edge, result_edge, cash_line,
             top_score, players: [...], lineups: [...]}. JSON-ready.

    The edge figures split (my average lineup - field average lineup) exactly:
    with e = my exposure - field ownership, it equals sum(e * actual), which is
    sum(e * projection)  [what I leaned into before lock]
    + sum(e * (actual - projection))  [how the surprises fell]."""
    points = pd.to_numeric(df["points"], errors="coerce").fillna(0.0).to_numpy() if "points" in df else np.zeros(len(df))
    rank = pd.to_numeric(df["rank"], errors="coerce")
    n_real = len(df) if n_real is None else n_real
    field = [row for row in parsed[:n_real] if row]
    n_field, n_mine = len(field), len(mine)

    def tally(rows):
        """(share of rows using each key, same for captain only, share weighted by multiplier)"""
        used, captain, weighted = Counter(), Counter(), Counter()
        for row in rows:
            for slot, key in row:
                used[key] += 1
                captain[key] += slot == "CPT"
                weighted[key] += _mult(slot)
        n = max(len(rows), 1)
        return ({k: v / n for k, v in used.items()}, {k: v / n for k, v in captain.items()},
                {k: v / n for k, v in weighted.items()})

    own, own_cpt, own_w = tally(field)
    # An entry with no lineup (a draft never filled) doesn't dilute my exposures.
    exp, exp_cpt, exp_w = tally([parsed[i] for i in mine if parsed[i]])
    by_key = {player_key(p["name"], etr_projections.norm_team(p["team"]), p["pos"], normalize_player_name): p
              for p in pool}

    def projection(key):
        if draws is None or key in unprojected or key not in draws:
            return None
        return float(draws[key].mean())

    players, ids, ranges = [], {}, []
    field_avg = my_avg = proj_edge = result_edge = 0.0
    for key in sorted(set(own) | set(exp), key=lambda k: (-exp_w.get(k, 0), -own.get(k, 0), str(k))):
        name, actual = summary.get(key, (str(key[0] if key[1] is None else key[1]), None))
        proj = projection(key)
        edge = exp_w.get(key, 0.0) - own_w.get(key, 0.0)
        if actual is not None:
            field_avg += own_w.get(key, 0.0) * actual
            my_avg += exp_w.get(key, 0.0) * actual
            proj_edge += edge * (proj or 0.0)
            result_edge += edge * (actual - (proj or 0.0))
        pct = None
        if proj is not None and actual is not None and draws[key].any():
            d = draws[key]
            pct = float((d < actual - 1e-9).mean() + 0.5 * (np.abs(d - actual) <= 1e-9).mean())
        if pct is not None and proj >= RANGE_MIN_PROJ:
            ranges.append([name, round(pct, 4)])
        if key not in exp and own.get(key, 0) < CHALK_OWN:
            continue
        leverage = exp.get(key, 0.0) - own.get(key, 0.0)
        p = by_key.get(key)
        ids[key] = len(players)
        players.append({
            "id": len(players), "name": name, "team": p["team"] if p else None, "pos": p["pos"] if p else None,
            "salary": float(p["salary"]) if p and p.get("salary") else None,
            "proj": proj, "actual": actual, "pct": pct,
            "own": own.get(key, 0.0), "own_cpt": own_cpt.get(key, 0.0),
            "mine": exp.get(key, 0.0), "mine_cpt": exp_cpt.get(key, 0.0), "leverage": leverage,
            "swing": edge * (actual - proj) if actual is not None and proj is not None else None,
            "flag": _flag(pct, leverage),
        })

    def signature(row):
        return tuple(sorted((slot == "CPT", key) for slot, key in row))

    duplicates = Counter(signature(row) for row in field)
    lineups = []
    for entry, i in zip(entries, mine):
        row = parsed[i]
        proj = scores = None
        if row and draws is not None:
            scores = sum(_mult(slot) * draws[key] for slot, key in row)
            proj = float(scores.mean())
        salaries = []
        for slot, key in row:
            p = by_key.get(key)
            value = p and (p.get("cpt_salary") if slot == "CPT" else p.get("salary"))
            salaries.append(float(value) if value else None)
        beaten = (points < points[i] - 1e-6).sum() + 0.5 * ((np.abs(points - points[i]) <= 1e-6).sum() - 1)
        number = re.search(r"\((\d+)/\d+\)\s*$", df["entryname"][i])
        pct = None
        if scores is not None:
            pct = float((scores < points[i] - 1e-6).mean() + 0.5 * (np.abs(scores - points[i]) <= 1e-6).mean())
        lineups.append({
            "entry_id": df["entryid"][i], "number": int(number.group(1)) if number else 1,
            "place": None if pd.isna(rank[i]) else int(rank[i]),
            "beat": float(beaten / max(len(df) - 1, 1)),
            "points": float(points[i]), "proj": proj, "sim_pct": pct,
            "winnings": entry.get("winnings"),
            "sim_roi": (entry["exp_return"] / entry["fee"] - 1) if "exp_return" in entry else None,
            "sim_cash": entry.get("exp_cash"), "sim_top1": entry.get("exp_top1"),
            "total_own": sum((own_cpt.get(k, 0.0) if s == "CPT" else own.get(k, 0.0) - own_cpt.get(k, 0.0))
                             for s, k in row),
            "salary": sum(salaries) if salaries and None not in salaries else None,
            "dupes": max(duplicates[signature(row)] - int(i < n_real), 0) if row else 0,
            "slots": [{"slot": slot, "id": ids[key]} for slot, key in row],
        })

    paid = max((int(t["rank_end"]) for t in tiers or []), default=0)
    cashing = points[(rank <= paid).to_numpy()] if paid else []
    scored = bool(summary)
    return {
        "field_size": n_real, "n_field_lineups": n_field, "n_mine": n_mine,
        "field_avg": field_avg if scored else None, "my_avg": my_avg if scored else None,
        "proj_edge": proj_edge if scored and draws is not None else None,
        "result_edge": result_edge if scored and draws is not None else None,
        "cash_line": float(min(cashing)) if len(cashing) else None,
        "top_score": float(points.max()) if len(points) else None,
        "players": players, "lineups": lineups, "ranges": ranges,
    }


def _contest_title(folder: str, stem: str, field_size: int, tiers: Optional[list]) -> str:
    """DK's own contest name: the payouts.json entry whose table graded this
    file (hand-typed CSV names don't always match DK's), else the file name."""
    path = os.path.join(folder, "payouts.json")
    if tiers is not None and os.path.exists(path):
        with open(path, "r", encoding="utf-8") as f:
            found = [c for c in (json.load(f) or {}).get("contests", []) if c.get("tiers") == tiers and c.get("name")]
        if found:
            return min(found, key=lambda c: abs(int(c.get("max_entries") or 0) - field_size))["name"]
    return stem.replace("_", " ")


def grade_contest(path: str, season: int, week: int, usernames: set, projections: str = "etr",
                  extra: Optional[List[Dict[str, Any]]] = None,
                  extra_summary: Optional[Dict[tuple, tuple]] = None) -> Dict[str, Any]:
    """Grade every entry of mine in one standings file.

    The Post Mortem page also uses this for other players and paper lineups:
    projections   "etr" (ETR where it covers the slate), "sim", or "none"
                  (skip projections and expected values -- much faster).
    extra         lineups never really entered, [{"entry_id", "row": [(SLOT,
                  player_key), ...]}]. When given, they are the entries graded
                  (usernames is ignored), scored from the file's player block
                  (extra_summary fills players nobody in this contest used) and
                  placed as if they had been added to the field.

    Output: {"entries": [...], "missing_payout": bool, "unprojected": int,
    "projections": "etr" | "sim" | None, "detail": {...} | None}. Empty entries
    when I'm not in it."""
    folder = os.path.dirname(path)
    slate = os.path.basename(folder)
    stem = os.path.splitext(os.path.basename(path))[0]
    result = {"entries": [], "missing_payout": False, "unprojected": 0, "projections": None, "detail": None}

    def column(name):
        return lambda c: c.strip().lstrip("\ufeff").lower() == name

    if extra is None:
        names = pd.read_csv(path, dtype=str, keep_default_na=False, encoding="utf-8-sig",
                            usecols=column("entryname"))
        if names.empty or not len(names.columns):
            return result
        if not names.iloc[:, 0].map(lambda n: _is_mine(n, usernames)).any():
            return result

    full = pd.read_csv(path, dtype=str, keep_default_na=False, encoding="utf-8-sig")
    full.columns = [c.strip().lstrip("\ufeff").lower() for c in full.columns]
    summary = _summary(full)
    df = full[full["entryid"].str.strip() != ""].reset_index(drop=True)
    n_real = len(df)
    if extra is None:
        is_mine = df["entryname"].map(lambda n: _is_mine(n, usernames)).to_numpy()
    else:
        summary = {**(extra_summary or {}), **summary}
        real_points = pd.to_numeric(df["points"], errors="coerce").fillna(0.0).to_numpy()
        scores = np.array([round(sum(_mult(s) * summary.get(k, (None, 0.0))[1] for s, k in e["row"]), 2)
                           for e in extra])
        everyone = np.sort(np.concatenate([real_points, scores]))
        added = pd.DataFrame({
            "entryid": [str(e["entry_id"]) for e in extra],
            "entryname": [f"paper ({i + 1}/{len(extra)})" for i in range(len(extra))],
            "points": scores.astype(str),
            # DK-style place: one more than the number of scores strictly above.
            "rank": (1 + len(everyone) - np.searchsorted(everyone, scores + 1e-6, side="right")).astype(str),
            "timeremaining": "0", "lineup": "",
        })
        df = pd.concat([df, added], ignore_index=True).fillna("")
        is_mine = np.arange(len(df)) >= n_real
    mine = np.where(is_mine)[0]

    meta = parse_filename(stem)
    fmt = ("battle_royale" if stem.upper().startswith("BR_")
           else "showdown" if slate.startswith("showdown_") else "classic")
    gradeable = fmt != "battle_royale" and meta is not None
    fee = meta["entry_fee"] if meta else None
    field_size = n_real
    base = {"week": week, "format": fmt, "slate": slate,
            "slate_kind": "short" if slate.startswith("classic_") else fmt if fmt != "classic" else "main",
            "contest": meta["contest_name"] if meta else stem}

    entries = [{**base, "fee": fee, "graded": False, "entry_id": df["entryid"][i]} for i in mine]
    if not gradeable:
        for entry in entries:
            entry["ungraded"] = True
    result["entries"] = entries

    rank = pd.to_numeric(df["rank"], errors="coerce")
    # A file exported while games were still running has no final places.
    final = not (pd.to_numeric(df.get("timeremaining", pd.Series(dtype=str)), errors="coerce") > 0).any()
    tiers = saved_payout_table(folder, stem, field_size) if gradeable else None
    result["missing_payout"] = gradeable and tiers is None

    if tiers is not None and final:
        tied = Counter(rank.dropna().astype(int))
        for entry, i in zip(entries, mine):
            if pd.isna(rank[i]):
                continue
            place = int(rank[i])
            winnings = split_tied_payout(tiers, place, tied[place])
            entry.update(graded=True, winnings=winnings, cash=winnings > 0,
                         top1=place <= max(1, int(field_size * 0.01)),
                         top01=place <= max(1, int(field_size * 0.001)))

    slot_re = _BR_SLOT_RE if fmt == "battle_royale" else slot_re_for(fmt)
    parsed = _parse_lineups(df["lineup"], slot_re)
    if extra is not None:
        parsed[n_real:] = [list(e["row"]) for e in extra]
    pool = _slate_pool(folder)

    # Projections and, with a payout table, expected values.
    draws, unprojected = None, set()
    if gradeable and projections != "none":
        keys = {key for row in parsed for _slot, key in row}
        sim, n_iter = _load_sim_scores(week, keys)
        if n_iter:
            etr = _etr_payload(week, season, slate, pool) if projections == "etr" else None
            draws, unprojected = player_draws(keys, pool, etr, sim, n_iter)
            result["projections"] = "etr" if etr else "sim"
            result["unprojected"] = sum(1 for i in mine for _s, key in parsed[i] if key in unprojected)
            # My average lineup score in each sim iteration (the points luck range).
            filled = [i for i in mine if parsed[i]]
            if filled:
                result["score_draws"] = sum(
                    _mult(slot) * draws[key] for i in filled for slot, key in parsed[i]) / len(filled)
            if tiers is not None:
                pool_rows = np.where(~is_mine)[0]
                if field_size > FIELD_SAMPLE:
                    rng = np.random.default_rng(zlib.crc32(stem.encode()))
                    others = rng.choice(pool_rows, size=min(FIELD_SAMPLE, len(pool_rows)), replace=False)
                else:
                    others = pool_rows
                lineups = [[(key, _mult(slot)) for slot, key in row] for row in parsed]
                values, result["sim_won"] = _expected(lineups, mine, others, draws, n_iter, tiers, fee, field_size)
                for entry, value in zip(entries, values):
                    entry.update(value)

    detail = _contest_detail(df, parsed, mine, entries, summary, pool, draws, unprojected, tiers, n_real)
    if fmt == "battle_royale":
        # A snake draft: no salaries, and bench points don't score, so the
        # "average lineup" figures would not mean anything.
        detail.update(field_avg=None, my_avg=None)
        for lineup in detail["lineups"]:
            lineup.update(salary=None, dupes=None)
    for entry, lineup in zip(entries, detail["lineups"]):
        entry["beat"] = lineup["beat"]
    graded = [e for e in entries if e["graded"]]
    expected = [e for e in graded if "exp_return" in e]
    result["detail"] = {
        **base, "id": f"{week}/{slate}/{stem}", "title": _contest_title(folder, stem, field_size, tiers), "fee": fee,
        "cost": fee * len(entries) if fee is not None else None,
        "winnings": sum(e["winnings"] for e in graded) if graded else None,
        "sim_roi": (sum(e["exp_return"] for e in expected) / sum(e["fee"] for e in expected) - 1) if expected else None,
        **detail,
    }
    return result


def _signature(path: str, season: int, week: int, usernames: set) -> list:
    """Everything a file's grade depends on; unchanged = reuse the cached one."""
    sim = os.path.join(_INTERIM, f"dfs_week_{week}_players.parquet")
    etr = max((_mtime(p) for p in etr_projections.list_csvs(etr_projections.ETR_DIR, week)), default=0.0)
    return [GRADING_VERSION, _mtime(path), os.path.getsize(path),
            _mtime(os.path.join(os.path.dirname(path), "payouts.json")),
            _mtime(os.path.join(os.path.dirname(path), "salaries_prelock.csv")), _mtime(sim), etr, sorted(usernames)]


def _grade_all(season: int, start_week: int) -> Dict[str, Dict[str, Any]]:
    """{relative csv path: grade_contest result} for every standings file from
    start_week on, regrading only what changed since the cache."""
    cache_path = os.path.join(_DIR, "graded.json")
    cache = {}
    if os.path.exists(cache_path):
        try:
            with open(cache_path, "r", encoding="utf-8") as f:
                cache = json.load(f)
        except (OSError, ValueError):
            cache = {}  # derived data: just regrade
    usernames = {u.lower() for u in load_my_usernames()}
    results, changed, weeks_loaded = {}, False, set()
    for path in sorted(glob.glob(os.path.join(_ARCHIVE, str(season), "week_*", "*", "*.csv"))):
        week = int(os.path.basename(os.path.dirname(os.path.dirname(path))).split("_")[1])
        if week < start_week or os.path.basename(path) == "salaries_prelock.csv":
            continue
        key = os.path.relpath(path, _ARCHIVE).replace(os.sep, "/")
        signature = _signature(path, season, week, usernames)
        hit = cache.get(key)
        if (hit and hit["signature"] == signature
                and (not hit.get("sim_file") or os.path.exists(os.path.join(_DIR, hit["sim_file"])))):
            results[key] = hit
            continue
        if week not in weeks_loaded:
            _WEEK_PARQUET_CACHE.pop(week, None)  # never grade on a stale sim
            weeks_loaded.add(week)
        graded = grade_contest(path, season, week, usernames)
        # Dollars won per sim iteration: 10,000 numbers, so kept beside the cache.
        graded.pop("score_draws", None)  # only the Post Mortem page uses it
        sim_won = graded.pop("sim_won", None)
        if sim_won is not None:
            graded["sim_file"] = f"sim_won/{key.replace('/', '__')[:-4]}.npy"
            os.makedirs(os.path.join(_DIR, "sim_won"), exist_ok=True)
            np.save(os.path.join(_DIR, graded["sim_file"]), np.asarray(sim_won, dtype=np.float32))
        results[key] = {**graded, "signature": signature}
        changed = True
    for week in weeks_loaded:
        _WEEK_PARQUET_CACHE.pop(week, None)  # the sim table is large; let it go
    if changed or set(results) != set(cache):
        _atomic_write(cache_path, json.dumps(results))
    return results


# ── payload ─────────────────────────────────────────────────────────────────

SUMS = ("n", "cost", "n_graded", "cost_graded", "winnings", "n_cash", "n_top1", "n_top01",
        "n_exp", "exp_cost", "exp_return", "exp_cash", "exp_top1", "exp_top01")


def bucket(entries: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Add entries up per (week, format, slate_kind). The page sums whichever
    buckets are selected, so every figure it shows comes from these totals.
    Expected figures cover graded entries that have an expectation, so they
    compare like with like."""
    out: Dict[tuple, Dict[str, Any]] = {}
    for e in entries:
        key = (e["week"], e["format"], e["slate_kind"])
        b = out.setdefault(key, {"week": key[0], "format": key[1], "slate_kind": key[2],
                                 **{s: 0 for s in SUMS}})
        b["n"] += 1
        b["cost"] += e["fee"]
        if not e["graded"]:
            continue
        b["n_graded"] += 1
        b["cost_graded"] += e["fee"]
        b["winnings"] += e["winnings"]
        for flag, total in (("cash", "n_cash"), ("top1", "n_top1"), ("top01", "n_top01")):
            b[total] += bool(e[flag])
        if "exp_return" in e:
            b["n_exp"] += 1
            b["exp_cost"] += e["fee"]
            for s in ("exp_return", "exp_cash", "exp_top1", "exp_top01"):
                b[s] += e[s]
    return [out[k] for k in sorted(out)]


def load_account() -> Dict[str, Any]:
    """Grade anything new, then the Bankroll page's payload."""
    with _LOCK:
        settings = load_settings()
        results = _grade_all(settings["season"], settings["start_week"])
    entries, notes = [], {"missing_payout": [], "unprojected": 0, "projections": set(),
                          "battle_royale": 0, "battle_royale_weeks": set(), "unfinished": 0}
    for key, res in results.items():
        if not res["entries"]:
            continue
        if res["missing_payout"]:
            notes["missing_payout"].append(key)
        notes["unprojected"] += res["unprojected"]
        if res["projections"]:
            notes["projections"].add(res["projections"])
        for e in res["entries"]:
            if e.get("ungraded"):
                notes["battle_royale"] += 1  # left out of every total until it can be graded
                notes["battle_royale_weeks"].add(e["week"])
                continue
            if not e["graded"] and not res["missing_payout"]:
                notes["unfinished"] += 1
            entries.append(e)
    return {
        "season": settings["season"], "start_week": settings["start_week"],
        "starting_bankroll": round(float(settings["starting_bankroll"]), 2),
        "buckets": bucket(entries),
        "notes": {**notes, "projections": sorted(notes["projections"]),
                  "battle_royale_weeks": sorted(notes["battle_royale_weeks"])},
        "graded_at": datetime.datetime.now().isoformat(timespec="minutes"),
    }


FORMAT_ORDER = {"classic": 0, "showdown": 1, "battle_royale": 2}


def load_week(week: int) -> Dict[str, Any]:
    """My contests in one week, lineups and players included (see _contest_detail).
    Biggest buy-in first within Classic, Showdown, then Battle Royale."""
    with _LOCK:
        settings = load_settings()
        results = _grade_all(settings["season"], settings["start_week"])
    contests = [r["detail"] for r in results.values() if r.get("detail") and r["detail"]["week"] == week]
    contests.sort(key=lambda c: (FORMAT_ORDER[c["format"]], c["slate"], -(c["cost"] or 0), c["title"]))
    return {"week": week, "contests": contests}
