"""Post Mortem: how one slate went for me, my paper lineups and a few players
worth copying, from DK's "Export Full Standings" CSVs in data/dfs_ownership/.

Every person's entries are graded by actual_bankroll.grade_contest (the same
code the Bankroll page uses), so money, projections (ETR where it covers the
slate, else the sims) and ownership mean the same thing on both pages.

Two ideas the page keeps apart:
  decision -- what was knowable before lock (projection, ownership, salary,
              duplicates, captain, team split)
  luck     -- where the real result landed among the simulated outcomes of the
              very same lineups

People: "me" (config.json my_usernames), "paper" (paper_entries.json) and each
name in config.json's tracked_users.

Store (gitignored -- money and ETR-derived figures, public repo)::

    data/postmortem/notes.json     my own written notes per slate
    data/postmortem/cache/*.json   graded results (regenerable)

First look at a slate takes about a minute; the season totals read every past
standings file once (about 15 minutes), then come from the cache.
"""
import csv
import functools
import glob
import hashlib
import json
import os
import re
import threading
from collections import Counter
from typing import Any, Dict, List, Optional

import numpy as np

from src.api import actual_bankroll as ab
from src.api import paper_store
from src.api import player_leaderboard
from src.scrapers.dk_scraper import normalize_player_name
from scripts.dfs_ownership.sim_replay_field import _WEEK_PARQUET_CACHE
from scripts.dfs_ownership.snapshot_contest_payouts import contest_slug
from scripts.dfs_ownership.standings_parser import parse_filename, player_key, resolve_lineup_name

_REPO_ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
_DIR = os.path.join(_REPO_ROOT, "data", "postmortem")
_ARCHIVE = os.path.join(_REPO_ROOT, "data", "dfs_ownership")
_CONFIG = os.path.join(_ARCHIVE, "config.json")

SEASON = 2026
SALARY_CAP = 50000
# Bump to rebuild the cache after changing what a graded result holds.
CACHE_VERSION = 1

# Takeaway thresholds: a difference smaller than these is not worth a line.
PROJ_GAP = 1.5          # average projected points per lineup
ROI_GAP = 0.20          # sim ROI, as a fraction
DUPE_GAP = 0.15         # share of lineups someone else also entered
SALARY_GAP = 400        # average dollars left unspent
OWN_GAP = 0.20          # average total ownership per lineup (1.0 = 100%)
SHARE_GAP = 0.15        # captain position / team split / flex position shares
KDST_GAP = 0.25         # average kickers + defenses per lineup
EXPOSURE_GAP = 0.20     # one player's exposure
MIN_SHARED_LINEUPS = 5  # fewer lineups than this is too few to compare duplicates
DEAD_PROJ = 1.0         # a rostered player projected under this is a wasted spot
LUCKY, UNLUCKY = 0.80, 0.20  # percentile of the simulated range

_LOCK = threading.Lock()
_HABITS_LOCK = threading.Lock()


# ── people and slates ───────────────────────────────────────────────────────

def _config() -> Dict[str, Any]:
    if not os.path.exists(_CONFIG):
        return {}
    with open(_CONFIG, "r", encoding="utf-8") as f:
        return json.load(f) or {}


def people() -> List[Dict[str, Any]]:
    """[{key, label, kind: "real" | "paper" | "pro", usernames}] in page order."""
    cfg = _config()
    out = [{"key": "me", "label": "Me", "kind": "real",
            "usernames": [str(u).lower() for u in cfg.get("my_usernames") or []]},
           {"key": "paper", "label": "My paper", "kind": "paper", "usernames": []}]
    seen = set()
    # config.json's list first, then players added from the leaderboard.
    for name in list(cfg.get("tracked_users") or []) + player_leaderboard.tracked_extra():
        if str(name).lower() in seen:
            continue
        seen.add(str(name).lower())
        out.append({"key": str(name).lower(), "label": str(name), "kind": "pro",
                    "usernames": [str(name).lower()]})
    return out


def known_usernames() -> Dict[str, str]:
    """{username lower: "me" | "pro"} for the leaderboard's badges."""
    out = {}
    for p in people():
        if p["kind"] in ("real", "pro"):
            for u in p["usernames"]:
                out[u] = "me" if p["kind"] == "real" else "pro"
    return out


def standings_files(folder: str) -> List[Dict[str, Any]]:
    """The slate's gradeable standings exports: [{path, stem, name, fee}]."""
    out = []
    for path in sorted(glob.glob(os.path.join(folder, "*.csv"))):
        stem = os.path.splitext(os.path.basename(path))[0]
        meta = parse_filename(stem)
        if meta and not stem.upper().startswith("BR_"):
            out.append({"path": path, "stem": stem, "name": meta["contest_name"], "fee": meta["entry_fee"]})
    return out


def _gameday(folder: str, week: int, season: int) -> str:
    """ISO date the slate was played: the manifest's, else (main/classic
    slates) that week's Sunday from the schedule, else ""."""
    path = os.path.join(folder, "manifest.json")
    if os.path.exists(path):
        with open(path, "r", encoding="utf-8") as f:
            day = (json.load(f) or {}).get("gameday")
        if day:
            return str(day)
    schedule = ab._SCHEDULE.format(season=season)
    if not os.path.exists(schedule):
        return ""
    with open(schedule, "r", encoding="utf-8-sig", newline="") as f:
        days = Counter(r["gameday"] for r in csv.DictReader(f) if int(r["week"]) == week)
    return days.most_common(1)[0][0] if days else ""


def slate_label(week: int, slate: str) -> str:
    if slate.startswith("showdown_"):
        return f"Week {week} · {slate.split('_')[1]} @ {slate.split('_')[2]}"
    name = "Main slate" if slate == "main_slate" else slate.replace("classic_", "").replace("_", " ").title()
    return f"Week {week} · {name}"


def list_slates(season: int = SEASON) -> List[Dict[str, Any]]:
    """Every slate with at least one standings export, newest first."""
    out = []
    for folder in glob.glob(os.path.join(_ARCHIVE, str(season), "week_*", "*")):
        files = standings_files(folder)
        if not files:
            continue
        slate = os.path.basename(folder)
        week = int(os.path.basename(os.path.dirname(folder)).split("_")[1])
        out.append({
            "week": week, "slate": slate, "label": slate_label(week, slate),
            "format": "showdown" if slate.startswith("showdown_") else "classic",
            "gameday": _gameday(folder, week, season), "n_contests": len(files),
            "has_payouts": os.path.exists(os.path.join(folder, "payouts.json")),
            "has_paper": os.path.exists(os.path.join(folder, "paper_entries.json")),
            "latest_file": max(os.path.getmtime(f["path"]) for f in files),
        })
    return sorted(out, key=lambda s: (s["week"], s["gameday"], s["latest_file"]), reverse=True)


def _folder(season: int, week: int, slate: str) -> str:
    return os.path.join(_ARCHIVE, str(int(season)), f"week_{int(week):02d}", paper_store._safe_slate_id(slate))


# ── paper lineups ───────────────────────────────────────────────────────────

def match_paper(entries: List[Dict[str, Any]], files: List[Dict[str, Any]]) -> tuple:
    """Which standings file each paper entry belongs to.

    Inputs:  entries (paper_entries.json rows), files (standings_files).
    Outputs: ({stem: [entries]}, [entries with no standings file]).
    A saved contest name ("Field General", or a full DK lobby name) is reduced
    to the CSV's short form; the entry fee breaks ties and is the last resort."""
    squash = lambda s: re.sub(r"[^a-z0-9]", "", str(s or "").lower())  # noqa: E731
    matched: Dict[str, list] = {}
    unmatched = []
    for e in entries:
        names = {squash(e.get("contest_name")), contest_slug(str(e.get("contest_name") or ""))}
        fee = float(e.get("entry_fee") or -1)
        by_name = [f for f in files if squash(f["name"]) in names]
        by_fee = [f for f in files if abs(f["fee"] - fee) < 1e-9]
        found = ([f for f in by_name if f in by_fee] or by_name or (by_fee if len(by_fee) == 1 else []))
        if found:
            matched.setdefault(found[0]["stem"], []).append(e)
        else:
            unmatched.append(e)
    return matched, unmatched


def paper_rows(entries: List[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Paper entries -> the `extra` rows grade_contest takes."""
    return [{"entry_id": e.get("entry_id"),
             "row": [(str(p.get("slot", "")).upper(),
                      player_key(p.get("name", ""), ab.etr_projections.norm_team(p.get("team", "")),
                                 p.get("pos", ""), normalize_player_name))
                     for p in e.get("players", [])]}
            for e in entries]


def slate_summary(files: List[Dict[str, Any]]) -> Dict[tuple, tuple]:
    """Real points for everyone any contest on the slate listed; the most
    recently downloaded file wins (an early export can be mid-game)."""
    out: Dict[tuple, tuple] = {}
    for f in sorted(files, key=lambda f: os.path.getmtime(f["path"])):
        df = ab.pd.read_csv(f["path"], dtype=str, keep_default_na=False, encoding="utf-8-sig",
                            usecols=lambda c: c.strip().lstrip("﻿").lower() in ("player", "roster position", "fpts"))
        df.columns = [c.strip().lstrip("﻿").lower() for c in df.columns]
        out.update(ab._summary(df))
    return out


# ── who plays where ─────────────────────────────────────────────────────────
# Many older slates have no salaries_prelock.csv, which would leave their
# players without a position or team (and wreck captain / team-split figures).

@functools.lru_cache(maxsize=None)
def _salary_names(path: str, mtime: float) -> Dict[str, tuple]:
    """{name key: (team, pos)} from one salary snapshot."""
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        return {normalize_player_name(r["name"]): (r["team"], r["pos"]) for r in csv.DictReader(f)}


@functools.lru_cache(maxsize=None)
def _sim_names(path: str, mtime: float) -> Dict[str, tuple]:
    """{name key: (team, pos)} from one week's sim players."""
    df = ab.pd.read_parquet(path, columns=["Player", "Team", "Pos"]).drop_duplicates()
    return {normalize_player_name(str(p)): (t, pos) for p, t, pos in zip(df["Player"], df["Team"], df["Pos"])}


def _lookup_sources(season: int, week: int):
    """Name maps to try, best first: this week's salaries, this week's sim,
    then other weeks' salaries, nearest first."""
    root = os.path.join(_ARCHIVE, str(season))
    files = glob.glob(os.path.join(root, "week_*", "*", "salaries_prelock.csv"))
    by_week = sorted(files, key=lambda p: abs(int(p.split("week_")[1][:2]) - week))
    same = [p for p in by_week if int(p.split("week_")[1][:2]) == week]
    for path in same:
        yield _salary_names(path, ab._mtime(path))
    sim = os.path.join(ab._INTERIM, f"dfs_week_{week}_players.parquet")
    if os.path.exists(sim):
        yield _sim_names(sim, ab._mtime(sim))
    for path in by_week[len(same):]:
        yield _salary_names(path, ab._mtime(path))


def fill_players(graded: Dict[str, Any], season: int, week: int) -> Dict[str, Any]:
    """Give every graded player a position and one spelling of his team.
    Output: the same dict, edited in place; unknown players keep pos None."""
    for p in ((graded.get("detail") or {}).get("players") or []):
        if p["pos"] is None:
            key, team = resolve_lineup_name(p["name"], normalize_player_name)
            if key == "__dst__":
                p["team"], p["pos"] = team, "DST"
            else:
                for names in _lookup_sources(season, week):
                    if key in names:
                        p["team"], p["pos"] = names[key]
                        break
        if p["team"]:
            p["team"] = ab.etr_projections.norm_team(p["team"])
    return graded


# ── grading with a cache ────────────────────────────────────────────────────

class _Slate:
    """One slate's files and paper entries, grading each (file, person) once."""

    def __init__(self, season: int, week: int, slate: str):
        self.season, self.week, self.slate = season, week, slate
        self.folder = _folder(season, week, slate)
        self.files = standings_files(self.folder)
        paper = paper_store.list_entries(season, week, slate)
        self.paper, self.paper_unmatched = match_paper(paper, self.files)
        self._summary = None

    def has_entries(self, person: Dict[str, Any], f: Dict[str, Any], min_fee: float) -> bool:
        if f["fee"] + 1e-9 < min_fee:
            return False
        return person["kind"] != "paper" or f["stem"] in self.paper

    def grade(self, person: Dict[str, Any], f: Dict[str, Any], projections: str) -> Dict[str, Any]:
        """grade_contest's result for one person in one file, from the cache
        when nothing it depends on has changed."""
        signature = ab._signature(f["path"], self.season, self.week, set(person["usernames"])) + [CACHE_VERSION]
        if person["kind"] == "paper":
            paper_path = os.path.join(self.folder, "paper_entries.json")
            signature += [ab._mtime(paper_path), max(os.path.getmtime(x["path"]) for x in self.files)]
        key = f"{os.path.relpath(f['path'], _ARCHIVE)}|{person['key']}|{projections}".replace(os.sep, "/")
        cache = os.path.join(_DIR, "cache", hashlib.sha1(key.encode()).hexdigest()[:20] + ".json")
        if os.path.exists(cache):
            try:
                with open(cache, "r", encoding="utf-8") as handle:
                    hit = json.load(handle)
                if hit["signature"] == signature:
                    return fill_players(hit, self.season, self.week)
            except (OSError, ValueError, KeyError):
                pass  # derived data: just regrade
        kwargs = {}
        if person["kind"] == "paper":
            if self._summary is None:
                self._summary = slate_summary(self.files)
            kwargs = {"extra": paper_rows(self.paper[f["stem"]]), "extra_summary": self._summary}
        graded = ab.grade_contest(f["path"], self.season, self.week, set(person["usernames"]),
                                  projections=projections, **kwargs)
        for name in ("sim_won", "score_draws"):
            if graded.get(name) is not None:
                graded[name] = [round(float(v), 2) for v in graded[name]]
        graded["signature"] = signature
        ab._atomic_write(cache, json.dumps(graded))
        return fill_players(graded, self.season, self.week)

    def results(self, person: Dict[str, Any], projections: str, min_fee: float = 0.0) -> List[Dict[str, Any]]:
        """This person's graded contests (those they are in) at or above min_fee."""
        out = []
        for f in self.files:
            if self.has_entries(person, f, min_fee):
                graded = self.grade(person, f, projections)
                if graded.get("detail") and graded["entries"]:
                    out.append(graded)
        return sorted(out, key=lambda r: (-(r["detail"]["fee"] or 0), r["detail"]["title"]))


# ── totals ──────────────────────────────────────────────────────────────────

def _mean(values) -> Optional[float]:
    values = [v for v in values if v is not None]
    return float(np.mean(values)) if values else None


def _percentile(draws: np.ndarray, value: float) -> float:
    """Share of the simulated outcomes below `value` (a tie counts half)."""
    return float((draws < value - 1e-6).mean() + 0.5 * (np.abs(draws - value) <= 1e-6).mean())


def money_and_luck(results: List[Dict[str, Any]]) -> Dict[str, Any]:
    """Money, points and luck across one person's contests on one slate.

    Contests on a slate share the same games, so simulated outcomes are added
    iteration by iteration (a hot game lifts every lineup at once).
    money_pctile / points_pctile: where the real winnings / real average score
    landed among those outcomes. Money is relative to the field; raw points
    move with the game itself, for everybody at once.
    beat_graded / exp_beat: share of the field a lineup beat, real and
    expected before lock, over the same entries."""
    entries = [e for r in results for e in r["entries"]]
    lineups = [l for r in results for l in r["detail"]["lineups"] if l["slots"]]
    graded = [e for e in entries if e.get("graded")]
    expected = [e for e in graded if "exp_return" in e]
    cost = sum(e["fee"] for e in graded) if graded else sum(e["fee"] or 0 for e in entries)
    won = sum(e["winnings"] for e in graded) if graded else None

    money_pctile = None
    with_money = [r for r in results if r.get("sim_won") and any(e.get("graded") for e in r["entries"])]
    if with_money:
        draws = np.sum([np.asarray(r["sim_won"]) for r in with_money], axis=0)
        money_pctile = _percentile(draws, sum(e.get("winnings") or 0 for r in with_money for e in r["entries"]))

    points_pctile = None
    with_draws = [r for r in results if r.get("score_draws")]
    if with_draws:
        weights = [sum(1 for l in r["detail"]["lineups"] if l["slots"]) for r in with_draws]
        draws = np.average([np.asarray(r["score_draws"]) for r in with_draws], axis=0, weights=weights)
        real = np.average([_mean(l["points"] for l in r["detail"]["lineups"] if l["slots"]) for r in with_draws],
                          weights=weights)
        points_pctile = _percentile(draws, float(real))

    exp_cost = sum(e["fee"] for e in expected)
    # exp_finish: chance of landing in each tenth of the field (worst first).
    finishes = [e for e in graded if e.get("exp_finish")]
    return {
        "beat_graded": _mean(e["beat"] for e in finishes),
        "exp_beat": _mean(sum((i + 0.5) / len(e["exp_finish"]) * v for i, v in enumerate(e["exp_finish"]))
                          for e in finishes),
        "n_contests": len(results), "n_lineups": len(lineups), "cost": cost, "won": won,
        "net": won - cost if won is not None else None,
        "roi": (won - cost) / cost if won is not None and cost else None,
        "sim_roi": (sum(e["exp_return"] for e in expected) - exp_cost) / exp_cost if exp_cost else None,
        "n_cash": sum(1 for e in graded if e["cash"]) if graded else None,
        "n_top1": sum(1 for e in graded if e["top1"]) if graded else None,
        "best_beat": max((l["beat"] for l in lineups), default=None),
        "avg_beat": _mean(l["beat"] for l in lineups),
        "avg_points": _mean(l["points"] for l in lineups),
        "avg_proj": _mean(l["proj"] for l in lineups),
        "money_pctile": money_pctile, "points_pctile": points_pctile,
    }


def construction(results: List[Dict[str, Any]], opponents: Optional[Dict[str, str]] = None) -> Dict[str, Any]:
    """How one person builds lineups.

    Inputs:  results (graded contests of one format), opponents ({team: team},
             classic only, for bring-backs).
    Output:  per-lineup averages and shares; {} with no filled lineups."""
    rows = []
    exposure: Counter = Counter()
    repeats = 0
    for r in results:
        players = r["detail"]["players"]
        seen: Counter = Counter()
        for lineup in r["detail"]["lineups"]:
            if not lineup["slots"]:
                continue
            picks = [(s["slot"], players[s["id"]]) for s in lineup["slots"]]
            rows.append((r["detail"]["format"], lineup, picks))
            exposure.update({p["name"] for _s, p in picks})
            seen[tuple(sorted((s == "CPT", p["name"]) for s, p in picks))] += 1
        repeats += sum(n - 1 for n in seen.values())
    if not rows:
        return {}
    n = len(rows)
    # share(counter, m): each count as a share of m lineups.
    share = lambda counter, m: {str(k): v / m for k, v in sorted(counter.items(), key=lambda kv: str(kv[0]))}  # noqa: E731

    out = {
        "n_lineups": n,
        "salary": _mean(l["salary"] for _f, l, _p in rows),
        "salary_left": _mean(SALARY_CAP - l["salary"] for _f, l, _p in rows if l["salary"] is not None),
        "total_own": _mean(l["total_own"] for _f, l, _p in rows),
        "dupe_share": sum(1 for _f, l, _p in rows if l["dupes"]) / n,
        "avg_dupes": _mean(l["dupes"] for _f, l, _p in rows),
        "own_repeats": repeats,
        "repeat_share": repeats / n,
        "unique_players": len(exposure),
        "top_exposure": [[name, count / n] for name, count in exposure.most_common(6)],
    }
    known_rows = [row for row in rows if all(p["pos"] and p["team"] for _s, p in row[2])]
    out["n_identified"] = len(known_rows)
    showdown = [row for row in known_rows if row[0] == "showdown"]
    classic = [row for row in known_rows if row[0] == "classic"]
    if showdown:
        captains, splits, qbs = Counter(), Counter(), Counter()
        stackable = stacked = kdst = 0
        for _f, _l, picks in showdown:
            captain = next((p for s, p in picks if s == "CPT"), None)
            captains[captain["pos"] if captain else "none"] += 1
            teams = Counter(p["team"] for _s, p in picks)
            big = max(teams.values())
            splits[f"{big}-{len(picks) - big}"] += 1
            qbs[sum(1 for _s, p in picks if p["pos"] == "QB")] += 1
            kdst += sum(1 for _s, p in picks if p["pos"] in ("K", "DST"))
            if captain and captain["pos"] in ("QB", "WR", "TE"):
                stackable += 1
                partners = {"WR", "TE"} if captain["pos"] == "QB" else {"QB"}
                stacked += any(s != "CPT" and p["team"] == captain["team"] and p["pos"] in partners
                               for s, p in picks)
        m = len(showdown)
        out.update(
            captain_pos=share(captains, m),
            split=share(splits, m),
            qbs=share(qbs, m),
            kdst=kdst / m, captain_stacked=stacked / stackable if stackable else None)
    if classic:
        stacks, flex = Counter(), Counter()
        back = known = 0
        for _f, _l, picks in classic:
            qb = next((p for s, p in picks if s == "QB"), None)
            if qb:
                stacks[min(sum(1 for _s, p in picks if p["team"] == qb["team"] and p["pos"] in ("WR", "TE")), 3)] += 1
                other = (opponents or {}).get(qb["team"])
                if other:
                    known += 1
                    back += any(p["team"] == other and p["pos"] in ("RB", "WR", "TE") for _s, p in picks)
            flex.update(p["pos"] for s, p in picks if s == "FLEX")
        m = len(classic)
        out.update(
            qb_stack={("3+" if k == "3" else k): v for k, v in share(stacks, m).items()},
            flex_pos=share(flex, m),
            bring_back=back / known if known else None)
    return out


def player_exposure(results: List[Dict[str, Any]]) -> Dict[tuple, float]:
    """{(name, team): share of this person's lineups that used him}."""
    used: Counter = Counter()
    total = 0
    for r in results:
        d = r["detail"]
        count = sum(1 for l in d["lineups"] if l["slots"])
        total += count
        for p in d["players"]:
            used[(p["name"], p["team"])] += p["mine"] * count
    return {k: v / total for k, v in used.items()} if total else {}


def player_table(by_person: Dict[str, List[Dict[str, Any]]]) -> List[Dict[str, Any]]:
    """One row per player: projection, result, field ownership (from the
    biggest contest that lists him) and each person's exposure."""
    info: Dict[tuple, Dict[str, Any]] = {}
    size: Dict[tuple, int] = {}
    for results in by_person.values():
        for r in results:
            for p in r["detail"]["players"]:
                key = (p["name"], p["team"])
                if r["detail"]["field_size"] > size.get(key, -1):
                    size[key] = r["detail"]["field_size"]
                    info[key] = {k: p[k] for k in ("name", "team", "pos", "salary", "proj", "actual", "pct",
                                                  "own", "own_cpt")}
    exposures = {person: player_exposure(results) for person, results in by_person.items() if results}
    rows = [{**row, "exposure": {person: e.get(key, 0.0) for person, e in exposures.items()}}
            for key, row in info.items()]
    return sorted(rows, key=lambda r: (-(r["own"] or 0), r["name"]))


# ── takeaways ───────────────────────────────────────────────────────────────

def head_to_head(view: Dict[str, Any], others: Dict[str, List[Dict[str, Any]]],
                 labels: Dict[str, str]) -> List[Dict[str, Any]]:
    """Contest by contest, the viewed person against each pro who was in the
    same field -- the only fair comparison for duplicates and finishes.

    Inputs:  view ({"key", "results": that person's graded contests}), others
             ({pro key: graded contests}), labels ({key: label}).
    Output:  [{id, title, fee, field_size, rows: [{key, label, ...}]}]."""
    out = []
    for r in view["results"]:
        d = r["detail"]
        rows = []
        for key, results in [(view["key"], view["results"]), *others.items()]:
            same = next((x for x in results if x["detail"]["id"] == d["id"]), None)
            if same is None or any(row["key"] == key for row in rows):
                continue
            summary = {**money_and_luck([same]), **construction([same])}
            rows.append({"key": key, "label": labels[key],
                         **{k: summary.get(k) for k in ("n_lineups", "avg_proj", "avg_points", "avg_beat", "won",
                                                        "cost", "dupe_share", "avg_dupes", "salary_left")}})
        if len(rows) > 1:
            out.append({"id": d["id"], "title": d["title"], "fee": d["fee"], "field_size": d["field_size"],
                        "rows": rows})
    return out


def _shared_dupes(shared: List[Dict[str, Any]], person: str) -> Optional[tuple]:
    """(my duplicated share, the pros') over shared contests, each contest
    counted by my lineups in it. None with fewer than MIN_SHARED_LINEUPS of
    mine to compare."""
    mine, theirs, weights = [], [], []
    for contest in shared:
        me = next((r for r in contest["rows"] if r["key"] == person), None)
        pros = [r["dupe_share"] for r in contest["rows"] if r["key"] != person and r["dupe_share"] is not None]
        if me and me["dupe_share"] is not None and pros:
            mine.append(me["dupe_share"])
            theirs.append(float(np.mean(pros)))
            weights.append(me["n_lineups"])
    if sum(weights) < MIN_SHARED_LINEUPS:
        return None
    return float(np.average(mine, weights=weights)), float(np.average(theirs, weights=weights))


def _benchmark(summaries: List[Dict[str, Any]]) -> Dict[str, Any]:
    """The pros averaged equally (each person counts once, however many
    lineups they entered)."""
    out: Dict[str, Any] = {}
    for key in {k for s in summaries for k in s}:
        values = [s.get(key) for s in summaries if s.get(key) is not None]
        if not values:
            continue
        if isinstance(values[0], dict):
            keys = {k for v in values for k in v}
            out[key] = {k: float(np.mean([v.get(k, 0.0) for v in values])) for k in keys}
        elif isinstance(values[0], (int, float)):
            out[key] = float(np.mean(values))
    return out


def takeaways(mine: Dict[str, Any], pros: List[Dict[str, Any]], results: List[Dict[str, Any]],
              players: List[Dict[str, Any]], person: str, pro_keys: List[str],
              shared: Optional[List[Dict[str, Any]]] = None) -> Dict[str, List[str]]:
    """Plain-language observations about my (or my paper) lineups.

    Inputs:  mine ({**money_and_luck, **construction}), pros (the same for each
             tracked player with lineups), results (my graded contests),
             players (player_table), person ("me" / "paper"), pro_keys, shared
             (head_to_head).
    Output:  {good, fix, differences, luck}. good/fix use only what was knowable
             before lock; a difference from the pros is not by itself a mistake."""
    good, fix, differences, luck = [], [], [], []
    if not mine.get("n_lineups"):
        return {"good": good, "fix": fix, "differences": differences, "luck": luck}
    bench = _benchmark(pros)
    pct = lambda v: f"{100 * v:.0f}%"  # noqa: E731
    gap = lambda key: (mine[key] - bench[key]) if mine.get(key) is not None and bench.get(key) is not None else None  # noqa: E731

    # Wasted spots: knowable at lock, wrong whatever happened.
    dead: Counter = Counter()
    for r in results:
        d = r["detail"]
        for lineup in d["lineups"]:
            for s in lineup["slots"]:
                p = d["players"][s["id"]]
                if p["proj"] is not None and p["proj"] < DEAD_PROJ:
                    dead[p["name"]] += 1
    for name, count in dead.most_common(5):
        fix.append(f"{count} lineup slot(s) went to {name}, projected under {DEAD_PROJ:g} point before lock.")
    if mine.get("own_repeats"):
        fix.append(f"{mine['own_repeats']} lineup(s) repeated another of your own lineups in the same contest.")

    value = gap("avg_proj")
    if value is not None and abs(value) >= PROJ_GAP:
        text = (f"Your lineups projected {mine['avg_proj']:.1f} points on average, "
                f"{abs(value):.1f} {'above' if value > 0 else 'below'} the pros' {bench['avg_proj']:.1f}.")
        (good if value > 0 else fix).append(text)
    value = gap("sim_roi")
    if value is not None and abs(value) >= ROI_GAP:
        text = (f"Expected return before the games was {100 * mine['sim_roi']:+.0f}% against the pros' "
                f"{100 * bench['sim_roi']:+.0f}% (the sim runs optimistic; compare, don't bank it).")
        (good if value > 0 else fix).append(text)
    dupes = _shared_dupes(shared or [], person)
    if dupes and abs(dupes[0] - dupes[1]) >= DUPE_GAP:
        text = (f"In contests you and the pros both entered, {pct(dupes[0])} of your lineups were also entered "
                f"by someone else (pros {pct(dupes[1])}). Shared lineups split their prizes.")
        (fix if dupes[0] > dupes[1] else good).append(text)

    value = gap("salary_left")
    if value is not None and abs(value) >= SALARY_GAP:
        differences.append(f"Salary left unspent: you ${mine['salary_left']:,.0f}, pros ${bench['salary_left']:,.0f}.")
    value = gap("total_own")
    if value is not None and abs(value) >= OWN_GAP:
        differences.append(f"Ownership added up per lineup: you {pct(mine['total_own'])}, "
                           f"pros {pct(bench['total_own'])}.")
    for key, label in (("captain_pos", "captain"), ("split", "team split"), ("qb_stack", "QB stack size"),
                       ("flex_pos", "FLEX")):
        a, b = mine.get(key), bench.get(key)
        if a is None or b is None:
            continue
        for k in sorted(set(a) | set(b), key=lambda k: -abs(a.get(k, 0) - b.get(k, 0))):
            if abs(a.get(k, 0) - b.get(k, 0)) >= SHARE_GAP:
                differences.append(f"{label.capitalize()} {k}: you {pct(a.get(k, 0))}, pros {pct(b.get(k, 0))}.")
    value = gap("kdst")
    if value is not None and abs(value) >= KDST_GAP:
        differences.append(f"Kickers and defenses per lineup: you {mine['kdst']:.2f}, pros {bench['kdst']:.2f}.")

    gaps = []
    for row in players:
        theirs = [row["exposure"][k] for k in pro_keys if k in row["exposure"]]
        if theirs and person in row["exposure"]:
            gaps.append((row["exposure"][person] - float(np.mean(theirs)), row, float(np.mean(theirs))))
    for diff, row, theirs in sorted(gaps, key=lambda g: -abs(g[0]))[:5]:
        if abs(diff) < EXPOSURE_GAP:
            break
        result = ("" if row["actual"] is None or row["proj"] is None
                  else f" He scored {row['actual']:.1f} against {row['proj']:.1f} projected.")
        differences.append(f"{row['name']}: you {pct(row['exposure'][person])}, pros {pct(theirs)}.{result}")

    value = mine.get("money_pctile")
    if value is not None:
        verdict = "lucky" if value >= LUCKY else "unlucky" if value <= UNLUCKY else "about as expected"
        luck.append(f"Winnings beat {pct(value)} of the simulated outcomes of these same lineups ({verdict}).")
    if mine.get("exp_beat") is not None:
        luck.append(f"Your average lineup beat {pct(mine['beat_graded'])} of its field; before lock the "
                    f"expectation was {pct(mine['exp_beat'])}.")
    if mine.get("points_pctile") is not None:
        luck.append(f"Raw scoring: {mine['avg_points']:.1f} points a lineup against {mine['avg_proj']:.1f} projected "
                    f"(better than {pct(mine['points_pctile'])} of simulations). This mostly says how the game "
                    "went, which hits the whole field.")
    swing: Counter = Counter()
    for r in results:
        d = r["detail"]
        count = sum(1 for l in d["lineups"] if l["slots"])
        for p in d["players"]:
            if p["swing"] is not None:
                swing[p["name"]] += p["swing"] * count / max(mine["n_lineups"], 1)
    ranked = sorted(swing.items(), key=lambda kv: kv[1])
    helped = [f"{name} (+{v:.1f})" for name, v in ranked[::-1][:3] if v >= 0.5]
    hurt = [f"{name} ({v:.1f})" for name, v in ranked[:3] if v <= -0.5]
    if helped:
        luck.append("Surprises that helped, in points per lineup against the field: " + ", ".join(helped) + ".")
    if hurt:
        luck.append("Surprises that hurt: " + ", ".join(hurt) + ".")
    return {"good": good, "fix": fix, "differences": differences, "luck": luck}


# ── pages ───────────────────────────────────────────────────────────────────

def _opponents(season: int, week: int) -> Dict[str, str]:
    path = ab._SCHEDULE.format(season=season)
    if not os.path.exists(path):
        return {}
    with open(path, "r", encoding="utf-8-sig", newline="") as f:
        out = {}
        for r in csv.DictReader(f):
            if int(r["week"]) == week:
                out[r["away_team"]], out[r["home_team"]] = r["home_team"], r["away_team"]
    return out


def _full_summary(results: List[Dict[str, Any]], opponents: Dict[str, str]) -> Dict[str, Any]:
    return {**money_and_luck(results), **construction(results, opponents)}


def report(week: int, slate: str, view: str = "me", projections: str = "etr", min_fee: float = 0.0,
           bench_fee: float = 100.0, season: int = SEASON) -> Dict[str, Any]:
    """Everything the slate view shows.

    Inputs:  view (a people() key), projections ("etr" / "sim"), min_fee (the
             viewed person's contests), bench_fee (the pros' contests when they
             are the comparison). Me and my paper lineups are compared in full.
    Output:  {slate, view, projections_used, people, contests, compare, players,
             head_to_head, takeaways, notes, missing_payout, paper_unmatched}."""
    everyone = people()
    if view not in {p["key"] for p in everyone}:
        raise ValueError(f"unknown person: {view}")
    opponents = _opponents(season, week)
    with _LOCK:
        _WEEK_PARQUET_CACHE.pop(week, None)  # never grade on a stale sim
        try:
            data = _Slate(season, week, slate)
            if not data.files:
                raise ValueError("no standings files for that slate")
            by_person, shared_results = {}, {}
            for person in everyone:
                if person["key"] == view:
                    fee = min_fee
                else:
                    fee = bench_fee if person["kind"] == "pro" else 0.0
                by_person[person["key"]] = data.results(person, projections, fee)
            # Head to head ignores the buy-in filter: only the viewed person's
            # own contests, against whichever pros were in them.
            theirs = {r["detail"]["id"] for r in by_person[view]}
            files = [f for f in data.files if f"{week}/{slate}/{f['stem']}" in theirs]
            for person in everyone:
                if person["kind"] == "pro" and person["key"] != view:
                    graded = [data.grade(person, f, projections) for f in files]
                    shared_results[person["key"]] = [g for g in graded if g.get("detail") and g["entries"]]
        finally:
            _WEEK_PARQUET_CACHE.pop(week, None)

    compare = [{"key": p["key"], "label": p["label"], "kind": p["kind"],
                **_full_summary(by_person[p["key"]], opponents)} for p in everyone]
    players = player_table(by_person)
    shared = head_to_head({"key": view, "results": by_person[view]}, shared_results,
                          {p["key"]: p["label"] for p in everyone})
    pro_keys = [p["key"] for p in everyone if p["kind"] == "pro"]
    notes = None
    if view in ("me", "paper"):
        mine = next(c for c in compare if c["key"] == view)
        pros = [c for c in compare if c["key"] in pro_keys and c.get("n_lineups")]
        notes = takeaways(mine, pros, by_person[view], players, view, pro_keys, shared)
    viewed = by_person[view]
    used = sorted({r["projections"] for results in by_person.values() for r in results if r.get("projections")})
    return {
        "week": week, "slate": slate, "label": slate_label(week, slate), "view": view,
        "format": "showdown" if slate.startswith("showdown_") else "classic",
        "projections_used": used,
        "people": [{k: p[k] for k in ("key", "label", "kind")} for p in everyone],
        "contests": [r["detail"] for r in viewed],
        "compare": compare, "players": players, "takeaways": notes, "head_to_head": shared,
        "notes": load_notes().get(f"{week}/{slate}", ""),
        "missing_payout": sorted({r["detail"]["title"] for r in viewed if r["missing_payout"]}),
        "paper_unmatched": sorted(Counter(str(e.get("contest_name")) for e in data.paper_unmatched).items()),
    }


def habits(slate_format: str = "showdown", min_fee: float = 100.0, season: int = SEASON) -> Dict[str, Any]:
    """How each person builds across every downloaded slate of one format.

    min_fee limits the pros only. No projections here (ETR files exist for the
    latest weeks only), so this is construction and results, not decisions."""
    everyone = people()
    totals = {p["key"]: {"rows": [], "slates": set()} for p in everyone}
    # No projections here, so it needn't hold up the slate view's lock.
    with _HABITS_LOCK:
        for slate in list_slates(season):
            if slate["format"] != slate_format:
                continue
            data = _Slate(season, slate["week"], slate["slate"])
            for person in everyone:
                results = data.results(person, "none", min_fee if person["kind"] == "pro" else 0.0)
                if not results:
                    continue
                opponents = _opponents(season, slate["week"]) if slate_format == "classic" else {}
                totals[person["key"]]["rows"].append((results, opponents))
                totals[person["key"]]["slates"].add((slate["week"], slate["slate"]))
    out = []
    for person in everyone:
        rows = totals[person["key"]]["rows"]
        results = [r for slate_results, _o in rows for r in slate_results]
        opponents = {k: v for _r, o in rows for k, v in o.items()}
        summary = _full_summary(results, opponents) if results else {}
        # Luck ranges and bring-backs belong to one week's games.
        for key in ("money_pctile", "points_pctile", "bring_back"):
            summary.pop(key, None)
        out.append({"key": person["key"], "label": person["label"], "kind": person["kind"],
                    "n_slates": len(totals[person["key"]]["slates"]), **summary})
    return {"format": slate_format, "min_fee": min_fee, "people": out}


def load_notes() -> Dict[str, str]:
    """{"week/slate": text}. A damaged file raises: showing no notes would
    invite typing over them."""
    path = os.path.join(_DIR, "notes.json")
    if not os.path.exists(path):
        return {}
    with open(path, "r", encoding="utf-8") as f:
        return json.load(f)


def save_notes(week: int, slate: str, text: str) -> Dict[str, str]:
    notes = load_notes()
    notes[f"{int(week)}/{paper_store._safe_slate_id(slate)}"] = str(text)[:20000]
    ab._atomic_write(os.path.join(_DIR, "notes.json"), json.dumps(notes, indent=2))
    return {"saved": True}


def fetch_payouts(week: int, season: int = SEASON, since_days: float = 10) -> Dict[str, Any]:
    """Save DK's payout tables for this week's contests, taking the contest ids
    from the contest-standings zips in ~/Downloads (works after settle).

    Output: {"ids": number of zips found, "saved": tables written}."""
    from scripts.dfs_ownership.snapshot_contest_payouts import ids_from_downloads, snapshot_contest_ids
    ids = ids_from_downloads(os.path.join(os.path.expanduser("~"), "Downloads"), since_days)
    return {"ids": len(ids), "saved": snapshot_contest_ids(season, ids, week) if ids else 0}
