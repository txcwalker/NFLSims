"""Shared filing logic for DK standings exports: which week/slate folder a
contest belongs in, what its file is called, and the actual extract-and-record.

Used by import_downloads.py (files whatever DK zips are sitting in Downloads)
and export_worklist.py (needs to know if a contest is already on disk).

Naming convention kept from the hand-filed archive: `<slug>_<price>_<N>max.csv`
(e.g. `firstdown_1_20max.csv`, `minimax_.5_150max.csv`), where the stem also
keys the contest's payouts.json entry. Two contests sharing a stem get a
prize-pool tag on the name part (`powersweep100_150_3max`) -- the same trick
Cam used by hand -- and then the last digits of the contest id as a last resort.
Qualifiers keep their "#N" digits in the slug, so they never collide.

Inputs/outputs are plain dicts and paths; network calls are injected so the
tests run offline.
"""
from __future__ import annotations

import glob
import io
import json
import os
import re
import sys
import zipfile
from datetime import datetime, timezone
from typing import Any, Callable, Dict, List, Optional

import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
if ROOT not in sys.path:
    sys.path.insert(0, ROOT)

from scripts.dfs_ownership import snapshot_contest_payouts as scp  # noqa: E402
from src.scrapers import contest_watch  # noqa: E402

ARCHIVE = scp.ARCHIVE
_SHOWDOWN_RE = re.compile(r"\(.*(?:@|\bvs\.?\s).*\)")


def load_schedule() -> pd.DataFrame:
    """The season schedule (week numbers + game dates), as snapshot_contest_payouts reads it."""
    return pd.read_csv(scp.SCHEDULE)


def is_showdown(name: str) -> bool:
    """A contest name with '(AWAY @ HOME)' or the word Showdown is a single-game slate."""
    return bool(_SHOWDOWN_RE.search(name or "") or "Showdown" in (name or ""))


def slate_folder(year: int, week: int, draft_group_id: Optional[int], name: str,
                 sched: pd.DataFrame, archive: str = ARCHIVE) -> Optional[str]:
    """Contest -> slate folder name inside week_NN, or None if it can't be filed.

    Inputs:  year/week; draft_group_id (DK draftGroupId); name (contest name);
             sched (schedule frame); archive (root, overridable for tests).
    Output:  'showdown_<A>_<H>' for a single-game contest (None when the teams
             do not play that week); otherwise the folder whose manifest.json
             holds this draft group (main_slate, classic_*), else the folder
             name the classic-slate registry chose, else 'classic_dg<id>'.
    Purpose: files a download without asking which slate it was."""
    if is_showdown(name):
        old = scp.ARCHIVE
        scp.ARCHIVE = archive  # _showdown_folder reuses an existing folder for the same two teams
        try:
            return scp._showdown_folder(year, week, name, sched)
        finally:
            scp.ARCHIVE = old
    if draft_group_id is None:
        return None
    week_dir = os.path.join(archive, str(year), f"week_{week:02d}")
    for mp in sorted(glob.glob(os.path.join(week_dir, "*", "manifest.json"))):
        try:
            with open(mp, encoding="utf-8") as f:
                if int(json.load(f).get("dk_draft_group_id") or 0) == int(draft_group_id):
                    return os.path.basename(os.path.dirname(mp))
        except (OSError, ValueError):
            continue
    try:
        from src.scrapers import dk_classic_slates
        entry = (dk_classic_slates._load().get(str(year), {}).get(str(week), {}) or {}).get(str(draft_group_id))
        if entry and entry.get("folder"):
            return entry["folder"]
    except Exception:  # noqa: BLE001 -- registry is optional
        pass
    return f"classic_dg{int(draft_group_id)}"


def csv_field_size(source) -> int:
    """Highest Rank in a standings CSV (path or file-like) = the field size."""
    ranks = pd.read_csv(source, usecols=["Rank"])["Rank"]
    return int(ranks.max()) if len(ranks) else 0


def _prize_tag(prize: float) -> str:
    return str(int(round(prize / 1000))) if prize >= 1000 else str(int(prize))


def candidate_stems(base: str, prize_pool: float, contest_id: int) -> List[str]:
    """Stems to try in order: the plain one, then name+prize tag, then name+id tail."""
    name, _, suffix = base.rpartition("_")
    name, _, price = name.rpartition("_")
    tail = f"_{price}_{suffix}"
    return [base, f"{name}{_prize_tag(prize_pool or 0)}{tail}", f"{name}{str(contest_id)[-4:]}{tail}"]


def choose_stem(folder: str, base: str, prize_pool: float, contest_id: int, field: int) -> tuple:
    """Pick the file stem for a contest.

    Returns (stem, existing) where `existing` is True when a file with that
    stem is already there AND has the same field size (so it is this contest,
    already downloaded -- nothing to write). A same-named file with a different
    field is another contest, so the next candidate is tried."""
    # Hand-filed names differ from DK's ("millionaire_4444_19max" for the "$2.5M MEGA
    # Millionaire"), so first look for ANY file with the same price+max-entries tail
    # and the same field size: that is this contest, already downloaded.
    tail = "_" + "_".join(base.rsplit("_", 2)[1:])
    for other in sorted(glob.glob(os.path.join(folder, "*" + tail + ".csv"))):
        if os.path.basename(other).upper().startswith("BR_"):
            continue
        try:
            if csv_field_size(other) == field:
                return os.path.splitext(os.path.basename(other))[0], True
        except Exception:  # noqa: BLE001
            continue
    for stem in candidate_stems(base, prize_pool, contest_id):
        path = os.path.join(folder, stem + ".csv")
        if not os.path.exists(path):
            return stem, False
        try:
            if csv_field_size(path) == field:
                return stem, True
        except Exception:  # noqa: BLE001 -- unreadable file: treat as a different contest
            continue
    return candidate_stems(base, prize_pool, contest_id)[-1], False


def read_standings(path: str) -> bytes:
    """Bytes of the standings CSV from a DK `contest-standings-<id>.zip` (first
    .csv inside) or from a plain .csv."""
    if path.lower().endswith(".zip"):
        with zipfile.ZipFile(path) as z:
            names = [n for n in z.namelist() if n.lower().endswith(".csv")]
            if not names:
                raise ValueError("no .csv inside the zip")
            return z.read(names[0])
    with open(path, "rb") as f:
        return f.read()


def record_payout(folder: str, rec: Dict[str, Any], year: int, week: int, slate: str,
                  draft_group_id: Optional[int]) -> None:
    """Merge one contest's payout record into <folder>/payouts.json (by contest_id)."""
    path = os.path.join(folder, "payouts.json")
    with contest_watch.file_lock(path):
        doc = contest_watch.load_json_lenient(path, None) or {"contests": []}
        by_id = {c["contest_id"]: c for c in doc.get("contests", [])}
        by_id[rec["contest_id"]] = rec
        doc.update({"year": year, "week": week, "slate_id": slate,
                    "draft_group_id": doc.get("draft_group_id") or draft_group_id,
                    "updated_at": datetime.now(timezone.utc).isoformat(),
                    "contests": sorted(by_id.values(), key=lambda x: (x["stem"], -(x.get("prize_pool") or 0)))})
        with open(path + ".tmp", "w", encoding="utf-8") as f:
            json.dump(doc, f, indent=2)
        os.replace(path + ".tmp", path)


def import_standings(path: str, cid: int, year: int, sched: pd.DataFrame,
                     fetch_detail: Callable[[int], Optional[dict]],
                     fetch_payout: Callable[[int], dict],
                     archive: str = ARCHIVE, dry_run: bool = False) -> Dict[str, Any]:
    """File one downloaded standings export.

    Inputs:  path -- the .zip/.csv; cid -- the DK contest id from its filename;
             fetch_detail(cid) -> DK contest-detail JSON ({'contestDetail': ...});
             fetch_payout(cid) -> {'tiers': [...], 'error': ...} (injected so
             tests need no network); dry_run -- report, write nothing.
    Output:  {'status': 'imported'|'have'|'skipped'|'error', 'reason', 'name',
             'slate', 'week', 'file'}.
    Purpose: identifies the contest from its id (name, fee, entries per user,
             prize pool, start time, draft group), picks week + slate folder,
             names the CSV by the archive convention, saves the payout table."""
    raw = fetch_detail(cid)
    cd = (raw or {}).get("contestDetail")
    if not cd:
        return {"status": "error", "reason": "DK returned no detail for this id"}
    name = cd.get("name", "")
    out = {"name": name}
    if cd.get("sport") != "NFL":
        return {**out, "status": "skipped", "reason": f"sport {cd.get('sport')}"}
    if contest_watch._OTHER_STYLE_RE.search(name):
        return {**out, "status": "skipped", "reason": "not a Classic/Showdown contest"}
    week = scp.week_of_start(cd.get("contestStartTime"), sched)
    if week is None:
        return {**out, "status": "skipped", "reason": "start time outside weeks 1-22"}
    slate = slate_folder(year, week, cd.get("draftGroupId"), name, sched, archive)
    if slate is None:
        return {**out, "status": "skipped", "week": week, "reason": "no matching slate folder (teams not in this week's schedule)"}
    out.update({"week": week, "slate": slate})
    folder = os.path.join(archive, str(year), f"week_{week:02d}", slate)

    try:
        data = read_standings(path)
        field = csv_field_size(io.BytesIO(data))
    except Exception as e:  # noqa: BLE001
        return {**out, "status": "error", "reason": f"unreadable standings file: {e}"}

    c = {"name": name, "entry_fee": cd.get("entryFee"), "max_entries_per_user": cd.get("maximumEntriesPerUser") or 1}
    base = scp.contest_stem(c)
    prize = float(cd.get("totalPayouts") or 0)
    stem, have = choose_stem(folder, base, prize, cid, field)
    out["file"] = os.path.join(f"week_{week:02d}", slate, stem + ".csv")
    if have:
        return {**out, "status": "have", "reason": "same contest already on disk"}
    if dry_run:
        return {**out, "status": "imported", "reason": "dry run"}

    os.makedirs(folder, exist_ok=True)
    with open(os.path.join(folder, stem + ".csv"), "wb") as f:
        f.write(data)
    pay = fetch_payout(cid)
    if pay.get("tiers"):
        rec = {"contest_id": cid, "name": name, "stem": stem, "entry_fee": cd.get("entryFee"),
               "prize_pool": prize, "max_entries": cd.get("maximumEntries"),
               "max_entries_per_user": c["max_entries_per_user"],
               "paying_positions": max(t["rank_end"] for t in pay["tiers"]),
               "guaranteed": cd.get("isGuaranteed"), "start_time": cd.get("contestStartTime"),
               "fetched_at": datetime.now(timezone.utc).isoformat(), "tiers": pay["tiers"]}
        record_payout(folder, rec, year, week, slate, cd.get("draftGroupId"))
        return {**out, "status": "imported", "reason": "csv + payout table saved"}
    return {**out, "status": "imported",
            "reason": f"csv saved, NO payout table ({pay.get('error') or 'cash tiers empty: seat/ticket prizes only'}); "
                      "the leaderboard counts money only with one"}


def standings_filename_id(path: str) -> Optional[int]:
    """'contest-standings-198675507 (1).zip' -> 198675507 (None if not a DK export name)."""
    m = re.match(r"contest-standings-(\d+)", os.path.basename(path), re.I)
    return int(m.group(1)) if m else None
