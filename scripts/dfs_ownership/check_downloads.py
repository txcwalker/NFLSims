"""Did every shortlisted standings file land in Downloads? And clean up double downloads.

Run through the daily command (before --import):
    contest_watch_daily.py --check      # report only
    contest_watch_daily.py --dedupe     # remove double downloads, then report

"Expected" is the worklist itself: every shortlisted contest that is final and not yet in the
archive. Each one is reported as downloaded, MISSING, cancelled (DK never ran it, e.g. it did
not fill), or downloaded-but-bad (unreadable, or exported while games were still on).

Cleanup rule for a contest with several files: keep the best one (readable, finished, most
rows; a zip over an extracted csv on a tie). Another file whose CSV bytes are IDENTICAL to the
kept one is deleted (nothing is lost). One that differs is moved to
<Downloads>/duplicate_standings/ for you to look at. Only files newer than --since-days are touched.

Inputs : Downloads, worklist rows, DK public contest detail (only for missing ids).
Outputs: a printed report; with dedupe, deleted/moved files.
"""
from __future__ import annotations

import glob
import hashlib
import html
import io
import os
import shutil
import sys
import time

import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from scripts.dfs_ownership import contest_filing as cf  # noqa: E402
from src.scrapers import contest_watch as cw  # noqa: E402

DUP_DIR = "duplicate_standings"
REPORT_PATH = os.path.join(ROOT, "data", "postmortem", "download_check.html")
# contest ids Cam has given up on (never ran, not exportable): {"<id>": "<date added>"}
SKIP_PATH = os.path.join(ROOT, "data", "contest_watch", "skipped.json")


def load_skips(path: str = SKIP_PATH) -> set:
    """Contest ids marked as not coming, so they stop counting as missing."""
    return {int(k) for k in (cw.load_json_lenient(path, {}) or {})}


def add_skips(ids: list, path: str = SKIP_PATH) -> set:
    """Remember ids (from --skip) and return the whole skip set."""
    cur = cw.load_json_lenient(path, {}) or {}
    cur.update({str(i): time.strftime("%Y-%m-%d") for i in ids})
    cw.atomic_write_json(path, cur)
    return {int(k) for k in cur}


def inspect(path: str) -> dict:
    """One standings file -> {path, ok, error, rows, unfinished, digest, mtime, is_zip}.

    `rows` = entry rows (rows with a Rank); `unfinished` = any entry still has time remaining,
    i.e. it was exported mid-game; `digest` identifies the CSV content, zipped or not."""
    info = {"path": path, "ok": False, "error": "", "rows": 0, "unfinished": False, "digest": "",
            "mtime": os.path.getmtime(path), "is_zip": path.lower().endswith(".zip")}
    try:
        data = cf.read_standings(path)
        info["digest"] = hashlib.sha1(data).hexdigest()
        df = pd.read_csv(io.BytesIO(data), usecols=["Rank", "TimeRemaining"], low_memory=False)
        entries = df[df["Rank"].notna()]
        info["rows"] = len(entries)
        info["unfinished"] = bool((pd.to_numeric(entries["TimeRemaining"], errors="coerce").fillna(0) > 0).any())
        info["ok"] = info["rows"] > 0
        if not info["ok"]:
            info["error"] = "no entries in the file"
    except Exception as exc:  # half-finished download, not a zip, wrong columns
        info["error"] = f"{type(exc).__name__}: {exc}"
    return info


def scan(folder: str, since_days: float) -> dict:
    """{contest_id: [inspect(...), ...]} for recent DK exports in `folder`, best file first."""
    cutoff = time.time() - since_days * 86400
    found: dict = {}
    for p in glob.glob(os.path.join(folder, "contest-standings-*")):
        if not p.lower().endswith((".zip", ".csv")) or os.path.getmtime(p) < cutoff:
            continue
        cid = cf.standings_filename_id(p)
        if cid:
            found.setdefault(cid, []).append(inspect(p))
    for files in found.values():
        files.sort(key=lambda f: (f["ok"], not f["unfinished"], f["rows"], f["is_zip"], f["mtime"]), reverse=True)
    return found


def dedupe(found: dict, folder: str) -> tuple:
    """Apply the cleanup rule (module docstring) to scan() output, in place.
    Returns (deleted paths, moved paths)."""
    deleted, moved = [], []
    dup_dir = os.path.join(folder, DUP_DIR)
    for files in found.values():
        keep = files[0]
        for f in files[1:]:
            if keep["ok"] and f["digest"] and f["digest"] == keep["digest"]:
                os.remove(f["path"])
                deleted.append(f["path"])
            else:
                os.makedirs(dup_dir, exist_ok=True)
                dest = os.path.join(dup_dir, os.path.basename(f["path"]))
                shutil.move(f["path"], dest)
                moved.append(dest)
        del files[1:]
    return deleted, moved


def compare(expected: list, found: dict, fetch_detail) -> dict:
    """Sort the worklist rows into downloaded / bad / missing / cancelled / unfilled / live.

    Inputs: expected (worklist rows: final, not yet archived), found (scan output),
    fetch_detail(cid) -> DK detail JSON, called only for ids with no file."""
    out: dict = {"ok": [], "bad": [], "missing": [], "cancelled": [], "unfilled": [], "live": []}
    for r in expected:
        files = found.get(int(r["contest_id"]))
        if files:
            best = files[0]
            if best["ok"] and not best["unfinished"]:
                out["ok"].append(r)
            else:
                why = best["error"] or "exported before the games finished: download again"
                out["bad"].append({**r, "why": why})
            continue
        detail = (fetch_detail(r["contest_id"]) or {}).get("contestDetail") or {}
        state = detail.get("contestState") or "unknown"
        entries, cap = detail.get("entries") or 0, detail.get("maximumEntries") or 0
        why = f"DK says {state}" + (f", {entries:,}/{cap:,} entries" if cap else "")
        if state.lower().startswith("cancel"):
            out["cancelled"].append(r)
        elif "must fill" in (r.get("name") or "").lower() and entries < cap:
            # DK reports these as "Completed", but an unfilled Must Fill contest never ran
            out["unfilled"].append({**r, "why": why})
        elif state.lower() in ("live", "upcoming"):
            out["live"].append({**r, "why": why})
        else:
            out["missing"].append({**r, "why": why})
    return out


def report(res: dict, expected: list, found: dict, pending: int, deleted: list, moved: list) -> None:
    """Print the check: totals, then every contest that needs attention."""
    if deleted or moved:
        print(f"Cleanup: deleted {len(deleted)} identical copies, moved {len(moved)} differing ones to {DUP_DIR}/")
    dups = sum(len(v) - 1 for v in found.values())
    want = {int(r["contest_id"]) for r in expected}
    print(f"Expected {len(expected)}: {len(res['ok'])} downloaded, {len(res['missing'])} missing, "
          f"{len(res['bad'])} bad, {len(res['cancelled']) + len(res['unfilled'])} never ran (cancelled or unfilled), "
          f"{len(res['live'])} still live. "
          f"Also {len(set(found) - want)} downloads not on the list, {pending} contests not final yet.")
    if dups:
        print(f"{dups} double downloads found (run with --dedupe to remove them)")
    for title, rows in (("MISSING", res["missing"]), ("BAD FILE", res["bad"]), ("cancelled", res["cancelled"]),
                        ("unfilled", res["unfilled"]), ("live", res["live"])):
        for r in sorted(rows, key=lambda r: (r["left"], r["slate"])):
            print(f"  {title:9s} {r['left']}d  wk{r['week']} {r['slate']:22s} {r['name'][:60]}  "
                  f"[{r['contest_id']}] {r.get('why', '')}")
    if ready(res):
        print("READY: every expected file is here. Next: contest_watch_daily.py --import --archive-zips")
    else:
        print(f"NOT READY: {len(res['missing'])} missing, {len(res['bad'])} bad "
              "(download them, or --skip <id> for one that will never exist)")


def ready(res: dict) -> bool:
    """True when nothing is left to download (unfilled, cancelled and live contests do not count)."""
    return not res["missing"] and not res["bad"]


def render(res: dict, expected: list) -> str:
    """compare() output -> a standalone page: a READY / NOT READY banner, then linked tables."""
    css = ("body{font:14px system-ui;margin:24px;background:#12141a;color:#e6e6e6}a{color:#7cc4ff}"
           "td,th{padding:3px 10px;text-align:left}th{border-bottom:1px solid #555}table{border-collapse:collapse}"
           ".m{color:#8a93a3}.ok{color:#6fd08c}.no{color:#ff6b6b}button{padding:4px 10px;cursor:pointer}"
           "tr.seen{opacity:.45}")
    banner = (f"<h1 class='ok'>READY to import</h1>" if ready(res) else
              f"<h1 class='no'>NOT READY: {len(res['missing'])} missing, {len(res['bad'])} bad</h1>")
    parts = [f"<!doctype html><meta charset='utf-8'><title>Download check</title><style>{css}</style>", banner,
             f"<p class='m'>{len(res['ok'])} of {len(expected)} expected files downloaded. Checked "
             f"{time.strftime('%a %b %d %I:%M%p')}. Run the check again after downloading.</p>"]
    sections = (("missing", "Missing: download these"), ("bad", "Bad file: download again"),
                ("cancelled", "Cancelled by DK (nothing to do)"), ("unfilled", "Never filled (nothing to do)"),
                ("live", "Still live: export after it finishes"))
    for key, title in sections:
        rows = sorted(res.get(key, []), key=lambda r: (r.get("left", 0), r.get("slate", "")))
        if not rows:
            continue
        parts.append(f"<h2>{title} <span class='m'>({len(rows)})</span></h2>")
        if key in ("missing", "bad"):
            parts.append("<button onclick='openNext(this)'>Open next 10 (allow pop-ups)</button>")
        parts.append("<table><tr><th>Left<th>Week<th>Slate<th>Contest<th>ID<th>Note</tr>")
        for r in rows:
            parts.append(
                f"<tr><td>{r.get('left', '')}d<td>{r.get('week', '')}<td>{html.escape(str(r.get('slate', '')))}"
                f"<td><a href='https://www.draftkings.com/contest/gamecenter/{r['contest_id']}' target='_blank'>"
                f"{html.escape(str(r.get('name', r['contest_id'])))}</a><td class='m'>{r['contest_id']}"
                f"<td class='m'>{html.escape(str(r.get('why', '')))}</tr>")
        parts.append("</table>")
    parts.append("<script>function openNext(b){var t=b.nextElementSibling,"
                 "rs=Array.from(t.querySelectorAll('tr:not(.seen) a')).slice(0,10);"
                 "for(var i=0;i<rs.length;i++){var w=window.open(rs[i].href,'_blank');"
                 "if(!w){alert('Allow pop-ups for this page, then click again.');break}"
                 "w.opener=null;rs[i].closest('tr').classList.add('seen')}}</script>")
    return "\n".join(parts)
