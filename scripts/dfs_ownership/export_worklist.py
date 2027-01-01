"""Build the "which standings can I still export?" page.

    venv\\Scripts\\python.exe scripts/dfs_ownership/export_worklist.py            # Cam's shortlist (contest_watch.is_wanted) inside DK's export window
    ... --all                      # every watched contest, not just the shortlist
    ... --week 14                  # one week only
    ... --days 10                  # window length (default 10; DK's help article, third-party mirror)
    ... --include-downloaded       # also list ones already on disk (collapsed by default)

Writes data/postmortem/export_worklist.html (gitignored, local only) and prints
a summary. Each row links to the contest's DK page; click Export Lineups to CSV
there, leave the zip in Downloads, then run import_downloads.py.

Source: the durable watchlist (src/scrapers/contest_watch.py), first topped up
from the lobby ledger and every saved payouts.json (watch_contests.py seed).
A start date marked "~" was derived from the lobby's day label, so it can be a
day off for contests we only saw once -- the real date is filled in the next
time the lobby shows the contest, or when a payout table is saved.

A contest counts as downloaded when its payouts.json entry's stem file exists
in the slate folder, or the plain stem file exists and no other watched
contest in the slate shares that stem.
"""
from __future__ import annotations

import argparse
import html
import os
import sys
from collections import Counter, defaultdict
from datetime import datetime, timezone

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, ROOT)

from scripts.dfs_ownership import contest_filing as cf  # noqa: E402
from scripts.dfs_ownership import watch_contests as wc  # noqa: E402
from src.scrapers import contest_watch as cw  # noqa: E402

OUT_PATH = os.path.join(ROOT, "data", "postmortem", "export_worklist.html")
BATCH = 10  # tabs per click of a section's "Open next" button

# Runs in the browser page only (Word ignores scripts). Opening is remembered in localStorage by
# contest id, so each click continues where the last one stopped, across reloads and rebuilds.
_JS = """
function seen(id){try{return localStorage.getItem('opened:'+id)}catch(e){return null}}
function mark(tr,on){tr.classList.toggle('seen',on);try{on?localStorage.setItem('opened:'+tr.dataset.id,'1'):localStorage.removeItem('opened:'+tr.dataset.id)}catch(e){}}
function refresh(sec){var left=sec.querySelectorAll('tr[data-id]:not(.seen)').length,b=sec.querySelector('.go');
  b.textContent=left?'Open next '+Math.min(BATCH,left)+' ('+left+' left)':'All opened';b.disabled=!left}
function openNext(btn){var sec=btn.closest('section'),rows=Array.from(sec.querySelectorAll('tr[data-id]:not(.seen)')).slice(0,BATCH);
  for(var i=0;i<rows.length;i++){var w=window.open(rows[i].querySelector('a').href,'_blank');
    if(!w){alert('The browser blocked the pop-ups. Allow pop-ups for this page (icon at the right of the address bar), then click again.');break}
    w.opener=null;mark(rows[i],true)}
  refresh(sec)}
function resetSection(btn){var sec=btn.closest('section');sec.querySelectorAll('tr[data-id]').forEach(function(tr){mark(tr,false)});refresh(sec)}
document.querySelectorAll('section').forEach(function(sec){sec.querySelectorAll('tr[data-id]').forEach(function(tr){if(seen(tr.dataset.id))tr.classList.add('seen')});refresh(sec)});
"""


SETTLE_HOURS = 6  # a contest is treated as still in progress for this long after its start (games run ~3.5h, then DK validates)


def build_rows(year: int = 2026, window_days: int = cw.EXPORT_WINDOW_DAYS, week: int | None = None,
               watchlist: dict | None = None, archive: str = cf.ARCHIVE, today: datetime | None = None,
               min_prize: float = 0, min_fee: float = 0, now: datetime | None = None,
               wanted_only: bool = False) -> list:
    """Watchlist -> one dict per contest that is still inside the export window.

    Each dict: record fields + week, slate, base (stem), have (bool), left (days),
    start (ET datetime), pending (True while the games are still being played or
    scored, so there is no final file yet). min_prize/min_fee drop small
    contests. wanted_only keeps just Cam's shortlist (contest_watch.is_wanted).
    Sorted soonest-to-expire first, then biggest prize."""
    sched = cf.load_schedule()
    wl = cw.load_watchlist() if watchlist is None else watchlist
    now = now or datetime.now(cw._ET)
    today = today or now
    # stems per slate, to tell a unique plain-stem file from a shared one
    rows, stem_count = [], Counter()
    for rec in wl.values():
        st = cw.start_datetime(rec)
        if st is None:
            continue
        left = (st.date() - today.date()).days + window_days
        if left < 0 or (rec.get("prize_pool") or 0) < min_prize or (rec.get("entry_fee") or 0) < min_fee:
            continue
        if wanted_only and not cw.is_wanted(rec["name"], rec.get("entry_fee"), rec.get("prize_pool"), st):
            continue
        if st > now and (st - now).total_seconds() > 3 * 86400:  # next week's contests are not worth listing yet
            continue
        wk = cf.scp.week_of_start(datetime.fromtimestamp(rec["start_ms"] / 1000, timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"), sched)
        if wk is None or (week and wk != week):
            continue
        slate = cf.slate_folder(year, wk, rec.get("dg"), rec["name"], sched, archive)
        if slate is None:
            continue
        mepu = int(rec.get("max_entries_per_user") or 1)
        base = cf.scp.contest_stem({"name": rec["name"], "entry_fee": rec.get("entry_fee") or 0,
                                    "max_entries_per_user": mepu})
        stem_count[(wk, slate, base)] += 1
        rows.append({**rec, "week": wk, "slate": slate, "base": base, "left": left, "start": st,
                     "pending": (now - st).total_seconds() < SETTLE_HOURS * 3600})

    payout_cache: dict = {}
    for r in rows:
        folder = os.path.join(archive, str(year), f"week_{r['week']:02d}", r["slate"])
        if folder not in payout_cache:
            doc = cw.load_json_lenient(os.path.join(folder, "payouts.json"), {}) or {}
            payout_cache[folder] = {c["contest_id"]: c.get("stem") for c in doc.get("contests", [])}
        stem = payout_cache[folder].get(r["contest_id"])
        if stem:
            r["have"] = os.path.exists(os.path.join(folder, stem + ".csv"))
        else:
            r["have"] = (stem_count[(r["week"], r["slate"], r["base"])] == 1
                         and os.path.exists(os.path.join(folder, r["base"] + ".csv")))
    rows.sort(key=lambda r: (r["left"], -(r.get("prize_pool") or 0)))
    return rows


def render(rows: list, include_downloaded: bool) -> str:
    """Rows -> a standalone HTML page, grouped by week and slate."""
    pend = [r for r in rows if r["pending"] and not r["have"]]
    todo = [r for r in rows if not r["have"] and not r["pending"]]
    done = [r for r in rows if r["have"]]
    css = ("body{font:14px system-ui;margin:24px;background:#12141a;color:#e6e6e6}a{color:#7cc4ff}"
           "td,th{padding:3px 10px;text-align:left}th{border-bottom:1px solid #555}h2{margin:26px 0 6px}"
           ".r{color:#ff6b6b;font-weight:700}.o{color:#ffb86b}.m{color:#8a93a3}table{border-collapse:collapse}"
           "button{margin:0 8px 6px 0;padding:4px 10px;cursor:pointer}button:disabled{cursor:default;opacity:.5}tr.seen{opacity:.45}")

    def table(rs: list) -> str:
        out = ["<table><tr><th>Left<th>Starts (ET)<th>Entry<th>Prize<th>Entries<th>Max/user<th>Contest<th>ID</tr>"]
        for r in rs:
            cls = "r" if r["left"] <= 2 else "o" if r["left"] <= 4 else ""
            ent = f"{r.get('current_entries') or 0:,}" + (f" / {r['max_entries']:,}" if r.get("max_entries") else "")
            approx = "~" if r.get("start_approx") else ""
            out.append(
                f'<tr data-id="{r["contest_id"]}"><td class="{cls}">{r["left"]}d<td>{approx}{r["start"]:%a %b %d %I:%M%p}'
                f'<td>${r.get("entry_fee") or 0:g}<td>${(r.get("prize_pool") or 0):,.0f}<td>{ent}'
                f'<td>{r.get("max_entries_per_user") or ""}'
                f'<td><a href="https://www.draftkings.com/contest/gamecenter/{r["contest_id"]}" target="_blank">'
                f'{html.escape(r["name"])}</a><td class="m">{r["contest_id"]}</tr>')
        out.append("</table>")
        return "".join(out)

    def grouped(rs: list, buttons: bool = False) -> str:
        groups: dict = defaultdict(list)
        for r in rs:
            groups[(r["week"], r["slate"])].append(r)
        order = sorted(groups.items(), key=lambda kv: min(x["left"] for x in kv[1]))
        bar = ("<button class='go' onclick='openNext(this)'></button>"
               "<button onclick='resetSection(this)'>Reset</button>") if buttons else ""
        return "".join(f"{'<section>' if buttons else ''}<h2>Week {wk} &middot; {html.escape(sl)} "
                       f"<span class='m'>({len(g)})</span></h2>{bar}{table(g)}{'</section>' if buttons else ''}"
                       for (wk, sl), g in order)

    parts = [f"<!doctype html><meta charset='utf-8'><title>Standings to export</title><style>{css}</style>",
             "<h1>Standings still worth exporting</h1>",
             f"<p class='m'>{len(todo)} ready to download, {len(pend)} still in progress or not yet final, {len(done)} already on disk. Open a contest, click <b>Export Lineups to CSV</b>, "
             "leave the zip in Downloads, then run <code>scripts/dfs_ownership/import_downloads.py</code>. "
             "&ldquo;Left&rdquo; = days until DK's ~10-day window closes (red &le; 2). "
             "&ldquo;~&rdquo; = start date estimated.</p>",
             f"<p class='m'>Open this page in a browser (not Word) for the buttons: each opens the next {BATCH} contests "
             "of a section in new tabs, and remembers which were opened. Allow pop-ups the first time.</p>",
             grouped(todo, buttons=True) or "<p>Nothing left to download.</p>"]
    if pend:
        parts.append(f"<details><summary>Not final yet ({len(pend)}): games still being played or scored</summary>{grouped(pend)}</details>")
    if include_downloaded and done:
        parts.append(f"<details><summary>Already downloaded ({len(done)})</summary>{grouped(done)}</details>")
    parts.append(f"<script>var BATCH={BATCH};{_JS}</script>")
    return "\n".join(parts)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--year", type=int, default=2026)
    ap.add_argument("--week", type=int)
    ap.add_argument("--days", type=int, default=cw.EXPORT_WINDOW_DAYS)
    ap.add_argument("--min-prize", type=float, default=0, help="drop contests with a smaller prize pool (dollars)")
    ap.add_argument("--min-fee", type=float, default=0, help="drop contests with a smaller entry fee (dollars)")
    ap.add_argument("--all", action="store_true",
                    help="list every watched contest instead of Cam's shortlist (contest_watch.is_wanted)")
    ap.add_argument("--out", default=OUT_PATH, help="output page (use another name if the default is open in Word, which locks it)")
    ap.add_argument("--include-downloaded", action="store_true")
    ap.add_argument("--no-seed", action="store_true", help="skip the ledger/payouts top-up")
    a = ap.parse_args()
    if not a.no_seed:
        wc.seed()
    rows = build_rows(a.year, a.days, a.week, min_prize=a.min_prize, min_fee=a.min_fee, wanted_only=not a.all)
    summarize(rows, write_page(rows, a.out, a.include_downloaded))


def write_page(rows: list, out: str = OUT_PATH, include_downloaded: bool = False) -> str:
    """Render `rows` to the HTML page at `out`; returns the path actually written.

    Inputs:  rows (build_rows output), out (path), include_downloaded (bool).
    Output:  absolute path of the written page (str).
    Purpose: Word locks an HTML file it has open (a `~$` owner file appears beside it) and the
             write then fails with PermissionError; fall back to a time-stamped sibling instead
             of crashing, so a daily run never dies on a page left open."""
    return write_text(render(rows, include_downloaded), out)


def write_text(text: str, out: str) -> str:
    """Write an HTML page, falling back to a time-stamped sibling if `out` is locked (see write_page)."""
    out = os.path.abspath(out)
    os.makedirs(os.path.dirname(out), exist_ok=True)
    try:
        with open(out, "w", encoding="utf-8") as f:
            f.write(text)
    except PermissionError:
        root, ext = os.path.splitext(out)
        out = f"{root}_{datetime.now():%H%M}{ext}"
        print(f"(page is open in another program and locked; wrote {os.path.basename(out)} instead)")
        with open(out, "w", encoding="utf-8") as f:
            f.write(text)
    return out


def summarize(rows: list, path: str) -> None:
    """Print ready / not-final / on-disk counts and the ready count per week and slate."""
    todo = [r for r in rows if not r["have"] and not r["pending"]]
    pend = sum(1 for r in rows if r["pending"] and not r["have"])
    print(f"{len(todo)} ready to download, {pend} not final yet, {len(rows) - len(todo) - pend} already on disk "
          f"-> {os.path.relpath(path, ROOT)}")
    by = Counter((r["week"], r["slate"]) for r in todo)
    for (wk, sl), n in sorted(by.items()):
        print(f"  week {wk:>2} {sl:28s} {n}")


if __name__ == "__main__":
    main()
