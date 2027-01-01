"""Phase 4: how duplicated is the field in each showdown contest of ONE game? (read-only analysis)

Inputs : data/dfs_ownership/<year>/week_NN/showdown_<GAME>/*.csv  (DK standings, one per contest, via
         load_showdown_contests.load_contest), payouts.json (prize tiers + field size per contest),
         paper_entries.json (our own paper lineups, optional).
Outputs: docs/eda_outputs/showdown_field_study/dupes_wk<NN>_<GAME>/ (or dupes_all_weeks/) -> report.md plus CSVs
         (contest_dupes.csv, top_finish_dupes.csv, ownership_by_contest.csv, paper_lineup_dupes.csv).
Purpose: answer "how many copies of a lineup does a real field hold, and how many copies do the lineups that
         finish near the top hold?" so the portfolio EV can price dupes from data instead of a guess.
Usage  : python scripts/evaluation/showdown_field_study/phase4_dupe_measurement.py --week 14 --game MIN_NE   (one game, per-contest tables)
         python scripts/evaluation/showdown_field_study/phase4_dupe_measurement.py --all                 (every game with standings + payouts,
                                                                                                       pooled by field size / contest cap / fee)
Tricky : * A lineup's identity is captain-sensitive (CPT + sorted FLEX), like the rest of the study.
         * Copies count ALL entries holding the lineup, including the same user's own copies: they split the
           prize exactly like a stranger's would.
         * Ties share a Rank in the file, so the prize split is computed from the tied group of places.
         * Two contests can share a stem (the two Bubble Screens): the payouts entry is chosen by the closest
           field size to the CSV's row count.
Analysis only: no engine, API or optimizer change.
"""
import argparse, json, re, sys
from pathlib import Path
import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import hashlib
from functools import lru_cache
from load_showdown_contests import load_contest, norm_stem, canon_game, BASE, ROOT  # noqa: E402

NICK_RAW = {"ARI": "Cardinals", "ATL": "Falcons", "BAL": "Ravens", "BUF": "Bills", "CAR": "Panthers", "CHI": "Bears",
            "CIN": "Bengals", "CLE": "Browns", "DAL": "Cowboys", "DEN": "Broncos", "DET": "Lions", "GB": "Packers",
            "HOU": "Texans", "IND": "Colts", "JAX": "Jaguars", "KC": "Chiefs", "LV": "Raiders", "LAC": "Chargers",
            "LA": "Rams", "LAR": "Rams", "MIA": "Dolphins", "MIN": "Vikings", "NE": "Patriots", "NO": "Saints",
            "NYG": "Giants", "NYJ": "Jets", "PHI": "Eagles", "PIT": "Steelers", "SF": "49ers", "SEA": "Seahawks",
            "TB": "Buccaneers", "TEN": "Titans", "WAS": "Commanders"}   # DST rows in standings use the team nickname
SUFFIX = re.compile(r"\b(jr|sr|ii|iii|iv)\b")
GROUPS = [("1-max", lambda m: m == 1), ("5-max", lambda m: m == 5), ("20/30-max", lambda m: m in (20, 30)),
          ("150-max", lambda m: m == 150)]


@lru_cache(maxsize=None)
def nname(s):
    """Normalize a player name so 'Aaron Jones' (paper) matches 'Aaron Jones Sr.' (standings)."""
    s = re.sub(r"[^a-z ]", "", str(s).lower().replace(".", ""))
    return re.sub(r"\s+", " ", SUFFIX.sub("", s)).strip()


def fix_stem(s):
    """Stable contest-family key. 'bubblescreen10_15_1max' (file, prize in name) == 'bubblescreen_15_1max' (payouts)."""
    s = re.sub(r"^([A-Za-z]+)\d+(?=_\d)", r"\1", s.replace(" ", ""))
    return norm_stem(s).replace("widlcat", "wildcat").replace("coevrfour", "coverfour")


def payout_array(tiers, n):
    """1-indexed prize by finishing place (index 0 unused), length n+2. Inputs: tiers list, field size."""
    arr = np.zeros(n + 2)
    for t in tiers:
        lo, hi = t["rank_start"], min(t["rank_end"], n)
        if lo <= n:
            arr[lo:hi + 1] = t["payout"]
    return arr


def pick_payout(stem, n_rows, pay):
    """Payout record for this CSV: same normalized stem, closest max_entries to the row count."""
    c = [p for p in pay if fix_stem(p["stem"]) == fix_stem(stem)]
    if not c:
        # file-name typos ('pwersweep', 'bubblesreen'): fall back to same entry fee + same per-user cap, and only
        # if the field size is within 25% of the CSV's row count (never borrow a different-sized contest's prizes)
        m = re.search(r"_([\d.]+)_(\d+)max$", stem)
        if not m:
            return None
        fee, cap = float(m.group(1)), int(m.group(2))
        c = [p for p in pay if abs(p["entry_fee"] - fee) < 1e-9 and p["max_entries_per_user"] == cap
             and abs(p["max_entries"] - n_rows) <= 0.25 * n_rows]
        if not c:
            return None
    return min(c, key=lambda p: abs(p["max_entries"] - n_rows))


def tie_loss(en, pa, paying):
    """Share of 'rank value' lost to prize splitting among paid places.

    For each entry at tied rank r with group size G: alone = prize at place r, actual = mean prize over
    places r..r+G-1. Returns 1 - sum(actual)/sum(alone) over entries with rank <= paying."""
    g = en.groupby("rank").size()
    alone = actual = 0.0
    for r, G in g.items():
        if r > paying:
            break
        alone += G * pa[r]
        actual += G * pa[r:r + G].mean()
    return 1 - actual / alone if alone else np.nan


def analyse_contest(en, pl, rec, label):
    """One contest -> (summary row dict, top-finish rows list, per-lineup copies Series)."""
    n = len(en)
    copies = en.groupby("key")["key"].transform("size")
    holders = en.groupby("key")["user"].transform("nunique")     # distinct people holding the lineup
    en = en.assign(K=copies, H=holders)
    uniq = en["key"].nunique()
    by_user = en.groupby("user").size()
    cap = rec["max_entries_per_user"]
    heavy = by_user[by_user >= max(2, 0.8 * cap)].sum() / n if cap > 1 else 0.0
    lc = en.groupby("key").size().sort_values(ascending=False)
    pa = payout_array(rec["tiers"], n)
    row = dict(contest=label, cap=cap, entries=n, field_size=rec["max_entries"], fee=rec["entry_fee"],
               paying=rec["paying_positions"], unique_lineups=uniq, unique_share=uniq / n,
               users=len(by_user), entries_per_user=n / len(by_user), heavy_user_entry_share=heavy,
               top1_lineup_share=lc.iloc[0] / n, top10_lineup_share=lc.iloc[:10].sum() / n,
               mean_copies_seen=float((en["K"]).mean()),
               share_K1=float((en["K"] == 1).mean()), share_K2=float((en["K"] == 2).mean()),
               share_K3plus=float((en["K"] >= 3).mean()), share_K6plus=float((en["K"] >= 6).mean()),
               share_K11plus=float((en["K"] >= 11).mean()),
               mean_holders=float(en["H"].mean()), share_H3plus=float((en["H"] >= 3).mean()),
               share_H6plus=float((en["H"] >= 6).mean()),
               split_loss_paid=tie_loss(en, pa, rec["paying_positions"]))
    top = []
    one_pct = max(1, int(np.ceil(0.01 * n)))
    for name, thr in [("1st place", 1), ("top 5", 5), ("top 1%", one_pct), ("top 5%", int(np.ceil(0.05 * n))),
                      ("paid places", rec["paying_positions"])]:
        s = en[en["rank"] <= thr]
        top.append(dict(contest=label, finish=name, entries=len(s), mean_K=s["K"].mean(), median_K=s["K"].median(),
                        share_K3plus=(s["K"] >= 3).mean(), share_K6plus=(s["K"] >= 6).mean(),
                        max_K=int(s["K"].max()), distinct_lineups=s["key"].nunique(),
                        mean_H=s["H"].mean(), share_H3plus=(s["H"] >= 3).mean()))
    # copies of the single winning lineup, spelled out
    row["winner_copies"] = int(en.loc[en["rank"] == 1, "K"].iloc[0]) if (en["rank"] == 1).any() else np.nan
    row["winner_split_share"] = float(pa[1:1 + int((en["rank"] == 1).sum())].mean() / pa[1]) if pa[1] else np.nan
    return row, top, en


def paper_lineups(folder, team_map):
    """Our paper lineups -> list of dict(contest_name, cpt, flex) with normalized names.

    Inputs: a game folder (paper_entries.json optional). Outputs: list of dicts, DST rows mapped to the team nickname."""
    f = folder / "paper_entries.json"
    if not f.exists():
        return []
    out = []
    for e in json.load(open(f))["entries"]:
        cpt, flex = None, []
        for p in e["players"]:
            nm = nname(NICK_RAW.get(p["team"], "")) if p["pos"] == "DST" else nname(p["name"])
            if p["slot"] == "CPT":
                cpt = nm
            else:
                flex.append(nm)
        out.append(dict(contest_name=e["contest_name"], max_entries=e["max_entries"], cpt=cpt, flex=tuple(sorted(flex))))
    return out


def find_payouts(folder):
    """payouts.json records for a game folder; falls back to the same week's folder with the same canonical game
    (week 1 SF_LA / week 12 GB_LA keep their payouts under the LAR spelling)."""
    f = folder / "payouts.json"
    if f.exists():
        return json.load(open(f))["contests"]
    for sib in folder.parent.glob("showdown_*"):
        if sib != folder and canon_game(sib.name[9:]) == canon_game(folder.name[9:]) and (sib / "payouts.json").exists():
            return json.load(open(sib / "payouts.json"))["contests"]
    return None


def process_folder(folder, week, game):
    """One game folder -> (contest rows, top-finish rows, ownership rows, paper-vs-field rows).

    Inputs: standings CSVs + payouts + optional paper entries. Outputs: lists of dicts, one entry per contest/finish/player."""
    pay = find_payouts(folder)
    if pay is None:
        return [], [], [], []
    paper = paper_lineups(folder, None)
    P = pd.DataFrame(paper) if paper else None
    rows, tops, own_rows, prow, seen = [], [], [], [], set()
    for p in sorted(folder.glob("*.csv")):
        if "salaries" in p.name:
            continue
        h = hashlib.md5(p.read_bytes()).hexdigest()
        if h in seen:                       # the same standings file downloaded twice
            continue
        seen.add(h)
        en, pl = load_contest(p)
        if len(en) < 50:
            continue
        rec = pick_payout(p.stem.replace(" ", ""), len(en), pay)
        if rec is None:
            print("  no payout record for", p.name)
            continue
        multi = sum(fix_stem(q["stem"]) == fix_stem(rec["stem"]) for q in pay) > 1
        label = f"wk{week:02d}_{game}_{rec['stem']}" + (f"_{int(rec['prize_pool'] // 1000)}K" if multi else "")
        r, t, en2 = analyse_contest(en, pl, rec, label)
        r.update(week=week, game=game, family=fix_stem(rec["stem"]))
        for x in t:
            x.update(week=week, game=game, cap=r["cap"], entries_total=r["entries"], fee=r["fee"])
        rows.append(r); tops += t
        for q in pl.itertuples():
            own_rows.append(dict(week=week, game=game, contest=label, cap=rec["max_entries_per_user"], entries=len(en),
                                 player=q.player.strip(), slot=q.slot, own=q.pct_drafted))
        if P is not None:
            ukeys = en2.drop_duplicates("key")[["key", "cpt", "flex"]]
            cnt = en2.groupby("key").size()
            nk = (ukeys["cpt"].map(nname) + "|" + ukeys["flex"].map(lambda t_: "|".join(sorted(nname(x) for x in t_))))
            ncnt = pd.Series(cnt.reindex(ukeys["key"]).values, index=nk.values).groupby(level=0).sum()
            for nm, grp in P.groupby("contest_name"):
                u = (grp["cpt"] + "|" + grp["flex"].map("|".join)).drop_duplicates()
                kr = u.map(lambda k: int(ncnt.get(k, 0)))
                prow.append(dict(week=week, game=game, contest=label, cap=r["cap"], entries=r["entries"], paper_set=nm,
                                 paper_unique=len(u), in_field=int((kr > 0).sum()), mean_copies_in_field=kr.mean(),
                                 max_copies_in_field=int(kr.max())))
        print(f"  {label}: {len(en)} entries")
    return rows, tops, own_rows, prow


SIZE_BINS = [0, 500, 1500, 5000, 25000, 100000, 1e9]
SIZE_LAB = ["a <500", "b 500-1.5K", "c 1.5-5K", "d 5-25K", "e 25-100K", "f >100K"]
FEE_BINS = [0, 1.01, 5.01, 20.01, 150.01, 1e9]
FEE_LAB = ["a <=$1", "b $2-5", "c $6-20", "d $21-150", "e >$150"]
CAP_LAB = {1: "a 1-max", 5: "b 5-max", 20: "c 20/30-max", 30: "c 20/30-max", 150: "d 150-max"}


def pooled(C, by):
    """Per-contest rows -> table pooled (equal weight per contest) by one grouping column.

    Winner columns: share of contests whose 1st-place lineup was held by exactly 1 / 2 / 3+ entries."""
    g = C.groupby(by, observed=True)
    out = pd.DataFrame({
        "contests": g.size(), "median_entries": g["entries"].median(),
        "unique_share": g["unique_share"].mean(), "share_K3plus": g["share_K3plus"].mean(),
        "share_K6plus": g["share_K6plus"].mean(), "share_K11plus": g["share_K11plus"].mean(),
        "winner_K1": g["winner_copies"].apply(lambda s: (s == 1).mean()),
        "winner_K2": g["winner_copies"].apply(lambda s: (s == 2).mean()),
        "winner_K3plus": g["winner_copies"].apply(lambda s: (s >= 3).mean()),
        "winner_prize_kept": g["winner_split_share"].mean(), "split_loss_paid": g["split_loss_paid"].median()})
    return out


def pooled_top(T, by):
    """Top-finish rows -> pooled table: mean copies and share of 3+ copies at each finish level, per group."""
    g = T.groupby([by, "finish"], observed=True)
    out = pd.DataFrame({"contests": g.size(), "mean_K": g["mean_K"].mean(), "median_K": g["median_K"].median(),
                        "share_K3plus": g["share_K3plus"].mean(), "share_K6plus": g["share_K6plus"].mean()})
    order = {"1st place": 0, "top 5": 1, "top 1%": 2, "top 5%": 3, "paid places": 4}
    return out.reset_index().assign(o=lambda d: d["finish"].map(order)).sort_values([by, "o"]).drop(columns="o") \
              .set_index([by, "finish"])


def ownership_tables(O):
    """Ownership rows -> (concentration per group, chalk/mid gaps small-vs-150max).

    Concentration = per game and group, sum of the 3 highest CPT / FLEX ownerships, then averaged over games.
    Gaps = for each game, the top-3 FLEX players by 150-max ownership ('chalk') and the players owned 5-15%
    in 150-max not in that top 3 ('mid'): mean ownership in the smaller contest group minus the 150-max group."""
    O = O.assign(group=O["cap"].map(CAP_LAB), wo=O["own"] * O["entries"])
    gl = O.groupby(["week", "game", "group", "slot", "player"]).apply(
        lambda d: d["wo"].sum() / d["entries"].sum(), include_groups=False).rename("own").reset_index()
    conc = []
    for (wk, gm, grp, sl), d in gl.groupby(["week", "game", "group", "slot"]):
        v = d["own"].sort_values(ascending=False).values
        conc.append(dict(group=grp, slot=sl, top1=v[0], top3_sum=v[:3].sum()))
    conc = pd.DataFrame(conc).groupby(["slot", "group"]).agg(games=("top1", "size"), top1_own=("top1", "mean"),
                                                             top3_sum=("top3_sum", "mean"))
    gaps = []
    for (wk, gm, sl), d in gl.groupby(["week", "game", "slot"]):
        w = d.pivot(index="player", columns="group", values="own")
        if "d 150-max" not in w:
            continue
        big = w["d 150-max"].dropna()
        chalk = big.sort_values(ascending=False).index[:3]
        mid = big[(big >= 5) & (big <= 15) & (~big.index.isin(chalk))].index
        for sm in [c for c in w.columns if c != "d 150-max"]:
            for nm, idx in (("chalk (top 3)", chalk), ("mid (5-15%)", mid)):
                x = (w.loc[idx, sm] - big.loc[idx]).dropna()
                if len(x):
                    gaps.append(dict(slot=sl, small_group=sm, tier=nm, gap=x.mean(), game=f"{wk}_{gm}"))
    gaps = pd.DataFrame(gaps).groupby(["slot", "small_group", "tier"]).agg(games=("gap", "size"), mean_gap_pts=("gap", "mean"),
                                                                           sd=("gap", "std"))
    return conc, gaps


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--week", type=int, default=14)
    ap.add_argument("--game", default="MIN_NE")
    ap.add_argument("--all", action="store_true", help="every game folder with standings + payouts")
    a = ap.parse_args()
    base = ROOT / "docs" / "eda_outputs" / "showdown_field_study"
    if a.all:
        todo = [(int(d.parent.name[-2:]), d.name[9:], d) for d in sorted(BASE.glob("2026/week_*/showdown_*"))
                if any(d.glob("*.csv"))]
        out = base / "dupes_all_weeks"
    else:
        todo = [(a.week, a.game, BASE / "2026" / f"week_{a.week:02d}" / f"showdown_{a.game}")]
        out = base / f"dupes_wk{a.week:02d}_{a.game}"
    out.mkdir(parents=True, exist_ok=True)

    R, T_, O_, P_ = [], [], [], []
    for wk, gm, d in todo:
        print(f"week {wk} {gm}", flush=True)
        r, t, o, p = process_folder(d, wk, gm)
        R += r; T_ += t; O_ += o; P_ += p
    C, T, O, PR = pd.DataFrame(R), pd.DataFrame(T_), pd.DataFrame(O_), pd.DataFrame(P_)
    C.to_csv(out / "contest_dupes.csv", index=False); T.to_csv(out / "top_finish_dupes.csv", index=False)
    O.to_csv(out / "ownership_long.csv", index=False)
    if len(PR):
        PR.to_csv(out / "paper_lineup_dupes.csv", index=False)

    C["size"] = pd.cut(C["entries"], SIZE_BINS, labels=SIZE_LAB)
    C["fee_band"] = pd.cut(C["fee"], FEE_BINS, labels=FEE_LAB)
    C["cap_group"] = C["cap"].map(CAP_LAB)
    T = T.merge(C[["contest", "size", "fee_band", "cap_group"]], on="contest")
    pd.set_option("display.width", 250); pd.set_option("display.max_columns", 40)
    fm = lambda d: d.to_string(float_format=lambda x: f"{x:.3f}")
    md = [f"# Showdown dupe measurement: {len(C)} contests across {C[['week', 'game']].drop_duplicates().shape[0]} games", "",
          "Read-only. Lineup identity = CPT + sorted FLEX. Equal weight per contest. K = entries holding a lineup.",
          "winner_K1/K2/K3plus = share of contests whose 1st-place lineup was held by exactly 1 / 2 / 3+ entries.",
          "winner_prize_kept = mean share of the 1st-place prize each copy of the winner kept after splitting.", ""]
    for title, by in (("field size (entries)", "size"), ("max entries per user", "cap_group"), ("entry fee", "fee_band")):
        md += [f"## By {title}", "```", fm(pooled(C, by)), "```", ""]
        md += [f"### Copies held by lineups at each finish level, by {title}", "```", fm(pooled_top(T, by)), "```", ""]
    conc, gaps = ownership_tables(O)
    md += ["## Ownership concentration (avg over games; entry-weighted % per contest group)", "```", fm(conc), "```", "",
           "## Smaller-field ownership minus 150-max ownership (points), by player tier", "```", fm(gaps), "```", ""]
    if len(PR):
        PR["cap_group"] = PR["cap"].map(CAP_LAB)
        gp = PR.groupby(["paper_set", "cap_group"]).apply(
            lambda d: pd.Series(dict(games=d[["week", "game"]].drop_duplicates().shape[0], lineups=d["paper_unique"].sum(),
                                     share_held_by_field=d["in_field"].sum() / d["paper_unique"].sum(),
                                     mean_copies=(d["mean_copies_in_field"] * d["paper_unique"]).sum() / d["paper_unique"].sum())),
            include_groups=False)
        md += ["## Our paper lineups: copies already in the real field (includes our own entry if we entered it)", "```", fm(gp), "```", ""]
    if not a.all:
        md += ["## Per-contest detail", "```", C.drop(columns=["size", "fee_band"]).to_string(index=False, float_format=lambda x: f"{x:.3f}"), "```"]
    (out / "report_pooled.md").write_text("\n".join(md), encoding="utf-8")
    C.to_csv(out / "contest_dupes.csv", index=False)
    print("\n".join(md))


if __name__ == "__main__":
    main()
