"""Phase 1 of the showdown field study (Q1-3, 5, 6, 9).

Inputs : load_showdown_contests.load_all() tables (entries / players / contests), payouts.json tiers
         (borrowed from a same-family, similar-size contest when a week has no payouts.json),
         salaries (salaries_prelock.csv else _processed/salary_history.parquet matched by team pair).
Outputs: docs/eda_outputs/showdown_field_study/contest_metrics.csv  (one row per contest)
         docs/eda_outputs/showdown_field_study/cpt_salary_roi.csv   (ROI by captain-salary bin)
         docs/eda_outputs/showdown_field_study/hindsight_optimal.json
Purpose: put the "is the field too good for showdown tournaments" questions on one measured footing.
Tricky : 'duplicate' = same CPT + same 5 FLEX within a contest, counted in ENTRIES (self-dupes by one
         account included). Ties share rank, so top-X% cuts are rank-based. Prize for a tied group =
         mean of the prize positions it spans (DK's chop rule).
"""
import json, sys, math
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from load_showdown_contests import load_all, norm_stem, BASE, canon_game            # noqa: E402
try:
    from src.scrapers.dk_scraper import normalize_player_name           # noqa: E402
except Exception:                                                       # fallback keeps script runnable
    import re

    def normalize_player_name(n):
        return re.sub(r"[^a-z ]", "", re.sub(r"\b(jr|sr|ii|iii|iv)\b\.?", "", n.lower())).strip()

OUT = ROOT / "docs" / "eda_outputs" / "showdown_field_study"
CAP = 50000
DUPE_BINS = [(1, 1, "1_solo"), (2, 2, "2"), (3, 5, "3-5"), (6, 10, "6-10"), (11, 25, "11-25"), (26, 10**9, "26+")]


def bucket_of(fee, mx):
    """Contest-size bucket the user asked about."""
    if fee >= 100: return "0 High stakes ($100+)"
    if mx == 1: return "1 Single entry"
    if mx == 3: return "2 3-max"
    if mx == 5: return "3 5-max"
    if mx in (15, 20): return "4 15/20-max"
    if mx in (50, 60): return "5 50/60-max"
    return "6 150-max"


def fix_stem(s):
    return norm_stem(s).replace("widlcat", "wildcat")


def payout_array(tiers, n):
    """1-indexed prize by finishing position (index 0 unused), length n+2."""
    arr = np.zeros(n + 2)
    for t in tiers:
        lo, hi = t["rank_start"], min(t["rank_end"], n)
        if lo <= n: arr[lo:hi + 1] = t["payout"]
    return arr


def resolve_payouts(con):
    """Fill tiers for contests lacking payouts.json from the same-family contest nearest in field size (+-6%)."""
    con = con.copy(); con["fam"] = con["stem"].map(fix_stem)
    con["payout_src"] = np.where(con.has_payouts, "own", "none")
    have = con[con.has_payouts]
    for i, r in con[~con.has_payouts].iterrows():
        d = have[have.fam == r.fam]
        if d.empty: continue
        j = (d.n_entries - r.n_entries).abs().idxmin()
        if abs(d.loc[j, "n_entries"] - r.n_entries) / r.n_entries <= 0.06:
            con.loc[i, "tiers"] = d.loc[j, "tiers"]; con.loc[i, "paying"] = d.loc[j, "paying"]
            con.loc[i, "prize_pool"] = d.loc[j, "prize_pool"]
            con.loc[i, "payout_src"] = "borrowed:" + d.loc[j, "contest"]
    return con


def salary_lookup():
    """(week, frozenset(teams)) -> DataFrame[name,team,salary]; prelock csv preferred, history parquet fallback."""
    out = {}
    hist = pd.read_parquet(BASE / "_processed" / "salary_history.parquet")
    for (wk, slate), g in hist[hist.slate.str.startswith("showdown_")].groupby(["week", "slate"]):
        out[(int(wk), frozenset(canon_game(slate).split("_")[1:]))] = g[["name", "team", "pos", "salary"]]
    for f in BASE.glob("2026/week_*/showdown_*/salaries_prelock.csv"):
        g = pd.read_csv(f)
        out[(int(f.parent.parent.name[-2:]), frozenset(canon_game(f.parent.name).split("_")[1:]))] = g[["name", "team", "pos", "salary"]]
    return out


def solve_optimal(pool):
    """Exact best CPT(1.5x) + 5 FLEX under the cap. Returns (score, cpt name, flex names)."""
    import pulp
    n = len(pool)
    pr = pulp.LpProblem("opt", pulp.LpMaximize)
    c = [pulp.LpVariable(f"c{i}", cat="Binary") for i in range(n)]
    f = [pulp.LpVariable(f"f{i}", cat="Binary") for i in range(n)]
    pr += pulp.lpSum(1.5 * pool.score.iat[i] * c[i] + pool.score.iat[i] * f[i] for i in range(n))
    pr += pulp.lpSum(c) == 1
    pr += pulp.lpSum(f) == 5
    for i in range(n): pr += c[i] + f[i] <= 1
    pr += pulp.lpSum(1.5 * pool.salary.iat[i] * c[i] + pool.salary.iat[i] * f[i] for i in range(n)) <= CAP
    pr.solve(pulp.PULP_CBC_CMD(msg=0))
    ci = [i for i in range(n) if c[i].value() > .5][0]
    fi = [i for i in range(n) if f[i].value() > .5]
    return round(1.5 * pool.score.iat[ci] + sum(pool.score.iat[i] for i in fi), 2), pool.name.iat[ci], list(pool.name.iloc[fi])


def slate_pools(pla, con):
    """Per (week, game): player base scores (union over the slate's contests) joined to salaries, plus optimal."""
    sal = salary_lookup(); res = {}
    pla = pla.merge(con[["contest", "week", "game"]], on="contest")
    for (wk, game), g in pla.groupby(["week", "game"]):
        fl = g[g.slot == "FLEX"].groupby("player").fpts.max()
        cp = g[g.slot == "CPT"].groupby("player").fpts.max() / 1.5
        sc = fl.combine_first(cp)
        s = sal.get((wk, frozenset(game.split("_"))))
        if s is None:
            res[(wk, game)] = dict(opt=None, why="no salaries"); continue
        s = s.copy(); s["nk"] = s.name.map(normalize_player_name)
        d = {normalize_player_name(k): v for k, v in sc.items()}
        s["score"] = s.nk.map(d)
        unmatched = [k for k in d if k not in set(s.nk)]
        s["score"] = s.score.fillna(0.0)
        pool = s.drop_duplicates("nk").reset_index(drop=True)
        o = solve_optimal(pool)
        res[(wk, game)] = dict(opt=o[0], cpt=o[1], flex=o[2], unmatched=unmatched, why="")
    return res


def dist_bins(dc):
    """Percent of the given per-entry dupe counts falling in each DUPE_BINS bucket."""
    dc = pd.Series(dc)
    return {f"pct_dupe_{lab}": float(((dc >= lo) & (dc <= hi)).mean() * 100) for lo, hi, lab in DUPE_BINS}


def analyse_contest(en, r, pools, parr):
    """One row of metrics for a contest, plus the entries frame with dupes/payout columns attached."""
    n = len(en)
    key_n = en.groupby("key").key.transform("size").values
    en = en.assign(dupes=key_n)
    row = dict(contest=r.contest, week=r.week, game=r.game, stem=r.stem, fee=r.fee, mx=r.max_per_user, n=n,
               bucket=bucket_of(r.fee, r.max_per_user), payout_src=r.payout_src)
    # Q1 optimal
    best = en.points.max(); opt = pools.get((r.week, r.game), {}).get("opt")
    row.update(best_observed=best, hindsight_opt=opt)
    if opt is not None:
        # a player missing from the salary pool (late add) can make the solved optimum sit BELOW a lineup that was played
        row["opt_from_best"] = bool(best > opt + 0.011); opt = max(opt, best); row["hindsight_opt"] = opt
        played = bool(best >= opt - 0.011)
        row["opt_played"] = played
        row["opt_entries"] = int((en.points >= opt - 0.011).sum()) if played else 0
        row["opt_gap"] = round(opt - best, 2)
    # Q3 winners
    w = en[en["rank"] == 1]
    row.update(n_rank1=len(w), winner_dupes=int(w.dupes.min()), winner_pts=best)
    # Q2 top .1% / 1%
    for lab, frac in (("p01", .001), ("p1", .01)):
        cut = max(1, math.ceil(frac * n)); t = en[en["rank"] <= cut]
        row[f"{lab}_entries"] = len(t); row[f"{lab}_uniq"] = t.key.nunique()
        row[f"{lab}_pct_entries_duped"] = float((t.dupes > 1).mean() * 100)
        row[f"{lab}_pct_uniq_duped"] = float((t.drop_duplicates("key").dupes > 1).mean() * 100)
        row[f"{lab}_mean_dupes"] = float(t.dupes.mean()); row[f"{lab}_median_dupes"] = float(t.dupes.median())
        row[f"{lab}_max_dupes"] = int(t.dupes.max())
        row.update({f"{lab}_{k}": v for k, v in dist_bins(t.dupes).items()})
    # Q5 / Q6 field concentration
    for th in (2, 5, 10, 25): row[f"field_pct_dupe_ge{th}"] = float((key_n >= th).mean() * 100)
    row.update({f"field_{k}": v for k, v in dist_bins(key_n).items()})
    kc = en.groupby("key").size().sort_values(ascending=False)
    row["n_unique_lineups"] = len(kc); row["pct_unique_lineups_duped"] = float((kc > 1).mean() * 100)
    for k in (1, 10, 100): row[f"top{k}_lineups_pct_field"] = float(kc.iloc[:k].sum() / n * 100)
    row["max_lineup_dupes"] = int(kc.iloc[0]); row["median_top10_dupes"] = float(kc.iloc[:10].median())
    row["lineups_for_50pct_field"] = int((kc.cumsum() / n < .5).sum() + 1)
    # payouts (tied group shares the mean of the positions it spans)
    if parr is not None:
        rk = en["rank"].values; g = en.groupby("rank")["rank"].transform("size").values
        cum = np.cumsum(parr); hi = np.minimum(rk + g - 1, len(parr) - 1)
        en = en.assign(payout=(cum[hi] - cum[rk - 1]) / g)
        row["paid_total"] = float(en.payout.sum()); row["fees_total"] = float(r.fee * n)
        row["pct_entries_cash"] = float((en.payout > 0).mean() * 100)
    return row, en


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    ent, pla, con = load_all(); con = resolve_payouts(con)
    pools = slate_pools(pla, con)
    print({k: (v.get("opt"), v.get("why"), len(v.get("unmatched", []))) for k, v in pools.items()})
    sal = salary_lookup(); rows = []; roi_rows = []
    bins = [0, 4000, 6000, 8000, 10000, 12000, 14000, 99999]
    labs = ["<4k", "4-6k", "6-8k", "8-10k", "10-12k", "12-14k", "14k+"]
    for r in con.itertuples():
        en = ent[ent.contest == r.contest]
        tiers = json.loads(r.tiers) if r.payout_src != "none" else None
        parr = payout_array(tiers, len(en)) if tiers else None
        row, en2 = analyse_contest(en, r, pools, parr); rows.append(row)
        s = sal.get((r.week, frozenset(r.game.split("_"))))
        if s is not None:                                   # Q9 captain salary
            cs = {normalize_player_name(a): b * 1.5 for a, b in zip(s.name, s.salary)}
            en2["cpt_sal"] = en2.cpt.map(normalize_player_name).map(cs)
            en2["bin"] = pd.cut(en2.cpt_sal, bins, labels=labs)
            cut1 = math.ceil(.01 * len(en2))
            en2["is_top1"] = en2["rank"] <= cut1
            if "payout" not in en2: en2["payout"] = np.nan
            g = en2.groupby("bin", observed=True).agg(entries=("rank", "size"), top1=("is_top1", "sum"), paid=("payout", "sum"))
            g["contest"] = r.contest; g["bucket"] = row["bucket"]; g["fee"] = r.fee
            g["cpt_sal_mean"] = en2.cpt_sal.mean(); g["cpt_sal_median"] = en2.cpt_sal.median()
            g["cpt_sal_top1_mean"] = en2[en2.is_top1].cpt_sal.mean()
            g["cpt_unmatched_pct"] = en2.cpt_sal.isna().mean() * 100
            roi_rows.append(g.reset_index())
        print(r.contest, len(en), flush=True)
    pd.DataFrame(rows).to_csv(OUT / "contest_metrics.csv", index=False)
    pd.concat(roi_rows).to_csv(OUT / "cpt_salary_roi.csv", index=False)
    json.dump({f"{k[0]}_{k[1]}": {kk: vv for kk, vv in v.items() if kk != "unmatched"}
               | {"n_unmatched": len(v.get("unmatched", [])), "unmatched": v.get("unmatched", [])[:8]}
               for k, v in pools.items()}, open(OUT / "hindsight_optimal.json", "w"), indent=1)


if __name__ == "__main__":
    main()
