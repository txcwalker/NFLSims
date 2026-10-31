"""Phase 1 report: bucket contest_metrics.csv / cpt_salary_roi.csv into the tables answering Q1-3, 5, 6, 9.

Inputs : docs/eda_outputs/showdown_field_study/{contest_metrics,cpt_salary_roi}.csv (from phase1_field_analysis.py)
Outputs: docs/eda_outputs/showdown_field_study/phase1_tables.md (also printed)
Purpose: per-contest metrics are averaged within a bucket (a 'typical contest'), so one 237k-entry
         mini-MAX does not drown out a 400-entry high-stakes contest.
"""
from pathlib import Path
import pandas as pd

OUT = Path(__file__).resolve().parents[3] / "docs" / "eda_outputs" / "showdown_field_study"
m = pd.read_csv(OUT / "contest_metrics.csv"); r = pd.read_csv(OUT / "cpt_salary_roi.csv")
md = []


def to_md(df):
    """Minimal DataFrame -> GitHub markdown (avoids a tabulate dependency)."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(2)) + "\n")


g = m.groupby("bucket")
base = g.agg(contests=("contest", "size"), median_field=("n", "median"))
tbl("Contests in each bucket", base)

# Q1
q1 = m[m.hindsight_opt.notna()].groupby("bucket").agg(
    contests=("contest", "size"), pct_opt_played=("opt_played", lambda x: x.mean() * 100),
    median_opt_entries_when_played=("opt_entries", lambda x: x[x > 0].median()),
    mean_gap_to_opt=("opt_gap", "mean"))
tbl("Q1 - Is the hindsight-optimal lineup played?", q1,
    "Optimal = exact CPT+5 FLEX under the $50k cap, using scores of players that appeared in any contest of the slate. "
    "Played = best observed score >= optimal score. Slates without salaries excluded here.")
q1b = m[m.hindsight_opt.notna()].groupby(["week", "game"]).agg(opt=("hindsight_opt", "first"), best_seen_max=("best_observed", "max"),
                                                              contests=("contest", "size"), contests_played=("opt_played", "sum"),
                                                              max_entries_on_opt=("opt_entries", "max"))
tbl("Q1 per slate", q1b)

# sanity: pooled payout vs fees
pm = m[m.payout_src != "none"].groupby("bucket").agg(contests=("contest", "size"), paid=("paid_total", "sum"),
                                                     fees=("fees_total", "sum"), pct_entries_cash=("pct_entries_cash", "mean"))
pm["field_ROI_%"] = (pm.paid / pm.fees - 1) * 100
tbl("Sanity - pooled field ROI (prize pool paid / entry fees)", pm.drop(columns=["paid", "fees"]),
    "Overlay/rake check; the field as a whole should sit near -rake or better when guarantees overlay.")

# Q2
cols = {}
for lab, name in (("p01", "top0.1%"), ("p1", "top1%")):
    x = g.agg(**{f"{name} entries(med)": (f"{lab}_entries", "median"),
                 f"{name} %entries duped": (f"{lab}_pct_entries_duped", "mean"),
                 f"{name} %uniq lineups duped": (f"{lab}_pct_uniq_duped", "mean"),
                 f"{name} median dupes": (f"{lab}_median_dupes", "mean"),
                 f"{name} mean dupes": (f"{lab}_mean_dupes", "mean"),
                 f"{name} max dupes": (f"{lab}_max_dupes", "mean")})
    tbl(f"Q2 - Duplication of {name} finishers", x)
    d = g.agg(**{lab_: (f"{lab}_pct_dupe_{lab_}", "mean") for lab_ in ["1_solo", "2", "3-5", "6-10", "11-25", "26+"]})
    tbl(f"Q2 - {name} finishers: % of entries by dupe-count bucket", d)

# Q3
m["win_solo"] = m.winner_dupes == 1; m["win_le2"] = m.winner_dupes <= 2; m["win_le5"] = m.winner_dupes <= 5
q3 = g.agg(contests=("contest", "size"), pct_solo_win=("win_solo", lambda x: x.mean() * 100),
           pct_dupes_le2=("win_le2", lambda x: x.mean() * 100), pct_dupes_le5=("win_le5", lambda x: x.mean() * 100),
           median_winner_dupes=("winner_dupes", "median"), mean_rank1_tied_entries=("n_rank1", "mean"))
tbl("Q3 - Who wins: duplication of the rank-1 lineup", q3,
    "pct_solo_win = share of contests whose winning lineup was owned by exactly 1 entry.")

# Q5
q5 = g.agg(**{f"%field in lineups dupe>={t}": (f"field_pct_dupe_ge{t}", "mean") for t in (2, 5, 10, 25)})
tbl("Q5 - Share of the FIELD (entries) sitting in duplicated lineups", q5)
q5b = g.agg(**{f"dupe {lab_}": (f"field_pct_dupe_{lab_}", "mean") for lab_ in ["1_solo", "2", "3-5", "6-10", "11-25", "26+"]})
tbl("Q5 - Field entries by dupe-count bucket (%)", q5b)

# Q6
q6 = g.agg(top1_pct_field=("top1_lineups_pct_field", "mean"), top10_pct_field=("top10_lineups_pct_field", "mean"),
           top100_pct_field=("top100_lineups_pct_field", "mean"), max_dupes_single_lineup=("max_lineup_dupes", "mean"),
           median_dupes_in_top10=("median_top10_dupes", "mean"), pct_unique_lineups_duped=("pct_unique_lineups_duped", "mean"),
           lineups_for_half_field=("lineups_for_50pct_field", "median"))
tbl("Q6 - Concentration: how much of the field do the most popular lineups hold", q6)

# Q9
f = r.copy()
f["paid"] = f.paid.fillna(0)
hasp = m.set_index("contest").payout_src.ne("none")
f = f[f.contest.map(hasp)]
roi = f.groupby("bin").agg(entries=("entries", "sum"), top1=("top1", "sum"), paid=("paid", "sum"))
fees = f.assign(fee_total=f.entries * f.fee).groupby("bin").fee_total.sum()
roi["share_of_field_%"] = roi.entries / roi.entries.sum() * 100
roi["share_of_top1%_%"] = roi.top1 / roi.top1.sum() * 100
roi["top1_rate_vs_field"] = roi["share_of_top1%_%"] / roi["share_of_field_%"]
roi["ROI_%"] = (roi.paid / fees - 1) * 100
order = ["<4k", "4-6k", "6-8k", "8-10k", "10-12k", "12-14k", "14k+"]
tbl("Q9 - Captain salary zone: field share, top-1% share, pooled ROI", roi.reindex([o for o in order if o in roi.index]).drop(columns=["paid"]),
    "Pooled over all contests with a salary pool + payout table (own or borrowed). top1_rate_vs_field >1 means over-represented among top-1% finishes.")
c = r.drop_duplicates("contest").merge(m[["contest", "bucket"]].rename(columns={"bucket": "b2"}), on="contest")
cs = c.groupby("b2").agg(cpt_salary_mean=("cpt_sal_mean", "mean"), cpt_salary_median=("cpt_sal_median", "mean"),
                         top1_cpt_salary_mean=("cpt_sal_top1_mean", "mean"))
tbl("Q9 - Average / median captain salary (field vs top-1%)", cs)
roi_b = f.assign(fee_total=f.entries * f.fee).groupby(["bucket", "bin"], observed=True).agg(
    paid=("paid", "sum"), fees=("fee_total", "sum"), entries=("entries", "sum"), top1=("top1", "sum"))
roi_b["ROI_%"] = (roi_b.paid / roi_b.fees - 1) * 100
tbl("Q9 - ROI by captain-salary bin within each bucket", roi_b.drop(columns=["paid", "fees"]))

# data coverage
cov = m.groupby("payout_src").size().rename("contests").to_frame()
cov.index = [i if not i.startswith("borrowed") else "borrowed" for i in cov.index]
tbl("Data coverage: payout source", cov.groupby(level=0).sum())
(OUT / "phase1_tables.md").write_text("# Showdown field study - Phase 1 tables\n" + "".join(md), encoding="utf-8")
print("".join(md))
