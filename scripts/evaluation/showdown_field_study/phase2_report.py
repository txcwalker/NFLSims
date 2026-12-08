"""Phase 2 report: Q4 (sim ROI of top finishers), Q7 (dead lineups / rake), Q8 (construction vs Vegas),
Q10 (solo vs chop economics), Q11 (our own play).

Inputs : data/interim/showdown_field_study/lineups/*.parquet (+ *_user.npz) from phase2_sim_scoring.py,
         contests.parquet/entries.parquet from the loader, data/external/schedule_2026.csv (Vegas).
Outputs: docs/eda_outputs/showdown_field_study/phase2_tables.md (printed too).
All bucket numbers are entry-weighted within a contest, then averaged across contests in the bucket.
"""
import sys, math
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE))
from phase1_field_analysis import bucket_of, resolve_payouts, OUT as DOCS            # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
USER = "mcalker897"
md = []


def to_md(df):
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(2)) + "\n")


def wmean(x, w):
    return float(np.average(x, weights=w)) if len(x) and w.sum() > 0 else np.nan


def wquantile(x, w, q):
    o = np.argsort(x); c = np.cumsum(np.asarray(w)[o]); return float(np.asarray(x)[o][np.searchsorted(c, q * c[-1])])


con = resolve_payouts(pd.read_parquet(CACHE / "contests.parquet"))
con["bucket"] = [bucket_of(f, m) for f, m in zip(con.fee, con.max_per_user)]
con = con.set_index("contest")
frames = []
for f in (CACHE / "lineups").glob("*.parquet"):
    d = pd.read_parquet(f); frames.append(d)
L = pd.concat(frames, ignore_index=True)
L["bucket"] = L.contest.map(con.bucket); L["fee"] = L.contest.map(con.fee); L["n_field"] = L.contest.map(con.n_entries)
L["payout_src"] = L.contest.map(con.payout_src); L["week"] = L.contest.map(con.week); L["game"] = L.contest.map(con.game)
L["ev_roi"] = L.sim_ev_pay / L.fee - 1
L["real_roi"] = L.real_payout / L.fee - 1
L["top1"] = L["rank"] <= np.ceil(.01 * L.n_field); L["top01"] = L["rank"] <= np.ceil(.001 * L.n_field)
P = L[L.payout_src != "none"].copy()
print(len(L), "lineups,", L.contest.nunique(), "contests;", P.contest.nunique(), "with payouts")
tbl("Coverage", pd.DataFrame({"lineups_with_unsim_player_%": [100 * (L.n_unsim > 0).mean()],
                              "lineups_with_kicker_%": [100 * L.has_k.mean()]}))

# ---------------- Q4 ----------------
rows = []
for (b, c), g in P.groupby(["bucket", "contest"]):
    w = g.dupes.values.astype(float); base = dict(bucket=b, contest=c)
    # percentile of each lineup's sim EV inside this field (entry-weighted)
    o = np.argsort(g.ev_roi.values); cw = np.cumsum(w[o]) / w.sum(); pct = np.empty(len(g)); pct[o] = cw * 100
    g = g.assign(ev_pct=pct)
    base["field_ev_roi"] = wmean(g.ev_roi, w); base["field_ev_median"] = wquantile(g.ev_roi.values, w, .5)
    base["field_pct_ev_pos"] = 100 * wmean((g.ev_roi > 0).astype(float), w)
    for lab in ("top01", "top1"):
        t = g[g[lab]]; tw = t.dupes.values.astype(float)
        base[f"{lab}_ev_roi"] = wmean(t.ev_roi, tw); base[f"{lab}_ev_median"] = wquantile(t.ev_roi.values, tw, .5)
        base[f"{lab}_pct_ev_pos"] = 100 * wmean((t.ev_roi > 0).astype(float), tw)
        base[f"{lab}_ev_pctile_in_field"] = wmean(t.ev_pct, tw)
        base[f"{lab}_in_sim_top1pct_ev"] = 100 * wmean((t.ev_pct >= 99).astype(float), tw)
    rows.append(base)
q4 = pd.DataFrame(rows); q4b = q4.groupby("bucket").mean(numeric_only=True)
tbl("Q4 - Our sim's ROI view of the lineups that actually finished top 0.1% / 1%", q4b[[
    "field_ev_roi", "field_pct_ev_pos", "top01_ev_roi", "top01_ev_median", "top01_pct_ev_pos", "top01_ev_pctile_in_field",
    "top1_ev_roi", "top1_ev_median", "top1_pct_ev_pos", "top1_ev_pctile_in_field", "top1_in_sim_top1pct_ev"]],
    "ev_roi = sim expected payout / fee - 1, scored against the REAL field with its real duplication (2000 sim iterations). "
    "ev_pctile_in_field: where those finishers sit in the sim's EV ranking of the field (50 = average, 99 = sim's top 1%). "
    "Pre-lock sim, so this is what we would have seen, not hindsight.")

# calibration: does the sim's P(top 1%) match how often lineups really finish top 1%?
cal = P[P.p_top1.notna()].copy()
cal["pbin"] = pd.cut(cal.p_top1, [-1, .002, .005, .01, .02, .05, .1, 1.01], labels=["<0.2%", "0.2-0.5%", "0.5-1%", "1-2%", "2-5%", "5-10%", "10%+"])
cal["w"] = cal.dupes
ca = cal.groupby("pbin", observed=True).apply(lambda g: pd.Series({
    "entries": g.w.sum(), "sim_P(top1%)_%": 100 * np.average(g.p_top1, weights=g.w),
    "actual_top1%_rate_%": 100 * np.average(g.top1.astype(float), weights=g.w)}), include_groups=False)
tbl("Q4 - Calibration: sim P(top 1%) vs how often those lineups really finished top 1%", ca,
    "Weighted by entries. If the sim were calibrated the two columns match. Real outcomes are one draw per slate, so bins with few slates are noisy; "
    "the gap in the top bins is the key number.")

# ---------------- Q7 ----------------
rows = []
for c, g in P.groupby("contest"):
    w = g.dupes.values.astype(float); fee = g.fee.iat[0]
    tot_loss = (w * (fee - g.sim_ev_pay.values)).sum()
    r = dict(contest=c, bucket=g.bucket.iat[0], rake_pct_sim=100 * tot_loss / (fee * w.sum()))
    for th in (.05, .10, .20):
        d = g.p_cash.values < th
        r[f"dead_p{int(th*100)}_pct_entries"] = 100 * w[d].sum() / w.sum()
        r[f"dead_p{int(th*100)}_share_of_rake"] = 100 * (w[d] * (fee - g.sim_ev_pay.values[d])).sum() / tot_loss
        r[f"dead_p{int(th*100)}_avg_roi"] = 100 * (g.ev_roi.values[d] @ w[d] / w[d].sum()) if w[d].sum() else np.nan
    d = g.ceil90.values < g.cashline_med.values
    r["ceilfail_pct_entries"] = 100 * w[d].sum() / w.sum()
    r["ceilfail_share_of_rake"] = 100 * (w[d] * (fee - g.sim_ev_pay.values[d])).sum() / tot_loss
    ok = g.n_unsim.values == 0
    r["dead_p20_pct_entries_excl_unsim"] = 100 * w[ok & (g.p_cash.values < .2)].sum() / w[ok].sum()
    r["pct_entries_ev_positive"] = 100 * w[g.ev_roi.values > 0].sum() / w.sum()
    rows.append(r)
q7 = pd.DataFrame(rows); q7b = q7.groupby("bucket").mean(numeric_only=True)
tbl("Q7 - Dead lineups and who pays the rake", q7b[["rake_pct_sim", "dead_p20_pct_entries", "dead_p20_share_of_rake", "dead_p20_avg_roi",
                                                  "dead_p10_pct_entries", "dead_p10_share_of_rake", "dead_p5_pct_entries", "dead_p5_share_of_rake",
                                                  "ceilfail_pct_entries", "ceilfail_share_of_rake", "pct_entries_ev_positive",
                                                  "dead_p20_pct_entries_excl_unsim"]],
    "dead_pX = lineups with sim P(cash) < X%. share_of_rake = their share of the field's total expected loss (fee - sim expected payout). "
    "ceilfail = even with every player at his sim 90th percentile, the lineup scores below the median cash line. "
    "A share_of_rake far above pct_entries means those lineups subsidise everyone else.")

# ---------------- Q8 ----------------
sched = pd.read_csv(ROOT / "data" / "external" / "schedule_2026.csv")
sched = sched[sched.week.between(1, 8)]
sched["pair"] = [frozenset([a, h]) for a, h in zip(sched.away_team, sched.home_team)]
vg = {(r.week, r.pair): r for r in sched.itertuples()}
rows = []
for c, g in L[L.n_unsim.eq(0) & L.cpt_team.notna()].groupby("contest"):
    v = vg.get((g.week.iat[0], frozenset(g.game.iat[0].split("_"))))
    if v is None or pd.isna(v.spread_line): continue
    fav = v.home_team if v.spread_line > 0 else v.away_team
    g = g.assign(cpt_fav=(g.cpt_team == fav), n_fav=np.where(g.cpt_team == fav, g.n_cpt_team, 6 - g.n_cpt_team))
    for label, mask in (("all entries", g.dupes >= 1), ("duped 10+", g.dupes >= 10), ("duped 2-9", g.dupes.between(2, 9)),
                        ("solo", g.dupes == 1), ("top 1% finishers", g.top1)):
        t = g[mask]; w = t.dupes.values.astype(float)
        if w.sum() == 0: continue
        rows.append(dict(contest=c, bucket=g.bucket.iat[0], group=label, game=g.game.iat[0], week=g.week.iat[0], spread=abs(v.spread_line), total=v.total_line,
                         cpt_on_fav_pct=100 * wmean(t.cpt_fav.astype(float), w), avg_fav_players=wmean(t.n_fav, w),
                         cpt_dst_pct=100 * wmean((t.cpt_pos == "DST").astype(float), w), cpt_qb_pct=100 * wmean((t.cpt_pos == "QB").astype(float), w),
                         cpt_k_pct=100 * wmean((t.cpt_pos == "K").astype(float), w),
                         cpt_rb_pct=100 * wmean((t.cpt_pos == "RB").astype(float), w), cpt_wr_pct=100 * wmean((t.cpt_pos == "WR").astype(float), w),
                         cpt_te_pct=100 * wmean((t.cpt_pos == "TE").astype(float), w),
                         split_3_3_pct=100 * wmean((t.n_fav == 3).astype(float), w), split_4_2_pct=100 * wmean(t.n_fav.isin([2, 4]).astype(float), w),
                         split_5_1_pct=100 * wmean(t.n_fav.isin([1, 5]).astype(float), w), has_k_pct=100 * wmean(t.has_k.astype(float), w)))
c8 = pd.DataFrame(rows)
tbl("Q8 - Construction by group (mean of contests; fav = Vegas favourite)", c8.groupby("group").mean(numeric_only=True)
    .drop(columns=["week", "spread", "total"]),
    "n_fav / cpt_on_fav use lineups with fully-known teams (no unsimulated backups). split_X_Y = how many players come from the favourite "
    "(3-3 even, 4-2 / 2-4 either way round, 5-1 / 1-5).")
hd = c8[c8.group == "duped 10+"].copy()
hd["spread_bin"] = pd.cut(hd.spread, [0, 3, 6, 100], labels=["<=3", "3-6", ">6"])
hd["total_bin"] = pd.cut(hd.total, [0, 45, 50, 100], labels=["<=45", "45-50", ">50"])
tbl("Q8 - Heavily duped (10+) lineups vs the game's spread", hd.groupby("spread_bin", observed=True)[["cpt_on_fav_pct", "avg_fav_players", "cpt_dst_pct", "split_3_3_pct", "split_5_1_pct"]].agg("mean").assign(contests=hd.groupby("spread_bin", observed=True).size()))
tbl("Q8 - Heavily duped (10+) lineups vs the game's total", hd.groupby("total_bin", observed=True)[["cpt_on_fav_pct", "avg_fav_players", "cpt_dst_pct", "cpt_k_pct", "split_3_3_pct"]].agg("mean").assign(contests=hd.groupby("total_bin", observed=True).size()))
al = c8[c8.group == "all entries"]
md.append(f"\nCorrelation across {len(al)} contests: spread vs share of captains on the favourite = {al.spread.corr(al.cpt_on_fav_pct):.2f}; "
          f"spread vs avg players on favourite = {al.spread.corr(al.avg_fav_players):.2f}; total vs QB-captain share = {al.total.corr(al.cpt_qb_pct):.2f}\n")

# ---------------- Q10 ----------------
P["dbin"] = pd.cut(P.dupes, [0, 1, 5, 25, 10**9], labels=["solo", "2-5", "6-25", "26+"])
rows = []
for (b, c), g in P.groupby(["bucket", "contest"]):
    fees = g.fee.iat[0] * g.dupes.sum(); paid = (g.dupes * g.real_payout).sum()
    for d, t in g.groupby("dbin", observed=True):
        rows.append(dict(bucket=b, contest=c, dbin=d, entries=t.dupes.sum(), fees=g.fee.iat[0] * t.dupes.sum(),
                         paid=(t.dupes * t.real_payout).sum(), sim_paid=(t.dupes * t.sim_ev_pay).sum(), total_paid=paid))
q10 = pd.DataFrame(rows)
a = q10.groupby("dbin", observed=True).agg(entries=("entries", "sum"), fees=("fees", "sum"), paid=("paid", "sum"), sim_paid=("sim_paid", "sum"))
a["share_of_entries_%"] = 100 * a.entries / a.entries.sum(); a["share_of_prize_$_%"] = 100 * a.paid / a.paid.sum()
a["realized_ROI_%"] = 100 * (a.paid / a.fees - 1); a["sim_ROI_%"] = 100 * (a.sim_paid / a.fees - 1)
tbl("Q10 - Where the money goes, by how duplicated the lineup was (all contests pooled)", a.drop(columns=["entries", "fees", "paid", "sim_paid"]),
    "realized = real payouts; sim_ROI = our sim's expected payout for the same lineups. Only ~19 slates of real outcomes, so treat realized ROI as noisy.")
b2 = q10.groupby(["bucket", "dbin"], observed=True).agg(fees=("fees", "sum"), paid=("paid", "sum"), sim_paid=("sim_paid", "sum"), entries=("entries", "sum"))
b2["realized_ROI_%"] = 100 * (b2.paid / b2.fees - 1); b2["sim_ROI_%"] = 100 * (b2.sim_paid / b2.fees - 1)
tot = q10.groupby("bucket").paid.sum(); b2["share_of_prize_$_%"] = [100 * p / tot[i[0]] for i, p in zip(b2.index, b2.paid)]
tbl("Q10 - Same, by contest bucket", b2.drop(columns=["fees", "paid", "sim_paid"]))
# sim-EV quartile (ownership-independent "good lineup" signal) x realized
P["evq"] = P.groupby("contest").ev_roi.transform(lambda s: pd.qcut(s.rank(method="first"), 4, labels=["Q1 low", "Q2", "Q3", "Q4 high"]))
e = P.assign(fees=P.fee * P.dupes, paid=P.dupes * P.real_payout, simp=P.dupes * P.sim_ev_pay).groupby("evq", observed=True).agg(
    entries=("dupes", "sum"), fees=("fees", "sum"), paid=("paid", "sum"), simp=("simp", "sum"))
e["sim_ROI_%"] = 100 * (e.simp / e.fees - 1); e["realized_ROI_%"] = 100 * (e.paid / e.fees - 1)
tbl("Q10 - Does a higher sim-EV lineup actually earn more? (quartiles of sim ROI within each contest)", e[["sim_ROI_%", "realized_ROI_%"]])

# ---------------- Q11 ----------------
ent = pd.read_parquet(CACHE / "entries.parquet", columns=["contest", "user", "key", "rank"])
mine = ent[ent.user.str.lower() == USER]
M = mine.merge(L[["contest", "key", "dupes", "real_payout", "sim_ev_pay", "p_top1", "ev_roi", "points", "bucket", "fee", "n_field", "payout_src", "game", "week"]],
               on=["contest", "key"], how="left", suffixes=("", "_l"))
M = M.rename(columns={"rank": "rank_"})
Mp = M[M.payout_src != "none"]
per = Mp.groupby("contest").agg(week=("week", "first"), game=("game", "first"), bucket=("bucket", "first"), fee=("fee", "first"), n=("key", "size"),
                                best_pctile=("rank_", lambda s: 100 * s.min() / Mp.loc[s.index, "n_field"].iat[0]),
                                avg_dupes=("dupes", "mean"), paid=("real_payout", "sum"), sim_paid=("sim_ev_pay", "sum"))
per["fees"] = per.fee * per.n; per["real_ROI_%"] = 100 * (per.paid / per.fees - 1); per["sim_ROI_%"] = 100 * (per.sim_paid / per.fees - 1)
tbl("Q11 - Our contests (mcalker897)", per[["week", "game", "bucket", "n", "fees", "paid", "real_ROI_%", "sim_ROI_%", "best_pctile", "avg_dupes"]].sort_values(["week", "game"]),
    "paid/fees in dollars; sim_ROI = what our pre-lock sim expected for the same lineups; best_pctile = best entry's finishing percentile (lower is better).")
tot = per[["fees", "paid", "sim_paid"]].sum()
by = per.groupby("bucket")[["fees", "paid", "sim_paid"]].sum()
by["real_ROI_%"] = 100 * (by.paid / by.fees - 1); by["sim_ROI_%"] = 100 * (by.sim_paid / by.fees - 1)
tbl("Q11 - Our results by bucket", by)
# luck test: resample sim iterations independently per slate (same-slate contests share an iteration)
import glob
pays = {}
for f in glob.glob(str(CACHE / "lineups" / "*_user.npz")):
    z = np.load(f, allow_pickle=True); cid = Path(f).stem[:-5]
    if cid in con.index and con.loc[cid, "payout_src"] != "none":
        pays[cid] = (z["pay"] * z["counts"][:, None]).sum(axis=0)                       # our total payout per iteration
slate_of = {cid: (con.loc[cid, "week"], con.loc[cid, "game"]) for cid in pays}
slates = sorted(set(slate_of.values())); rng = np.random.default_rng(0)
n_it = len(next(iter(pays.values())))
fees_of = {cid: float(per.loc[cid, "fees"]) for cid in pays if cid in per.index}
pnl = np.zeros(20000)
for s in slates:
    cids = [c for c in pays if slate_of[c] == s and c in fees_of]
    draw = rng.integers(0, n_it, 20000)
    pnl += sum(pays[c][draw] - fees_of[c] for c in cids)
real_pnl = float(per.paid.sum() - per.fees.sum())
tbl("Q11 - Luck vs process", pd.DataFrame({
    "contests": [len(per)], "total_fees": [tot.fees], "total_paid": [tot.paid], "real_net": [real_pnl],
    "sim_expected_net": [float(pnl.mean())], "sim_net_sd": [float(pnl.std())],
    "real_net_percentile_in_sim": [float((pnl < real_pnl).mean() * 100)],
    "field_avg_net_at_our_fees": [float(-tot.fees * 0.17)]}),
    "real_net_percentile_in_sim: where our real P&L falls among 20k resampled outcomes of OUR OWN lineups under OUR sim "
    "(<10 = unlucky vs the sim's own view; extreme values can also mean the sim is mis-calibrated). field_avg_net uses a flat 17% rake.")
Mt = M.dropna(subset=["p_top1"]).copy(); Mt["top1"] = Mt.rank_ <= np.ceil(.01 * Mt.n_field)
tbl("Q11 - Our lineups: sim's P(top 1%) vs reality", pd.DataFrame({
    "entries": [len(Mt)], "sim_expected_top1%_finishes": [Mt.p_top1.sum()], "actual_top1%_finishes": [int(Mt.top1.sum())],
    "sim_mean_P(top1%)_%": [100 * Mt.p_top1.mean()], "field_avg_P(top1%)_%": [1.0]}))
(DOCS / "phase2_tables.md").write_text("# Showdown field study - Phase 2 tables\n" + "".join(md), encoding="utf-8")
print("".join(md))
