"""Phase 3a (cached-data half): answers the follow-up questions that need no new simulation.

Inputs : data/interim/showdown_field_study/{contests,lineups/*.parquet} (Phase 2 lineup tables: real rank/points/
         payout/dupes + sim p_cash/p_top1/sim_mean + construction), data/external/schedule_2026.csv (Vegas lines and
         the real final scores), phase1 salary_lookup (captain salary).
Outputs: docs/eda_outputs/showdown_field_study/phase3a_tables.md, captain_salary_hist.png
Purpose: one table per question -
  P1-2  distinct lineups in the top 0.1% / 1% and the finishing place of the k-th distinct lineup
  P1-3  solo (non-duped) top-1% lineups: game environment (total vs Vegas, captain team vs implied team score)
  P1-6  captain salary histogram (field share, top-1% share, ROI) and captain position
  P2-3  realized cash / top-1% / top-0.1% / ROI by sim P(cash) bucket; construction of the dead group
  P2-8  does the field's captain choice track the spread, and do top-1% finishers differ from the field
Notes  : 'top X%' is rank-based (rank <= ceil(X*N)); ties share a rank, so a bucket can hold slightly more than X%.
         Lineups with n_unsim>0 hold a player the sim lacks (scored 0) and look artificially dead, so dead-lineup
         tables are shown with and without them.
"""
import sys, math
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(ROOT))
from phase1_field_analysis import bucket_of, salary_lookup, OUT          # noqa: E402
from src.scrapers.dk_scraper import normalize_player_name                 # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
md = []


def to_md(df):
    """Minimal DataFrame -> GitHub markdown (no tabulate dependency)."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(2)) + "\n")
    print(md[-1], flush=True)


def load():
    """Returns lineup table L (all contests) joined to contest + schedule info."""
    con = pd.read_parquet(CACHE / "contests.parquet")
    con["bucket"] = [bucket_of(f, m) for f, m in zip(con.fee, con.max_per_user)]
    L = pd.concat([pd.read_parquet(p) for p in sorted((CACHE / "lineups").glob("*.parquet"))], ignore_index=True)
    L = L.merge(con[["contest", "week", "game", "fee", "n_entries", "bucket", "paying"]], on="contest")
    N = L.groupby("contest").dupes.transform("sum")
    L["N"] = N
    L["cut1"] = np.ceil(.01 * N); L["cut01"] = np.ceil(.001 * N)
    L["top1"] = L["rank"] <= L.cut1; L["top01"] = L["rank"] <= L.cut01
    s = pd.read_csv(ROOT / "data" / "external" / "schedule_2026.csv")
    # contest folders are not always AWAY_HOME, so join on the unordered team pair (and take home/away from the schedule)
    s["pair"] = [("_".join(sorted([a.replace("LAR", "LA"), h.replace("LAR", "LA")]))) for a, h in zip(s.away_team, s.home_team)]
    for c in ("home_team", "away_team"): s[c] = s[c].str.replace("LAR", "LA")
    s = s[["week", "pair", "home_team", "away_team", "home_score", "away_score", "spread_line", "total_line"]]
    L["pair"] = ["_".join(sorted(x.split("_"))) for x in L.game]
    g = L[["week", "game", "pair"]].drop_duplicates().merge(s, on=["week", "pair"], how="left")
    g["act_total"] = g.home_score + g.away_score
    g["fav"] = np.where(g.spread_line > 0, g.home_team, np.where(g.spread_line < 0, g.away_team, None))
    g["fav_margin"] = np.where(g.spread_line > 0, g.home_score - g.away_score, g.away_score - g.home_score)
    g["spread"] = g.spread_line.abs()
    g["impl_home"] = (g.total_line + g.spread_line) / 2; g["impl_away"] = (g.total_line - g.spread_line) / 2
    L = L.merge(g.drop(columns=["spread_line", "pair"]), on=["week", "game"], how="left").drop(columns=["pair"])
    L["cpt_act_vs_impl"] = np.where(L.cpt_team == L.home_team, L.home_score - L.impl_home, L.away_score - L.impl_away)
    L["cpt_on_fav"] = (L.cpt_team == L.fav)
    return L, g


def wmean(x, w):
    return float(np.average(x, weights=w)) if len(x) and np.sum(w) > 0 else np.nan


def p12_distinct(L):
    """Distinct lineups inside the top 0.1% / 1%, and the place of the k-th distinct lineup (k = cut size)."""
    rows = []
    for c, g in L.groupby("contest"):
        g = g.sort_values("rank"); N = int(g.N.iat[0]); r = dict(contest=c, bucket=g.bucket.iat[0], N=N)
        for lab, cut in (("01", math.ceil(.001 * N)), ("1", math.ceil(.01 * N))):
            ranks = g["rank"].values
            r[f"distinct_top{lab}"] = int((ranks <= cut).sum())
            r[f"entries_top{lab}"] = int(g.dupes[ranks <= cut].sum())
            k = min(cut, len(ranks)); r[f"place_of_{lab}th_distinct"] = int(ranks[k - 1])
            r[f"pct_field_at_{lab}th_distinct"] = 100 * ranks[k - 1] / N
            r[f"cut_{lab}"] = cut
        rows.append(r)
    d = pd.DataFrame(rows)
    agg = d.groupby("bucket").agg(contests=("contest", "size"), median_N=("N", "median"),
                                  cut01=("cut_01", "median"), distinct_in_top01_mean=("distinct_top01", "mean"),
                                  distinct_in_top01_median=("distinct_top01", "median"),
                                  place_of_cut01_th_distinct_median=("place_of_01th_distinct", "median"),
                                  pct_field_median_01=("pct_field_at_01th_distinct", "median"))
    tbl("P1-2/5 - Distinct lineups inside the top 0.1%", agg,
        "A top-0.1% cut of k entries holds fewer than k distinct lineups when lineups are duplicated. Last two columns: where "
        "the k-th DISTINCT lineup finishes (place, and as % of field) - i.e. how far down you must go to see k different lineups.")
    agg = d.groupby("bucket").agg(cut1=("cut_1", "median"), distinct_in_top1_mean=("distinct_top1", "mean"),
                                  distinct_in_top1_median=("distinct_top1", "median"),
                                  place_of_cut1_th_distinct_median=("place_of_1th_distinct", "median"),
                                  pct_field_median_1=("pct_field_at_1th_distinct", "median"))
    tbl("P1-2/5 - Distinct lineups inside the top 1%", agg)
    return d


def p13_solo(L):
    """Solo (dupes==1) lineups in the top 1% and the winners: what kind of game did they win in?"""
    big = L[L.bucket.isin(["4 15/20-max", "5 50/60-max", "6 150-max"])]
    t = big[big.top1 & big.act_total.notna()].copy()
    t["solo"] = t.dupes == 1
    t["env"] = pd.cut(t.act_total - t.total_line, [-100, -7, 7, 100], labels=["UNDER (>7 below)", "near line", "OVER (>7 above)"])
    t["team_env"] = pd.cut(t.cpt_act_vs_impl, [-100, -7, 7, 100], labels=["cpt team >7 below implied", "within 7", "cpt team >7 above implied"])
    # per-contest solo share of the top 1%, then averaged by environment
    pc = t.groupby(["contest", "env"], observed=True).apply(lambda g: pd.Series(dict(
        solo_share=g.solo.mean(), n=len(g))), include_groups=False).reset_index()
    cst = pc.groupby("env", observed=True).agg(contests=("contest", "nunique"), mean_solo_share_of_top1=("solo_share", "mean"))
    tbl("P1-3 - Solo share of top-1% lineups by game environment (15/20, 50/60, 150-max contests)", cst * [1, 100],
        "env = actual game total minus the Vegas total. mean_solo_share = % of the top-1% lineups that were unique.")
    # distribution of where solo winners and solo top-1 lineups come from
    tm = t.groupby(["team_env", "solo"], observed=True).size().unstack(fill_value=0)
    tm.columns = ["duped_top1", "solo_top1"]
    tm["solo_share_%"] = 100 * tm.solo_top1 / (tm.solo_top1 + tm.duped_top1)
    tbl("P1-3 - Did the captain's team beat its Vegas-implied score? (top-1% lineups)", tm,
        "implied = (total +/- spread)/2. Solo lineups should lean on captains whose team blew past its implied score if uniqueness comes from ceiling outcomes.")
    # winners (rank 1) in big fields
    w = big[(big["rank"] == 1) & big.act_total.notna()].copy()
    w["winner_solo"] = w.dupes == 1
    w["delta_total"] = w.act_total - w.total_line
    ws = w.groupby("bucket").agg(contests=("contest", "nunique"), solo_winner_pct=("winner_solo", lambda x: 100 * x.mean()),
                                 winner_game_total_vs_line=("delta_total", "mean"),
                                 winner_cpt_vs_implied=("cpt_act_vs_impl", "mean"))
    tbl("P1-3 - Winning lineups: game environment", ws)
    solo_w = w[w.winner_solo][["week", "game", "bucket", "fee", "N", "points", "cpt", "act_total", "total_line", "cpt_pos",
                               "n_cpt_team", "p_top1", "sim_ev_pay"]].sort_values(["week", "game"])
    solo_w["N"] = solo_w.N.astype(int)
    tbl("P1-3 - Every contest won by a unique lineup (big-field buckets): the lineup and the sim's prior on it", solo_w.reset_index(drop=True),
        "p_top1 = the sim's pre-lock chance this lineup lands in the top 1% (n_unsim>0 lineups are understated).")
    # construction: solo top-1% vs duped top-1% vs all
    def con(g): return pd.Series(dict(
        pct_cpt_QB=100 * (g.cpt_pos == "QB").mean(), pct_cpt_RB=100 * (g.cpt_pos == "RB").mean(), pct_cpt_WR=100 * (g.cpt_pos == "WR").mean(),
        pct_cpt_TE=100 * (g.cpt_pos == "TE").mean(), pct_cpt_DST=100 * (g.cpt_pos == "DST").mean(), pct_cpt_K=100 * (g.cpt_pos == "K").mean(),
        pct_split_3_3=100 * (g.n_cpt_team == 3).mean(), pct_split_5_1=100 * ((g.n_cpt_team == 5) | (g.n_cpt_team == 1)).mean(),
        pct_has_K=100 * g.has_k.mean(), pct_cpt_on_fav=100 * g.cpt_on_fav.mean(), mean_p_top1=100 * g.p_top1.mean()))
    allb = big.assign(grp="field (all entries)")
    t["grp"] = np.where(t.solo, "top1% SOLO", "top1% duped")
    cmp_ = pd.concat([allb[["grp", "cpt_pos", "n_cpt_team", "has_k", "cpt_on_fav", "p_top1"]], t[["grp", "cpt_pos", "n_cpt_team", "has_k", "cpt_on_fav", "p_top1"]]])
    tbl("P1-3 - Construction: solo top-1% vs duped top-1% vs the field (lineup-weighted, big fields)", cmp_.groupby("grp").apply(con, include_groups=False))


def p16_captain(L):
    """Captain salary histogram + captain position, with field share, top-1% share and pooled ROI."""
    sal = salary_lookup()
    rows = []
    for (wk, game), g in L.groupby(["week", "game"]):
        s = sal.get((int(wk), frozenset(game.split("_"))))
        if s is None: continue
        m = {normalize_player_name(n): v for n, v in zip(s.name, s.salary)}
        rows.append(g.assign(cpt_sal=g.cpt.map(lambda x: m.get(normalize_player_name(x)))))
    S = pd.concat(rows)
    miss = S.cpt_sal.isna().mean()
    S = S[S.cpt_sal.notna()].copy()
    S["bin"] = pd.cut(S.cpt_sal, [0, 4000, 5000, 6000, 7000, 8000, 9000, 10000, 11000, 12000, 13000, 100000],
                      labels=["<4k", "4-5k", "5-6k", "6-7k", "7-8k", "8-9k", "9-10k", "10-11k", "11-12k", "12-13k", "13k+"])
    S["paid"] = S.real_payout * S.dupes; S["fees"] = S.fee * S.dupes
    def roll(by):
        out = []
        for k, g in S.groupby(by, observed=True):
            gp = g[g.real_payout.notna()]
            out.append(dict(**{by: k}, entries=g.dupes.sum(), top1=g.dupes[g.top1].sum(), top01=g.dupes[g.top01].sum(),
                            roi_pct=100 * (gp.paid.sum() / gp.fees.sum() - 1) if len(gp) else np.nan))
        r = pd.DataFrame(out).set_index(by)
        r["field_share_%"] = 100 * r.entries / r.entries.sum(); r["top1_share_%"] = 100 * r.top1 / r.top1.sum()
        r["top01_share_%"] = 100 * r.top01 / r.top01.sum(); r["top1_vs_field"] = r["top1_share_%"] / r["field_share_%"]
        return r.drop(columns=["entries", "top1", "top01"])
    a = roll("bin")
    tbl(f"P1-6 - Captain BASE salary histogram (contest-weighted by entries; {100 * miss:.1f}% of lineups unmatched)", a,
        "top1_vs_field > 1: over-represented among top-1% finishes. Slates with a salary pool only; roi pooled over contests with a payout table.")
    tbl("P1-6 - Captain position", roll("cpt_pos"))
    fig, ax = plt_setup()
    x = np.arange(len(a))
    ax.bar(x - .2, a["field_share_%"], .4, label="field share %"); ax.bar(x + .2, a["top1_share_%"], .4, label="top-1% share %")
    ax.set_xticks(x); ax.set_xticklabels(a.index); ax.set_ylabel("% of entries"); ax.set_xlabel("captain base salary")
    ax2 = ax.twinx(); ax2.plot(x, a.roi_pct, "k.-", label="pooled ROI %"); ax2.axhline(0, color="gray", lw=.5); ax2.set_ylabel("ROI %")
    ax.legend(loc="upper left"); ax2.legend(loc="upper right"); ax.set_title("Showdown captain salary: frequency, top-1% frequency, ROI")
    fig.savefig(OUT / "captain_salary_hist.png", dpi=120, bbox_inches="tight")
    md.append("\n![captain salary histogram](captain_salary_hist.png)\n")


def plt_setup():
    import matplotlib; matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    return plt.subplots(figsize=(9, 4.5))


def p23_dead(L):
    """Realized outcomes by sim P(cash) bucket, and who the dead lineups are."""
    D = L[L.p_cash.notna() & L.real_payout.notna()].copy()
    D["pc"] = pd.cut(D.p_cash, [-.01, .02, .05, .10, .20, .35, 1.01], labels=["<2%", "2-5%", "5-10%", "10-20%", "20-35%", "35%+"])
    D["paid"] = D.real_payout * D.dupes; D["fees"] = D.fee * D.dupes
    def res(g):
        return pd.Series(dict(lineups=len(g), pct_entries=np.nan, sim_p_cash_mean=100 * wmean(g.p_cash, g.dupes),
                              real_cash_rate=100 * wmean(g.real_payout > 0, g.dupes), sim_top1=100 * wmean(g.p_top1, g.dupes),
                              real_top1=100 * wmean(g.top1, g.dupes), sim_top01=100 * wmean(g.p_top01, g.dupes),
                              real_top01=100 * wmean(g.top01, g.dupes), real_roi=100 * (g.paid.sum() / g.fees.sum() - 1),
                              entries=g.dupes.sum()))
    for lab, d in (("ALL lineups", D), ("only lineups with every player in the sim (n_unsim==0)", D[D.n_unsim == 0])):
        r = d.groupby("pc", observed=True).apply(res, include_groups=False)
        r["pct_entries"] = 100 * r.entries / r.entries.sum()
        tbl(f"P2-3 - Realized results by the sim's P(cash) bucket - {lab}", r.drop(columns=["entries"]),
            "sim_* are the sim's pre-lock probabilities; real_* what happened. If the sim were calibrated each sim/real pair would match.")
    for lab, d in (("all", D), ("by bucket (n_unsim==0)", D[D.n_unsim == 0])):
        pass
    # who is dead (<5%) vs the rest, n_unsim==0
    d0 = D[D.n_unsim == 0].copy()
    d0["dead"] = np.where(d0.p_cash < .05, "dead (<5%)", np.where(d0.p_cash < .20, "weak (5-20%)", "live (20%+)"))
    d0["dupe_bin"] = pd.cut(d0.dupes, [0, 1, 5, 25, 1e9], labels=["solo", "2-5", "6-25", "26+"])
    def con(g): return pd.Series(dict(
        lineups=len(g), pct_cpt_QB=100 * wmean(g.cpt_pos == "QB", g.dupes), pct_cpt_DST_or_K=100 * wmean(g.cpt_pos.isin(["DST", "K"]), g.dupes),
        pct_cpt_RB=100 * wmean(g.cpt_pos == "RB", g.dupes), pct_cpt_WR_TE=100 * wmean(g.cpt_pos.isin(["WR", "TE"]), g.dupes),
        pct_5_1_or_1_5=100 * wmean(g.n_cpt_team.isin([1, 5]), g.dupes), pct_3_3=100 * wmean(g.n_cpt_team == 3, g.dupes),
        pct_has_K=100 * wmean(g.has_k, g.dupes), pct_cpt_on_fav=100 * wmean(g.cpt_on_fav, g.dupes),
        pct_solo=100 * wmean(g.dupes == 1, g.dupes), pct_26plus=100 * wmean(g.dupes >= 26, g.dupes), sim_mean_pts=wmean(g.sim_mean, g.dupes)))
    tbl("P2-3 - Who are the dead lineups? (entry-weighted, n_unsim==0)", d0.groupby("dead").apply(con, include_groups=False))
    # contribution to field loss
    gb = d0.groupby("dead").agg(fees=("fees", "sum"), paid=("paid", "sum"))
    gb["roi_%"] = 100 * (gb.paid / gb.fees - 1); gb["share_of_total_loss_%"] = 100 * (gb.fees - gb.paid) / (gb.fees.sum() - gb.paid.sum())
    tbl("P2-3 - Where the money goes (n_unsim==0)", gb[["roi_%", "share_of_total_loss_%"]])


def p28_spread(L):
    """Field vs top-1% captain choice by spread; does captaining the favorite correlate with finishing high?"""
    D = L[L.fav.notna() & L.act_total.notna()].copy()
    rows = []
    for c, g in D.groupby("contest"):
        t1, t01 = g[g.top1], g[g.top01]
        rows.append(dict(contest=c, bucket=g.bucket.iat[0], spread=g.spread.iat[0], total=g.total_line.iat[0], fav_margin=g.fav_margin.iat[0],
                         field_fav=wmean(g.cpt_on_fav, g.dupes), top1_fav=wmean(t1.cpt_on_fav, t1.dupes),
                         top01_fav=wmean(t01.cpt_on_fav, t01.dupes) if len(t01) else np.nan,
                         fav_players_field=np.nan, fav_won=float(g.fav_margin.iat[0] > 0)))
    d = pd.DataFrame(rows)
    d["game"] = d.contest.str.split("_").str[:3].str.join("_")      # contests of one game are not independent: average them
    d = d.groupby("game").agg(contests=("contest", "size"), spread=("spread", "first"), total=("total", "first"), fav_margin=("fav_margin", "first"),
                              field_fav=("field_fav", "mean"), top1_fav=("top1_fav", "mean"), top01_fav=("top01_fav", "mean"),
                              fav_won=("fav_won", "first")).reset_index().rename(columns={"game": "contest"})
    tbl("P2-8 - Per-game inputs (contests of the same game averaged)", d.set_index("contest"))
    d["spread_bin"] = pd.cut(d.spread, [-.1, 3, 6, 100], labels=["<=3", "3-6", ">6"])
    agg = d.groupby("spread_bin", observed=True).agg(games=("contest", "size"), field_cpt_on_fav=("field_fav", "mean"),
                                                    top1_cpt_on_fav=("top1_fav", "mean"), top01_cpt_on_fav=("top01_fav", "mean"),
                                                    fav_won_pct=("fav_won", "mean"), avg_fav_margin=("fav_margin", "mean"))
    for c in ["field_cpt_on_fav", "top1_cpt_on_fav", "top01_cpt_on_fav", "fav_won_pct"]: agg[c] *= 100
    agg["top1_minus_field"] = agg.top1_cpt_on_fav - agg.field_cpt_on_fav
    tbl("P2-8 - Captain on the favourite: field vs top-1% finishers, by Vegas spread", agg,
        "Each GAME counted once (its contests averaged) - the effective sample is the number of games, not contests. fav_won_pct: how often the favourite actually won. If the field were well calibrated to spread, "
        "its fav-captain share would track how often the favourite scores more.")
    r = {"spread vs field fav-captain share": d.spread.corr(d.field_fav), "spread vs top-1% fav-captain share": d.spread.corr(d.top1_fav),
         "fav margin (actual) vs top-1% fav-captain share": d.fav_margin.corr(d.top1_fav),
         "fav margin (actual) vs field fav-captain share": d.fav_margin.corr(d.field_fav)}
    tbl("P2-8 - Correlations across contests", pd.DataFrame({"corr": r}))
    # does captaining the fav help? by actual result of the game
    d["fav_result"] = np.where(d.fav_margin > 0, "favourite won", "favourite lost")
    r2 = d.groupby("fav_result").agg(games=("contest", "size"), field_cpt_on_fav=("field_fav", "mean"), top1_cpt_on_fav=("top1_fav", "mean"))
    r2[["field_cpt_on_fav", "top1_cpt_on_fav"]] *= 100
    tbl("P2-8 - Hindsight: top-1% captain choice when the favourite won vs lost", r2,
        "Mechanical: the winning side's captains dominate top finishes. The informative part is how big the field's miss is when the favourite loses.")


def main():
    L, g = load()
    print(len(L), "lineups", L.contest.nunique(), "contests; env rows missing:", int(L.act_total.isna().sum()), flush=True)
    p12_distinct(L); p13_solo(L); p16_captain(L); p23_dead(L); p28_spread(L)
    (OUT / "phase3a_tables.md").write_text("# Showdown field study - Phase 3a tables\n" + "".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
