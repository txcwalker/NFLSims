"""Phase 5: funnel index -- how crowded is the neighbourhood around a showdown lineup / player? (read-only analysis)

Inputs : data/dfs_ownership/2026/week_NN/showdown_<GAME>/*.csv (DK standings: every entry's lineup, final rank,
         right-hand player block with CPT/FLEX ownership), payouts.json (field size, prizes), salaries_prelock.csv.
Outputs: docs/eda_outputs/showdown_field_study/funnel_index/ -> report.md, lineup_funnel_<game>.csv,
         player_funnel.csv (one row per player x slot x contest).
Purpose: exact duplicates split a prize, but SIMILAR lineups matter too: when a package of 4-5 players hits, every
         lineup built around it hits with you and the contest is decided by the 1-2 slots that differ. This measures,
         for every lineup, how many other entries sit within 0 / 1 / 2 flex swaps (same captain) or share 4+ / 5+ of
         the six players (any captain), compares that to lineups of the same overall popularity, and rolls it up
         per player (does the 3600 TE funnel people into the same builds?).
Definitions (all counts are OTHER entries, the lineup itself excluded):
         exact  = same captain + all 5 flex shared       within1 = same captain + >=4 of 5 flex shared
         within2 = same captain + >=3 of 5 flex shared   any5 / any4 = >=5 / >=4 of the 6 players shared, any slots
Funnel residual = log(1+count) minus the mean of log(1+count) among lineups in the same popularity bin (20 bins of
         sum-log-ownership, entry weighted), so >0 means more crowded than equally popular lineups.
Usage  : python scripts/evaluation/showdown_field_study/phase5_funnel_index.py [--random 3 --seed 11] [--games 9:JAX_BAL,...]
Analysis only: no engine, API or optimizer change. Backtest on REAL fields; production use needs an estimated field.
"""
import argparse, json, random, sys
from collections import Counter
from itertools import combinations
from pathlib import Path
import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from phase4_dupe_measurement import find_payouts, pick_payout, nname, fix_stem  # noqa: E402
from load_showdown_contests import load_contest, BASE, ROOT  # noqa: E402

MIN_N = 500                       # contests smaller than this are skipped (neighbour counts are meaningless)
NBINS = 20
SAL_BANDS = [0, 3600, 6000, 9000, 1e9]
SAL_LAB = ["a <=3600", "b 3.7-6K", "c 6.1-9K", "d >9K"]


def neighbour_counts(en, chunk=400):
    """Other-entry counts within the similarity definitions, per UNIQUE lineup.

    Inputs: entries frame with key/cpt/flex. Outputs: (unique frame with columns w, exact, within1, within2, any5,
    any4 as counts of OTHER entries, player index list). Uses 0/1 player matrices and chunked matrix products, so
    190K entries (about 24K distinct lineups) cost seconds, not an all-pairs python loop."""
    u = en.groupby("key").agg(w=("key", "size"), cpt=("cpt", "first"), flex=("flex", "first")).reset_index()
    players = sorted(set(u["cpt"]) | {p for t in u["flex"] for p in t})
    ix = {p: i for i, p in enumerate(players)}
    U, P = len(u), len(players)
    Mc = np.zeros((U, P), np.float32); Mf = np.zeros((U, P), np.float32)
    for i, (c, f) in enumerate(zip(u["cpt"], u["flex"])):
        Mc[i, ix[c]] = 1
        for p in f:
            Mf[i, ix[p]] = 1
    Ma = Mc + Mf
    w = u["w"].values.astype(np.float32)
    out = {k: np.zeros(U, np.float64) for k in ("exact", "within1", "within2", "any5", "any4")}
    for s in range(0, U, chunk):
        sl = slice(s, min(U, s + chunk))
        same = (Mc[sl] @ Mc.T) > 0.5
        sf = Mf[sl] @ Mf.T
        sa = Ma[sl] @ Ma.T
        out["exact"][sl] = (same & (sf > 4.5)).astype(np.float32) @ w
        out["within1"][sl] = (same & (sf > 3.5)).astype(np.float32) @ w
        out["within2"][sl] = (same & (sf > 2.5)).astype(np.float32) @ w
        out["any5"][sl] = (sa > 4.5).astype(np.float32) @ w
        out["any4"][sl] = (sa > 3.5).astype(np.float32) @ w
    for k in out:
        out[k] = out[k] - 1          # every lineup matches itself once (its own entry): leave only OTHER entries
        u[k] = out[k]
    return u, players


def popularity(u, pl):
    """Sum of log ownership (captain at CPT ownership, flex at FLEX ownership) for each unique lineup."""
    own = {s: {r.player.strip(): max(r.pct_drafted, 0.05) / 100 for r in pl[pl.slot == s].itertuples()} for s in ("CPT", "FLEX")}
    return np.array([np.log(own["CPT"].get(c, 5e-4)) + sum(np.log(own["FLEX"].get(p, 5e-4)) for p in f)
                     for c, f in zip(u["cpt"], u["flex"])])


def residuals(u, cols=("exact", "within1", "within2", "any5", "any4")):
    """Funnel residual per unique lineup and metric: log1p(count) minus the entry-weighted mean of log1p(count) among
    lineups in the same popularity bin (equal-entry-weight bins of the popularity score)."""
    order = np.argsort(u["pop"].values)
    cw = np.cumsum(u["w"].values[order]) / u["w"].sum()
    bins = np.empty(len(u), int)
    bins[order] = np.minimum((cw * NBINS).astype(int), NBINS - 1)
    u["pbin"] = bins
    for k in cols:
        y = np.log1p(u[k].values)
        m = pd.Series(y * u["w"].values).groupby(bins).sum() / pd.Series(u["w"].values).groupby(bins).sum()
        u["f_" + k] = y - m.reindex(bins).values
    return u


def salary_table(folder):
    """name(normalized) -> (salary, pos, team). Best effort: DST rows are keyed by nickname."""
    f = folder / "salaries_prelock.csv"
    if not f.exists():
        return {}
    d = pd.read_csv(f)
    return {nname(r.name): (r.salary, r.pos, r.team) for r in d.itertuples()}


def package_report(u, who=None, top=3):
    """Most common 3-player packages among lineups containing `who`, with how common each package is field-wide.

    Tokens are slot aware ('C:Name' = captain). Returns (rows, entries holding who) where each row is
    (share among his entries, share of the WHOLE field holding the package, lift = ratio, package tuple).
    Lift near 1 = the package is just what everyone plays; lift >> 1 = his owners are unusually concentrated on it."""
    cnt, tot = Counter(), 0
    toks_all = [frozenset(["C:" + c] + list(f)) for c, f in zip(u["cpt"], u["flex"])]
    for c, f, w in zip(u["cpt"], u["flex"], u["w"]):
        if c != who and who not in f:
            continue
        tot += w
        others = sorted(t for t in (["C:" + c] + list(f)) if t != who and t != "C:" + who)
        for combo in combinations(others, 3):
            cnt[combo] += w
    wsum = float(u["w"].sum())
    rows = []
    for combo, n in cnt.most_common(top):
        field = float(sum(w for t, w in zip(toks_all, u["w"]) if all(x in t for x in combo))) / wsum
        rows.append((n / tot, field, (n / tot) / field if field else np.nan, combo))
    return rows, tot


def pick_slates(n, seed):
    """Random games that have both standings and prelock salaries, at most one per week."""
    cand = {}
    for d in sorted(BASE.glob("2026/week_*/showdown_*")):
        if (d / "salaries_prelock.csv").exists() and any(p for p in d.glob("*.csv") if "salaries" not in p.name) \
                and find_payouts(d) is not None:
            cand.setdefault(int(d.parent.name[-2:]), []).append(d.name[9:])
    rng = random.Random(seed)
    weeks = rng.sample(sorted(cand), min(n, len(cand)))
    return [(w, rng.choice(cand[w])) for w in sorted(weeks)]


def analyse_game(week, game, out, min_n=MIN_N):
    """All big-enough contests of one game -> (player rows, lineup-level frames per contest, outcome rows)."""
    folder = BASE / "2026" / f"week_{week:02d}" / f"showdown_{game}"
    pay = find_payouts(folder)
    sal = salary_table(folder)
    prow, orow, frames = [], [], {}
    for p in sorted(folder.glob("*.csv")):
        if "salaries" in p.name:
            continue
        en, pl = load_contest(p)
        if len(en) < min_n:
            continue
        rec = pick_payout(p.stem.replace(" ", ""), len(en), pay)
        if rec is None:
            continue
        en["cpt"] = en["cpt"].str.strip()
        en["flex"] = en["flex"].map(lambda t: tuple(sorted(x.strip() for x in t)))
        en["key"] = en["cpt"] + "|" + en["flex"].map("|".join)
        pl = pl.assign(player=pl["player"].str.strip())
        label = f"wk{week:02d}_{game}_{rec['stem']}" + ("_" + str(int(rec["prize_pool"] // 1000)) + "K" if
                                                         sum(fix_stem(q["stem"]) == fix_stem(rec["stem"]) for q in pay) > 1 else "")
        u, players = neighbour_counts(en)
        u["pop"] = popularity(u, pl)
        u = residuals(u)
        n = len(en)
        # ---- player roll-up (entry weighted) ----
        own = {s: {r.player: r.pct_drafted for r in pl[pl.slot == s].itertuples()} for s in ("CPT", "FLEX")}
        for slot in ("CPT", "FLEX"):
            for pname in players:
                if slot == "CPT":
                    m = (u["cpt"] == pname).values
                else:
                    m = u["flex"].map(lambda t: pname in t).values
                w = u["w"].values[m]
                if w.sum() < 100:
                    continue
                s_, pos_, tm_ = sal.get(nname(pname), (np.nan, "", ""))
                prow.append(dict(contest=label, week=week, game=game, entries=n, cap=rec["max_entries_per_user"], player=pname,
                                 slot=slot, own=own[slot].get(pname, np.nan), salary=s_, pos=pos_, team=tm_,
                                 lineups_entries=int(w.sum()),
                                 exact_ge1=float(np.average(u["exact"].values[m] >= 1, weights=w)),
                                 exact_ge3=float(np.average(u["exact"].values[m] >= 3, weights=w)),
                                 field_exact_ge1=float(np.average(u["exact"].values >= 1, weights=u["w"].values)),
                                 within2_per1k=np.average(u["within2"].values[m], weights=w) / n * 1000,
                                 any4_per1k=np.average(u["any4"].values[m], weights=w) / n * 1000,
                                 f_exact=np.average(u["f_exact"].values[m], weights=w),
                                 f_within1=np.average(u["f_within1"].values[m], weights=w),
                                 f_within2=np.average(u["f_within2"].values[m], weights=w),
                                 f_any4=np.average(u["f_any4"].values[m], weights=w)))
        # ---- outcomes: do crowded lineups finish differently than equally popular ones? ----
        rk = en.groupby("key")["rank"].apply(list)
        top1 = max(1, int(np.ceil(0.01 * n)))
        ent = en[["key", "rank", "points"]].merge(u[["key", "pbin", "f_within2", "f_any4", "exact"]], on="key")
        for met in ("f_within2", "f_any4"):
            hi = ent.groupby("pbin")[met].transform(lambda s: s > s.median())
            for name, grp in (("high", ent[hi]), ("low", ent[~hi])):
                orow.append(dict(contest=label, metric=met, half=name, entries=len(grp),
                                 top1pct_rate=(grp["rank"] <= top1).mean(), mean_rank_pct=(grp["rank"] / n).mean()))
        frames[label] = u
        print(f"  {label}: {n} entries, {len(u)} distinct lineups", flush=True)
    return prow, orow, frames


def fm(d, **kw):
    return d.to_string(float_format=lambda x: f"{x:.3f}", **kw)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--random", type=int, default=3)
    ap.add_argument("--seed", type=int, default=11)
    ap.add_argument("--games", default="", help="week:GAME,week:GAME overrides --random")
    a = ap.parse_args()
    slates = [(int(x.split(":")[0]), x.split(":")[1]) for x in a.games.split(",") if x] or pick_slates(a.random, a.seed)
    out = ROOT / "docs" / "eda_outputs" / "showdown_field_study" / "funnel_index"
    out.mkdir(parents=True, exist_ok=True)
    P, O, F = [], [], {}
    for wk, gm in slates:
        print(f"week {wk} {gm}", flush=True)
        p, o, fr = analyse_game(wk, gm, out)
        P += p; O += o; F.update(fr)
    PL, OU = pd.DataFrame(P), pd.DataFrame(O)
    PL.to_csv(out / "player_funnel.csv", index=False)
    PL["sal_band"] = pd.cut(PL["salary"], SAL_BANDS, labels=SAL_LAB)
    md = [f"# Funnel index on {len(slates)} random slates: " + ", ".join(f"wk{w} {g}" for w, g in slates), "",
          "Residual = log1p(other entries within the similarity) minus same for equally popular lineups. >0 = crowded.",
          "exp(residual) is roughly the 'x times more neighbours than a typical equally popular lineup' multiple.", ""]
    # 1) by salary band
    big = PL[PL["own"] >= 3]
    for met in ("f_exact", "f_within2", "f_any4"):
        t = big.groupby(["slot", "sal_band"], observed=True)[met].agg(["size", "mean", "median"])
        md += [f"## {met} by salary band (players with >=3% ownership in that slot)", "```", fm(t), "```", ""]
    t = big.groupby(["slot", "sal_band"], observed=True)[["exact_ge1", "field_exact_ge1"]].mean()
    md += ["## Share of a player's entries that have at least one exact duplicate, by salary band (field_exact_ge1 = same contest, whole field)", "```", fm(t), "```", ""]
    t = big.groupby(["slot", "pos"], observed=True)["f_within2"].agg(["size", "mean"])
    md += ["## f_within2 by position", "```", fm(t), "```", ""]
    # 2) per-slate player tables, mid-size multi-entry contest
    for wk, gm in slates:
        sub = PL[(PL.week == wk) & (PL.game == gm) & (PL.own >= 3)]
        if sub.empty:
            continue
        agg = sub.groupby(["player", "slot"]).agg(contests=("contest", "size"), own=("own", "mean"), salary=("salary", "first"),
                                                 pos=("pos", "first"), exact_ge1=("exact_ge1", "mean"),
                                                 field_exact_ge1=("field_exact_ge1", "mean"), within2_per1k=("within2_per1k", "mean"),
                                                 f_within2=("f_within2", "mean"), f_any4=("f_any4", "mean")).reset_index()
        agg = agg[agg.contests >= 3].sort_values("f_within2", ascending=False)
        md += [f"## Week {wk} {gm}: players by funnel (f_within2), averaged over contests", "```",
               fm(agg.head(6).set_index("player")), "...", fm(agg.tail(3).set_index("player")), "```", ""]
        # packages for the most-funnelled cheap-ish flex player and the top flex by ownership, in the biggest labelled contest
        cl = [c for c in F if c.startswith(f"wk{wk:02d}_{gm}_")]
        if not cl:
            continue
        big_c = max(cl, key=lambda c: F[c]["w"].sum() if F[c]["w"].sum() <= 100000 else 0)
        u = F[big_c]
        flexs = agg[agg.slot == "FLEX"]
        cheap = flexs[flexs.salary <= 4500].head(1)["player"].tolist()
        topown = flexs.sort_values("own", ascending=False).head(1)["player"].tolist()
        for who in cheap + topown:
            pk, tot = package_report(u, who=who)
            md += [f"Packages with {who} in {big_c} ({int(tot)} entries hold him). share = of his entries; field = of ALL entries; lift = share/field:", "```"]
            md += [f"  share {s_:5.1%}  field {f_:5.1%}  lift {l_:5.1f}x  " + " + ".join(c) for s_, f_, l_, c in pk] + ["```", ""]
    # 3) outcome test
    if len(OU):
        piv = OU.pivot_table(index=["contest", "metric"], columns="half", values=["top1pct_rate", "mean_rank_pct"]).reset_index()
        piv.columns = ["_".join(c).strip("_") for c in piv.columns]
        piv["ratio_top1"] = piv["top1pct_rate_high"] / piv["top1pct_rate_low"].replace(0, np.nan)
        summ = piv.groupby("metric").agg(contests=("contest", "size"), median_ratio_top1=("ratio_top1", "median"),
                                         share_contests_high_better=("ratio_top1", lambda s: (s > 1).mean()),
                                         mean_rank_pct_high=("mean_rank_pct_high", "mean"), mean_rank_pct_low=("mean_rank_pct_low", "mean"))
        piv["slate"] = piv["contest"].str.extract(r"^(wk\d+_[A-Z]+_[A-Z]+)")[0]
        piv["lr"] = np.log(piv["top1pct_rate_high"].clip(lower=1e-4) / piv["top1pct_rate_low"].clip(lower=1e-4))
        by_slate = piv.groupby(["metric", "slate"]).agg(contests=("lr", "size"), mean_log_ratio=("lr", "mean"),
                                                         rank_pct_high=("mean_rank_pct_high", "mean"),
                                                         rank_pct_low=("mean_rank_pct_low", "mean")).reset_index()
        by_slate["crowded_better"] = by_slate["mean_log_ratio"] > 0
        sl_sum = by_slate.groupby("metric").agg(slates=("slate", "size"), share_slates_crowded_better=("crowded_better", "mean"),
                                                mean_log_ratio=("mean_log_ratio", "mean"), sd=("mean_log_ratio", "std"))
        sl_sum["se"] = sl_sum["sd"] / np.sqrt(sl_sum["slates"])
        md += ["## Per-slate summary of the outcome test", "```", fm(sl_sum), "```", ""]
        md += ["## Do crowded lineups finish differently than equally popular, less crowded ones?",
               "Within each popularity bin, entries are split at the median funnel residual; high = more crowded.",
               "ratio_top1 = top-1% rate of the crowded half / the less crowded half (1 = no difference).", "```", fm(summ), "```", "",
               "Per slate (the independent unit; contests of one game share one real result):", "```", fm(by_slate), "```", "",
               "Per contest:", "```", fm(piv.set_index(["contest", "metric"])[["top1pct_rate_high", "top1pct_rate_low", "ratio_top1"]]), "```"]
    (out / "report.md").write_text("\n".join(md), encoding="utf-8")
    print("\n".join(md))


if __name__ == "__main__":
    main()
