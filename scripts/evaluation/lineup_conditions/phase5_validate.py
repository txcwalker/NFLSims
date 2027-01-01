"""Phase 5 validation: do the lineup-level odds and the 'what it needs' rules hold up on real lineups from real contests?

Inputs : phase4_data (salaries + real points for finished Showdown slates), data/interim/showdown_field_study/entries.parquet
         (every entry of the largest contest per slate, weeks 1-8 only), the shipped shape pools (src/api/lineup_conditions).
Outputs: docs/eda_outputs/lineup_conditions/phase5_validation.md, data/interim/lineup_conditions/phase5/*.csv (gitignored).
Purpose: A) CALIBRATION. For ~6,000 real entries per slate, the engine's P(lineup reaches the top-1% line / top-0.1% line / busts)
            from independent draws, against whether the lineup REALLY reached 0.915 / 0.96 / 0.77 x the real hindsight optimum, and
            whether it really finished in the top 1% of its contest.
         B) RULES. For the 30 highest-predicted (top-5% line) + 30 random lineups per slate, build the 'ways to win / bust' rules and check them
            against reality: does a lineup whose real scores satisfy a rule win (bust) more often than one that does not?
Caveats: one real world per slate (outcomes clustered); projection = salary regression (not ETR); field = a 150-max cheap contest
         (any big contest works, the lineup pool is what it is); no QB-receiver correlation in the draws.
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase5_validate.py [n_draw] [workers]
"""
import re, sys, time
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE)); ROOT = HERE.parents[2]; sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc, lineup_needs as ln  # noqa: E402
from src.api.etr_projections import norm_name  # noqa: E402
from src.api.showdown_forced_solver import best_lineup  # noqa: E402
import phase4_data as P  # noqa: E402
from phase4_run import make_pool  # noqa: E402

OUT_DOC = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
OUT_DATA = ROOT / "data" / "interim" / "lineup_conditions" / "phase5"
N_LINEUPS, N_TOP, N_RAND = 6000, 30, 30


def find_contest(entries_counts: pd.Series, week: int, teams: set) -> str:
    """Largest contest of that week whose team pair matches (entries name them NN_A_B_...; LAR/LA already unified by the study)."""
    best = None
    for c, n in entries_counts.items():
        m = re.match(r"(\d\d)_([A-Z]+)_([A-Z]+)_", c)
        if m and int(m.group(1)) == week and {P.norm_team(m.group(2)), P.norm_team(m.group(3))} == teams:
            if best is None or n > entries_counts[best]:
                best = c
    return best


def lineup_matrix(rows: pd.DataFrame, name_idx: dict, n: int):
    """Entries -> (cpt[L], flex[L,5], weights[n, L]) for the lineups whose six names all resolve. Output also keeps the row positions."""
    keep, cpt, flex = [], [], []
    for pos, (c, fl) in enumerate(zip(rows.cpt.values, rows.flex.values)):
        ids = [name_idx.get(norm_name(c))] + [name_idx.get(norm_name(x)) for x in str(fl).split("|")]
        if None in ids or len(ids) != 6 or len(set(ids)) != 6:
            continue
        keep.append(pos); cpt.append(ids[0]); flex.append(ids[1:])
    return np.array(keep), np.array(cpt), np.array(flex)


def main():
    n_draw = int(sys.argv[1]) if len(sys.argv) > 1 else 6000
    workers = int(sys.argv[2]) if len(sys.argv) > 2 else 8
    OUT_DATA.mkdir(parents=True, exist_ok=True)
    slates = P.salary_projection(P.load_slates())
    en = pd.read_parquet(ROOT / "data/interim/showdown_field_study/entries.parquet", columns=["contest", "points", "cpt", "flex"])
    counts = en.contest.value_counts()
    marg = lc.Marginals(lc.load_pools())
    calib, rule_rows, notes = [], [], []
    t0 = time.time()
    for sl in slates:
        d = sl["df"]; teams = set(d.team)
        contest = find_contest(counts, sl["week"], teams)
        if contest is None:
            continue
        ent = en[en.contest == contest]
        line95 = float(np.quantile(ent.points.values, 0.95)); line99 = float(np.quantile(ent.points.values, 0.99)); line999 = float(np.quantile(ent.points.values, 0.999))
        samp = ent.sample(min(N_LINEUPS, len(ent)), random_state=7).reset_index(drop=True)
        name_idx = {norm_name(nm): i for i, nm in enumerate(d.name)}
        keep, cpt, flex = lineup_matrix(samp, name_idx, len(d))
        if len(keep) < 200:
            notes.append(f"{sl['week']} {sl['folder']}: only {len(keep)} lineups resolved, skipped"); continue
        samp = samp.iloc[keep].reset_index(drop=True)
        pool = make_pool(d)
        draws = lc.draw_slate(pool, marg, n_draw, seed=5)
        sal = d.salary.values.astype(float); tm = list(d.team); act = d.actual.values.astype(float)
        opt = ln.optimal_totals(sal, tm, draws, workers=workers)
        real_opt = best_lineup(sal, act, tm)[0]
        W = np.zeros((len(d), len(samp))); W[cpt, np.arange(len(samp))] = 1.5
        for k in range(5): W[flex[:, k], np.arange(len(samp))] += 1.0
        real_score = act @ W
        p = {k: np.zeros(len(samp)) for k in ("win", "top5", "top01", "bust")}
        for a in range(0, len(samp), 1500):
            S = draws @ W[:, a:a + 1500]; R = S / np.maximum(opt[:, None], 1e-9)
            p["win"][a:a + 1500] = (R >= ln.LINES["top1"]).mean(0); p["top5"][a:a + 1500] = (R >= ln.LINES["top5"]).mean(0); p["top01"][a:a + 1500] = (R >= ln.LINES["top01"]).mean(0)
            p["bust"][a:a + 1500] = (R < ln.LINES["cash"]).mean(0)
        rr = real_score / real_opt
        df = pd.DataFrame(dict(week=sl["week"], slate=sl["folder"], p_win=p["win"], p_top5=p["top5"], p_top01=p["top01"], p_bust=p["bust"],
                               y_win=(rr >= ln.LINES["top1"]).astype(int), y_top5=(rr >= ln.LINES["top5"]).astype(int), y_field5=(samp.points.values >= line95).astype(int), y_top01=(rr >= ln.LINES["top01"]).astype(int),
                               y_bust=(rr < ln.LINES["cash"]).astype(int), y_field1=(samp.points.values >= line99).astype(int),
                               y_field01=(samp.points.values >= line999).astype(int), real_ratio=rr, entry_points=samp.points.values, my_points=real_score))
        calib.append(df)
        # B) rules on the top-predicted + random lineups (unique lineups only)
        uniq = df.assign(k=[tuple(sorted(flex[i])) + (cpt[i],) for i in range(len(df))]).drop_duplicates("k").index.values
        top = uniq[np.argsort(-p["top5"][uniq])[:N_TOP]]
        rnd = np.random.default_rng(3).choice(uniq, size=min(N_RAND, len(uniq)), replace=False)
        for i in list(top) + list(rnd):
            need = ln.lineup_needs(draws, opt, int(cpt[i]), [int(x) for x in flex[i]])
            members = need["members"]
            for kind, key, y in (("win", "win_rules", df.y_top5[i]), ("bust", "bust_rules", df.y_bust[i])):
                rules = need[key]["rules"]
                sat = []
                for r in rules:
                    ok = all((act[c["idx"]] >= c["cut"]) if c["op"] == ">=" else (act[c["idx"]] <= c["cut"]) for c in r["conditions"])
                    sat.append(ok)
                rule_rows.append(dict(week=sl["week"], slate=sl["folder"], kind=kind, group="top" if i in top else "random", y=int(y),
                                      base=need["baseline"][kind], n_rules=len(rules), any_sat=int(any(sat)) if rules else -1,
                                      first_sat=int(sat[0]) if rules else -1, first_precision=rules[0]["precision"] if rules else np.nan,
                                      covered=need[key]["covered"], reliable=int(need["thin"]["reliable"])))
        print(f"{sl['week']:2d} {sl['folder']}: {len(samp)} lineups, {time.time()-t0:.0f}s", flush=True)
    c = pd.concat(calib, ignore_index=True); r = pd.DataFrame(rule_rows)
    c.to_csv(OUT_DATA / "calibration.csv", index=False); r.to_csv(OUT_DATA / "rules.csv", index=False)

    rep = ["# Phase 5 validation: lineup odds and 'what it needs' rules vs real contests\n",
           f"{c.groupby(['week','slate']).ngroups} slates (weeks 1-8 have entry-level data), {len(c):,} real entries sampled "
           f"(<= {N_LINEUPS} per slate, drawn at random from the contest's entries), {n_draw:,} independent draws per slate. "
           "Projection input = salary regression (not ETR). Lineup 'win' = real score >= 0.915 x the slate's real hindsight optimum "
           "(top-1% line, Phase 0); 'field top 1%' = really in the top 1% of that contest by points.\n"] + [f"- {n}" for n in notes]
    # A: calibration
    rep.append("\n## A. Calibration of the lineup-level odds\n")
    bins = [-0.0001, 0.001, 0.003, 0.01, 0.03, 0.08, 0.2, 1.0]
    for pcol, ys, title in (("p_top5", ["y_top5", "y_field5"], "reach the top-5% line (the rule target)"), ("p_win", ["y_win", "y_field1"], "reach the top-1% line"), ("p_top01", ["y_top01", "y_field01"], "reach the top-0.1% line"), ("p_bust", ["y_bust"], "miss the cash line")):
        b = pd.cut(c[pcol], bins if pcol != "p_bust" else [-0.0001, 0.2, 0.4, 0.6, 0.8, 0.95, 1.0])
        t = c.groupby(b, observed=True).agg(n=(pcol, "size"), predicted=(pcol, "mean"), **{y: (y, "mean") for y in ys})
        rep.append(f"### P({title})\n```\n{t.round(4).to_string()}\n```")
        rep.append(f"overall: predicted {c[pcol].mean():.4f}; realised " + ", ".join(f"{y} {c[y].mean():.4f}" for y in ys) + "\n")
    # rank ability
    from itertools import product
    def auc(score, y):
        o = pd.Series(score).rank().values; n1 = y.sum(); n0 = len(y) - n1
        return (o[y == 1].sum() - n1 * (n1 + 1) / 2) / (n1 * n0) if n1 and n0 else np.nan
    rep.append("## Ranking ability (AUC of the engine's probability for the real outcome)\n```\n" + "\n".join(
        f"{p_:8s} -> {y_:9s} AUC {auc(c[p_].values, c[y_].values):.3f}   (n positives {int(c[y_].sum())})"
        for p_, y_ in (("p_top5", "y_top5"), ("p_top5", "y_field5"), ("p_win", "y_win"), ("p_win", "y_field1"), ("p_top01", "y_top01"), ("p_top01", "y_field01"), ("p_bust", "y_bust"))) + "\n```")
    rep.append(f"Sanity: correlation between my recomputed lineup points and the contest's own points = {np.corrcoef(c.my_points, c.entry_points)[0,1]:.4f}\n")
    # per-slate spread
    s = c.groupby(["week", "slate"]).agg(pred_top5=("p_top5", "mean"), real_top5=("y_top5", "mean"), pred_win=("p_win", "mean"), real_win=("y_win", "mean"), pred_bust=("p_bust", "mean"), real_bust=("y_bust", "mean"))
    rep.append("### Per slate (mean over lineups)\n```\n" + s.round(4).to_string() + "\n```")
    # B: rules
    rep.append("\n## B. Do the rules hold on real lineups?\n")
    for kind in ("win", "bust"):
        x = r[(r.kind == kind) & (r.n_rules > 0)]
        if x.empty:
            rep.append(f"### {kind}: no lineup produced a rule\n"); continue
        rep.append(f"### {'STRONG-NIGHT (top-5% line)' if kind == 'win' else 'BUST'} rules ({len(x)} lineups with at least one rule of {int(((r.kind == kind)).sum())}; reliable-wins flag share {x.reliable.mean():.0%})")
        t = x.groupby("any_sat").agg(n=("y", "size"), realised=("y", "mean"), engine_base=("base", "mean"))
        rep.append("by whether ANY of the lineup's rules is satisfied by the real scores (1 = yes):\n```\n" + t.round(4).to_string() + "\n```")
        t = x.groupby("first_sat").agg(n=("y", "size"), realised=("y", "mean"), engine_base=("base", "mean"), engine_rule_precision=("first_precision", "mean"))
        rep.append("by whether the FIRST (strongest) rule is satisfied:\n```\n" + t.round(4).to_string() + "\n```")
        t = x.groupby(["group", "any_sat"]).agg(n=("y", "size"), realised=("y", "mean"))
        rep.append("split by lineup group (top = highest predicted P(win), random = random entries):\n```\n" + t.round(4).to_string() + "\n```")
    (OUT_DOC / "phase5_validation.md").write_text("\n".join(rep), encoding="utf-8")
    print("\n".join(rep))


if __name__ == "__main__":
    main()
