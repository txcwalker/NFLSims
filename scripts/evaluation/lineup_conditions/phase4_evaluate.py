"""Phase 4, step B: do the tipping curves agree with what really happened on finished Showdown slates?

Inputs : data/interim/lineup_conditions/phase4/*.json (curves from phase4_run.py), phase4_data.load_slates() (salaries + real points).
Outputs: docs/eda_outputs/lineup_conditions/phase4_calibration.md + data/interim/lineup_conditions/phase4/rows.csv (one row per
         player x slot x band: predicted probability, realised 0/1).
Purpose: for every player, slot (CPT / FLEX) and regret band, the engine says P(best lineup holding him in that slot is within the
         band's regret of the unforced optimum | his score = v). Given his REAL score v and everyone's real scores, the realised
         answer is exactly computable (forced solver on real points) -- so the curves can be scored like any probability forecast:
         calibration bins, Brier score and Brier skill vs a constant base rate, and a check of the 50% tipping points.
Caveats: the 21 slates are all that have standings AND salaries on disk; players within one slate share one real world, so
         outcomes are strongly clustered (effective n is far below the row count). Players absent from every standings file
         (2%) are excluded from the realised tables. Projection = salary regression (not ETR) -- a test of method, not of ETR.
Run    : venv\\Scripts\\python.exe scripts/evaluation/lineup_conditions/phase4_evaluate.py
"""
import json, sys
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
from src.api.showdown_forced_solver import best_lineup  # noqa: E402
import phase4_data as P  # noqa: E402

DIR = ROOT / "data" / "interim" / "lineup_conditions" / "phase4"
OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
CAPS = [c for _, c in lc.REGRET_BANDS]
NAMES = lc.BAND_NAMES


def realised_rows(sl, curves):
    """All (player, slot, band) forecasts for one slate with their realised outcome. Output: list of dicts."""
    d = sl["df"]; sal = d.salary.values.astype(float); act = d.actual.values.astype(float); teams = list(d.team)
    opt, opt_lu = best_lineup(sal, act, teams)
    grid = np.array(curves["grid"])
    cur = {(g["pos"], g["salary"]): g for g in curves["groups"]}
    rows = []
    for j in range(len(d)):
        if not d.listed[j]:
            continue
        g = cur[(d.pos[j], int(d.salary[j]))]
        for slot in ("cpt", "flex"):
            b, _ = best_lineup(sal, act, teams, force=(slot, j))
            if b is None:
                continue
            regret = 0.0 if opt <= 0 else max(0.0, (opt - b) / opt)
            arr = np.array(g[slot])
            for k, cap in enumerate(CAPS):
                rows.append(dict(week=sl["week"], slate=sl["folder"], name=d.name[j], pos=d.pos[j], salary=int(d.salary[j]), actual=act[j],
                                 slot=slot, band=NAMES[k], p=float(np.interp(act[j], grid, arr[:, k])), y=int(regret <= cap + 1e-9), regret=regret))
    return rows


def main():
    slates = P.salary_projection(P.load_slates())
    rows = []
    for sl in slates:
        f = DIR / f"w{sl['week']:02d}_{sl['folder']}.json"
        if f.exists():
            rows += realised_rows(sl, json.loads(f.read_text()))
    r = pd.DataFrame(rows); r.to_csv(DIR / "rows.csv", index=False)
    nsl = r.groupby(["week", "slate"]).ngroups
    rep = [f"# Phase 4: do the tipping curves match finished slates?\n",
           f"{nsl} Showdown slates, {r.groupby(['week','slate','name']).ngroups} listed player-slates. Each forecast = engine P(regret <= band | player's REAL score); "
           f"outcome = whether the best lineup holding him in that slot, on REAL points, really was within that regret of the real optimum.\n"
           "Projection input: leave-one-week-out salary regression (not ETR). Rows within a slate are strongly clustered; read the bins as indicative.\n"]
    # overall per slot x band
    rep.append("## Calibration by slot and band (all forecasts)\n")
    t = r.groupby(["slot", "band"], sort=False).agg(n=("y", "size"), predicted=("p", "mean"), realised=("y", "mean"))
    base = r.groupby(["slot", "band"], sort=False).y.mean()
    t["brier"] = r.assign(e=(r.p - r.y) ** 2).groupby(["slot", "band"], sort=False).e.mean()
    t["brier_base"] = [float(((r[(r.slot == s) & (r.band == b)].y - base[(s, b)]) ** 2).mean()) for s, b in t.index]
    t["skill"] = 1 - t.brier / t.brier_base
    rep.append("```\n" + t.round(3).to_string() + "\n```")
    # identical-group dedupe: players with the same (position, salary, real score) in one slate have identical forecasts AND outcomes
    # (e.g. twenty $200 scrubs who scored 0), so counting each of them is pseudo-replication. Count each such group once.
    u = r.drop_duplicates(["week", "slate", "slot", "band", "pos", "salary", "actual"])
    tu = u.groupby(["slot", "band"], sort=False).agg(n=("y", "size"), predicted=("p", "mean"), realised=("y", "mean"))
    rep.append(f"\n### Same table, identical (position, salary, score) groups counted once ({u.groupby(['week','slate','name']).ngroups} player-slates kept)\n```\n" + tu.round(3).to_string() + "\n```")
    # bins
    r["pbin"] = pd.cut(r.p, [-0.001, 0.05, 0.15, 0.35, 0.65, 0.85, 0.95, 1.0])
    for slot in ("cpt", "flex"):
        for band in ("optimal", "top 1% line", "cash line"):
            s = r[(r.slot == slot) & (r.band == band)]
            tb = s.groupby("pbin", observed=True).agg(n=("y", "size"), predicted=("p", "mean"), realised=("y", "mean"))
            rep.append(f"\n### {slot.upper()} / {band}: predicted vs realised by probability bin\n```\n{tb.round(3).to_string()}\n```")
    # by salary tier
    r["tier"] = pd.cut(r.salary, [0, 2000, 6000, 9000, 20000], labels=["<=2K", "2-6K", "6-9K", "9K+"])
    rep.append("\n## By salary tier (band = top 1% line)\n")
    for slot in ("cpt", "flex"):
        s = r[(r.slot == slot) & (r.band == "top 1% line")]
        tb = s.groupby("tier", observed=True).agg(n=("y", "size"), predicted=("p", "mean"), realised=("y", "mean"))
        rep.append(f"{slot.upper()}\n```\n{tb.round(3).to_string()}\n```")
    rep.append("\n## By position (band = top 1% line)\n")
    for slot in ("cpt", "flex"):
        s = r[(r.slot == slot) & (r.band == "top 1% line")]
        tb = s.groupby("pos", observed=True).agg(n=("y", "size"), predicted=("p", "mean"), realised=("y", "mean"))
        rep.append(f"{slot.upper()}\n```\n{tb.round(3).to_string()}\n```")
    # the real optimal lineup's pieces
    rep.append("\n## What the engine said about the REAL optimal lineup's players\n")
    opt_rows = r[(r.band == "optimal") & (r.y == 1)]
    for slot in ("cpt", "flex"):
        s = opt_rows[opt_rows.slot == slot]
        rep.append(f"- real optimal {slot.upper()}: n={len(s)}, mean engine P(optimal | his score) = {s.p.mean():.2f}, median {s.p.median():.2f}")
    # the 50% tipping point test
    rep.append("\n## 50% tipping points: share of players past the point who really were optimal / top-1%-line pieces\n")
    for slot in ("cpt", "flex"):
        for band in ("optimal", "top 1% line"):
            s = r[(r.slot == slot) & (r.band == band)]
            hi, lo = s[s.p >= 0.5], s[s.p < 0.5]
            rep.append(f"- {slot.upper()} {band}: engine p>=0.5: n={len(hi)}, realised {hi.y.mean():.2f} (predicted {hi.p.mean():.2f}); "
                       f"engine p<0.5: n={len(lo)}, realised {lo.y.mean():.2f} (predicted {lo.p.mean():.2f})")
    # per-slate clustering check: slate-level mean predicted vs realised
    s = r[(r.slot == "flex") & (r.band == "top 1% line")].groupby(["week", "slate"]).agg(predicted=("p", "mean"), realised=("y", "mean"))
    rep.append(f"\n## Slate-to-slate spread (FLEX, top 1% line): realised share varies {s.realised.min():.2f} to {s.realised.max():.2f} "
               f"across slates (predicted {s.predicted.min():.2f} to {s.predicted.max():.2f}); correlation {s.corr().iloc[0,1]:.2f}\n")
    (OUT / "phase4_calibration.md").write_text("\n".join(rep), encoding="utf-8")
    print("\n".join(rep))


if __name__ == "__main__":
    main()
