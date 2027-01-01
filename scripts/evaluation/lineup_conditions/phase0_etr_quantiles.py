"""Phase 0, step A: what quantile of real outcomes are ETR's DK Floor and DK Ceiling?

Inputs : data/etr/week N/main_slate/*.csv (Proj, Floor, Ceiling per player);
         data/dfs_ownership/2026/week_NN/main_slate/firstdown_1_20max.csv (right-hand Player/FPTS block =
         real DK points for every player any entry used).  [v2: actuals now from data/eval/2026/player_actuals_week.parquet,
         because week 14 main-slate standings are not downloaded; DK score uses the sim formula, fumbles -1 each]
Outputs: printed tables + docs/eda_outputs/lineup_conditions/phase0_etr_quantiles.md
Purpose: the tipping-point plan anchors each player's distribution to ETR's mean and ceiling, so we need to
         know how far into the real tail a "ceiling" sits and whether the mean is unbiased.
Tricky : players not in the standings block (0% drafted) are unmatched, and a player who was inactive can show 0
         (kept, reported separately); DST/K skipped (naming differs).
"""
import csv, sys
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api.etr_projections import norm_name, norm_team  # noqa: E402

OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"


def load_etr(week):
    """Returns DataFrame name,pos,team,proj,floor,ceil for a week's ETR main-slate file."""
    p = next((ROOT / "data" / "etr" / f"week {week}" / "main_slate").glob("*.csv"))
    rows = []
    for r in csv.DictReader(open(p, encoding="utf-8-sig")):
        pos = (r.get("DK Pos") or r.get("Pos") or "").upper()
        if pos not in ("QB", "RB", "WR", "TE"):
            continue
        try:
            rows.append(dict(name=norm_name(r["Player"]), pos=pos, team=norm_team(r["Team"]),
                             proj=float(r["DK Proj"]), floor=float(r["DK Floor"]), ceil=float(r["DK Ceiling"])))
        except (ValueError, KeyError):
            pass
    return pd.DataFrame(rows)


def load_actuals(week):
    """Returns {norm_name: dk_score} for players with a real stat line that week (nflverse player-game file;
    inactive players have no row, so they are UNMATCHED rather than zeros)."""
    d = pd.read_parquet(ROOT / "data" / "eval" / "2026" / "player_actuals_week.parquet")
    d = d[d.week == week]
    return {norm_name(n): float(v) for n, v in zip(d.player_name, d.dk_score)}


def main():
    frames = []
    for wk in (13, 14):
        e = load_etr(wk); a = load_actuals(wk)
        e["actual"] = e["name"].map(a); e["week"] = wk
        frames.append(e)
    d = pd.concat(frames)
    tot = len(d); d = d[d.proj >= 4].copy()
    matched = d.dropna(subset=["actual"]).copy()
    lines = [f"# Phase 0A: ETR floor/ceiling quantiles (weeks 13-14 main slate)\n",
             f"ETR rows proj>=4: {len(d)}; matched to a real score: {len(matched)} ({100*len(matched)/len(d):.0f}%).\n"]
    matched["zero"] = matched.actual <= 0.0
    matched["above_ceil"] = matched.actual >= matched.ceil
    matched["below_floor"] = matched.actual <= matched.floor
    matched["ratio"] = matched.actual / matched.proj
    matched["bucket"] = pd.cut(matched.proj, [4, 8, 12, 16, 20, 40])
    for name, g in [("ALL", matched)] + [(p, matched[matched.pos == p]) for p in ("QB", "RB", "WR", "TE")]:
        lines.append(f"\n## {name}  (n={len(g)}, scored exactly 0: {100*g.zero.mean():.1f}%)")
        lines.append(f"- mean actual / mean ETR proj: {g.actual.mean()/g.proj.mean():.3f}")
        lines.append(f"- share at/above ETR ceiling: {100*g.above_ceil.mean():.1f}%   share at/below floor: {100*g.below_floor.mean():.1f}%")
        lines.append(f"- ceiling / proj ratio median {np.median(g.ceil/g.proj):.2f};  floor / proj median {np.median(g.floor/g.proj):.2f}")
        b = g.groupby("bucket", observed=True).agg(n=("actual", "size"), act_over_proj=("ratio", "mean"),
                                                   above_ceil=("above_ceil", "mean"), below_floor=("below_floor", "mean"))
        lines.append("```\n" + b.round(3).to_string() + "\n```")
    # without zeros (inactive / DNP) the floor share is cleaner
    nz = matched[~matched.zero]
    lines.append(f"\n## Excluding exact-zero scores (n={len(nz)})\n- above ceiling {100*nz.above_ceil.mean():.1f}%, below floor {100*nz.below_floor.mean():.1f}%, actual/proj {nz.actual.mean()/nz.proj.mean():.3f}")
    OUT.mkdir(parents=True, exist_ok=True)
    (OUT / "phase0_etr_quantiles.md").write_text("\n".join(lines), encoding="utf-8")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
