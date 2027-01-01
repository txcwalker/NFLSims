"""Phase 1 calibration: are the ETR-anchored distributions calibrated on real weeks 13-14 (main slate, QB/RB/WR/TE)?

Inputs : ETR main-slate files (Proj, Floor, Ceiling), real DK points from nflverse stats_player_week_2026.csv via
         lineup_conditions.dk_points_player, shape pools from src/nfl_sim/models/lineup_conditions_v_0_1_0.
Outputs: printed + docs/eda_outputs/lineup_conditions/phase1_calibrate.md
Purpose: the in-sample part is the ceiling (it is the anchor, so it matches by construction). The honest tests are:
         (1) PIT uniformity (where actual scores land in each player's modelled distribution),
         (2) P(<= ETR floor), which is NOT used in anchoring, (3) P(>= 10 / 15 / 20 / 25 / 30) vs observed frequencies,
         each for ANCHORED vs raw history shape (no ceiling anchor) to show whether anchoring helps.
Players: ETR proj >= 4 AND a real stat line that week (inactive players have no row, so they are not scored as zeros).
"""
import csv, sys
from pathlib import Path
import numpy as np, pandas as pd

ROOT = Path(__file__).resolve().parents[3]
sys.path.insert(0, str(ROOT))
from src.api import lineup_conditions as lc  # noqa: E402
from src.api.etr_projections import norm_name, norm_team  # noqa: E402

OUT = ROOT / "docs" / "eda_outputs" / "lineup_conditions"
H = ROOT / "data" / "interim" / "nflverse_history"


def etr(week):
    p = next((ROOT / "data" / "etr" / f"week {week}" / "main_slate").glob("*.csv"))
    out = []
    for r in csv.DictReader(open(p, encoding="utf-8-sig")):
        pos = (r.get("DK Pos") or "").upper()
        if pos in ("QB", "RB", "WR", "TE"):
            try: out.append(dict(week=week, key=norm_name(r["Player"]), pos=pos, proj=float(r["DK Proj"]), floor=float(r["DK Floor"]), ceil=float(r["DK Ceiling"])))
            except ValueError: pass
    return pd.DataFrame(out)


def pit(sample, x, rng):
    """Randomised PIT: fraction of the sample below x plus a uniform share of the ties (handles the mass at zero)."""
    lo = np.searchsorted(sample, x, "left") / len(sample); hi = np.searchsorted(sample, x, "right") / len(sample)
    return lo + rng.random() * (hi - lo)


def main():
    act = pd.read_csv(H / "stats_player_week_2026.csv", low_memory=False)
    act = act[(act.season_type == "REG") & act.position.isin(["QB", "RB", "WR", "TE"])].copy()
    act["dk"] = lc.dk_points_player(act); act["key"] = act.player_display_name.map(norm_name)
    act = act.groupby(["week", "key"], as_index=False).agg(dk=("dk", "sum"))
    d = pd.concat([etr(13), etr(14)]); d = d[d.proj >= 4].merge(act, on=["week", "key"], how="inner")
    pools = lc.load_pools(); rng = np.random.default_rng(5)
    MODES = {"raw": (0.0, "tail"), "power100": (1.0, "power"), "tail50": (0.5, "tail"), "tail100": (1.0, "tail")}
    Ms = {k: lc.Marginals(pools, strength=v[0], method=v[1]) for k, v in MODES.items()}
    res = {k: [] for k in MODES}
    thr = (10, 15, 20, 25, 30)
    for mode in res:
        pits, floors, tails = [], [], {t: [] for t in thr}
        for r in d.itertuples():
            s = Ms[mode].cdf_sample(r.pos, r.proj, r.ceil)
            pits.append(pit(s, r.dk, rng)); floors.append((s <= r.floor).mean())
            for t in thr: tails[t].append((s >= t).mean())
        d["pit_" + mode] = pits; res[mode] = (np.array(floors), {t: np.array(v) for t, v in tails.items()})
    rep = [f"# Phase 1 calibration: ETR-anchored vs raw-history distributions, weeks 13-14 main slate\n",
           f"{len(d)} players with ETR proj >= 4 and a real stat line (QB {int((d.pos=='QB').sum())}, RB {int((d.pos=='RB').sum())}, WR {int((d.pos=='WR').sum())}, TE {int((d.pos=='TE').sum())}).\n",
           f"Real mean / ETR mean = {d.dk.mean()/d.proj.mean():.3f}; share of actual >= ETR ceiling {100*(d.dk>=d.ceil).mean():.1f}%; share <= ETR floor {100*(d.dk<=d.floor).mean():.1f}%.\n"]
    for mode in MODES:
        pt = d["pit_" + mode].values; h = np.histogram(pt, bins=10, range=(0, 1))[0] / len(pt)
        ks = np.abs(np.sort(pt) - (np.arange(len(pt)) + 0.5) / len(pt)).max()
        fl, tl = res[mode]
        rep.append(f"## {mode}\n- PIT deciles (ideal 0.10 each): " + " ".join(f"{x:.2f}" for x in h) + f"   KS distance {ks:.3f}")
        rep.append(f"- P(<= ETR floor): model {100*fl.mean():.1f}% vs observed {100*(d.dk<=d.floor).mean():.1f}%")
        rep.append("- P(score >= t): model vs observed  " + ";  ".join(f"{t}: {100*tl[t].mean():.1f}% vs {100*(d.dk>=t).mean():.1f}%" for t in thr))
        for pos in ("QB", "RB", "WR", "TE"):
            m = (d.pos == pos).values
            rep.append(f"  - {pos} (n={m.sum()}): P(>=20) model {100*tl[20][m].mean():.1f}% vs {100*(d.dk[m]>=20).mean():.1f}%;  P(<=floor) model {100*fl[m].mean():.1f}% vs {100*(d.dk[m]<=d.floor[m]).mean():.1f}%;  PIT mean {d['pit_'+mode][m].mean():.2f}")
        rep.append("")
    d["cr"] = d.ceil / d.proj; d["ratio"] = d.dk / d.proj; d["tercile"] = pd.qcut(d.cr, 3, labels=["low ceil/proj", "mid", "high ceil/proj"])
    tt = d.groupby("tercile", observed=True).agg(n=("dk", "size"), cr=("cr", "mean"), sd_ratio=("ratio", "std"), mean_ratio=("ratio", "mean"), above_ceil=("dk", lambda x: np.nan))
    tt["above_ceil"] = d.groupby("tercile", observed=True).apply(lambda g: (g.dk >= g.ceil).mean())
    rep.append("## Does ETR's ceiling/proj ratio carry dispersion information? (terciles of ceiling/proj)\n```\n" + tt.round(3).to_string() + "\n```")
    (OUT / "phase1_calibrate.md").write_text("\n".join(x for x in rep if x != ""), encoding="utf-8"); print("\n".join(rep))


if __name__ == "__main__":
    main()
