"""Phase 4/5 data: finished Showdown slates with salaries and REAL scores for every player (kickers and defenses included).

Inputs : data/dfs_ownership/2026/week_NN/showdown_*/salaries_prelock.csv (DK showdown salaries at lock) and the contest standings
         CSVs in the same folder (their Player / Roster Position / FPTS block lists every drafted player's real points).
Outputs: load_slates() -> list of dicts {week, folder, df[name, team, pos, salary, actual, key, proj]};
         salary_projection() fills `proj` with a leave-one-week-out salary kernel regression (a deliberately crude projection:
         Cam's hypothesis is that projections barely matter, so validate against the weakest sensible one).
Purpose: shared by phase4_validate.py (do the tipping curves calibrate?) and phase5_validate.py (do lineup conditions calibrate?).
Rules  : standings CSVs are frozen at download time (some mid-slate), so each player takes his score from the NEWEST file that
         lists him. A slate needs >= 12 priced players and both teams. A priced player missing from every standings file scored
         nothing anyone drafted: his actual is 0.0 and `listed` is False.
"""
import glob
import re
from pathlib import Path
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[3]
import sys
sys.path.insert(0, str(ROOT))
from src.api.etr_projections import norm_name, norm_team  # noqa: E402

BASE = ROOT / "data" / "dfs_ownership" / "2026"
NICK_TO_TEAM = {"49ers": "SF", "Bears": "CHI", "Bengals": "CIN", "Bills": "BUF", "Broncos": "DEN", "Browns": "CLE", "Buccaneers": "TB",
                "Cardinals": "ARI", "Chargers": "LAC", "Chiefs": "KC", "Colts": "IND", "Commanders": "WAS", "Cowboys": "DAL",
                "Dolphins": "MIA", "Eagles": "PHI", "Falcons": "ATL", "Giants": "NYG", "Jaguars": "JAX", "Jets": "NYJ", "Lions": "DET",
                "Packers": "GB", "Panthers": "CAR", "Patriots": "NE", "Raiders": "LV", "Rams": "LA", "Ravens": "BAL", "Saints": "NO",
                "Seahawks": "SEA", "Steelers": "PIT", "Texans": "HOU", "Titans": "TEN", "Vikings": "MIN"}


def standings_scores(folder: Path) -> dict:
    """{normalised name: real points} from every standings CSV in a slate folder (newest file wins per player)."""
    files = [f for f in folder.glob("*.csv") if f.name != "salaries_prelock.csv"]
    out, seen_mtime = {}, {}
    for f in sorted(files, key=lambda p: p.stat().st_mtime):
        try:
            d = pd.read_csv(f, encoding="utf-8-sig", low_memory=False).dropna(subset=["Player"])[["Player", "Roster Position", "FPTS"]]
        except (ValueError, OSError):
            continue
        for p, slot, fp in zip(d["Player"], d["Roster Position"], d["FPTS"]):
            v = float(fp) / (1.5 if str(slot).upper() == "CPT" else 1.0)
            out[str(p).strip()] = v                                     # newest file overwrites older ones
    return out


def load_slates(weeks=range(1, 15)):
    """All usable Showdown slates. Output: list of dicts (see module docstring)."""
    slates = []
    for w in weeks:
        for sal_path in sorted(glob.glob(str(BASE / f"week_{w:02d}" / "showdown_*" / "salaries_prelock.csv"))):
            folder = Path(sal_path).parent
            sal = pd.read_csv(sal_path)
            sal = sal[sal.salary > 0].copy()
            scores = standings_scores(folder)
            if not scores or len(sal) < 12 or sal.team.map(norm_team).nunique() != 2:
                continue
            sal["team"] = sal.team.map(norm_team)
            by_norm = {norm_name(k): v for k, v in scores.items()}
            nick = {norm_name(k): v for k, v in scores.items() if k.strip() in NICK_TO_TEAM}
            act, listed = [], []
            for r in sal.itertuples():
                key = norm_name(r.name)
                v = by_norm.get(key)
                if v is None and r.pos == "DST":                         # salaries and standings may name a defence differently
                    nm = next((n for n, t in NICK_TO_TEAM.items() if t == r.team), None)
                    v = scores.get(nm) if nm else None
                act.append(0.0 if v is None else v); listed.append(v is not None)
            sal["actual"] = act; sal["listed"] = listed
            sal["key"] = sal.name.map(norm_name) + "|" + sal.team
            slates.append(dict(week=w, folder=folder.name, df=sal.reset_index(drop=True)[["name", "team", "pos", "salary", "actual", "listed", "key"]]))
    return slates


def salary_projection(slates, bandwidth=0.18, min_proj=0.3):
    """Fill df['proj'] with a leave-one-WEEK-out Gaussian kernel regression of real points on log salary, per position.
    Inputs: slates from load_slates(). Output: the same list with a `proj` column (mean DK points a player at this position and
    salary scores, estimated from OTHER weeks only, so no slate predicts itself)."""
    allp = pd.concat([s["df"].assign(week=s["week"]) for s in slates], ignore_index=True)
    allp["ls"] = np.log(allp.salary)
    for s in slates:
        d = s["df"]; others = allp[allp.week != s["week"]]
        proj = []
        for r in d.itertuples():
            o = others[others.pos == r.pos]
            w = np.exp(-0.5 * ((o.ls.values - np.log(r.salary)) / bandwidth) ** 2)
            proj.append(max(min_proj, float((w * o.actual.values).sum() / w.sum())) if w.sum() > 1e-9 else 5.0)
        d["proj"] = proj
    return slates


if __name__ == "__main__":
    sl = salary_projection(load_slates())
    print(len(sl), "slates;", sum(len(s["df"]) for s in sl), "player-slates;",
          "unlisted share", round(float(np.mean(np.concatenate([~s["df"].listed.values for s in sl]))), 3))
    d = sl[10]["df"]; print(sl[10]["week"], sl[10]["folder"]); print(d.assign(proj=d.proj.round(1)).head(12).to_string())
