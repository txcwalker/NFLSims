"""Sim sensitivity, PHASE 1: inventory of perturbable inputs + their real cross-team sigma.

Purpose
    First step of the "What the sims are thinking" project (tornado-chart sensitivity of the
    sim to its inputs). Lists every input we could nudge, how big a realistic 1-sigma nudge is,
    and whether the engine source reads the field at all. Runs NO simulations.

Inputs
    data/current_rosters/dfs/*_traits_2026.json   (team rosters, dict)  - QB/catcher/RB fields
    data/dna/trench_dna.json, trench_tiers_2026.json, coach_dna.json, team_to_coach_2026.json
    src/nfl_sim/**/*.py                            (text, for the "is it read?" scan + constants)
    Field lists + loaders are reused from sim_attribution.py so both tools stay in sync.

Outputs
    docs/eda_outputs/sim_sensitivity/phase1_inputs.csv      one row per perturbable field
    docs/eda_outputs/sim_sensitivity/phase1_constants.csv   one row per numeric engine constant
    docs/eda_outputs/sim_sensitivity/README.md              human-readable summary

Method
    sigma = standard deviation across the league's real 2026 values:
      QB            -> 32 starting QBs (unweighted)
      catchers/RBs  -> usage-weighted over players with real usage (same filters as the
                       attribution tool's league_neutrals)
      trench/tiers  -> 32 teams
      coach         -> the 32 teams' play-callers
    "reads" = count of quoted occurrences of the field name in engine source (excluding
    train_*.py). 0 hits => the field cannot affect the sim (perturbation would read zero).
    >0 hits is NECESSARY not sufficient (a field can be written but never consumed), so
    Phase 3's null/dead-field tests are what confirm it.

Usage: venv\\Scripts\\python.exe scripts/evaluation/sensitivity_inventory.py
"""
import glob
import os
import re
import sys

import numpy as np
import pandas as pd

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, os.path.dirname(__file__))
sys.path.insert(0, ROOT)

import sim_attribution as sa  # noqa: E402  (also chdir's to ROOT)

OUT_DIR = "docs/eda_outputs/sim_sensitivity"
COACH_FIELDS = ["proe", "deep_shot_rate", "air_yards_tendency", "screen_rate", "play_action_rate",
                "no_huddle_rate", "rpo_rate", "conservative_score_bias"]
# AGENTS.md §8 (audit S3-9): only proe and deep_shot_rate are consumed by the engine.
KNOWN_DEAD_COACH = set(COACH_FIELDS) - {"proe", "deep_shot_rate"}
# Constants worth tornado-ing: the hand-tuned calibration dials, not structural numbers.
DIALS = ["QB_CPOE_COMPLETION_GAIN", "PASS_DEF_COMPLETION_SCALE", "OPEN_FIELD_CALIBRATION_OFFSET",
         "SACK_PROB_CALIBRATION_MULT", "SEP_BONUS_SCALE", "TRENCH_TAIL_GAIN", "PROE_FADE_SLOPE",
         "PACE_NUDGE_SECONDS", "CLEAN_POCKET_THROWAWAY_RATE", "PRESSURE_THROWAWAY_DIVERT",
         "SKILL_SHRINK", "ADOT_ANCHOR_COMPRESS", "SACK_FUMBLE_RATE"]


def wstd(vals, weights=None):
    """(Weighted) standard deviation. Inputs: list[float], optional list[float] weights.
    Output: (mean, std, n) as floats/int; std is population std (we want spread of the league,
    not an estimate of an underlying parameter)."""
    v = np.asarray(vals, float)
    w = np.ones_like(v) if weights is None else np.asarray(weights, float)
    mu = np.average(v, weights=w)
    return float(mu), float(np.sqrt(np.average((v - mu) ** 2, weights=w))), len(v)


def engine_source():
    """Concatenate engine source (src/nfl_sim, minus training scripts) for the read scan.
    Output: dict[path -> text]."""
    out = {}
    for p in glob.glob("src/nfl_sim/**/*.py", recursive=True):
        if os.path.basename(p).startswith("train") or "/tests/" in p.replace("\\", "/"):
            continue
        out[p.replace("\\", "/")] = open(p, encoding="utf-8", errors="ignore").read()
    return out


def read_hits(field, src):
    """Count quoted occurrences of `field` in engine source. Output: (n_hits, [short file names])."""
    pat = re.compile(r"""['"]%s['"]""" % re.escape(field))
    files = {os.path.basename(p): len(pat.findall(t)) for p, t in src.items()}
    files = {k: v for k, v in files.items() if v}
    return sum(files.values()), sorted(files)


def build_inputs(L, src):
    """Build the per-field inventory table. Inputs: league data L (sim_attribution.load_league),
    engine source dict. Output: pd.DataFrame."""
    rows = []

    def add(family, unit, field, vals, weights=None, note="", labels=None):
        vals_w = [(v, (weights[i] if weights else 1.0)) for i, v in enumerate(vals) if v is not None]
        if len(vals_w) < 3:
            rows.append(dict(family=family, unit=unit, field=field, mean=None, sigma=None, n=len(vals_w), note=note))
            return
        mu, sd, n = wstd([v for v, _ in vals_w], [w for _, w in vals_w] if weights else None)
        # Robust sigma (1.4826*MAD): one tiny-sample outlier (e.g. a backup QB's CPOE) can inflate
        # plain std several-fold, and the shift size for Phase 2 should reflect a NORMAL spread.
        raw = np.array([v for v, _ in vals_w])
        rsd = float(1.4826 * np.median(np.abs(raw - np.median(raw))))
        out = ""
        if rsd > 0:
            z = np.abs(raw - np.median(raw)) / rsd
            if z.max() > 4:
                i = int(z.argmax())
                lab = labels[[k for k, v in enumerate(vals) if v is not None][i]] if labels else f"idx{i}"
                out = f"{lab}={raw[i]:.3g} ({z.max():.0f} robust-sd out)"
        rows.append(dict(family=family, unit=unit, field=field, mean=round(mu, 4), sigma=round(sd, 4),
                         robust_sigma=round(rsd, 4), n=n, outlier=out, note=note))

    teams, ros = L["teams"], L["rosters"]
    qbs = [ros[t][sa.starter_qb(ros[t], L["qb_dna"])] for t in teams]
    for f in sa.QB_FIELDS:
        add("player", "QB", f, [sa._num(q.get(f)) for q in qbs],
            labels=[f"{t}:{sa.starter_qb(ros[t], L['qb_dna'])}" for t in teams])

    for unit, pos, share, min_share, fields in (
            ("PASS_CATCHERS", {"WR", "TE"}, "target_share", 0.03, sa.CATCHER_FIELDS),
            ("RB", {"RB"}, "carry_share", 0.05, sa.RB_FIELDS)):
        pl = [p for t in teams for p in ros[t].values()
              if p.get("pos") in pos and p.get("status", "active") == "active" and (p.get(share) or 0) >= min_share]
        for f in fields:
            add("player", unit, f, [sa._num(p.get(f)) for p in pl], [p.get(share) for p in pl],
                note=f"usage-weighted by {share}")
        for f in (share,):
            add("player", unit, f, [sa._num(p.get(f)) for p in pl], None, note="usage share (volume, not efficiency)")

    tr = [L["trench"][str(sa.YEAR)][t] for t in teams]
    for unit, flds in sa.TRENCH_FIELDS.items():
        for f in flds:
            add("team", unit, f, [sa._num(r.get(f)) for r in tr])
    for unit, f in sa.TIER_FIELDS.items():
        add("team", unit + "_tier", f, [sa._num(L["tiers"].get(t, {}).get(f)) for t in teams])

    cn = [L["coach"].get(L["team_coaches"].get(t), {}) for t in teams]
    for f in COACH_FIELDS:
        add("team", "COACH", f, [sa._num(c.get(f)) for c in cn],
            note="KNOWN DEAD (audit S3-9)" if f in KNOWN_DEAD_COACH else "")

    df = pd.DataFrame(rows)
    hits = [read_hits(f, src) for f in df["field"]]
    df["engine_reads"] = [h[0] for h in hits]
    df["read_in"] = [", ".join(h[1]) for h in hits]
    df["status"] = np.where(df["note"].str.contains("DEAD"), "dead (documented)",
                            np.where(df["engine_reads"] == 0, "NOT READ (source scan)",
                                     np.where(df["sigma"].isna(), "no data", "candidate")))
    return df


def build_constants(src):
    """Scan game_engine.py for module-level numeric constants. Output: pd.DataFrame
    (name, value, is_dial). Value is the literal at the definition line."""
    txt = src["src/nfl_sim/game_engine.py"]
    rows = []
    for m in re.finditer(r"^([A-Z][A-Z0-9_]+)\s*=\s*(-?\d+(?:\.\d+)?)\b", txt, re.M):
        rows.append(dict(name=m.group(1), value=float(m.group(2)), is_dial=m.group(1) in DIALS))
    return pd.DataFrame(rows).drop_duplicates("name")


def md_table(df):
    """DataFrame -> GitHub markdown table (avoids a `tabulate` dependency). Output: str."""
    cols = list(df.columns)
    lines = ["| " + " | ".join(cols) + " |", "|" + "---|" * len(cols)]
    for _, r in df.iterrows():
        lines.append("| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |")
    return "\n".join(lines)


def main():
    """Entry point: build both tables, write CSVs + README summary."""
    os.makedirs(OUT_DIR, exist_ok=True)
    src = engine_source()
    L = sa.load_league()
    df, consts = build_inputs(L, src), build_constants(src)
    df.to_csv(f"{OUT_DIR}/phase1_inputs.csv", index=False)
    consts.to_csv(f"{OUT_DIR}/phase1_constants.csv", index=False)

    cand = df[df.status == "candidate"]
    md = ["# Sim sensitivity -- Phase 1 inventory", "",
          "Generated by `scripts/evaluation/sensitivity_inventory.py`. No simulations were run. "
          "sigma = league-wide standard deviation of the 2026 values (see script docstring).", "",
          f"- Perturbable fields: **{len(df)}** ({len(cand)} candidates, "
          f"{(df.status.str.startswith('dead')).sum()} documented dead, "
          f"{(df.status == 'NOT READ (source scan)').sum()} not found in engine source, "
          f"{(df.status == 'no data').sum()} no data).",
          f"- Engine constants found: **{len(consts)}**, of which **{int(consts.is_dial.sum())}** flagged as calibration dials.", "",
          "## Candidate fields", "", md_table(cand[["unit", "field", "mean", "sigma", "robust_sigma", "n", "engine_reads", "outlier"]]),
          "",
          "## Excluded", "", md_table(df[df.status != "candidate"][["unit", "field", "status", "note"]]), "",
          "## Calibration dials", "", md_table(consts[consts.is_dial][["name", "value"]]), ""]
    open(f"{OUT_DIR}/README.md", "w", encoding="utf-8").write("\n".join(md))
    print("\n".join(md))


if __name__ == "__main__":
    main()
