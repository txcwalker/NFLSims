"""Phase 3b-5: how accurate CAN a projection be, and how much of our miss is volume vs conversion?

Inputs : data/interim/showdown_field_study/player_eval_w1_7.parquet (graded player-games, weeks 1-7, real stat lines),
         data/interim/dfs_week_N_players.parquet (10k simulated iterations per game).
Outputs: docs/eda_outputs/showdown_field_study/phase3b_ceiling_tables.md (also printed).
Purpose: a noise-ceiling benchmark. If the sim were perfectly calibrated, its own mean projection would correlate with a simulated
         'actual' (one random iteration) at some level r_sim. That is the best accuracy any forecast of this kind can expect. Comparing
         the REAL correlation with r_sim per stat shows which parts of the sim are close to the ceiling (e.g. volume) and which are
         not (e.g. points), and so where measurable improvement is still available.
Measures (pooled over proj>=5 player-games, weeks 1-7):
  corr       - Pearson r between projected mean and outcome, per stat; real vs the sim's own draws (mean, sd over 200 draws)
  top-k hit  - of each week's top-k projected players at a position, share that finish in that week's actual top-k
  volume->pts- how tightly points follow volume: correlation of (actual opps - projected opps) with (actual pts - projected pts),
               real vs sim draws. The user's point: getting the volume right does not guarantee the points.
"""
import sys
from pathlib import Path
import numpy as np, pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE))
from phase1_field_analysis import OUT          # noqa: E402

CACHE = ROOT / "data" / "interim" / "showdown_field_study"
INTERIM = ROOT / "data" / "interim"
STATS = ["dk_score", "targets", "rAtt", "pAtt", "rec", "recYds", "rYds", "pYds"]
SCOPE = {"dk_score": ("QB", "RB", "WR", "TE"), "targets": ("RB", "WR", "TE"), "rAtt": ("RB",), "pAtt": ("QB",), "rec": ("RB", "WR", "TE"),
         "recYds": ("RB", "WR", "TE"), "rYds": ("RB",), "pYds": ("QB",)}
N_DRAWS = 200
md = []


def to_md(df):
    """Minimal DataFrame -> markdown."""
    df = df.reset_index()
    rows = ["| " + " | ".join(map(str, df.columns)) + " |", "|" + "---|" * len(df.columns)]
    rows += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in r) + " |" for r in df.itertuples(index=False)]
    return chr(10).join(rows)


def tbl(title, df, note=""):
    md.append(f"\n### {title}\n" + (f"_{note}_\n" if note else "") + "\n" + to_md(df.round(3)) + "\n"); print(md[-1], flush=True)


def load_arrays(d):
    """For each graded player-game: arrays of every stat over the 10k sim iterations. Returns meta frame + {stat: (n x 10000)}."""
    meta, arrs = [], {s: [] for s in STATS}
    for wk, g in d.groupby("week"):
        p = pd.read_parquet(INTERIM / f"dfs_week_{wk}_players.parquet", columns=["game_id", "Team", "Player", "Pos", "iteration"] + STATS)
        keys = g[["game_id", "Team", "Player", "Pos"]].drop_duplicates().reset_index(drop=True)
        p = p.merge(keys.assign(_i=np.arange(len(keys))), on=["game_id", "Team", "Player", "Pos"])
        for s in STATS:
            a = np.zeros((len(keys), 10000), np.float32); a[p._i.values, p.iteration.values] = p[s].values; arrs[s].append(a)
        meta.append(keys.assign(week=wk))
    return pd.concat(meta, ignore_index=True), {s: np.concatenate(v) for s, v in arrs.items()}


def main():
    d = pd.read_parquet(CACHE / "player_eval_w1_7.parquet"); d = d[d.dk_score_actual.notna() & (d.proj_dk >= 5)]
    meta, A = load_arrays(d)
    meta = meta.merge(d[["game_id", "Team", "Player", "Pos"] + [f"{s}_actual" for s in STATS]], on=["game_id", "Team", "Player", "Pos"], how="left")
    ok = meta.dk_score_actual.notna().values
    meta = meta[ok].reset_index(drop=True); A = {s: v[ok] for s, v in A.items()}
    mean = {s: v.mean(1) for s, v in A.items()}
    rng = np.random.default_rng(0); draws = rng.choice(10000, N_DRAWS, replace=False)
    rows = []
    for s in STATS:
        m = meta.Pos.isin(SCOPE[s]).values & (mean[s] > 0)
        real = np.corrcoef(mean[s][m], meta[f"{s}_actual"].values[m])[0, 1]
        sim = np.array([np.corrcoef(mean[s][m], A[s][m, i])[0, 1] for i in draws])
        mae_real = np.abs(mean[s][m] - meta[f"{s}_actual"].values[m]).mean(); mae_sim = np.mean([np.abs(mean[s][m] - A[s][m, i]).mean() for i in draws])
        rows.append(dict(stat=s, n=int(m.sum()), real_corr=real, sim_ceiling_corr=sim.mean(), sim_ceiling_sd=sim.std(), z_real_vs_ceiling=(real - sim.mean()) / sim.std(),
                         real_mae=mae_real, sim_expected_mae=mae_sim, mae_ratio=mae_real / mae_sim))
    tbl("1 - Projection accuracy vs the noise ceiling (corr of projected mean with the outcome, per stat)", pd.DataFrame(rows).set_index("stat"),
        "sim_ceiling_corr = what a perfectly calibrated sim scores against its own draws. z<-2 means reality is clearly less predictable "
        "than the sim thinks. mae_ratio>1 means larger real errors than the sim expects.")

    # top-k hit rate by position
    rows = []
    for pos, k in (("RB", 12), ("WR", 24), ("TE", 12), ("QB", 12)):
        for stat in ("dk_score", "targets" if pos != "QB" else "pAtt", "rAtt" if pos == "RB" else None):
            if stat is None or (pos == "TE" and stat == "rAtt"): continue
            hits, sims = [], []
            for wk, g in meta[meta.Pos == pos].groupby("week"):
                ix = g.index.values
                if len(ix) < k + 3: continue
                top = ix[np.argsort(-mean[stat][ix])[:k]]
                real_top = set(ix[np.argsort(-meta[f"{stat}_actual"].values[ix])[:k]])
                hits.append(len(real_top & set(top)) / k)
                for i in draws[:40]:
                    sims.append(len(set(ix[np.argsort(-A[stat][ix, i])[:k]]) & set(top)) / k)
            if hits: rows.append(dict(pos=pos, k=k, stat=stat, weeks=len(hits), real_hit_pct=100 * np.mean(hits), sim_ceiling_hit_pct=100 * np.mean(sims),
                                      random_hit_pct=100 * k / meta[meta.Pos == pos].groupby("week").size().mean()))
    tbl("2 - Top-k identification: of each week's top-k projected players, how many finish in the actual top-k?", pd.DataFrame(rows).set_index(["pos", "stat"]),
        "random_hit_pct = chance level for the player pool of that position. 'sim_ceiling' is the same test against the sim's own draws.")

    # volume -> points tightness
    rows = []
    for pos, vs in (("RB", ["rAtt", "targets"]), ("WR", ["targets"]), ("TE", ["targets"]), ("QB", ["pAtt", "rAtt"])):
        m = (meta.Pos == pos).values
        opp_mean = sum(mean[v][m] for v in vs); opp_act = sum(meta[f"{v}_actual"].values[m] for v in vs)
        real = np.corrcoef(opp_act - opp_mean, meta.dk_score_actual.values[m] - mean["dk_score"][m])[0, 1]
        real_r_opp = np.corrcoef(opp_mean, opp_act)[0, 1]
        sim_c, sim_o = [], []
        for i in draws:
            o = sum(A[v][m, i] for v in vs); sim_c.append(np.corrcoef(o - opp_mean, A["dk_score"][m, i] - mean["dk_score"][m])[0, 1]); sim_o.append(np.corrcoef(opp_mean, o)[0, 1])
        rows.append(dict(pos=pos, n=int(m.sum()), volume_proj_corr_real=real_r_opp, volume_proj_corr_ceiling=np.mean(sim_o),
                         volume_miss_vs_points_miss_real=real, same_in_sim=np.mean(sim_c), sim_sd=np.std(sim_c)))
    tbl("3 - Does hitting the volume deliver the points? (opportunities = RB: carries+targets, WR/TE: targets, QB: pass+rush att)", pd.DataFrame(rows).set_index("pos"),
        "volume_proj_corr: how well projected opportunities track actual ones (real vs ceiling). volume_miss_vs_points_miss: correlation of the "
        "volume surprise with the points surprise. Lower real than sim means points are decoupled from volume more than the sim thinks.")
    (OUT / "phase3b_ceiling_tables.md").write_text("# Showdown field study - Phase 3b noise ceiling\n" + "".join(md), encoding="utf-8")


if __name__ == "__main__":
    main()
