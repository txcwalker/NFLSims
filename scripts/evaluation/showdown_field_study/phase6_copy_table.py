"""Phase 6a: build the lineup-level training table for the showdown COPY-COUNT model (read-only analysis).

Inputs : data/dfs_ownership/2026/week_NN/showdown_<GAME>/*.csv  (DK standings: every entry's lineup + the right-hand
         CPT/FLEX %Drafted block), payouts.json (field size, fee, per-user cap), salaries_prelock.csv (salary/pos/team;
         only some folders have one, so positions/teams fall back to a name->(pos, team) map pooled over all folders).
Outputs: data/interim/showdown_field_study/copy_table.parquet  (gitignored cache), one row per DISTINCT lineup per
         contest: w = entries holding it (K), others = w - 1, ownership/position/stack/salary features, contest context.
Purpose: the model in phase6_copy_model.py predicts `others` (how many OTHER entries hold exactly this lineup) from what
         we know before lock. Entry weighting (weight = w) is deliberate: for a Poisson field, the number of OTHER
         copies seen by a randomly chosen entry is Poisson with the same mean as the lineup's expected copies, so an
         entry-weighted fit estimates the expected copies of a lineup we are about to enter (an unweighted fit over
         distinct lineups would be zero-truncated and too low).
Notes  : ownership here is the REALISED %Drafted from the standings file (a production flag uses projected ownership;
         phase6_copy_model.py tests how much projection error hurts). Lineup features that need a player's
         position/team use `pos`/`team` from the salary files; players found in no salary file get 'UNK'.
Usage  : python scripts/evaluation/showdown_field_study/phase6_copy_table.py
"""
import hashlib
import sys
from pathlib import Path

import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from phase4_dupe_measurement import find_payouts, pick_payout, nname, fix_stem  # noqa: E402
from load_showdown_contests import load_contest, canon_game, BASE, CACHE  # noqa: E402

MIN_N = 300                 # skip tiny contests: copy counts there are mostly 0 and say little
FLOOR = 5e-4                # ownership floor (fraction) so log() is finite for unlisted players
OUT = CACHE / "copy_table.parquet"
CAPSALARY = 50000


def global_player_map():
    """name(normalized) -> {game: (pos, team, salary)} pooled over every salary file, plus a fallback pos-by-name.

    Inputs: all salaries_prelock.csv. Output: (per_game dict, pos_by_name dict). Purpose: positions/teams for folders
    that have no salary file of their own (position never changes; team is only used when it is one of the game's teams)."""
    per_game, pos_by_name, teams_by_name = {}, {}, {}
    for f in sorted(BASE.glob("2026/week_*/showdown_*/salaries_prelock.csv")):
        d = pd.read_csv(f)
        key = f.parent.name[9:]
        for r in d.itertuples():
            per_game.setdefault((f.parent.parent.name, key), {})[nname(r.name)] = (r.pos, r.team, r.salary)
            pos_by_name[nname(r.name)] = r.pos
            teams_by_name.setdefault(nname(r.name), set()).add(r.team)
    return per_game, pos_by_name, teams_by_name


def lineup_features(cpt, flex, own_c, own_f, info, game_teams):
    """Features of one lineup. Inputs: captain, 5 flex names, ownership dicts (fractions), per-player (pos, team, salary)
    lookup, the game's two team codes. Output: dict of numeric features (no leakage of the copy count itself)."""
    lc = np.log(max(own_c.get(cpt, 0.0), FLOOR))
    lf = [np.log(max(own_f.get(p, 0.0), FLOOR)) for p in flex]
    fo = [own_f.get(p, 0.0) for p in flex]
    f = dict(log_cpt_own=lc, sum_log_flex_own=float(sum(lf)), sum_log_own=lc + float(sum(lf)),
             min_log_flex=min(lf), max_log_flex=max(lf),
             n_flex_lt2=sum(o < 0.02 for o in fo), n_flex_lt5=sum(o < 0.05 for o in fo),
             n_flex_gt20=sum(o > 0.20 for o in fo), n_flex_gt35=sum(o > 0.35 for o in fo))
    nm = lambda p: nname(p)
    meta = [info.get(nm(p), ("UNK", "UNK", np.nan)) for p in (cpt,) + tuple(flex)]
    cp, ct, cs = meta[0]
    fl = meta[1:]
    f["cpt_pos"] = cp
    for pos in ("QB", "RB", "WR", "TE", "DST", "K"):
        f[f"n_{pos}"] = sum(m[0] == pos for m in fl)
    known = ct in game_teams
    f["pos_known"] = int(cp != "UNK" and all(m[0] != "UNK" for m in fl))
    if known:
        same = [m for m in fl if m[1] == ct]
        f["n_same_team"] = len(same)
        f["n_opp_team"] = sum(m[1] != ct and m[1] in game_teams for m in fl)
        f["split_max"] = max(len(same) + 1, 6 - len(same))        # size of the biggest team group (6 = one-team)
        qb_same = any(m[0] == "QB" for m in same)
        pc_same = sum(m[0] in ("WR", "TE") for m in same)
        f["cpt_qb_flex_pc"] = int(cp == "QB" and pc_same > 0)             # QB captain + his pass catcher(s)
        f["cpt_pc_flex_qb"] = int(cp in ("WR", "TE") and qb_same)         # pass-catcher captain + his QB
        f["cpt_rb_flex_dst"] = int(cp == "RB" and any(m[0] == "DST" for m in same))   # RB + own defence (game-script)
        f["cpt_dst_flex_rb"] = int(cp == "DST" and any(m[0] == "RB" for m in same))
        opp_dst = any(m[0] == "DST" and m[1] != ct for m in fl)
        f["dst_vs_cpt_offence"] = int(opp_dst and cp in ("QB", "RB", "WR", "TE"))     # opposing defence with our offence
        f["bringback"] = int(f["n_opp_team"] > 0 and (cp == "QB" or qb_same))
        f["team_known"] = 1
    else:
        for k in ("n_same_team", "n_opp_team", "split_max", "cpt_qb_flex_pc", "cpt_pc_flex_qb", "cpt_rb_flex_dst",
                  "cpt_dst_flex_rb", "dst_vs_cpt_offence", "bringback"):
            f[k] = np.nan
        f["team_known"] = 0
    sal = [m[2] for m in fl]
    if not np.isnan(cs) and not any(np.isnan(s) for s in sal):
        used = 1.5 * cs + float(sum(sal))
        f.update(salary_known=1, cpt_salary=1.5 * cs, left=CAPSALARY - used, flex_cheap=sum(s <= 3600 for s in sal),
                 flex_min_sal=min(sal), flex_max_sal=max(sal))
    else:
        f.update(salary_known=0, cpt_salary=np.nan, left=np.nan, flex_cheap=np.nan, flex_min_sal=np.nan, flex_max_sal=np.nan)
    return f


def build_contest(en, pl, rec, label, week, game, info, game_teams):
    """One contest -> DataFrame of distinct lineups with features. Inputs: entries/player block from load_contest, the
    payout record (cap, fee, field size), game metadata. Output: rows carrying w, others and every feature."""
    en = en.copy()
    en["cpt"] = en["cpt"].str.strip()
    en["flex"] = en["flex"].map(lambda t: tuple(sorted(x.strip() for x in t)))
    en["key"] = en["cpt"] + "|" + en["flex"].map("|".join)
    pl = pl.assign(player=pl["player"].str.strip())
    own_c = {r.player: r.pct_drafted / 100 for r in pl[pl.slot == "CPT"].itertuples()}
    own_f = {r.player: r.pct_drafted / 100 for r in pl[pl.slot == "FLEX"].itertuples()}
    u = en.groupby("key").agg(w=("rank", "size"), cpt=("cpt", "first"), flex=("flex", "first"),
                              best_rank=("rank", "min"), points=("points", "first")).reset_index()
    rows = [lineup_features(c, f, own_c, own_f, info, game_teams) for c, f in zip(u["cpt"], u["flex"])]
    X = pd.DataFrame(rows)
    out = pd.concat([u[["key", "w", "best_rank", "points"]].reset_index(drop=True), X], axis=1)
    out["others"] = out["w"] - 1
    # raw ownership of the six slots (captain at CPT %, flex at FLEX %) so the model script can re-derive the ownership
    # features from NOISY ownership (projection-error test); names come from `key` (cpt|f1|..|f5)
    out["o0"] = [own_c.get(c, 0.0) for c in u["cpt"]]
    for i in range(5):
        out[f"o{i + 1}"] = [own_f.get(f[i], 0.0) for f in u["flex"]]
    out["contest"] = label
    out["week"] = week
    out["game"] = game
    out["n_entries"] = len(en)
    out["cap"] = rec["max_entries_per_user"]
    out["fee"] = rec["entry_fee"]
    return out


def main():
    CACHE.mkdir(parents=True, exist_ok=True)
    per_game, pos_by_name, teams_by_name = global_player_map()
    frames, skipped = [], []
    for folder in sorted(BASE.glob("2026/week_*/showdown_*")):
        week = int(folder.parent.name[5:])
        game = folder.name[9:]
        pay = find_payouts(folder)
        if pay is None:
            continue
        game_teams = set(canon_game(game).split("_"))
        info = dict(per_game.get((folder.parent.name, game), {}))
        if not info:                         # no salary file here: positions by name, teams unknown for this game
            sib = [v for (wk, g), v in per_game.items() if wk == folder.parent.name and canon_game(g) == canon_game(game)]
            info = dict(sib[0]) if sib else {}
        # players with no row for THIS game: use any other folder's position, team left unknown
        class _Info(dict):
            """Per-game lookup; names absent from this game's salary file fall back to the pooled position and to a
            team only when the player has appeared on exactly one of this game's two teams."""
            def get(self, k, d=None):
                if k in self:
                    return self[k]
                if k in pos_by_name:
                    tm = [t for t in teams_by_name.get(k, ()) if t in game_teams]
                    return (pos_by_name[k], tm[0] if len(tm) == 1 else "UNK", np.nan)
                return d
        info = _Info(info)
        seen = set()
        for p in sorted(folder.glob("*.csv")):
            if "salaries" in p.name:
                continue
            h = hashlib.md5(p.read_bytes()).hexdigest()
            if h in seen:
                continue
            seen.add(h)
            en, pl = load_contest(p)
            if len(en) < MIN_N:
                continue
            rec = pick_payout(p.stem.replace(" ", ""), len(en), pay)
            if rec is None:
                skipped.append(p.name)
                continue
            multi = sum(fix_stem(q["stem"]) == fix_stem(rec["stem"]) for q in pay) > 1
            label = f"wk{week:02d}_{game}_{rec['stem']}" + (f"_{int(rec['prize_pool'] // 1000)}K" if multi else "")
            frames.append(build_contest(en, pl, rec, label, week, game, info, game_teams))
            print(f"  {label}: {len(en)} entries, {len(frames[-1])} lineups", flush=True)
    df = pd.concat(frames, ignore_index=True)
    df.to_parquet(OUT)
    print(f"\nwrote {OUT}: {len(df):,} distinct lineups, {int(df['w'].sum()):,} entries, {df['contest'].nunique()} contests")
    print("skipped (no payout record):", skipped)
    print("share of entries with positions known:", round(np.average(df['pos_known'], weights=df['w']), 3),
          "| teams known:", round(np.average(df['team_known'], weights=df['w']), 3),
          "| salary known:", round(np.average(df['salary_known'], weights=df['w']), 3))


if __name__ == "__main__":
    main()
