"""Loader for DK showdown contest standings CSVs (data/dfs_ownership/<year>/week_NN/showdown_*/).

Inputs : standings CSVs (Rank, EntryId, EntryName, Points, Lineup, + right-hand Player/%Drafted/FPTS block),
         payouts.json (tiers per contest stem), manifest.json (vegas), salaries_prelock.csv.
Outputs: load_all() -> (entries_df, players_df, contests_df), cached to data/interim/showdown_field_study/*.parquet.
Purpose: one clean long table (one row per entry) so every study question is a groupby.
Tricky: Lineup is one string 'CPT a b FLEX c d ...'; the player block is shorter than the entry block and
        sits in the same rows, so it is split off by non-null Player.
"""
import json, re, hashlib
from pathlib import Path
import pandas as pd

ROOT = Path(__file__).resolve().parents[3]
BASE = ROOT / "data" / "dfs_ownership"
CACHE = ROOT / "data" / "interim" / "showdown_field_study"
STEM_RE = re.compile(r"^(?P<name>.+?)[_ ]*(?P<fee>[\d.]+)_(?P<max>\d+)max$")


def canon_game(game):
    """Folder names say LAR; every data source in this repo (sim, rosters, salaries) says LA."""
    return "_".join("LA" if t == "LAR" else t for t in game.split("_"))


def parse_lineup(s):
    """'CPT A B FLEX C D ...' -> (cpt, tuple(sorted flex))."""
    m = re.match(r"CPT (.+?) FLEX (.+)$", s.strip())
    cpt = m.group(1)
    flex = tuple(sorted(x.strip() for x in re.split(r" FLEX ", m.group(2))))
    return cpt, flex


def norm_stem(stem):
    """Normalise file-stem typos ('widlcat', 'bubble_screen') to a stable contest family key."""
    s = stem.replace("_", "").replace(" ", "").replace("-", "")
    return s


def load_contest(path):
    df = pd.read_csv(path, encoding="utf-8-sig", low_memory=False)
    pl = df[["Player", "Roster Position", "%Drafted", "FPTS"]].dropna(subset=["Player"]).copy()
    pl.columns = ["player", "slot", "pct_drafted", "fpts"]
    pl["pct_drafted"] = pl["pct_drafted"].astype(str).str.rstrip("%").astype(float)
    en = df[["Rank", "EntryId", "EntryName", "Points", "Lineup"]].dropna(subset=["EntryId"]).copy()
    en.columns = ["rank", "entry_id", "entry_name", "points", "lineup"]
    en["user"] = en["entry_name"].str.replace(r"\s*\(\d+/\d+\)\s*$", "", regex=True)
    bad = en["lineup"].isna() | en["points"].isna()      # unset / late-swap blanks have no lineup
    if bad.any(): print(f"  {path.name}: dropped {int(bad.sum())} entries with no lineup")
    en = en[~bad].copy()
    en["rank"] = en["rank"].astype(int)
    pc = en["lineup"].map(parse_lineup)
    en["cpt"] = pc.map(lambda t: t[0]); en["flex"] = pc.map(lambda t: t[1])
    en["key"] = en["cpt"] + "|" + en["flex"].map("|".join)          # captain-sensitive lineup identity
    return en, pl


def load_all(rebuild=False):
    CACHE.mkdir(parents=True, exist_ok=True)
    fe, fp, fc = CACHE / "entries.parquet", CACHE / "players.parquet", CACHE / "contests.parquet"
    if not rebuild and fe.exists():
        return pd.read_parquet(fe), pd.read_parquet(fp), pd.read_parquet(fc)
    E, P, C = [], [], []
    for wk in sorted(BASE.glob("2026/week_*")):
        for sd in sorted(wk.glob("showdown_*")):
            csvs = [p for p in sd.glob("*.csv") if "salaries" not in p.name]
            if not csvs: continue
            pay = {}
            if (sd / "payouts.json").exists():
                for c in json.load(open(sd / "payouts.json"))["contests"]: pay[norm_stem(c["stem"])] = c
            man = json.load(open(sd / "manifest.json")) if (sd / "manifest.json").exists() else {}
            seen = {}
            for p in csvs:
                h = hashlib.md5(p.read_bytes()).hexdigest()
                if h in seen: print("DUP file ignored:", p, "==", seen[h]); continue
                seen[h] = p
                en, pl = load_contest(p)
                m = STEM_RE.match(p.stem.replace(" ", ""))
                cid = f"{wk.name[-2:]}_{sd.name[9:]}_{p.stem.replace(' ','')}"
                pj = pay.get(norm_stem(p.stem), {})
                en["contest"] = cid; pl["contest"] = cid
                C.append(dict(contest=cid, week=int(wk.name[-2:]), game=canon_game(sd.name[9:]), stem=p.stem,
                              fee=float(m["fee"]) if m else None, max_per_user=int(m["max"]) if m else None,
                              n_entries=len(en), paying=pj.get("paying_positions"), prize_pool=pj.get("prize_pool"),
                              has_payouts=bool(pj), total=man.get("vegas", {}).get("total_line"),
                              spread_home=man.get("vegas", {}).get("spread_line_home"),
                              tiers=json.dumps(pj.get("tiers", []))))
                E.append(en); P.append(pl)
    ent, pla, con = pd.concat(E, ignore_index=True), pd.concat(P, ignore_index=True), pd.DataFrame(C)
    ent["flex"] = ent["flex"].map("|".join)
    ent.to_parquet(fe); pla.to_parquet(fp); con.to_parquet(fc)
    return ent, pla, con


if __name__ == "__main__":
    e, p, c = load_all(rebuild=True)
    print(c.drop(columns="tiers").to_string()); print(len(e), "entries")
