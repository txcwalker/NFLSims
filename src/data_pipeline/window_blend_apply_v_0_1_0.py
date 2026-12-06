"""Glue between window_blend_v_0_1_0 (pure math) and the weekly refresh
(scripts/roster_management/refresh_weekly_dna_v_0_1_0.py, `--blend-mode window`).

Everything here only RETURNS values; the refresh script decides whether to use
them, so the default (legacy) path is untouched. Settings come from the
2024+2025 backtest (docs/eda_outputs/window_blend_backtest/):

  - flat fields  : window_blend(scheme=FLAT_SCHEME) then keep PRESEASON_ANCHOR[class]
                   of the preseason value -- shares 15%, efficiency ratios 50%
                   (the anchor hurts shares, helps ratios).
  - zone shares  : red-zone / goal-line target_share + carry_share pooled over the
                   last ZONE_WINDOW team games, no gate, no anchor.
  - team rates   : def_pressure_rate / def_sack_rate / sack_rate_allowed, same
                   window blend with a 50% preseason anchor.
Not covered (stay on the legacy blend): rookies, NGS fields, zone catch_rate/cpoe,
the trench composite z-scores. Teammate opportunity shifts are NOT modelled --
Cam hand-tunes those in data/overrides/2026/week_NN.
"""
from collections import defaultdict

import pandas as pd

from src.data_pipeline import window_blend_v_0_1_0 as wb
from src.data_pipeline.rolling_stats_v_0_1_0 import (
    PLAYER_RATE_FIELDS, TEAM_RATE_FIELDS, build_player_game_log, build_player_ngs_game_log,
    build_team_game_log, classify_zone,
)

FLAT_SCHEME = "flat"
FILL = "mean"
# Cam, 2026-10-07: from four real games on, preseason inputs must have ZERO weight -- everything is 2026 data. Preseason is
# only a FALLBACK for game slots a player has not played yet (window_blend fills empty slots with it) or for a player with no
# qualifying game at all. The 2024/2025 backtest favored a 50% anchor on efficiency stats (~4 pts less input error); Cam chose
# to revisit that in the offseason. Raise these to bring an anchor back.
PRESEASON_ANCHOR = {"share": 0.0, "ratio": 0.0, "team": 0.0}
ZONE_WINDOW = 8
SEASON_ONLY_SCHEME = "season_only"
# Season-long store (Cam, 2026-10-28): same 5-input recipe as DFS through Week 5, then plain season-to-date.
SEASON_STORE_SEASON_ONLY_FROM_WEEK = 5   # completed_week >= 5 -> sims for Week 6 and later


def season_store_scheme(completed_week):
    """Input: completed_week (int). Output: scheme name for the season-long store.
    Purpose: single definition of the Week-5 switch from the last-4 recipe to season-to-date."""
    return SEASON_ONLY_SCHEME if completed_week >= SEASON_STORE_SEASON_ONLY_FROM_WEEK else FLAT_SCHEME


def season_store_zone_window(completed_week):
    """Zone shares pool the last ZONE_WINDOW team games; once the season store goes season-only it pools
    every game played instead."""
    return 99 if completed_week >= SEASON_STORE_SEASON_ONLY_FROM_WEEK else ZONE_WINDOW
ZONE_FIELDS = ("target_share", "carry_share")
ID_COLS = ("receiver_player_id", "rusher_player_id", "passer_player_id")


def build_context(pbp):
    """Inputs: the season's pass/run PBP through the completed week.
    Output: dict with team_weeks {team: {weeks}}, active {pid: {weeks}},
    team_of {pid: modal team}, zone_counts {(field, pid, week, zone): plays}.
    Purpose: computed once per refresh and shared by every player."""
    team_weeks = defaultdict(set)
    for col in ("posteam", "defteam"):
        for team, wk in pbp[[col, "week"]].dropna().drop_duplicates().itertuples(index=False):
            team_weeks[team].add(int(wk))
    active = defaultdict(set)
    team_of = {}
    for col in ID_COLS:
        sub = pbp.dropna(subset=[col])
        for pid, wk in sub[[col, "week"]].drop_duplicates().itertuples(index=False):
            active[pid].add(int(wk))
        for pid, tm in sub.groupby(col)["posteam"].agg(lambda s: s.mode().iat[0]).items():
            team_of.setdefault(pid, tm)
    zone_counts = {}
    z = pbp[pbp["yardline_100"].notna()].copy()
    z["zone"] = z["yardline_100"].apply(classify_zone)
    z = z[z["zone"].isin(["redzone", "goalline"])]
    for field, idcol, ptype in (("target_share", "receiver_player_id", "pass"), ("carry_share", "rusher_player_id", "run")):
        zz = z[z["play_type"] == ptype].dropna(subset=[idcol])
        if field == "carry_share" and "qb_scramble" in zz.columns:
            zz = zz[zz["qb_scramble"].fillna(0) != 1]  # QB carry_share = designed runs only (scrambles are scramble_rate)
        g = zz.groupby([idcol, "week", "zone"]).size()
        for (pid, wk, zone), n in g.items():
            zone_counts[(field, pid, int(wk), zone)] = int(n)
    return {"team_weeks": team_weeks, "active": active, "team_of": team_of, "zone_counts": zone_counts}


def _clean(d):
    return {int(k): float(v) for k, v in d.items() if v is not None and v == v}


def _anchored(window_value, preseason, anchor):
    if window_value is None:
        return None
    if preseason is None:
        return window_value
    return (1 - anchor) * window_value + anchor * preseason


def games_played(traits, ctx, completed_week):
    """Team games through `completed_week` in which this player appeared in any play."""
    pid = traits.get("player_id")
    team_weeks = ctx["team_weeks"].get(ctx["team_of"].get(pid), set())
    return len([w for w in team_weeks if w <= completed_week and w in ctx["active"].get(pid, ())])


def _blend_log_fields(traits, log, vol, fields, ctx, completed_week, scheme, fill, share_fields_have_zero=True):
    """Inputs: a veteran's traits, his per-week log/volume dicts, the fields to blend.
    Output: {field: blended value}. Shared by the PBP-derived fields and the NGS fields so both
    follow the identical rules (min-volume gate, volume-weighted slots, own-pooled fallback)."""
    pid = traits.get("player_id")
    team_weeks = ctx["team_weeks"].get(ctx["team_of"].get(pid), set())
    pre_all = traits.get("preseason_projection", {})
    active = ctx["active"][pid]
    games_played = len([w for w in team_weeks if w <= completed_week and w in active])
    out = {}
    for field in fields:
        is_share = field in wb.SHARE_FIELDS
        if field not in log:
            # A share field with no log means he was on the field but never got a target/carry --
            # that is a real 0.0, not "unknown" (a WR with no carries must not inherit a preseason carry_share).
            if not (is_share and games_played >= 1):
                continue
        flog, fvol = _clean(log.get(field, {})), _clean(vol.get(field, {}))
        pre = pre_all.get(field)
        mv = wb.MIN_VOLUME.get(field, 0)
        # Once a player has played 4 games, preseason must have NO influence: slots he cannot fill
        # (a game under the min-volume bar) use his OWN pooled 2026 value instead. Preseason only
        # fills for players with < 4 games, or when he has no 2026 sample of this stat at all.
        own = None
        if games_played >= 4:
            if is_share:
                own = wb.season_value(flog, fvol, team_weeks, active, completed_week, True, 0)
            else:
                tot = sum(fvol.get(w, 0) for w in flog if w <= completed_week)
                own = (sum(flog[w] * fvol.get(w, 0) for w in flog if w <= completed_week) / tot) if tot > 0 else None
        v = wb.window_blend(flog, fvol, team_weeks, active, completed_week, pre, scheme, is_share, mv, fill,
                            fill_value=own)
        v = _anchored(v, pre, PRESEASON_ANCHOR["share" if is_share else "ratio"])
        if v is not None:
            out[field] = v
    return out


def player_flat_values(traits, pbp, ctx, team_totals, completed_week, scheme=FLAT_SCHEME, fill=FILL):
    """Inputs: a veteran's traits dict (needs player_id, pos, preseason_projection),
    PBP, build_context() output, team_totals, completed_week.
    Output: {field: value} for every PLAYER_RATE_FIELD the player has a log for
    (and only those -- others are left to the legacy blend).
    Purpose: the 5-input weighted blend, anchored to preseason per field class."""
    pid = traits.get("player_id")
    if not pid:
        return {}
    log, vol = build_player_game_log(pbp, pid, traits["pos"], team_totals=team_totals)
    return _blend_log_fields(traits, log, vol, PLAYER_RATE_FIELDS, ctx, completed_week, scheme, fill)


def player_ngs_values(traits, ngs_pass, ngs_recv, ctx, completed_week, scheme=FLAT_SCHEME, fill=FILL):
    """Inputs: a veteran's traits, the NGS passing / receiving frames through completed_week.
    Output: {field: value} for avg_time_to_throw_sec (QB) / avg_separation_yds (receivers) when he has
    NGS weeks. Purpose (2026-10-28): NGS stats used to stay on the slow legacy blend with a 17-game
    preseason pool; now they follow the same recipe as every other stat (volume = attempts / targets)."""
    pid = traits.get("player_id")
    if not pid:
        return {}
    log, vol = build_player_ngs_game_log(ngs_pass, ngs_recv, pid, traits["pos"])
    return _blend_log_fields(traits, log, vol, tuple(log), ctx, completed_week, scheme, fill)


def player_zone_values(traits, ctx, team_zone_totals, completed_week, window=ZONE_WINDOW):
    """Output: {zone: {field: value}} for redzone/goalline target_share/carry_share
    pooled over the last `window` team games (player zone plays / team zone
    plays). A zone/field is omitted (legacy value stays) when he wasn't active
    in any of those games or the team had no plays there."""
    pid = traits.get("player_id")
    team = ctx["team_of"].get(pid)
    if not pid or team is None:
        return {}
    weeks = sorted(w for w in ctx["team_weeks"][team] if w <= completed_week)[-window:]
    if not any(w in ctx["active"][pid] for w in weeks):
        return {}
    out = {}
    for zone in ("redzone", "goalline"):
        for field in ZONE_FIELDS:
            den_key = "team_targets" if field == "target_share" else "team_carries"
            num = sum(ctx["zone_counts"].get((field, pid, w, zone), 0) for w in weeks)
            den = sum((team_zone_totals.get((team, w, zone)) or {}).get(den_key, 0) for w in weeks)
            if den > 0:
                out.setdefault(zone, {})[field] = num / den
    return out


def team_values(team, pbp, ctx, projection, completed_week, scheme=FLAT_SCHEME):
    """Output: {field: value} for TEAM_RATE_FIELDS -- window blend with a 50%
    preseason anchor; volume = that side's pass dropbacks per week."""
    log = build_team_game_log(pbp, team)
    pp = pbp[pbp["play_type"] == "pass"]
    off_db = pp[pp["posteam"] == team].groupby("week").size().to_dict()
    def_db = pp[pp["defteam"] == team].groupby("week").size().to_dict()
    weeks = ctx["team_weeks"].get(team, set())
    out = {}
    for field in TEAM_RATE_FIELDS:
        if field not in log:
            continue
        vol = off_db if field == "sack_rate_allowed" else def_db
        pre = projection.get(field)
        v = wb.window_blend(_clean(log[field]), _clean(vol), weeks, weeks, completed_week, pre, scheme,
                            False, wb.MIN_VOLUME.get(field, 0), FILL)
        v = _anchored(v, pre, PRESEASON_ANCHOR["team"])
        if v is not None:
            out[field] = v
    return out
