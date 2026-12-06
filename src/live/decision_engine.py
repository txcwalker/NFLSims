# src/live/decision_engine.py
# Python port of R/simulators/fourth_down/fourth_down_decision.R.
# Computes Go/Punt/FG expected win probability for a 4th-down game state,
# using the same three trained models the rest of the Python sim stack uses
# (src/nfl_sim/models/{win_probability_v_0_1_0,fg_v_0_1_0,fourth_down_conversion_v_0_1_0}),
# replacing the old Rscript subprocess bridge (simulator_bridge.py) in the live-bot hot path.
# References: R/simulators/fourth_down/fourth_down_decision.R, src/live/simulator_bridge.py,
#             docs/audit/fourth_down_audit/README.md (2026-11-07 audit that shaped this file)
# ------------------------------------------------------------------------------

import json
import os
import sys
from typing import Any, Dict, List, Optional

import numpy as np

sys.path.append(os.path.abspath(os.path.join(os.path.dirname(__file__), "../..")))

from src.nfl_sim.models.win_probability_v_0_1_0.inference import WinProbabilityModelV010
from src.nfl_sim.models.fg_v_0_1_0.inference import FieldGoalModelV010
from src.nfl_sim.models.fourth_down_conversion_v_0_1_0.inference import FourthDownConversionModelV010

# Models are lightweight (joblib/xgboost artifacts, no roster/DNA context needed)
# so instantiating once at module load is safe and avoids the ModelRegistry
# singleton-staleness footgun documented in AGENTS.md.
_wp_model = WinProbabilityModelV010()
_fg_model = FieldGoalModelV010()
_fd_model = FourthDownConversionModelV010()

# Same configurable thresholds as .FD_ENV in fourth_down_decision.R, except
# NO_FG_MAXDIST: 2026-11-07 (Cam) raised 50 -> 65. 50 silently removed every
# 51-65 yd attempt (real teams take them, esp. end of half/game); 65 matches the
# hard cap inside FieldGoalModelV010. The R original still defaults to 50.
# These are policy guardrails ("a team this close always kicks/goes"), so a
# suppressed option is reported as None, never as a 0% win probability.
NO_PUNT_INSIDE = float(os.getenv("NO_PUNT_INSIDE", "35"))
_no_punt_kdist_env = os.getenv("NO_PUNT_KDIST", "")
NO_PUNT_KDIST = float(_no_punt_kdist_env) if _no_punt_kdist_env else None
NO_FG_MAXDIST = float(os.getenv("NO_FG_MAXDIST", "65"))

# --- Transition assumptions (each one checked against real 2021-25 play-by-play, see
# docs/audit/fourth_down_audit/README.md) -------------------------------------------------
KICKOFF_RECV_YL = 70.0        # receiver's yardline_100 after a made FG / TD (real 2024-25 mean 69.9-70.4)
SECONDS_FG, SECONDS_GO, SECONDS_PUNT = 5, 8, 10   # clock used by the play; punt matches the real mean (10 s)
FG_SPOT_BEHIND_LOS = 7        # the kick is made from 7 yards behind the line of scrimmage
MISSED_FG_MIN_RECV_YL = 80.0  # a miss from inside the 20 gives the opponent the ball at their own 20
FIRST_HALF_SECONDS = 1800

# --- Verdict bands (2026-11-09, Cam). Measured WP error of one branch is ~1-1.5 pts and the median
# best-vs-second-best gap is only ~2.5 pts, so options inside TOSSUP_PTS of the best are statistical
# ties; up to ACCEPTABLE_PTS behind the best is a defensible call (95% -> 90% is still fine);
# beyond that the choice cost real win probability. Constants, not model parameters.
TOSSUP_PTS = float(os.getenv("FD_TOSSUP_PTS", "1.5"))
ACCEPTABLE_PTS = float(os.getenv("FD_ACCEPTABLE_PTS", "5.0"))

# Empirical landing spots for a converted 4th-down play (built by
# scripts/audit/fourth_down/build_conversion_gain_table.py). The engine is a closed-form WP
# calculation, not a play simulator, so it averages WP over these equally-likely landing spots.
_GAINS_PATH = os.path.join(os.path.dirname(__file__), "..", "nfl_sim", "models",
                           "fourth_down_conversion_v_0_1_0", "conversion_gains.json")
with open(_GAINS_PATH, "r") as _f:
    _GAINS = json.load(_f)


def _dist_key(ydstogo: float) -> str:
    """
    Inputs : ydstogo (float yards).
    Outputs: bucket name ("1".."5", "6-7", "8-10", "11+") used by the conversion-gain table.
    Purpose: shared bucketing so the engine and build_conversion_gain_table.py agree.
    """
    d = int(round(ydstogo))
    if d <= 5:
        return str(max(d, 1))
    if d <= 7:
        return "6-7"
    if d <= 10:
        return "8-10"
    return "11+"


def _int_or(value: Any, default: int) -> int:
    """int(value), but ONLY falls back to `default` when value is None. The old `value or 3`
    turned a real 0 (no timeouts left) into 3 -- the exact case that matters in the 4th quarter."""
    return default if value is None else int(value)


def _norm_rk(state: Dict[str, Any]) -> Dict[str, Any]:
    """
    Inputs : a state dict (mutated in place and returned).
    Outputs: the same dict with receive_2h_ko forced to 0 once the second half has started.
    Purpose: receive_2h_ko = 1 if the team with the ball will receive the SECOND-HALF kickoff
    (nflfastR definition; 0 for every second-half play). None = unknown, in which case _wp_many
    averages over both possibilities.
    Why it matters (audit 2026-11-07): the WP model was trained with the real flag. Feeding a
    constant 0 inflates first-half WP by ~3.5 pts (mean predicted 55.1% vs actual 51.6%; with the
    real flag 51.8%) and, because the inflation lands on whichever team has the ball in each
    branch, it tilted decisions toward Go and away from the kicks.
    """
    if state["game_seconds_remaining"] <= FIRST_HALF_SECONDS:
        state["receive_2h_ko"] = 0.0
    return state


def _base_state(game_state: Dict[str, Any]) -> Dict[str, Any]:
    """Normalizes a raw game_state dict to the fields every model call needs."""
    rk = game_state.get("receive_2h_ko")
    state = {
        "down": int(game_state.get("down") or 4),
        "yardline_100": float(game_state.get("yardline_100")),
        "ydstogo": float(game_state.get("ydstogo")),
        "game_seconds_remaining": float(game_state.get("game_seconds_remaining") or 0),
        "score_differential": float(game_state.get("score_differential") or 0),
        "posteam_timeouts_remaining": _int_or(game_state.get("posteam_timeouts_remaining"), 3),
        "defteam_timeouts_remaining": _int_or(game_state.get("defteam_timeouts_remaining"), 3),
        "receive_2h_ko": None if rk is None else float(rk),
    }
    return _norm_rk(state)


def _flip(state: Dict[str, Any]) -> Dict[str, Any]:
    """Possession-change transform: negate score diff, swap timeouts, and flip who gets the
    second-half kickoff (first half only; unknown stays unknown)."""
    flipped = dict(state)
    flipped["score_differential"] = -state["score_differential"]
    flipped["posteam_timeouts_remaining"] = state["defteam_timeouts_remaining"]
    flipped["defteam_timeouts_remaining"] = state["posteam_timeouts_remaining"]
    rk = state.get("receive_2h_ko")
    if rk is not None and state["game_seconds_remaining"] > FIRST_HALF_SECONDS:
        flipped["receive_2h_ko"] = 1.0 - rk
    return flipped


def _next_state(base: Dict[str, Any], *, flip: bool, yardline_100: float, seconds: float,
                score_delta: float = 0.0) -> Dict[str, Any]:
    """
    Builds the 1st-down state that follows a play.
    Inputs : base (the 4th-down state), flip (True if the other team now has the ball),
             yardline_100 (the NEW offense's distance to the goal it attacks), seconds (clock used),
             score_delta (points the OLD offense just scored, applied before any flip).
    Outputs: a WP-model-ready state dict. Distance is min(10, yards to goal) -- real 1st-and-goal
             has distance == yardline, never "1st and 10 at the 6" (the same off-distribution
             state the sim had before its 2026-10-23 fix, see game_engine._cap_distance_to_goal).
    """
    s = dict(base)
    s["score_differential"] = base["score_differential"] + score_delta
    if flip:
        s = _flip(s)
    s["down"] = 1
    s["yardline_100"] = float(yardline_100)
    s["ydstogo"] = float(min(10.0, max(yardline_100, 1.0)))
    s["game_seconds_remaining"] = max(0.0, base["game_seconds_remaining"] - seconds)
    return _norm_rk(s)


def _wp_many(states: List[Dict[str, Any]]) -> np.ndarray:
    """
    Inputs : list of state dicts (receive_2h_ko may be None = unknown -> averaged over 0 and 1).
    Outputs: np.ndarray, one posteam-perspective WP in [0, 1] per input state, from ONE model
             call (same boundary rule as WinProbabilityModelV010: no time left => decided by
             the score).
    Purpose: the engine evaluates ~25 states per 4th down; batching keeps it fast.
    """
    feats = _wp_model.features
    rows, owner, weight = [], [], []
    for i, st in enumerate(states):
        rk = st.get("receive_2h_ko")
        variants = [(0.0, 0.5), (1.0, 0.5)] if rk is None else [(float(rk), 1.0)]
        for r, w in variants:
            rows.append([r if c == "receive_2h_ko" else float(st.get(c, _wp_model.fallbacks.get(c, 0.0))) for c in feats])
            owner.append(i)
            weight.append(w)
    probs = _wp_model.model.predict_proba(np.asarray(rows, dtype=float))[:, 1]
    out = np.zeros(len(states))
    np.add.at(out, owner, probs * np.asarray(weight))
    for i, st in enumerate(states):
        if st["game_seconds_remaining"] <= 0.0:
            sd = st["score_differential"]
            out[i] = 1.0 if sd > 0 else (0.0 if sd < 0 else 0.5)
    return np.clip(out, 0.0, 1.0)


def predict_win_probability(game_state: Dict[str, Any]) -> float:
    """Thin public passthrough to the shared WP model (posteam perspective)."""
    return float(_wp_many([_base_state(game_state)])[0])


def grade_options(evs: Dict[str, Optional[float]], tossup: float = None, acceptable: float = None
                  ) -> Dict[str, Dict[str, Any]]:
    """
    Inputs : evs -- {"go"|"punt"|"fg": win probability in [0, 1] or None if the option is not
             modeled}; tossup / acceptable -- band widths in WIN-PROBABILITY POINTS (defaults
             TOSSUP_PTS / ACCEPTABLE_PTS).
    Outputs: {option: {"regret": pts behind the best option (0 for the best), "grade": one of
             "best" | "toss_up" | "acceptable" | "wrong"}} for every modeled option; unmodeled
             options are omitted.
    Purpose: the at-a-glance verdict. If the runner-up is within `tossup` of the leader, every
             option within `tossup` of the leader is a "toss_up" (the model cannot separate them);
             otherwise the leader is "best". Everything else is "acceptable" while it is within
             `acceptable` pts of the leader, "wrong" beyond that.
    """
    tossup = TOSSUP_PTS if tossup is None else tossup
    acceptable = ACCEPTABLE_PTS if acceptable is None else acceptable
    live = {k: v for k, v in evs.items() if v is not None}
    if not live:
        return {}
    top = max(live.values())
    regret = {k: (top - v) * 100.0 for k, v in live.items()}
    others = sorted(r for r in regret.values() if r > 1e-12)
    contested = len(live) > 1 and bool(others) and others[0] <= tossup + 1e-9
    # exact ties at the top (regret 0 for two options) are also a toss-up
    contested = contested or sum(1 for r in regret.values() if r <= 1e-12) > 1
    out = {}
    for k, r in regret.items():
        if contested and r <= tossup + 1e-9:
            g = "toss_up"
        elif r <= 1e-12:
            g = "best"
        elif r <= acceptable + 1e-9:
            g = "acceptable"
        else:
            g = "wrong"
        out[k] = {"regret": round(r, 2), "grade": g}
    return out


def break_even(success_wp: float, failure_wp: float, alt_wp: Optional[float], fd_prob: float,
               tossup: float = None) -> Optional[Dict[str, float]]:
    """
    Inputs : win probabilities (0-1) if the Go converts / fails, the best non-Go option's WP
             (None if there is none), the model's conversion probability.
    Outputs: None if there is no alternative or Go's success is not better than its failure;
             else {"break_even": conversion probability at which Go equals the alternative,
             "cushion_pts": (model probability - break-even) in percentage points,
             "band_low"/"band_high": the conversion probabilities between which Go and the
             alternative are within `tossup` WP pts of each other (the toss-up band), clipped 0-1}.
    Purpose: Go EV = p*s + (1-p)*f is linear in p, so the break-even is (alt - f) / (s - f) -- "how
             often must the conversion work for going to be right", the pot-odds view of 4th down.
    """
    tossup = TOSSUP_PTS if tossup is None else tossup
    spread = success_wp - failure_wp
    if alt_wp is None or spread <= 1e-9:
        return None
    be = (alt_wp - failure_wp) / spread
    half = (tossup / 100.0) / spread
    clip = lambda x: float(min(1.0, max(0.0, x)))
    return {
        "break_even": clip(be),
        "cushion_pts": (fd_prob - be) * 100.0,
        "band_low": clip(be - half),
        "band_high": clip(be + half),
        "unclipped_break_even": float(be),
    }


def evaluate_fourth_down(game_state: Dict[str, Any]) -> Dict[str, Any]:
    """
    Computes Go/Punt/FG expected win probability (posteam perspective) for a
    single 4th-down game state. Mirrors simulate_fourth_down_decision()'s
    output shape from fourth_down_decision.R so callers (main.py) don't change.

    Inputs (game_state dict): yardline_100, ydstogo, game_seconds_remaining, score_differential
        (posteam minus defteam), posteam/defteam_timeouts_remaining (0 is honoured; missing -> 3),
        receive_2h_ko (1 = the team with the ball receives the 2nd-half kickoff, 0 = it does not,
        missing/None = unknown -> WP averaged over both; ignored in the 2nd half).
    Outputs: dict with base_wp, field_goal_ev/make_wp/miss_wp, go_for_it_ev/success_wp/
        failure_wp, go_td_prob (chance a conversion is a touchdown), punt_wp, punt_suppressed,
        fg_suppressed, fg_prob, fd_prob, delta_fg/go/punt, recommendation {action, wp} (action is
        lowercase "go"/"fg"/"punt"). A suppressed option's WP is None (never 0).
    Purpose: one batch of WP-model calls evaluates every branch:
        GO   = P(convert) * mean WP over the empirical landing spots + P(fail) * WP(opp ball at the line)
        FG   = P(make) * WP(after kickoff, +3) + P(miss) * WP(opp ball 7 yds behind the line)
        PUNT = 1 - WP(opponent's first snap after an average punt)
    """
    base = _base_state(game_state)
    yl = base["yardline_100"]
    d = base["ydstogo"]
    kick_distance = yl + 17.0

    suppress_punt = (yl <= NO_PUNT_INSIDE) or (NO_PUNT_KDIST is not None and kick_distance <= NO_PUNT_KDIST)
    fg_suppressed = kick_distance > NO_FG_MAXDIST
    fg_prob = _fg_model.predict_success_probability(yl)
    fd_prob = float(_fd_model.predict_conversion_probability(base))

    states: List[Dict[str, Any]] = [base]       # [0] = the 4th-down state itself
    slots: Dict[str, int] = {}

    # ---- Go: landing spots for a conversion, and the line-of-scrimmage turnover on a failure ----
    entry = _GAINS["buckets"][_dist_key(d)]
    table = entry["tight"] if (yl <= _GAINS["tight_yardline_max"] and entry.get("tight")) else entry["open"]
    go_idx: List[int] = []
    go_is_td: List[bool] = []
    for extra in table:
        gain = d + extra
        if gain >= yl:      # reaches the end zone: +7, kickoff to the opponent
            st = _next_state(base, flip=True, yardline_100=KICKOFF_RECV_YL, seconds=SECONDS_GO, score_delta=7)
            go_is_td.append(True)
        else:
            st = _next_state(base, flip=False, yardline_100=yl - gain, seconds=SECONDS_GO)
            go_is_td.append(False)
        go_idx.append(len(states))
        states.append(st)
    slots["go_fail"] = len(states)
    fail_spot = max(yl - entry["fail_gain_mean"], 1.0)
    states.append(_next_state(base, flip=True, yardline_100=100.0 - fail_spot, seconds=SECONDS_GO))

    # ---- Field goal ----
    if not fg_suppressed:
        slots["fg_make"] = len(states)
        states.append(_next_state(base, flip=True, yardline_100=KICKOFF_RECV_YL, seconds=SECONDS_FG, score_delta=3))
        slots["fg_miss"] = len(states)
        # missed FG: opponent takes over at the spot of the kick (7 yds behind the line), or at their 20
        states.append(_next_state(base, flip=True, seconds=SECONDS_FG,
                                  yardline_100=min(MISSED_FG_MIN_RECV_YL, 100.0 - (yl + FG_SPOT_BEHIND_LOS))))

    # ---- Punt ----
    if not suppress_punt:
        slots["punt"] = len(states)
        states.append(_next_state(base, flip=True, yardline_100=min(85.0, 100.0 + (45.0 - yl)), seconds=SECONDS_PUNT))

    wp = _wp_many(states)
    base_wp = float(wp[0])

    succ_vals = np.array([(1.0 - wp[i]) if td else wp[i] for i, td in zip(go_idx, go_is_td)])
    go_success_wp = float(succ_vals.mean())
    go_td_prob = float(np.mean(go_is_td))
    go_fail_wp = float(1.0 - wp[slots["go_fail"]])
    go_ev = fd_prob * go_success_wp + (1.0 - fd_prob) * go_fail_wp

    fg_ev = fg_make_wp = fg_miss_wp = None
    if not fg_suppressed:
        fg_make_wp = float(1.0 - wp[slots["fg_make"]])
        fg_miss_wp = float(1.0 - wp[slots["fg_miss"]])
        fg_ev = fg_prob * fg_make_wp + (1.0 - fg_prob) * fg_miss_wp

    punt_wp: Optional[float] = float(1.0 - wp[slots["punt"]]) if not suppress_punt else None

    candidates = {"go": go_ev}
    if fg_ev is not None:
        candidates["fg"] = fg_ev
    if punt_wp is not None:
        candidates["punt"] = punt_wp
    best_action = max(candidates, key=candidates.get)
    best_wp = candidates[best_action]

    def _f(x):
        # normalize numpy scalars to plain float for sqlite3/json downstream (state_store, posting_policy)
        return None if x is None else float(x)

    grades = grade_options({"go": go_ev, "fg": fg_ev, "punt": punt_wp})
    kick_alts = [v for v in (fg_ev, punt_wp) if v is not None]
    be = break_even(go_success_wp, go_fail_wp, max(kick_alts) if kick_alts else None, fd_prob)

    return {
        "grades": grades,
        "break_even": {k: _f(v) for k, v in be.items()} if be else None,
        "base_wp": _f(base_wp),
        "field_goal_ev": _f(fg_ev),
        "field_goal_make_wp": _f(fg_make_wp),
        "field_goal_miss_wp": _f(fg_miss_wp),
        "go_for_it_ev": _f(go_ev),
        "go_for_it_success_wp": _f(go_success_wp),
        "go_for_it_failure_wp": _f(go_fail_wp),
        "go_td_prob": _f(go_td_prob),
        "punt_wp": _f(punt_wp),
        "punt_suppressed": suppress_punt,
        "fg_suppressed": fg_suppressed,
        "fg_prob": _f(fg_prob),
        "fd_prob": _f(fd_prob),
        "delta_fg": _f(fg_ev - base_wp) if fg_ev is not None else None,
        "delta_go": _f(go_ev - base_wp),
        "delta_punt": _f(punt_wp - base_wp) if punt_wp is not None else None,
        "recommendation": {"action": best_action, "wp": _f(best_wp)},
    }


if __name__ == "__main__":
    print("=" * 60)
    print("Testing decision_engine.evaluate_fourth_down()")
    print("=" * 60)

    scenarios = [
        {
            "desc": "4th & 4 at Opp 45, Q3 20:00 remaining, down 2",
            "state": {
                "down": 4, "yardline_100": 45, "ydstogo": 4,
                "game_seconds_remaining": 1200, "score_differential": -2,
                "posteam_timeouts_remaining": 2, "defteam_timeouts_remaining": 2,
            },
        },
        {
            "desc": "4th & Goal from the 2, tied, 2:00 left in Q4",
            "state": {
                "down": 4, "yardline_100": 2, "ydstogo": 2,
                "game_seconds_remaining": 120, "score_differential": 0,
                "posteam_timeouts_remaining": 1, "defteam_timeouts_remaining": 1,
            },
        },
        {
            "desc": "4th & 12 on own 30 (obvious punt), up 10, Q1",
            "state": {
                "down": 4, "yardline_100": 70, "ydstogo": 12,
                "game_seconds_remaining": 2700, "score_differential": 10,
                "posteam_timeouts_remaining": 3, "defteam_timeouts_remaining": 3,
            },
        },
    ]

    for tc in scenarios:
        res = evaluate_fourth_down(tc["state"])
        print(f"\n{tc['desc']}")
        print(f"  base_wp={res['base_wp']:.3f}")
        print(f"  GO ev={res['go_for_it_ev']}, PUNT wp={res['punt_wp']}, FG ev={res['field_goal_ev']}")
        print(f"  recommendation={res['recommendation']}")
