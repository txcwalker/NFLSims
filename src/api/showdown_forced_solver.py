"""Exact showdown solve with one player FORCED into a slot (CPT or FLEX).

Inputs : salaries (array, FLEX prices), scores (array, one draw), teams (list), force = None | ('cpt', j) | ('flex', j).
Outputs: (best_total_score, [cpt, flex x5]) -- the best legal lineup (<= $50,000, both teams) containing j in that slot,
         or (None, []) if none exists.
Purpose: B(X, slot) in the tipping-point plan: "the best lineup that holds this player in this slot", compared with the
         unforced optimum OPT. Same branch-and-bound as src/nfl_sim/optimizer.solve_showdown_iteration (suffix-sum prune),
         with the forced player pre-selected. Verified equal to that solver when force=None (see phase0 check).
Tricky : a forced FLEX player is skipped as captain; one-team lineups are illegal; negative scores stay as candidates.
"""
import numpy as np


def best_lineup(salaries, scores, teams, cap=50000, force=None):
    n = len(salaries)
    order = sorted(range(n), key=lambda i: scores[i], reverse=True)
    fkind, fj = (force if force else (None, None))
    best = (-1e18, [])
    caps = [fj] if fkind == "cpt" else range(n)
    for c in caps:
        if fkind == "flex" and c == fj:
            continue
        rem = cap - 1.5 * salaries[c]
        if rem < 0:
            continue
        pre = [fj] if fkind == "flex" else []
        rem -= sum(salaries[i] for i in pre)
        if rem < 0:
            continue
        need = 5 - len(pre)
        cand = [i for i in order if i != c and i not in pre and salaries[i] <= rem]
        m = len(cand)
        if m < need:
            continue
        suf = [0.0] * (m + 1)
        for k in range(m - 1, -1, -1):
            suf[k] = suf[k + 1] + scores[cand[k]]
        base = 1.5 * scores[c] + sum(scores[i] for i in pre)
        state = {"s": -1e18, "set": None}

        def dfs(k, cnt, sal, sc, sel):
            if cnt == need:
                full = pre + sel
                if all(teams[i] == teams[c] for i in full):
                    return
                if sc > state["s"]:
                    state["s"], state["set"] = sc, list(sel)
                return
            if k >= m or cnt + (m - k) < need:
                return
            if sc + suf[k] - suf[k + need - cnt] <= state["s"]:
                return
            i = cand[k]
            if sal + salaries[i] <= rem:
                sel.append(i); dfs(k + 1, cnt + 1, sal + salaries[i], sc + scores[i], sel); sel.pop()
            dfs(k + 1, cnt, sal, sc, sel)

        dfs(0, 0, 0.0, 0.0, [])
        if state["set"] is not None and base + state["s"] > best[0]:
            best = (base + state["s"], [c] + pre + state["set"])
    return (best[0], best[1]) if best[1] else (None, [])
