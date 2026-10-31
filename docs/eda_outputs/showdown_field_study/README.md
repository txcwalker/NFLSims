# Showdown field study (2026-10-29/30)

**Question:** are DraftKings NFL showdown tournaments profitable now that the field is strong, and where do our sims/lineups fall short?
Triggered by CAR@GB (2026-10-29): the true optimal lineup (captain on the losing team, ~5% owned) was duplicated 40+ times and the
10th-best lineup finished ~500th. Data: 167 contests / ~8.25M entries / 19 slates, weeks 1-8, standings CSVs from `data/dfs_ownership/2026/`.
User account analysed: `mcalker897` (20 contests).

Status: Phase 1, Phase 2, Phase 3a, Phase 3b done. **Showdown-specific leftovers:** Phase 3c (per-slate chalk vs unique, dupe-tax rules in
production), salary-floor rerun of the candidate search, scoring the real showdown optimizer's output. **Sim-fix work was split out**
into its own thread (accuracy scorecard first): [docs/prompts/sim_accuracy_scorecard_prompt.md](../../prompts/sim_accuracy_scorecard_prompt.md).

## Run order (all under [scripts/evaluation/showdown_field_study/](../../../scripts/evaluation/showdown_field_study/); use `venv`)
1. `load_showdown_contests.py` - parse standings -> `data/interim/showdown_field_study/{entries,players,contests}.parquet` (cached).
2. `phase1_field_analysis.py` -> `phase1_report.py` (`phase1_tables.md`, `contest_metrics.csv`, `cpt_salary_roi.csv`, `hindsight_optimal.json`).
3. `phase2_sim_scoring.py` (scores every distinct lineup against the pre-lock sim; writes `data/interim/.../lineups/*.parquet`) -> `phase2_report.py`, `phase2_candidates.py`.
4. `phase3a_tables.py` (cached-data tables) and `phase3a_sim.py` -> `phase3a_sim_report.py` (optimal lineup in the sim, dupe tax).
5. `build_player_eval_cache.py` (graded player-games) -> `phase3b_calibration.py`, `phase3b_ladder.py`, `phase3b_anchor.py`, `phase3b_volume_eff.py`, `phase3b_ceiling.py`.

## Findings (read with the caveats below)
**Field structure (Phase 1, real data, solid).** The field loses 11-20% pooled in every contest bucket. ~93% of big-field entries sit in duplicated
lineups; the top-0.1% of a ~85k-entry field is ~85 entries but only ~6-8 distinct lineups; no 80/20 effect (top-10 lineups hold 3.5-5% of a big
field). Hindsight-optimal lineup is played in 14-50% of contests depending on size. Solo winners: 43% single-entry, 12-17% in big fields.
**Duplication (Phase 3a).** Dupe tax (share of would-be-unique EV lost to splitting prizes): 2 copies 18%, 3-5 35%, 6-10 52%, 11-25 66%,
26-50 75%, 100+ 88%; higher-ceiling lineups pay more (top ceiling quartile 57% at 6-10 copies vs 15% for the lowest). Solo share of the top 1% is
~25-28% regardless of game environment (under/near/over the total). Captain WR/RB over-represented among top-1% finishers, QB/DST under; no
reliable captain-salary zone (12 slates, noisy). Truly dead lineups (sim P(cash)<5%, fully-modelled) are ~4.4% of entries but ~27% of net field loss.
**Sim vs reality (Phases 2-3b).** The sim's lineup ranking has little skill: AUC for the real top 1% is 0.52 (lineup mean) / 0.56 (P(top1)) vs ~0.73 /
~0.78 expected if calibrated (the benchmark itself is soft: kicker proxy, ties, dupes). Sim EV does not predict realized ROI. Own play: -42% on
$237, sim claimed +94..+203% (real result at the 2.8th percentile of the sim's own outcome range). Player means are roughly unbiased (+0.2 DK) but
stars are over-projected (16+ bucket -8.5%, weekly top-25 -9.3%) and sub-5-pt players under-projected (+26..+49%); distributions are too narrow
(15% above q90 vs 10%). Team DK totals ~15% too narrow. **Game margin MAE: sim 10.9 vs Vegas 9.4 (SE 0.44); total 11.3 vs 10.6.** Sim totals are
compressed: slope 0.41 on Vegas totals, only 12 of 26 Vegas >=48 games reach 48 in the sim. Anchoring the sim's game margin/total to Vegas by
iteration re-weighting (`phase3b_anchor.py`) lifts player corr 0.48->0.51 and lineup mean AUC 0.52->0.56; modest. Efficiency is ~58% of the
player-miss variance (QB 75%) but does NOT persist (corr of prior vs current efficiency miss -0.01; prior-miss corrections make MAE worse).
**Noise ceiling (`phase3b_ceiling.py`).** A perfectly calibrated sim would correlate 0.59 with player DK outcomes (actual 0.48). Volume is
FURTHER below its ceiling than points (targets 0.59 vs 0.73, carries 0.64 vs 0.79, MAE +24%/+36% vs +15% for points), and volume surprises
convert to points MORE tightly in reality than in the sim (RB 0.67 vs 0.57).

## Caveats / gotchas
- Only ~19 slates and weeks 1-7 (107 games) of real outcomes: everything is directional; slate-level ROI is dominated by 1-2 big hits (SF@LA).
- Sim has no kicker rows: K = max(0, 0.38 x team points + N(0, 2.5)). ~18.55% of lineups hold a player the sim lacks (scored 0, `n_unsim>0`); dead-lineup and AUC tables exclude them.
- Standings folders use `LAR`, everything else `LA` (`canon_game`); folder names are not always AWAY_HOME - join schedule by unordered team pair.
- `payout_array()` returns a table with a leading 0 pad (index 0): use `cum = np.cumsum(parr)` and `cum[end]-cum[start-1]`. Adding a second pad shifts every prize by one place (bug caught and fixed in phase3a_sim.py).
- Sim used is the pre-lock sim, 2000 of 10,000 iterations (500/400 in the heavier scripts). Hindsight optimal needs a DK salary pool; 7 slates have none (no manifest).
- "Top X%" is rank-based; tied ranks share the mean of the spanned prize positions.
