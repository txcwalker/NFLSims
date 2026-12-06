"""Auto-apply chain (scripts/roster_management/injury_apply.py + the injury_report_job hook).
Sync/compile/resim are injected or stubbed, so no sims run and no repo file is touched."""
import json
import os
import sys

import pytest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), "..", "scripts", "roster_management"))
import injury_apply as ia  # noqa: E402
import injury_ledger_sync as sync  # noqa: E402
from src.api import injury_report_job  # noqa: E402


@pytest.fixture(autouse=True)
def _no_real_ir_or_stale_steps(monkeypatch):
    """Both steps read the real report/sheets, and the IR step WRITES season sheets."""
    monkeypatch.setattr(ia, "_ir_step", lambda week, path: {
        "hold": [], "possible_returns": [], "conflicts": [], "touched_teams": []})
    monkeypatch.setattr(ia, "_stale_step", lambda week: [])


def _game(g, material, added=("A",), removed=()):
    a, h = g.split("@")
    return {"game": g, "away": a, "home": h, "added": list(added), "removed": list(removed), "material": material}


def _run(monkeypatch, tmp_path, games, resim_fn, **kw):
    monkeypatch.setattr(ia, "APPLY_PATH", str(tmp_path / "last_apply.json"))
    monkeypatch.setattr(sync, "sync_week", lambda week, **k: {
        "report_generated_at": "t", "games": games, "conflicts": [], "unmatched": [], "touched_teams": ["WAS", "NYG"]})
    compiled = []
    res = ia.apply_and_resim(10, compile_fn=lambda w, t: compiled.append(t), resim_fn=resim_fn, **kw)
    return res, compiled


def test_only_material_games_resimmed_and_all_touched_teams_compiled(monkeypatch, tmp_path):
    sims = []
    res, compiled = _run(monkeypatch, tmp_path, [_game("WAS@NYG", True), _game("KC@LV", False)],
                         lambda w, m, n: sims.append(m))
    assert sims == [[("WAS", "NYG")]] and compiled == ["WAS", "NYG"]
    assert [g["resimmed"] for g in res["games"]] == [True, False]
    assert json.load(open(tmp_path / "last_apply.json"))["week"] == 10


def test_ruled_back_in_counts_like_ruled_out(monkeypatch, tmp_path):
    sims = []
    _run(monkeypatch, tmp_path, [_game("WAS@NYG", True, added=(), removed=("Bijan",))], lambda w, m, n: sims.append(m))
    assert len(sims) == 1


def test_locked_game_error_does_not_stop_the_others(monkeypatch, tmp_path):
    def resim(w, m, n):
        if m[0][0] == "WAS":
            raise RuntimeError("all requested games already kicked off")
    res, _ = _run(monkeypatch, tmp_path, [_game("WAS@NYG", True), _game("KC@LV", True)], resim)
    assert res["games"][0]["error"] and not res["games"][0]["resimmed"] and res["games"][1]["resimmed"]


def test_no_resim_flag_and_sync_failure_is_recorded(monkeypatch, tmp_path):
    sims = []
    _run(monkeypatch, tmp_path, [_game("WAS@NYG", True)], lambda w, m, n: sims.append(m), resim=False)
    assert sims == []
    monkeypatch.setattr(sync, "sync_week", lambda *a, **k: (_ for _ in ()).throw(ValueError("boom")))
    res = ia.apply_and_resim(10, compile_fn=lambda *a: None, resim_fn=lambda *a: None)
    assert "boom" in res["error"]


def test_materiality_rule():
    assert sync._is_material({"pos": "QB"})
    assert sync._is_material({"pos": "RB", "target_share": "0.03", "carry_share": "0.30"})
    assert not sync._is_material({"pos": "WR", "target_share": "0.03", "carry_share": "0"})


def test_report_job_runs_hook_after_good_write_only(monkeypatch, tmp_path):
    from src.scrapers import dk_injury_report
    calls = []
    injury_report_job.set_post_run_hook(lambda: calls.append(1))
    written = {"path": "x"}
    monkeypatch.setattr(dk_injury_report, "write_report", lambda report, out_dir=None: written["path"])
    try:
        injury_report_job.start_run(builder=lambda **k: {"errors": []}, sync=True)     # out_dir=None = real mode
        assert calls == [1] and injury_report_job.get_status()["state"] == "done"
        written["path"] = None                                                         # failed run: no write
        injury_report_job.start_run(builder=lambda **k: {"errors": ["down"]}, sync=True)
        assert calls == [1] and injury_report_job.get_status()["state"] == "error"
        injury_report_job.start_run(builder=lambda **k: {"errors": []}, out_dir=str(tmp_path), sync=True)
        assert calls == [1]                                                            # scratch dir: hook skipped
    finally:
        injury_report_job.set_post_run_hook(None)
