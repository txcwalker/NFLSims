"""Tests for the injury report's background job + API routes (src/api/injury_report_job.py,
GET /api/injury_report, POST /api/injury_report/refresh). No network: the report
builder is replaced by fakes, and files go to a temp dir."""

import json
import time

import pytest

from src.api import injury_report_job as job
from src.scrapers import dk_injury_report as rep


@pytest.fixture(autouse=True)
def _reset_status():
    """The job keeps per-process state; every test starts idle."""
    job._status.update(state="idle", started_at=None, finished_at=None, phase=None, done=0, total=0, error=None)
    yield
    job._status.update(state="idle", started_at=None, finished_at=None, phase=None, done=0, total=0, error=None)


def _good_report(**over):
    base = {"generated_at": "2026-11-05T20:00:00+00:00", "slates": [{"draft_group_id": 1}],
            "players": [{"name": "Brian Robinson Jr.", "designation": "Q_IN"}], "errors": []}
    base.update(over)
    return base


def test_successful_run_writes_report_and_reports_progress(tmp_path):
    seen = []

    def builder(progress=None, log=None):
        progress("slates", 0, 3)
        progress("news", 2, 4)
        seen.append(job.get_status()["phase"])      # visible while the run is going
        return _good_report()

    out = job.start_run(builder, out_dir=str(tmp_path), sync=True)
    assert out["started"] is True
    st = job.get_status()
    assert st["state"] == "done" and st["error"] is None and st["finished_at"] is not None
    assert (st["phase"], st["done"], st["total"]) == ("news", 2, 4)
    assert seen == ["news"]
    assert job.read_latest(str(tmp_path))["players"][0]["name"] == "Brian Robinson Jr."


def test_failed_run_reports_error_and_keeps_previous_report(tmp_path):
    rep.write_report(_good_report(), str(tmp_path))                     # the last good report

    def offline(progress=None, log=None):
        return {"generated_at": "2026-11-05T21:00:00+00:00", "slates": [], "players": [],
                "errors": ["DK lobby returned no NFL slates (offline, or nothing live)"]}

    job.start_run(offline, out_dir=str(tmp_path), sync=True)
    st = job.get_status()
    assert st["state"] == "error" and "no NFL slates" in st["error"]
    assert job.read_latest(str(tmp_path))["players"][0]["name"] == "Brian Robinson Jr."   # untouched


def test_builder_exception_becomes_visible_error_not_a_stuck_running_state(tmp_path):
    def boom(progress=None, log=None):
        raise RuntimeError("kaboom")

    job.start_run(boom, out_dir=str(tmp_path), sync=True)
    st = job.get_status()
    assert st["state"] == "error" and "RuntimeError: kaboom" in st["error"]


def test_second_start_while_running_is_a_no_op(tmp_path):
    job._status.update(state="running", started_at=time.time())
    out = job.start_run(lambda **_: _good_report(), out_dir=str(tmp_path), sync=True)
    assert out["started"] is False
    assert job.get_status()["state"] == "running"        # nothing new began
    assert job.read_latest(str(tmp_path)) is None


def test_read_latest_missing_or_corrupt_is_none(tmp_path):
    assert job.read_latest(str(tmp_path)) is None
    (tmp_path / rep.LATEST_NAME).write_text("{not json", encoding="utf-8")
    assert job.read_latest(str(tmp_path)) is None


def test_background_thread_run_finishes(tmp_path):
    job.start_run(lambda progress=None, log=None: _good_report(), out_dir=str(tmp_path))
    for _ in range(100):
        if job.get_status()["state"] != "running":
            break
        time.sleep(0.05)
    assert job.get_status()["state"] == "done"


def test_api_routes(monkeypatch, tmp_path):
    """GET returns {report, run}; POST starts a run (patched builder) and is idempotent while running."""
    from fastapi.testclient import TestClient
    import src.api.app as app_mod

    monkeypatch.setattr(rep, "REPORT_DIR", str(tmp_path))
    monkeypatch.setattr(job, "read_latest",
                        lambda out_dir=None: json.loads((tmp_path / rep.LATEST_NAME).read_text(encoding="utf-8"))
                        if (tmp_path / rep.LATEST_NAME).exists() else None)
    client = TestClient(app_mod.app)

    r = client.get("/api/injury_report")
    assert r.status_code == 200
    assert r.json()["report"] is None and r.json()["run"]["state"] == "idle"

    rep.write_report(_good_report(), str(tmp_path))
    assert client.get("/api/injury_report").json()["report"]["players"][0]["designation"] == "Q_IN"

    job._status.update(state="running", started_at=time.time())
    p = client.post("/api/injury_report/refresh")
    assert p.status_code == 200 and p.json()["started"] is False
