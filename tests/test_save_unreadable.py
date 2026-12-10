"""A save file that exists but can't be read must never look like "nothing
saved": the Optimizer autosaves over whatever it was told was empty."""
import pytest

from src.api import optimizer_store, workspace_store

SaveUnreadableError = optimizer_store.SaveUnreadableError


@pytest.fixture
def stores(tmp_path, monkeypatch):
    monkeypatch.setattr(optimizer_store, "_BASE", str(tmp_path / "optimizer"))
    monkeypatch.setattr(workspace_store, "_BASE", str(tmp_path / "workspace"))
    return tmp_path


def _damage(path):
    with open(path, "w", encoding="utf-8") as f:
        f.write('{"data": {"lineups": [')  # cut off mid-write


def test_missing_state_is_empty_but_damaged_state_raises(stores):
    assert optimizer_store.read_state(2026, 5) == {}
    optimizer_store.write_state(2026, 5, {"settings": {}})
    _damage(optimizer_store._state_path(2026, 5))
    with pytest.raises(SaveUnreadableError):
        optimizer_store.read_state(2026, 5)


def test_damaged_slot_is_reported_and_not_overwritten(stores):
    workspace_store.write_slot(2026, 5, "classic", 1, {"lineups": [1]})
    path = workspace_store._slot_path(2026, 5, "classic", 1)
    _damage(path)
    before = open(path, encoding="utf-8").read()

    with pytest.raises(SaveUnreadableError):
        workspace_store.read_slot(2026, 5, "classic", 1)
    with pytest.raises(SaveUnreadableError):
        workspace_store.write_slot(2026, 5, "classic", 1, {})
    with pytest.raises(SaveUnreadableError):
        workspace_store.rename_slot(2026, 5, "classic", 1, "x")
    assert open(path, encoding="utf-8").read() == before
    assert workspace_store.list_slots(2026, 5, "classic")["slots"][0]["has_data"]


def test_start_fresh_still_clears_a_damaged_slot(stores):
    workspace_store.write_slot(2026, 5, "classic", 1, {"lineups": [1]})
    _damage(workspace_store._slot_path(2026, 5, "classic", 1))
    workspace_store.clear_slot(2026, 5, "classic", 1)
    assert workspace_store.read_slot(2026, 5, "classic", 1)["data"] == {}


def test_api_answers_500_naming_the_file(stores):
    from fastapi.testclient import TestClient
    from src.api.app import app

    optimizer_store.write_state(2026, 5, {"settings": {}})
    _damage(optimizer_store._state_path(2026, 5))
    res = TestClient(app).get("/api/optimizer/state?week=5&season=2026")
    assert res.status_code == 500
    assert "state.json" in res.json()["detail"]
