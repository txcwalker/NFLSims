"""Tests for the 4th-down flag store (src/api/fourth_down_flags.py) -- all on a temp file, never the real store."""
import os
import sys

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

from src.api import fourth_down_flags as ff


def test_flag_lifecycle(tmp_path):
    p = str(tmp_path / "flags.json")
    assert ff.list_flags(p) == []
    snap = {"desc": "4th & 3 at Own 30 | Q3 7:30", "recommendation": "GO"}
    f = ff.upsert_flag("g1", "p1", snapshot=snap, path=p)
    assert f["key"] == "g1:p1" and f["note"] == "" and f["reviewed"] is False and f["snapshot"] == snap
    # editing the note must not touch the snapshot or flagged_at
    f2 = ff.upsert_flag("g1", "p1", note="why punt here?", path=p)
    assert f2["note"] == "why punt here?" and f2["snapshot"] == snap and f2["flagged_at"] == f["flagged_at"]
    f3 = ff.upsert_flag("g1", "p1", reviewed=True, path=p)
    assert f3["reviewed"] is True and f3["note"] == "why punt here?"
    ff.upsert_flag("g2", "p9", snapshot={"x": 1}, path=p)
    assert {x["key"] for x in ff.list_flags(p)} == {"g1:p1", "g2:p9"}
    assert ff.delete_flag("g1", "p1", path=p) is True
    assert ff.delete_flag("g1", "p1", path=p) is False
    assert [x["key"] for x in ff.list_flags(p)] == ["g2:p9"]


def test_upsert_is_idempotent_no_duplicates(tmp_path):
    p = str(tmp_path / "flags.json")
    for _ in range(3):
        ff.upsert_flag("g", "p", snapshot={"a": 1}, path=p)
    assert len(ff.list_flags(p)) == 1


def test_corrupt_file_reads_as_empty(tmp_path):
    p = tmp_path / "flags.json"
    p.write_text("{not json")
    assert ff.list_flags(str(p)) == []
