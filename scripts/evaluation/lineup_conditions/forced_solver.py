"""Thin re-export: the exact forced-slot showdown solver now lives in src/api/showdown_forced_solver.py (Phase 2)."""
import sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parents[3]))
from src.api.showdown_forced_solver import best_lineup  # noqa: E402,F401
