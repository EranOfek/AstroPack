# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/worker_io.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-22
# Description : Read what the MATLAB worker writes: algorithm version, and
#               the result files of a workdir.
#
# Usage       : version = current_algo_version(root); doc = read_workdir(folder)
# Notes       : No ClickHouse access here.
# ***************************************************************************
"""Read the files written by the MATLAB forced photometry worker."""

from __future__ import annotations

import json
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any

import pyarrow.parquet as pq

# A worker does not refresh its state file during a calculation
STATE_MAX_AGE = timedelta(hours=2)


def read_json(path: Path) -> dict[str, Any]:
    """Decode a JSON file; an absent or broken file gives an empty dict."""
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        return {}


def parse_time(text: str, default: datetime) -> datetime:
    """Parse an ISO-8601 time of a status file."""
    try:
        value = datetime.fromisoformat(text.replace("Z", "+00:00"))
    except (ValueError, AttributeError):
        return default
    return value if value.tzinfo else value.replace(tzinfo=timezone.utc)


def current_algo_version(on_demand_root: Path) -> str | None:
    """
    Algorithm version published by the live workers, or None when no recent
    worker is found or the workers disagree (then nothing is reused).
    """
    oldest = datetime.now(timezone.utc) - STATE_MAX_AGE
    versions = set()
    for path in (Path(on_demand_root) / "forced_photometry" / "workers").glob("*.json"):
        state = read_json(path)
        updated = parse_time(state.get("updated_at", ""), datetime.min.replace(tzinfo=timezone.utc))
        version = (state.get("algo_versions") or {}).get("forced_photometry")
        if updated >= oldest and version:
            versions.add(version)
    return versions.pop() if len(versions) == 1 else None


def read_table(work_folder: Path, result: dict[str, Any]) -> list[dict[str, Any]]:
    """Rows of the Parquet result table named in result.json."""
    name = result.get("table_file")
    if not name:
        return []
    return pq.read_table(Path(work_folder) / name).to_pylist()
