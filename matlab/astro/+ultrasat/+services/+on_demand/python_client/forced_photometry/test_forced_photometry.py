#!/usr/bin/env python3
# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/test_forced_photometry.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-23
# Description : pytest: hash, submit-or-reuse logic (fake store and worker),
#               and an optional test against a real ClickHouse server.
#
# Usage       : pytest forced_photometry/test_forced_photometry.py
# Notes       : The ClickHouse test runs only with FP_CH_TEST=1 and
#               CH_PASSWORD. It creates its own tables and drops them.
# ***************************************************************************
"""Tests of the forced photometry client."""

from __future__ import annotations

import json
import os
import sys
import threading
import time
import uuid
from datetime import datetime, timezone
from pathlib import Path

import pyarrow as pa
import pyarrow.parquet as pq
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))

from forced_photometry import ForcedPhotParams, ForcedPhotService, ForcedPhotStore
from on_demand_client import OnDemandClient

PARAMS = ForcedPhotParams(10.0, 20.0, 2460000.5, 2460002.5)


class FakeStore:
    """In-memory stand-in for ForcedPhotStore."""

    def __init__(self) -> None:
        self.requests: list[dict] = []
        self.results: dict[str, list[dict]] = {}
        self.down = False

    def _check(self) -> None:
        if self.down:
            raise ConnectionError("database down")

    def find_reusable(self, params_hash, algo_version, completed_after):
        self._check()
        for r in reversed(self.requests):
            if (r["params_hash"], r["algo_version"], r["status"]) == (params_hash, algo_version, "ok") \
                    and r["source_request_id"] == r["request_id"] and r["completed_at"] >= completed_after:
                return {"request_id": r["request_id"], "result_rows": r["result_rows"]}
        return None

    def has_request(self, request_id):
        self._check()
        return any(r["request_id"] == request_id for r in self.requests)

    def get_request(self, request_id):
        self._check()
        return next((r for r in self.requests if r["request_id"] == request_id), None)

    def read_results(self, source_request_id):
        return list(self.results.get(source_request_id, []))

    def insert_results(self, request_id, rows):
        self._check()
        self.results[request_id] = rows

    def insert_request(self, record):
        self._check()
        self.requests.append(record)


def fake_worker(root: Path, stop: threading.Event, calls: list[str]) -> None:
    """Answer inbox triggers the way the MATLAB mock does, one at a time."""
    inbox = root / "forced_photometry" / "inbox"
    while not stop.is_set():
        for trigger in inbox.glob("*.json"):
            if trigger.name.endswith(".out.json"):
                continue
            doc = json.loads(trigger.read_text(encoding="utf-8"))
            folder = Path(doc["work_folder"])
            request = json.loads((folder / "request.json").read_text(encoding="utf-8"))
            pq.write_table(
                pa.Table.from_pylist([{
                    "image_id": "a", "image_file": "a.fits", "jd": request["jd_start"],
                    "ra_deg": request["ra_deg"], "dec_deg": request["dec_deg"],
                    "flux_psf": 1.0, "fluxerr_psf": 0.1, "mag_psf": 25.0,
                    "magerr_psf": float("nan"), "sn": 10.0, "flags": 0,
                }]),
                folder / "forced_photometry.parquet",
            )
            (folder / "result.json").write_text(json.dumps({
                "algo_version": "mock-1", "table_file": "forced_photometry.parquet",
                "failed": [], "elapsed_sec": 0.1,
            }))
            (folder / "status.json").write_text(json.dumps({"state": "ok"}))
            calls.append(doc["request_id"])
            out = trigger.with_name(trigger.stem + ".out.json")
            out.with_suffix(".tmp").write_text(json.dumps({"status": "ok"}))
            out.with_suffix(".tmp").replace(out)
            trigger.unlink()
        time.sleep(0.02)


@pytest.fixture
def setup(tmp_path: Path):
    """On-demand root with a published version, a fake worker and a fake store."""
    workers = tmp_path / "forced_photometry" / "workers"
    workers.mkdir(parents=True)
    (tmp_path / "forced_photometry" / "inbox").mkdir()
    (workers / "host.json").write_text(json.dumps({
        "updated_at": datetime.now(timezone.utc).isoformat(),
        "algo_versions": {"forced_photometry": "mock-1"},
    }))
    stop, calls = threading.Event(), []
    thread = threading.Thread(target=fake_worker, args=(tmp_path, stop, calls), daemon=True)
    thread.start()
    store = FakeStore()
    client = OnDemandClient(on_demand_root=tmp_path, poll_sec=0.02, enable_chlog=False)
    yield ForcedPhotService(client, store), store, calls
    stop.set()
    thread.join(timeout=2)


def test_equal_requests_have_equal_hash() -> None:
    same = ForcedPhotParams(10.000000001, 20.0, 2460000.5000001, 2460002.5)
    assert same.params_hash() == PARAMS.params_hash()
    wrapped = ForcedPhotParams(359.99999999, -0.0, 1.0, 2.0)
    assert wrapped.params_hash() == ForcedPhotParams(0.0, 0.0, 1.0, 2.0).params_hash()
    assert ForcedPhotParams(10.001, 20.0, 2460000.5, 2460002.5).params_hash() != PARAMS.params_hash()


@pytest.mark.parametrize("args", [(400, 0, 1, 2), (0, 91, 1, 2), (0, 0, 2, 1), (0, 0, 0, 600),
                                  (float("nan"), 0, 1, 2)])
def test_bad_parameters_are_rejected(args) -> None:
    with pytest.raises(ValueError):
        ForcedPhotParams(*args)


def test_miss_then_hit(setup) -> None:
    service, store, calls = setup
    first = service.run(PARAMS, timeout_sec=5)
    second = service.run(PARAMS, timeout_sec=5)
    assert (first.status, first.reused, first.stored) == ("ok", False, True)
    assert (second.status, second.reused, second.stored) == ("ok", True, True)
    assert second.source_request_id == first.request_id
    assert len(calls) == 1 and len(store.requests) == 2 and len(second.rows) == 1
    # force_recompute calls the worker again
    assert service.run(PARAMS, force_recompute=True, timeout_sec=5).reused is False
    assert len(calls) == 2


def test_recent_range_is_not_reused(setup) -> None:
    service, _, calls = setup
    today = time.time() / 86400 + 2440587.5  # current Julian date
    recent = ForcedPhotParams(10.0, 20.0, today - 2, today - 1)
    service.run(recent, timeout_sec=5)
    assert service.run(recent, timeout_sec=5).reused is False
    assert len(calls) == 2


def test_database_down_then_sync(setup) -> None:
    service, store, calls = setup
    store.down = True
    out = service.run(PARAMS, timeout_sec=5)
    assert (out.status, out.stored, len(out.rows)) == ("ok", False, 1)
    store.down = False
    assert service.sync() == (1, 0)
    assert service.sync() == (1, 0)  # the second pass inserts nothing new
    assert len(store.requests) == 1 and len(calls) == 1


def test_caller_request_id(setup) -> None:
    service, store, calls = setup
    portal_id = str(uuid.uuid4())
    first = service.run(PARAMS, request_id=portal_id.upper(), timeout_sec=5)
    assert (first.request_id, first.status, first.stored) == (portal_id, "ok", True)
    # A repeat returns the stored result: no new job and no second row
    again = service.run(PARAMS, request_id=portal_id, force_recompute=True, timeout_sec=5)
    assert (again.status, again.reused, len(again.rows)) == ("ok", True, 1)
    assert len(calls) == 1 and len(store.requests) == 1
    with pytest.raises(ValueError):
        service.run(ForcedPhotParams(11.0, 20.0, 1.0, 2.0), request_id=portal_id)
    with pytest.raises(ValueError):
        service.run(PARAMS, request_id="not-a-uuid")


def test_repeat_while_database_down_uses_workdir(setup) -> None:
    service, store, calls = setup
    portal_id = str(uuid.uuid4())
    store.down = True
    service.run(PARAMS, request_id=portal_id, timeout_sec=5)
    again = service.run(PARAMS, request_id=portal_id, timeout_sec=5)
    assert (again.status, again.stored, len(again.rows)) == ("ok", False, 1)
    with pytest.raises(ValueError):
        service.run(ForcedPhotParams(11.0, 20.0, 1.0, 2.0), request_id=portal_id)
    store.down = False
    assert service.run(PARAMS, request_id=portal_id, timeout_sec=5).stored is True
    assert len(calls) == 1 and len(store.requests) == 1


@pytest.mark.skipif(os.getenv("FP_CH_TEST") != "1", reason="set FP_CH_TEST=1 to use ClickHouse")
def test_real_clickhouse(setup) -> None:
    service, _, calls = setup
    suffix = uuid.uuid4().hex[:8]
    store = ForcedPhotStore.from_env(
        requests_table=f"tmp_fp_requests_{suffix}", results_table=f"tmp_fp_results_{suffix}"
    )
    store.ensure_tables()
    try:
        service.store = store
        first = service.run(PARAMS, requester="pytest", timeout_sec=5)
        second = service.run(PARAMS, requester="pytest", timeout_sec=5)
        assert (first.stored, second.reused, second.stored) == (True, True, True)
        assert second.source_request_id == first.request_id
        assert second.rows[0]["image_file"] == "a.fits" and second.rows[0]["mag_psf"] == 25.0
        assert store.has_request(second.request_id) and len(calls) == 1
        repeat = service.run(PARAMS, request_id=second.request_id, timeout_sec=5)
        assert (repeat.source_request_id, len(repeat.rows)) == (first.request_id, 1)
        assert repeat.status == "ok" and len(calls) == 1
    finally:
        for name in (store.requests_table, store.results_table):
            store.client.command(f"DROP TABLE IF EXISTS {store.database}.{name}")
