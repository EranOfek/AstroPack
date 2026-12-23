# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/service.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-23
# Description : Return a stored result, or submit to MATLAB and store it.
#
# Usage       : service = ForcedPhotService(OnDemandClient(), store)
#               outcome = service.run(ForcedPhotParams(...), request_id=portal_uuid)
# Notes       : A ClickHouse problem never fails a request: it is calculated
#               and stored later by sync (docs/DATABASE.md section 8).
# ***************************************************************************
"""Submit-or-reuse logic of forced photometry."""

from __future__ import annotations

import json
import logging
import uuid
from dataclasses import dataclass, field
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any

from on_demand_client import OnDemandClient

from .params import ForcedPhotParams, jd_to_datetime
from .worker_io import current_algo_version, parse_time, read_json, read_table

SETTLE_DAYS = 7
log = logging.getLogger(__name__)


@dataclass
class ForcedPhotOutcome:
    """What the caller gets back for one request."""

    request_id: str
    status: str  # 'ok' | 'partial' | 'error' | 'timeout'
    message: str = ""
    reused: bool = False
    source_request_id: str = ""
    stored: bool = False
    rows: list[dict[str, Any]] = field(default_factory=list)


class ForcedPhotService:
    """Run forced photometry requests with reuse of stored results."""

    def __init__(self, client: OnDemandClient, store: Any, settle_days: float = SETTLE_DAYS) -> None:
        """client submits to MATLAB; store is a ForcedPhotStore."""
        self.client = client
        self.store = store
        self.settle_days = settle_days

    def run(
        self,
        params: ForcedPhotParams,
        *,
        request_id: str | None = None,
        requester: str = "",
        force_recompute: bool = False,
        timeout_sec: float = 600.0,
    ) -> ForcedPhotOutcome:
        """
        Handle one request and wait for it.

        request_id is the caller's UUID (the portal's); one is generated when
        omitted. Calling again with the same id and parameters never submits a
        second job: it returns what is stored, or waits for the job already sent.
        Raises ValueError for a bad UUID or an id used with other parameters.
        """
        if request_id is None:
            request_id = str(uuid.uuid4())
        else:
            # Canonical form, so one id always names one folder and one row
            request_id = str(uuid.UUID(str(request_id)))
            outcome = self._resume(request_id, params, timeout_sec)
            if outcome is not None:
                return outcome
        if not force_recompute:
            outcome = self._try_reuse(request_id, params, requester)
            if outcome is not None:
                return outcome

        # Miss: let MATLAB calculate, then store what it wrote
        work = params.work_request()
        work["requester"] = requester
        handle = self.client.submit_job(
            "forced_photometry", work, request_id=request_id, timeout_sec=int(timeout_sec)
        )
        done = self.client.wait_for_job(handle, timeout_sec=timeout_sec)
        if done.status == "timeout":
            # Still queued or running: sync stores it when it finishes
            return ForcedPhotOutcome(request_id, "timeout", done.message)
        return self.store_workdir(handle.work_folder)

    def _resume(
        self, request_id: str, params: ForcedPhotParams, timeout_sec: float
    ) -> ForcedPhotOutcome | None:
        """Outcome of an id that was already sent, or None when the id is new."""
        try:
            record = self.store.get_request(request_id)
        except Exception as exc:  # database down: the work folder can still answer
            log.warning("ClickHouse lookup failed: %s", exc)
            record = None
        if record is not None:
            self._check_same(request_id, record["params_hash"], params)
            source = record["source_request_id"]
            rows = self.store.read_results(source)
            if len(rows) != record["result_rows"]:
                message = "stored result is incomplete; send a new request_id"
                return ForcedPhotOutcome(request_id, "error", message)
            return ForcedPhotOutcome(
                request_id, record["status"], record["message"], True, source, True, rows
            )

        # Not stored yet: the job may be queued, running or waiting for sync
        pattern = f"*/*/*/{request_id}/request.json"
        found = sorted(self.client.work_root("forced_photometry").glob(pattern))
        if not found:
            return None
        sent = ForcedPhotParams.from_work_request(read_json(found[-1]))
        self._check_same(request_id, sent.params_hash(), params)
        folder = found[-1].parent
        self.client.poll_workdir(folder, timeout_sec=timeout_sec)
        return self.store_workdir(folder)

    @staticmethod
    def _check_same(request_id: str, params_hash: str, params: ForcedPhotParams) -> None:
        """A request_id belongs to one set of parameters."""
        if params_hash != params.params_hash():
            raise ValueError(f"request_id {request_id} was used with other parameters")

    def _try_reuse(
        self, request_id: str, params: ForcedPhotParams, requester: str
    ) -> ForcedPhotOutcome | None:
        """Answer from ClickHouse when an equal, settled result exists."""
        algo = current_algo_version(self.client.root)
        if algo is None:
            return None
        created = datetime.now(timezone.utc)
        settled = jd_to_datetime(params.jd_end) + timedelta(days=self.settle_days)
        try:
            found = self.store.find_reusable(params.params_hash(), algo, settled)
            if found is None:
                return None
            source = found["request_id"]
            rows = self.store.read_results(source)
            if len(rows) != found["result_rows"]:
                log.warning("stored result %s is incomplete; recalculating", source)
                return None
        except Exception as exc:  # any database problem counts as a miss
            log.warning("ClickHouse lookup failed: %s", exc)
            return None

        outcome = ForcedPhotOutcome(
            request_id, "ok", "reused stored result", True, source, False, rows
        )
        record = self._record(request_id, params, requester, created, "ok", "")
        record.update(algo_version=algo, source_request_id=source, result_rows=len(rows))
        try:
            self.store.insert_request(record)
            outcome.stored = True
        except Exception as exc:
            log.warning("ClickHouse insert failed: %s", exc)
        return outcome

    def store_workdir(self, work_folder: Path) -> ForcedPhotOutcome:
        """Read a finished workdir and insert it, unless it is already stored."""
        folder = Path(work_folder)
        request = read_json(folder / "request.json")
        status_doc = read_json(folder / "status.json")
        result = read_json(folder / "result.json")
        request_id = str(request.get("request_id", ""))
        state = status_doc.get("state")
        if state not in ("ok", "error"):
            return ForcedPhotOutcome(request_id, "timeout", f"not finished (state={state})")

        rows = read_table(folder, result) if state == "ok" else []
        status = "partial" if state == "ok" and result.get("failed") else state
        message = str(status_doc.get("message") or "")
        outcome = ForcedPhotOutcome(request_id, status, message, False, request_id, False, rows)

        try:
            params = ForcedPhotParams.from_work_request(request)
        except (KeyError, TypeError, ValueError):
            return outcome  # an invalid request has no hash and is not stored

        now = datetime.now(timezone.utc)
        record = self._record(
            request_id, params, str(request.get("requester", "")),
            parse_time(status_doc.get("created_at", ""), now), status, message,
        )
        record.update(
            completed_at=parse_time(status_doc.get("completed_at", ""), now),
            # Without result.json (a failed job) the worker version is unknown
            algo_version=str(result.get("algo_version", "")),
            code_version=str(status_doc.get("code_version", "")),
            host=str(status_doc.get("host", "")),
            elapsed_sec=float(result.get("elapsed_sec", 0.0)),
            result_rows=len(rows),
        )
        try:
            if not self.store.has_request(request_id):
                self.store.insert_results(request_id, rows)
                self.store.insert_request(record)
            outcome.stored = True
        except Exception as exc:
            log.warning("ClickHouse insert failed, run sync later: %s", exc)
        return outcome

    def sync(self) -> tuple[int, int]:
        """
        Store every finished workdir that is missing from ClickHouse.
        Returns (stored or already present, failed to store).
        """
        stored = failed = 0
        pattern = "*/*/*/*/request.json"  # yyyy/mm/dd/<request_id>
        for path in sorted(self.client.work_root("forced_photometry").glob(pattern)):
            request = read_json(path)
            status = read_json(path.parent / "status.json")
            # Dry runs and requests of other formats are never stored
            if request.get("dry_run") or status.get("state") not in ("ok", "error"):
                continue
            try:
                ForcedPhotParams.from_work_request(request)
                uuid.UUID(str(request.get("request_id")))
            except (KeyError, TypeError, ValueError):
                continue
            if self.store_workdir(path.parent).stored:
                stored += 1
            else:
                failed += 1
        return stored, failed

    @staticmethod
    def _record(
        request_id: str,
        params: ForcedPhotParams,
        requester: str,
        created: datetime,
        status: str,
        message: str,
    ) -> dict[str, Any]:
        """Request row with defaults for a request computed here and now."""
        return {
            "request_id": request_id,
            "created_at": created,
            "completed_at": datetime.now(timezone.utc),
            "requester": requester,
            "status": status,
            "message": message,
            "ra_deg": params.ra_deg,
            "dec_deg": params.dec_deg,
            "jd_start": params.jd_start,
            "jd_end": params.jd_end,
            "params_json": json.dumps(params.work_request()),
            "params_hash": params.params_hash(),
            "algo_version": "",
            "source_request_id": request_id,
            "result_rows": 0,
            "code_version": "",
            "host": "",
            "elapsed_sec": 0.0,
        }
