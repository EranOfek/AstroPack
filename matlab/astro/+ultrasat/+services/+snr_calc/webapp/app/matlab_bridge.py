# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +snr_calc/webapp/app/matlab_bridge.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : JSON file exchange with the MATLAB worker (JsonFileIpc)
# ***************************************************************************
"""
Protocol (see ultrasat.services.common.JsonFileIpc):

* write ``input/<id>.tmp`` and rename it to ``input/<id>.json``
* the worker writes ``input/<id>.out.json`` and moves the request to
  ``processed/yyyy/MM/dd/``
* the reply is moved to the same day folder here; the worker deletes old files

Waiting is asynchronous, so a slow calculation does not block other requests.
"""

import asyncio
import json
import logging
import os
import time
import uuid
from datetime import datetime, timezone
from pathlib import Path

logger = logging.getLogger(__name__)


class MatlabBusyError(Exception):
    """Too many requests are already waiting."""


class MatlabTimeoutError(Exception):
    """The worker did not reply in time."""


class MatlabBridgeError(Exception):
    """The exchange folder cannot be used, or the reply cannot be read."""


class MatlabBridge:
    """Send requests to the MATLAB worker through the exchange folder."""

    def __init__(
        self,
        exchange_path: Path,
        timeout_sec: float = 30,
        poll_interval_sec: float = 0.05,
        max_pending: int = 20,
        watchdog_stale_sec: float = 60,
        keep_orphan_replies_sec: float = 3600,
    ):
        self.input_path = exchange_path / "input"
        self.processed_path = exchange_path / "processed"
        self.watchdog_file = exchange_path / "snr_calc.watchdog"
        self.timeout_sec = timeout_sec
        self.poll_interval_sec = poll_interval_sec
        self.max_pending = max_pending
        self.watchdog_stale_sec = watchdog_stale_sec
        self.keep_orphan_replies_sec = keep_orphan_replies_sec
        self.pending = 0
        self._last_cleanup = 0.0

    def create_folders(self) -> None:
        self.input_path.mkdir(parents=True, exist_ok=True)
        self.processed_path.mkdir(parents=True, exist_ok=True)

    def watchdog_age(self) -> float | None:
        """Seconds since the worker updated its watchdog file, None if missing."""
        try:
            return max(0.0, time.time() - self.watchdog_file.stat().st_mtime)
        except OSError:
            return None

    def is_worker_alive(self) -> bool:
        age = self.watchdog_age()
        return age is not None and age <= self.watchdog_stale_sec

    async def call(self, request: dict) -> dict:
        """Send one request and wait for the reply."""
        if self.pending >= self.max_pending:
            raise MatlabBusyError(f"{self.pending} requests are already waiting")
        self.pending += 1
        try:
            return await self._exchange(request)
        finally:
            self.pending -= 1

    async def _exchange(self, request: dict) -> dict:
        # The time stamp keeps the worker's name order; the random part avoids collisions
        stamp = datetime.now(timezone.utc).strftime("%Y_%m_%d_%H_%M_%S_%f")[:-3]
        request_id = f"{stamp}_{uuid.uuid4().hex[:8]}"
        request_file = self.input_path / f"{request_id}.json"
        reply_file = self.input_path / f"{request_id}.out.json"
        tmp_file = self.input_path / f"{request_id}.tmp"

        try:
            self.create_folders()
            self._cleanup_orphans()
            tmp_file.write_text(json.dumps(request, indent=2), encoding="utf-8")
            os.replace(tmp_file, request_file)
        except OSError as ex:
            raise MatlabBridgeError(f"cannot write the request file: {ex}") from ex

        logger.info("request %s: %s", request_id, json.dumps(request))
        started = time.monotonic()
        try:
            text = await self._wait_for_reply(reply_file, started)
            try:
                reply = json.loads(text)
            except ValueError as ex:
                raise MatlabBridgeError(f"the reply is not valid JSON: {ex}") from ex
            if not isinstance(reply, dict):
                raise MatlabBridgeError("the reply is not a JSON object")

            logger.info(
                "reply %s after %.2f s: %s",
                request_id, time.monotonic() - started, json.dumps(reply),
            )
            return reply
        finally:
            # Without a reply (timeout, disconnected client) the request must not
            # stay in the queue. After a reply the request belongs to the worker,
            # which is about to move it to the processed folder.
            if not reply_file.exists():
                self._remove(request_file)
            self._archive(reply_file)

    async def _wait_for_reply(self, reply_file: Path, started: float) -> str:
        """Wait until the reply file exists and can be read."""
        last_error = None
        while True:
            if reply_file.exists():
                try:
                    return reply_file.read_text(encoding="utf-8")
                except OSError as ex:
                    # On Windows the file can be locked for a moment after the rename
                    last_error = ex
            if time.monotonic() - started > self.timeout_sec:
                if last_error:
                    raise MatlabBridgeError(f"cannot read the reply file: {last_error}")
                raise MatlabTimeoutError(f"no reply within {self.timeout_sec} seconds")
            await asyncio.sleep(self.poll_interval_sec)

    def _remove(self, path: Path) -> None:
        try:
            path.unlink(missing_ok=True)
        except OSError as ex:
            # On Windows the worker may have the file open
            logger.warning("cannot delete %s: %s", path, ex)

    def _archive(self, reply_file: Path) -> None:
        if not reply_file.exists():
            return
        day_dir = self.processed_path / datetime.now(timezone.utc).strftime("%Y/%m/%d")
        try:
            day_dir.mkdir(parents=True, exist_ok=True)
            os.replace(reply_file, day_dir / reply_file.name)
        except OSError as ex:
            logger.warning("cannot archive %s: %s", reply_file, ex)

    def _cleanup_orphans(self) -> None:
        """Remove replies that arrived after their request timed out."""
        now = time.time()
        if now - self._last_cleanup < 60:
            return
        self._last_cleanup = now
        for pattern in ("*.out.json", "*.tmp"):
            for path in self.input_path.glob(pattern):
                try:
                    if now - path.stat().st_mtime > self.keep_orphan_replies_sec:
                        logger.info("removing orphan file %s", path)
                        path.unlink()
                except OSError as ex:
                    logger.warning("cannot delete %s: %s", path, ex)
