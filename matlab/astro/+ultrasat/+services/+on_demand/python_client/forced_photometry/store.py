# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/store.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-23
# Description : All ClickHouse access of forced photometry.
#
# Usage       : store = ForcedPhotStore.from_env(); store.ensure_tables()
# Notes       : Connection from CH_HOST (euclid), CH_HTTP_PORT (8123),
#               CH_USER (default), CH_PASSWORD and CH_DATABASE (last1).
#               CH_PORT is not used: it usually names the native port 9000.
#               The password is never stored in a file.
# ***************************************************************************
"""ClickHouse store for forced photometry requests and results."""

from __future__ import annotations

import json
import math
import os
import re
from datetime import datetime
from pathlib import Path
from typing import Any

import clickhouse_connect

REQUEST_COLUMNS = (
    "request_id", "created_at", "completed_at", "requester", "status", "message",
    "ra_deg", "dec_deg", "jd_start", "jd_end", "params_json", "params_hash",
    "algo_version", "source_request_id", "result_rows", "code_version", "host",
    "elapsed_sec",
)
# Result columns with their own type; anything else goes into extra_json
RESULT_VALUES = (
    "image_id", "jd", "ra_deg", "dec_deg", "flux_psf", "fluxerr_psf",
    "mag_psf", "magerr_psf", "sn", "flags",
)
SQL_FILE = Path(__file__).resolve().parent / "sql" / "create_tables.sql"


def _json_value(value: Any) -> Any:
    """NaN and infinity are not valid JSON; store them as null."""
    if isinstance(value, float) and not math.isfinite(value):
        return None
    return value


def _identifier(name: str) -> str:
    """Database and table names are put into SQL text, so check them."""
    if not re.fullmatch(r"[A-Za-z_][A-Za-z0-9_]*", name):
        raise ValueError(f"invalid ClickHouse identifier: {name!r}")
    return name


class ForcedPhotStore:
    """Read and write the two forced photometry tables."""

    def __init__(
        self,
        client: Any,
        database: str = "last1",
        requests_table: str = "forced_phot_requests",
        results_table: str = "forced_phot_results",
    ) -> None:
        """Wrap a clickhouse-connect client."""
        self.client = client
        self.database = _identifier(database)
        self.requests_table = _identifier(requests_table)
        self.results_table = _identifier(results_table)

    @classmethod
    def from_env(cls, **table_names: str) -> "ForcedPhotStore":
        """Connect using the CH_* environment variables."""
        password = os.getenv("CH_PASSWORD")
        if password is None:
            raise RuntimeError("CH_PASSWORD environment variable is not set")
        client = clickhouse_connect.get_client(
            host=os.getenv("CH_HOST", "euclid"),
            port=int(os.getenv("CH_HTTP_PORT", "8123")),
            username=os.getenv("CH_USER", "default"),
            password=password,
            connect_timeout=5,
        )
        return cls(client, database=os.getenv("CH_DATABASE", "last1"), **table_names)

    @property
    def _requests(self) -> str:
        return f"{self.database}.{self.requests_table}"

    @property
    def _results(self) -> str:
        return f"{self.database}.{self.results_table}"

    def ensure_tables(self) -> None:
        """Create the two tables when they do not exist."""
        text = SQL_FILE.read_text(encoding="utf-8")
        text = "\n".join(l for l in text.splitlines() if not l.startswith("--"))
        for statement in text.split("\n;\n"):
            self.client.command(
                statement.strip()
                .replace("{db}", self.database)
                .replace("{requests}", self.requests_table)
                .replace("{results}", self.results_table)
            )

    def find_reusable(
        self, params_hash: str, algo_version: str, completed_after: datetime
    ) -> dict[str, Any] | None:
        """
        Newest computed, fully successful request with this hash and version
        that completed after completed_after (the settling rule).
        """
        rows = self.client.query(
            f"SELECT toString(request_id), result_rows FROM {self._requests} "
            "WHERE params_hash = {hash:String} AND algo_version = {algo:String} "
            "AND status = 'ok' AND source_request_id = request_id "
            "AND toUnixTimestamp64Milli(completed_at) >= {after:Int64} "
            "ORDER BY completed_at DESC LIMIT 1",
            parameters={
                "hash": params_hash,
                "algo": algo_version,
                "after": int(completed_after.timestamp() * 1000),
            },
        ).result_rows
        if not rows:
            return None
        return {"request_id": rows[0][0], "result_rows": int(rows[0][1])}

    def has_request(self, request_id: str) -> bool:
        """True when the commit row of this request exists."""
        rows = self.client.query(
            f"SELECT count() FROM {self._requests} WHERE request_id = {{id:UUID}}",
            parameters={"id": request_id},
        ).result_rows
        return int(rows[0][0]) > 0

    def get_request(self, request_id: str) -> dict[str, Any] | None:
        """The stored request row of this id (what a repeated call needs), or None."""
        rows = self.client.query(
            "SELECT params_hash, toString(source_request_id), status, message, result_rows "
            f"FROM {self._requests} WHERE request_id = {{id:UUID}} LIMIT 1",
            parameters={"id": request_id},
        ).result_rows
        if not rows:
            return None
        params_hash, source, status, message, count = rows[0]
        # params_hash may come back as bytes when the column is a FixedString
        if isinstance(params_hash, bytes):
            params_hash = params_hash.decode("ascii")
        return {
            "params_hash": params_hash, "source_request_id": source,
            "status": str(status), "message": message, "result_rows": int(count),
        }

    def read_results(self, source_request_id: str) -> list[dict[str, Any]]:
        """Result rows of a computed request, one per row_index."""
        result = self.client.query(
            f"SELECT row_index, {', '.join(RESULT_VALUES)}, extra_json FROM {self._results} "
            "WHERE request_id = {id:UUID} ORDER BY row_index LIMIT 1 BY row_index",
            parameters={"id": source_request_id},
        )
        rows = []
        for values in result.result_rows:
            row = dict(zip(result.column_names, values))
            row.update(json.loads(row.pop("extra_json") or "{}"))
            row.pop("row_index")
            rows.append(row)
        return rows

    def insert_results(self, request_id: str, rows: list[dict[str, Any]]) -> None:
        """Insert the result rows of one request in one batch."""
        if not rows:
            return
        data = []
        for index, row in enumerate(rows):
            extra = {k: _json_value(v) for k, v in row.items() if k not in RESULT_VALUES}
            data.append(
                [request_id, index]
                + [row[name] for name in RESULT_VALUES]
                + [json.dumps(extra, allow_nan=False, default=str)]
            )
        self.client.insert(
            self.results_table,
            data,
            database=self.database,
            column_names=["request_id", "row_index", *RESULT_VALUES, "extra_json"],
        )

    def insert_request(self, record: dict[str, Any]) -> None:
        """Insert the request row. Call after insert_results: it is the commit mark."""
        self.client.insert(
            self.requests_table,
            [[record[name] for name in REQUEST_COLUMNS]],
            database=self.database,
            column_names=list(REQUEST_COLUMNS),
        )
