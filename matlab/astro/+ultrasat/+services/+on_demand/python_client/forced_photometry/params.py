# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/params.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-22
# Description : Request parameters of forced photometry and their hash.
#
# Usage       : p = ForcedPhotParams(ra_deg=10, dec_deg=20,
#                                    jd_start=2460000.5, jd_end=2460003.5)
#               p.params_hash()
# Notes       : The hash is computed only here. Changing the canonical form
#               requires a new HASH_VERSION.
# ***************************************************************************
"""Request parameters, validation and canonical hash."""

from __future__ import annotations

import hashlib
import json
import math
from dataclasses import dataclass, field
from datetime import datetime, timedelta, timezone
from typing import Any

HASH_VERSION = 1
MAX_RANGE_DAYS = 500
_JD_UNIX_EPOCH = 2440587.5


def jd_to_datetime(jd: float) -> datetime:
    """Convert a Julian date to an aware UTC datetime."""
    return datetime(1970, 1, 1, tzinfo=timezone.utc) + timedelta(days=jd - _JD_UNIX_EPOCH)


@dataclass(frozen=True)
class ForcedPhotParams:
    """Science parameters of one request: one position and a JD range."""

    ra_deg: float
    dec_deg: float
    jd_start: float
    jd_end: float
    params: dict[str, Any] = field(default_factory=dict)

    def __post_init__(self) -> None:
        """Reject bad values early, with the same limits as the MATLAB worker."""
        for name in ("ra_deg", "dec_deg", "jd_start", "jd_end"):
            if not math.isfinite(getattr(self, name)):
                raise ValueError(f"{name} must be a finite number")
        if not 0 <= self.ra_deg <= 360:
            raise ValueError("ra_deg must be within 0..360")
        if not -90 <= self.dec_deg <= 90:
            raise ValueError("dec_deg must be within -90..90")
        if self.jd_end < self.jd_start:
            raise ValueError("jd_end is before jd_start")
        if self.jd_end - self.jd_start >= MAX_RANGE_DAYS:
            raise ValueError(f"JD range is limited to {MAX_RANGE_DAYS} days")

    def canonical(self) -> str:
        """Text form in which equal requests are identical."""
        # Round first, then wrap: 359.99999999 and 0 are the same position
        ra = round(self.ra_deg, 7) % 360.0
        # Adding 0.0 turns -0.0 into 0.0
        dec = round(self.dec_deg, 7) + 0.0
        doc = {
            "hash_version": HASH_VERSION,
            "ra_deg": f"{ra:.7f}",
            "dec_deg": f"{dec:.7f}",
            "jd_start": f"{self.jd_start:.6f}",
            "jd_end": f"{self.jd_end:.6f}",
            "params": self.params,
        }
        return json.dumps(doc, sort_keys=True, separators=(",", ":"), allow_nan=False)

    def params_hash(self) -> str:
        """SHA-256 of the canonical form, 64 hex characters."""
        return hashlib.sha256(self.canonical().encode("utf-8")).hexdigest()

    def work_request(self) -> dict[str, Any]:
        """Science fields of request.json."""
        return {
            "action": "forced_photometry",
            "ra_deg": self.ra_deg,
            "dec_deg": self.dec_deg,
            "jd_start": self.jd_start,
            "jd_end": self.jd_end,
            "params": self.params,
        }

    @classmethod
    def from_work_request(cls, doc: dict[str, Any]) -> "ForcedPhotParams":
        """Rebuild the parameters from a request.json document."""
        return cls(
            ra_deg=float(doc["ra_deg"]),
            dec_deg=float(doc["dec_deg"]),
            jd_start=float(doc["jd_start"]),
            jd_end=float(doc["jd_end"]),
            params=dict(doc.get("params") or {}),
        )
