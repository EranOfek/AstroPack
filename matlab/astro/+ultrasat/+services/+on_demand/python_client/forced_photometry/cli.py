#!/usr/bin/env python3
# ***************************************************************************
# Project     : AstroPack / on_demand
# Filename    : +on_demand/python_client/forced_photometry/cli.py
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-22
# Modified    : 2026-12-23
# Description : Command line: create tables, run one request, sync workdirs.
#
# Usage       : from the python_client folder:
#               python -m forced_photometry.cli init-tables
#               python -m forced_photometry.cli run --ra 10 --dec 20
#                   --jd-start 2460000.5 --jd-end 2460003.5 [--request-id UUID]
#               python -m forced_photometry.cli sync
# Notes       : Needs CH_PASSWORD, and ON_DEMAND_PATH for run and sync.
# ***************************************************************************
"""Command line tool for forced photometry."""

from __future__ import annotations

import argparse
import logging

from on_demand_client import OnDemandClient

from .params import ForcedPhotParams
from .service import ForcedPhotService
from .store import ForcedPhotStore


def main(argv: list[str] | None = None) -> int:
    """Parse the arguments and run one command."""
    parser = argparse.ArgumentParser(description="Forced photometry on-demand client")
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("init-tables", help="create the ClickHouse tables")
    commands.add_parser("sync", help="store finished workdirs missing from ClickHouse")
    run = commands.add_parser("run", help="run one request and wait")
    for name in ("--ra", "--dec", "--jd-start", "--jd-end"):
        run.add_argument(name, type=float, required=True)
    run.add_argument("--request-id", help="caller's UUID; generated when omitted")
    run.add_argument("--requester", default="cli")
    run.add_argument("--force", action="store_true", help="do not reuse stored results")
    run.add_argument("--timeout", type=float, default=600.0)
    args = parser.parse_args(argv)
    logging.basicConfig(level=logging.WARNING, format="%(levelname)s %(message)s")

    store = ForcedPhotStore.from_env()
    if args.command == "init-tables":
        store.ensure_tables()
        print(f"tables ready in database {store.database}")
        return 0

    service = ForcedPhotService(OnDemandClient(), store)
    if args.command == "sync":
        stored, failed = service.sync()
        print(f"sync: stored={stored} failed={failed}")
        return 1 if failed else 0

    params = ForcedPhotParams(args.ra, args.dec, args.jd_start, args.jd_end)
    out = service.run(
        params,
        request_id=args.request_id,
        requester=args.requester,
        force_recompute=args.force,
        timeout_sec=args.timeout,
    )
    print(
        f"request_id={out.request_id} status={out.status} reused={out.reused} "
        f"stored={out.stored} rows={len(out.rows)} {out.message}"
    )
    for row in out.rows[:10]:
        print(f"  jd={row['jd']:.5f} mag={row['mag_psf']:.4f} flux={row['flux_psf']:.2f}")
    return 0 if out.status in ("ok", "partial") else 1


if __name__ == "__main__":
    raise SystemExit(main())
