#!/usr/bin/env python3
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/verify_worker.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : Send the golden requests to a running worker (or to the web
#               API) and compare the results
# ***************************************************************************
"""
Verify a running SNR calculator against tests/golden_values.json.

    python3 verify_worker.py                      # through the exchange folder
    python3 verify_worker.py --url http://127.0.0.1:8077   # through the web API
    python3 verify_worker.py --limit 5

Uses only the Python standard library. Exit code 0 when all results match.
"""

import argparse
import json
import os
import sys
import time
import urllib.error
import urllib.request
import uuid
from pathlib import Path

GOLDEN = Path(__file__).resolve().parent.parent / "tests" / "golden_values.json"
# The calculator rounds to 2 decimals; allow for rounding differences between platforms
TOLERANCE = 0.011


def call_exchange(request: dict, exchange: Path, timeout: float) -> dict:
    """Send one request through the file exchange and return the reply."""
    name = f"verify_{time.strftime('%Y%m%d_%H%M%S')}_{uuid.uuid4().hex[:8]}"
    input_dir = exchange / "input"
    request_file = input_dir / f"{name}.json"
    reply_file = input_dir / f"{name}.out.json"
    tmp_file = input_dir / f"{name}.tmp"
    tmp_file.write_text(json.dumps(request), encoding="utf-8")
    os.replace(tmp_file, request_file)

    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if reply_file.exists():
            try:
                reply = json.loads(reply_file.read_text(encoding="utf-8"))
                reply_file.unlink()
                return reply
            except OSError:
                pass  # locked for a moment on Windows, try again
        time.sleep(0.05)

    request_file.unlink(missing_ok=True)
    return {"status": "timeout", "message": f"no reply within {timeout} seconds"}


def call_web(request: dict, url: str, timeout: float) -> dict:
    """Send one request to the web API and return the reply."""
    http_request = urllib.request.Request(
        url.rstrip("/") + "/snr_calc",
        data=json.dumps(request).encode("utf-8"),
        headers={"Content-Type": "application/json"},
    )
    try:
        with urllib.request.urlopen(http_request, timeout=timeout) as response:
            return json.load(response)
    except urllib.error.HTTPError as ex:
        return {"status": "error", "message": f"HTTP {ex.code}: {ex.read().decode(errors='replace')}"}
    except (urllib.error.URLError, TimeoutError) as ex:
        return {"status": "error", "message": str(ex)}


def matches(actual, expected) -> bool:
    """Compare one numeric result field."""
    if actual is None or expected is None:
        return actual is None and expected is None
    return abs(actual - expected) <= TOLERANCE


def main() -> int:
    parser = argparse.ArgumentParser(description="Verify the SNR calculator against golden values")
    parser.add_argument("--url", help="base URL of the web app; default: use the exchange folder")
    parser.add_argument("--exchange", help="default: $SOC_PATH/runtime/exchange/snr_calc")
    parser.add_argument("--timeout", type=float, default=60.0, help="seconds per request")
    parser.add_argument("--limit", type=int, help="check only the first N cases")
    args = parser.parse_args()

    exchange = None
    if not args.url:
        if args.exchange:
            exchange = Path(args.exchange)
        elif os.getenv("SOC_PATH"):
            exchange = Path(os.environ["SOC_PATH"]) / "runtime" / "exchange" / "snr_calc"
        else:
            parser.error("set SOC_PATH or use --exchange or --url")
        if not (exchange / "input").is_dir():
            parser.error(f"input folder not found (is the worker running?): {exchange / 'input'}")

    cases = json.loads(GOLDEN.read_text(encoding="utf-8"))[: args.limit]
    failed = 0
    started = time.monotonic()
    for index, case in enumerate(cases, start=1):
        if args.url:
            reply = call_web(case["request"], args.url, args.timeout)
        else:
            reply = call_exchange(case["request"], exchange, args.timeout)

        ok = (
            reply.get("status") == "ok"
            and matches(reply.get("result_snr"), case["result_snr"])
            and matches(reply.get("result_limiting_magnitude"), case["result_limiting_magnitude"])
        )
        if not ok:
            failed += 1
            print(f"FAIL case {index}: {case['request']}\n     expected "
                  f"{case['result_snr']} / {case['result_limiting_magnitude']}, got {reply}")
            if reply.get("status") == "timeout":
                print("Stopping: the worker does not answer.")
                break

    elapsed = time.monotonic() - started
    print(f"{index - failed} passed, {failed} failed, of {len(cases)} cases in {elapsed:.1f} s")
    return 0 if failed == 0 and index == len(cases) else 1


if __name__ == "__main__":
    sys.exit(main())
