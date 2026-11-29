# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +snr_calc/webapp/app/healthcheck.py
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : Docker health check of the web server (not of MATLAB)
# ***************************************************************************
"""Exit code 0 when GET /health answers on the configured port."""

import sys
import urllib.request

from .config import load_settings


def main() -> int:
    port = load_settings().server["port"]
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/health", timeout=4) as response:
            return 0 if response.status == 200 else 1
    except OSError as ex:
        print(f"health check failed: {ex}")
        return 1


if __name__ == "__main__":
    sys.exit(main())
