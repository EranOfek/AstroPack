#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/run_service_linux.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run the SNR calculator worker from source (licensed MATLAB).
#               For the compiled application see run_app_linux.sh
# ***************************************************************************
#
# Required environment:
#   SOC_PATH             root of the exchange and log folders
#   ASTROPACK_DATA_PATH  data root (+cats, spec)
# Optional:
#   MATLAB_EXE           default: matlab (from PATH)
#
# The worker is restarted if MATLAB exits. Stop with Ctrl+C.
# ***************************************************************************

set -euo pipefail

for VAR in SOC_PATH ASTROPACK_DATA_PATH; do
    if [ -z "${!VAR:-}" ]; then
        echo "ERROR: $VAR is not set" >&2
        exit 1
    fi
done

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"
MATLAB_EXE="${MATLAB_EXE:-matlab}"
if ! command -v "$MATLAB_EXE" >/dev/null; then
    echo "ERROR: MATLAB not found: $MATLAB_EXE (set MATLAB_EXE)" >&2
    exit 1
fi

trap 'exit 130' INT TERM

while true; do
    "$MATLAB_EXE" -batch \
        "addpath('$SCRIPT_DIR'); snr_calc_setup_path(); ultrasat.services.snr_calc.snr_calc_service()" || true
    echo "MATLAB exited, restarting in 5 seconds..."
    sleep 5
done
