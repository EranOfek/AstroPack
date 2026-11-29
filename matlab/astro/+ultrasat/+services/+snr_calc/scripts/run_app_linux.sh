#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/run_app_linux.sh
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 29/11/2026
# Description : Run the compiled SNR calculator worker with MATLAB Runtime
# ***************************************************************************
#
# Used by the systemd unit; can also be run by hand:
#   export SOC_PATH=/data/soc
#   ./run_app_linux.sh
#
# Optional:
#   MATLAB_RUNTIME   default /usr/local/MATLAB/MATLAB_Runtime/R2025b
#
# Restart on failure is done by systemd (Restart=always), not by this script.
# ***************************************************************************

set -euo pipefail

if [ -z "${SOC_PATH:-}" ]; then
    echo "ERROR: SOC_PATH is not set" >&2
    exit 1
fi

MATLAB_RUNTIME="${MATLAB_RUNTIME:-/usr/local/MATLAB/MATLAB_Runtime/R2025b}"
APP_DIR="$SOC_PATH/snr/snr_matlab"

if [ ! -x "$APP_DIR/run_snr_calc_app.sh" ]; then
    echo "ERROR: $APP_DIR/run_snr_calc_app.sh not found, run compile_linux.sh" >&2
    exit 1
fi
if [ ! -d "$MATLAB_RUNTIME" ]; then
    echo "ERROR: MATLAB Runtime not found: $MATLAB_RUNTIME" >&2
    exit 1
fi

export ASTROPACK_CONFIG_PATH="$APP_DIR/config"
export MCR_CACHE_ROOT="${MCR_CACHE_ROOT:-$SOC_PATH/temp/mcr_cache}"
mkdir -p "$MCR_CACHE_ROOT"

# snakeyaml-1.9.jar is loaded relative to the current folder
cd "$APP_DIR"
exec ./run_snr_calc_app.sh "$MATLAB_RUNTIME"
