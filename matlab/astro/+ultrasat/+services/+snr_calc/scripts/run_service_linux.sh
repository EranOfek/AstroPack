#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/run_service_linux.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run the snr_calc worker from source (licensed MATLAB)
# ***************************************************************************
#
# Usage:     ./run_service_linux.sh [--once]   (compiled: run_app_linux.sh)
# Requires:  SOC_PATH, ASTROPACK_DATA_PATH
# Details:   ../../+common/scripts/run_matlab_service.sh
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"

exec bash "$SCRIPT_DIR/../../+common/scripts/run_matlab_service.sh" --require ASTROPACK_DATA_PATH \
    --setup "addpath('$SCRIPT_DIR'); snr_calc_setup_path()" \
    "ultrasat.services.snr_calc.snr_calc_service()" "$@"
