#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+slew_calc/scripts/run_service_linux.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run the slew_calc worker from source (licensed MATLAB)
# ***************************************************************************
#
# Usage:     ./run_service_linux.sh [--once]
# Requires:  SOC_PATH
# Details:   ../../+common/scripts/run_matlab_service.sh
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"

exec bash "$SCRIPT_DIR/../../+common/scripts/run_matlab_service.sh" \
    "ultrasat.services.slew_calc.slew_calc_service()" "$@"
