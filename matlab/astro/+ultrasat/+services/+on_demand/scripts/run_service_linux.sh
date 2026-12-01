#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+on_demand/scripts/run_service_linux.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run the on_demand worker from source (licensed MATLAB)
# ***************************************************************************
#
# Usage:     ./run_service_linux.sh forced_photometry|custom_coadd [--once]
# Requires:  SOC_PATH, ON_DEMAND_PATH
# Details:   ../../+common/scripts/run_matlab_service.sh
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"

TYPE="${1:-}"
case "$TYPE" in
    forced_photometry|custom_coadd) shift ;;
    *)
        echo "Usage: $0 forced_photometry|custom_coadd [--once]" >&2
        exit 2
        ;;
esac

exec bash "$SCRIPT_DIR/../../+common/scripts/run_matlab_service.sh" --require ON_DEMAND_PATH \
    "ultrasat.services.on_demand.on_demand_service('Type','$TYPE')" "$@"
