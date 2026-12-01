#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+common/scripts/run_matlab_service.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run a MATLAB worker service from source (licensed MATLAB).
#               Called by <service>/scripts/run_service_linux.sh
# ***************************************************************************
#
# Usage:
#   run_matlab_service.sh [--once] [--require VAR]... [--setup STATEMENT] CALL
#
#   CALL      MATLAB statement that runs the service (blocking)
#   --once    run MATLAB once and return its exit status (used by systemd);
#             default: restart MATLAB when it exits, stop with Ctrl+C
#   --require environment variable that must be set (SOC_PATH always is)
#   --setup   MATLAB statement that sets the path, instead of
#             soc_service_setup_path()
#
# Optional environment:
#   MATLAB_EXE              default: matlab (from PATH)
#   ASTROPACK_PATH          default: the checkout containing this script
#   ASTROPACK_CONFIG_PATH   default: $ASTROPACK_PATH/config
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"

ONCE=false
REQUIRED=(SOC_PATH)
SETUP="addpath('$SCRIPT_DIR'); soc_service_setup_path()"
CALL=""

while [ $# -gt 0 ]; do
    case "$1" in
        --once)    ONCE=true ;;
        --require) REQUIRED+=("$2"); shift ;;
        --setup)   SETUP="$2"; shift ;;
        -*)        echo "ERROR: unknown option: $1" >&2; exit 2 ;;
        *)
            if [ -n "$CALL" ]; then
                echo "ERROR: unexpected argument: $1" >&2
                exit 2
            fi
            CALL="$1"
            ;;
    esac
    shift
done

if [ -z "$CALL" ]; then
    echo "ERROR: missing MATLAB statement to run" >&2
    exit 2
fi

for VAR in "${REQUIRED[@]}"; do
    if [ -z "${!VAR:-}" ]; then
        echo "ERROR: $VAR is not set" >&2
        exit 1
    fi
done

MATLAB_EXE="${MATLAB_EXE:-matlab}"
if ! command -v "$MATLAB_EXE" >/dev/null; then
    echo "ERROR: MATLAB not found: $MATLAB_EXE (set MATLAB_EXE)" >&2
    exit 1
fi

export ASTROPACK_PATH="${ASTROPACK_PATH:-$(cd "$SCRIPT_DIR/../../../../../.." && pwd)}"
export ASTROPACK_CONFIG_PATH="${ASTROPACK_CONFIG_PATH:-$ASTROPACK_PATH/config}"

if [ "$ONCE" = true ]; then
    exec "$MATLAB_EXE" -batch "$SETUP; $CALL"
fi

trap 'exit 130' INT TERM

while true; do
    "$MATLAB_EXE" -batch "$SETUP; $CALL" || true
    echo "MATLAB exited, restarting in 5 seconds..."
    sleep 5
done
