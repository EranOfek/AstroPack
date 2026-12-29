#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT Planner
# Filename    : +planner/+cli/planner_cli_test.sh
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-29
# Modified    : 2026-12-29
# Description : Create HCS and LCS plans, save .mat and export .json
# ***************************************************************************
# Usage: planner_cli_test.sh [hcs|lcs|all] [--out DIR] [--login] [--submit]
# Without --login and --submit no login and no server are needed.
# MATLAB must be on the PATH (or set MATLAB_EXE) with the AstroPack startup.
# ***************************************************************************
set -eu

PLAN_TYPE=all
OUT_DIR=""
LOGIN=false
SUBMIT=false
MATLAB_EXE="${MATLAB_EXE:-matlab}"

usage() {
    echo "Usage: planner_cli_test.sh [hcs|lcs|all] [--out DIR] [--login] [--submit]"
    exit 2
}

# Read the arguments one by one
while [ $# -gt 0 ]; do
    case "$1" in
        hcs|lcs|all) PLAN_TYPE="$1" ;;
        --login)     LOGIN=true ;;
        --submit)    SUBMIT=true ;;
        --out)       [ $# -ge 2 ] || usage; OUT_DIR="$2"; shift ;;
        *)           usage ;;
    esac
    shift
done

# The logger needs a reachable SOC_PATH, use a temporary folder if there is none
if [ -z "${SOC_PATH:-}" ] || [ ! -d "${SOC_PATH}" ]; then
    SOC_PATH="${TMPDIR:-/tmp}/ultrasat_soc"
    mkdir -p "$SOC_PATH"
    export SOC_PATH
    echo "SOC_PATH is not available, logging to $SOC_PATH"
fi

"$MATLAB_EXE" -batch "ultrasat.planner.cli.runPlannerCli('$PLAN_TYPE', 'OutDir', '$OUT_DIR', 'Login', $LOGIN, 'Submit', $SUBMIT)"
