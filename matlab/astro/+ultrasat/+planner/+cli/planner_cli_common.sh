#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT Planner
# Filename    : +planner/+cli/planner_cli_common.sh
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-29
# Modified    : 2026-12-29
# Description : Shared part of planner_cli_hcs.sh and planner_cli_lcs.sh
# ***************************************************************************
# Usage: planner_cli_common.sh hcs|lcs [--start yyyy-mm-dd] [--months N]
#        [--out DIR] [--login] [--submit]     (--months is for HCS only)
# Without --login and --submit no login and no server are needed.
# MATLAB must be on the PATH (or set MATLAB_EXE) with the AstroPack startup.
# ***************************************************************************
set -eu

PLAN_TYPE=""
OUT_DIR=""
START=""
MONTHS=0
LOGIN=false
SUBMIT=false
MATLAB_EXE="${MATLAB_EXE:-matlab}"

usage() {
    echo "Usage: planner_cli_hcs.sh [--start yyyy-mm-dd] [--months N] [--out DIR] [--login] [--submit]"
    echo "       planner_cli_lcs.sh [--start yyyy-mm-dd] [--out DIR] [--login] [--submit]"
    exit 2
}

# Read the arguments one by one
while [ $# -gt 0 ]; do
    case "$1" in
        hcs|lcs)     PLAN_TYPE="$1" ;;
        --login)     LOGIN=true ;;
        --submit)    SUBMIT=true ;;
        --start)     [ $# -ge 2 ] || usage; START="$2"; shift ;;
        --months)    [ $# -ge 2 ] || usage; MONTHS="$2"; shift ;;
        --out)       [ $# -ge 2 ] || usage; OUT_DIR="$2"; shift ;;
        *)           usage ;;
    esac
    shift
done

[ -n "$PLAN_TYPE" ] || usage
if [ "$PLAN_TYPE" = lcs ] && [ "$MONTHS" != 0 ]; then usage; fi

# The logger needs a reachable SOC_PATH, use a temporary folder if there is none
if [ -z "${SOC_PATH:-}" ] || [ ! -d "${SOC_PATH}" ]; then
    SOC_PATH="${TMPDIR:-/tmp}/ultrasat_soc"
    mkdir -p "$SOC_PATH"
    export SOC_PATH
    echo "SOC_PATH is not available, logging to $SOC_PATH"
fi

"$MATLAB_EXE" -batch "ultrasat.planner.cli.runPlannerCli('$PLAN_TYPE', 'OutDir', '$OUT_DIR', 'Login', $LOGIN, 'Submit', $SUBMIT, 'StartTime', '$START', 'Months', $MONTHS)"
