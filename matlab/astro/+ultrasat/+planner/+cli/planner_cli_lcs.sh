#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT Planner
# Filename    : +planner/+cli/planner_cli_lcs.sh
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-29
# Modified    : 2026-12-29
# Description : LCS plan, 420 days from 2027-01-13, save .mat and export .json
# ***************************************************************************
# Usage: planner_cli_lcs.sh [arguments of planner_cli_common.sh]
# ***************************************************************************
exec bash "$(dirname "$0")/planner_cli_common.sh" lcs --start 2027-01-13 "$@"
