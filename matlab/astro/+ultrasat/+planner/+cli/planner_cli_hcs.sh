#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT Planner
# Filename    : +planner/+cli/planner_cli_hcs.sh
# Author      : Chen Tishler <chen@tishler.dev>
# Created     : 2026-12-29
# Modified    : 2026-12-29
# Description : HCS plan, 6 months from 2027-01-13, save .mat and export .json
# ***************************************************************************
# Usage: planner_cli_hcs.sh [arguments of planner_cli_common.sh]
# ***************************************************************************
exec bash "$(dirname "$0")/planner_cli_common.sh" hcs --start 2027-01-13 --months 6 "$@"
