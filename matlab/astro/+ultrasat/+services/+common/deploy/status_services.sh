#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+common/deploy/status_services.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Show the installed MATLAB workers and the age of their heartbeat
# ***************************************************************************
#
# Usage:  ./status_services.sh        (no sudo needed)
# Optional environment (for tests): CONF_DIR
# ***************************************************************************

set -uo pipefail

CONF_DIR="${CONF_DIR:-${ENV_DIR:-/etc/ultrasat}/matlab-services.d}"

printf '%-48s %-12s %-14s %s\n' UNIT STATE "HEARTBEAT [s]" "LIMIT [s]"
for CONF in "$CONF_DIR"/*.conf; do
    if [ ! -e "$CONF" ]; then
        echo "no workers installed ($CONF_DIR)"
        break
    fi
    (
        UNIT="" WATCHDOG_FILE="" MAX_AGE=""
        # shellcheck disable=SC1090
        source "$CONF"
        STATE="$(systemctl is-active "$UNIT" 2>/dev/null)"
        if MODIFIED="$(stat -c %Y "$WATCHDOG_FILE" 2>/dev/null)"; then
            AGE=$(( $(date +%s) - MODIFIED ))
        else
            AGE="missing"
        fi
        printf '%-48s %-12s %-14s %s\n' "$UNIT" "${STATE:-unknown}" "$AGE" "$MAX_AGE"
    )
done
