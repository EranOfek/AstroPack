#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+common/deploy/check_matlab_watchdog.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Restart MATLAB workers whose heartbeat file is stale
# ***************************************************************************
#
# Run by soc-matlab-watchdog.timer. A worker that exits is restarted by systemd
# itself (Restart=always); this check handles a worker that runs but is stuck.
#
# For each <name>.conf in the configuration folder (written by
# install_services.sh: UNIT, WATCHDOG_FILE, MAX_AGE, GRACE):
#   - skip a unit that is not active (stopped on purpose, or restarting)
#   - skip a unit active for less than GRACE seconds (MATLAB is starting)
#   - skip, with a warning, if the folder of the heartbeat is not accessible
#     (for example an unmounted share)
#   - restart if the heartbeat file is missing or older than MAX_AGE seconds
#
# Always exits 0. Optional environment (for tests): CONF_DIR, UPTIME_FILE.
# ***************************************************************************

set -uo pipefail

CONF_DIR="${CONF_DIR:-/etc/ultrasat/matlab-services.d}"
UPTIME_FILE="${UPTIME_FILE:-/proc/uptime}"

check_worker() {
    local UNIT="" WATCHDOG_FILE="" MAX_AGE="" GRACE=""
    # shellcheck disable=SC1090
    source "$1"
    if [ -z "$UNIT" ] || [ -z "$WATCHDOG_FILE" ] || [ -z "$MAX_AGE" ] || [ -z "$GRACE" ]; then
        echo "WARNING: incomplete configuration: $1"
        return
    fi

    [ "$(systemctl is-active "$UNIT" 2>/dev/null)" = "active" ] || return

    local ENTERED UPTIME
    ENTERED="$(systemctl show -p ActiveEnterTimestampMonotonic --value "$UNIT")"
    read -r UPTIME _ < "$UPTIME_FILE"
    # ENTERED is in microseconds since boot, UPTIME in seconds
    [ $(( ${UPTIME%.*} - ${ENTERED:-0} / 1000000 )) -ge "$GRACE" ] || return

    if [ ! -d "$(dirname "$WATCHDOG_FILE")" ]; then
        echo "WARNING: $UNIT: heartbeat folder not accessible, not restarting: $(dirname "$WATCHDOG_FILE")"
        return
    fi

    # The worker replaces the file by delete and rename: look twice
    [ -f "$WATCHDOG_FILE" ] || sleep 2

    local REASON="" MODIFIED AGE
    if [ ! -f "$WATCHDOG_FILE" ]; then
        REASON="heartbeat file missing: $WATCHDOG_FILE"
    else
        MODIFIED="$(stat -c %Y "$WATCHDOG_FILE" 2>/dev/null)" || return
        AGE=$(( $(date +%s) - MODIFIED ))
        if [ "$AGE" -gt "$MAX_AGE" ]; then
            REASON="heartbeat is $AGE s old (limit $MAX_AGE s)"
        fi
    fi

    if [ -n "$REASON" ]; then
        echo "Restarting $UNIT: $REASON"
        systemctl restart --no-block "$UNIT" || echo "ERROR: could not restart $UNIT"
    fi
}

for CONF in "$CONF_DIR"/*.conf; do
    [ -e "$CONF" ] || continue
    ( check_worker "$CONF" )
done

exit 0
