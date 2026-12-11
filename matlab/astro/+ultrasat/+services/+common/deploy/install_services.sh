#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+common/deploy/install_services.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Install the systemd units of MATLAB workers and their watchdog
# ***************************************************************************
#
# Usage:
#   sudo ./install_services.sh SERVICE...            install or update, restart
#   sudo ./install_services.sh --remove SERVICE...   stop and remove
#   ./install_services.sh --dry-run DIR SERVICE...   only write the files to DIR
#
# SERVICE: alerts_filter  slew_calc  snr_calc  too_planner
#          on_demand:forced_photometry  on_demand:custom_coadd
#
# Settings: /etc/ultrasat/matlab.env, and optionally
# /etc/ultrasat/matlab-<name>.env per worker (see matlab.env.example).
# Run again after changing them. ENV_DIR overrides /etc/ultrasat (tests).
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(dirname "$(readlink -f "$0")")"
ENV_DIR="${ENV_DIR:-/etc/ultrasat}"
SYSTEMD_DIR="/etc/systemd/system"
CONF_DIR="$ENV_DIR/matlab-services.d"
LIB_DIR="/usr/local/lib/ultrasat"

usage() {
    sed -n '/^# Usage:/,/^# \*\*\*/p' "$0" | sed '$d; s/^# \{0,1\}//' >&2
    exit 2
}

die() {
    echo "ERROR: $*" >&2
    exit 1
}

# Set SERVICE, TYPE, NAME and UNIT from one command line argument
parse_service() {
    SERVICE="${1%%:*}"
    TYPE=""
    [ "$SERVICE" = "$1" ] || TYPE="${1#*:}"
    case "$SERVICE:$TYPE" in
        alerts_filter:|slew_calc:|snr_calc:|too_planner:) NAME="$SERVICE" ;;
        on_demand:forced_photometry|on_demand:custom_coadd) NAME="${SERVICE}_$TYPE" ;;
        *) die "unknown service: $1" ;;
    esac
    UNIT="soc-${NAME//_/-}-matlab"
}

# Read the settings of one worker, check them and write its unit and watchdog
# configuration to the folders $2 and $3. Runs in a subshell.
generate() (
    parse_service "$1"
    OUT_SYSTEMD="$2"
    OUT_CONF="$3"

    # Only the settings files count, not the environment of the caller
    unset SOC_USER SOC_PATH ASTROPACK_PATH ASTROPACK_DATA_PATH ON_DEMAND_PATH MATLAB_EXE \
        MATLAB_RUNTIME RUN_MODE WATCHDOG_MAX_AGE WATCHDOG_GRACE MEMORY_MAX
    set -a
    # shellcheck disable=SC1090,SC1091
    source "$ENV_DIR/matlab.env"
    if [ -f "$ENV_DIR/matlab-$NAME.env" ]; then
        # shellcheck disable=SC1090
        source "$ENV_DIR/matlab-$NAME.env"
    fi
    set +a

    require() {
        local VAR
        for VAR in "$@"; do
            [ -n "${!VAR:-}" ] || die "$NAME: $VAR is not set in $ENV_DIR/matlab.env or matlab-$NAME.env"
        done
    }

    # Defaults. The watchdog limit must exceed the longest single request,
    # because a worker cannot update its heartbeat during a calculation.
    case "$SERVICE" in
        snr_calc)      MAX_AGE=120;  MEMORY=5G ;;
        slew_calc)     MAX_AGE=120;  MEMORY=8G ;;
        alerts_filter) MAX_AGE=600;  MEMORY=8G ;;
        *)             MAX_AGE=3600; MEMORY=8G ;;
    esac
    MAX_AGE="${WATCHDOG_MAX_AGE:-$MAX_AGE}"
    MEMORY="${MEMORY_MAX:-$MEMORY}"
    GRACE="${WATCHDOG_GRACE:-300}"
    RUN_MODE="${RUN_MODE:-source}"

    require SOC_USER SOC_PATH ASTROPACK_PATH
    SCRIPTS="$ASTROPACK_PATH/matlab/astro/+ultrasat/+services/+$SERVICE/scripts"

    case "$RUN_MODE" in
        source)
            require MATLAB_EXE
            [ -x "$MATLAB_EXE" ] || die "$NAME: MATLAB_EXE is not an executable file: $MATLAB_EXE"
            case "$SERVICE" in
                snr_calc|too_planner) require ASTROPACK_DATA_PATH ;;
                on_demand)            require ON_DEMAND_PATH ;;
            esac
            SCRIPT="$SCRIPTS/run_service_linux.sh"
            COMMAND="\"$SCRIPT\"${TYPE:+ $TYPE} --once"
            ;;
        compiled)
            [ "$SERVICE" = "snr_calc" ] || die "$NAME: RUN_MODE=compiled is only available for snr_calc"
            [ -x "$SOC_PATH/snr/snr_matlab/run_snr_calc_app.sh" ] ||
                die "$NAME: compiled application not found, run compile_linux.sh first"
            SCRIPT="$SCRIPTS/run_app_linux.sh"
            COMMAND="\"$SCRIPT\""
            ;;
        *) die "$NAME: RUN_MODE must be source or compiled, not '$RUN_MODE'" ;;
    esac
    [ -f "$SCRIPT" ] || die "$NAME: not found: $SCRIPT (check ASTROPACK_PATH)"

    if [ "$SERVICE" = "on_demand" ]; then
        require ON_DEMAND_PATH
        WATCHDOG_FILE="$ON_DEMAND_PATH/$TYPE/workers/$(hostname -s).watchdog"
    else
        WATCHDOG_FILE="$SOC_PATH/runtime/exchange/$SERVICE/$SERVICE.watchdog"
    fi

    TEXT="$(cat "$SCRIPT_DIR/soc-matlab.service.in")"
    TEXT="${TEXT//@UNIT@/$UNIT}"
    TEXT="${TEXT//@NAME@/$NAME}"
    TEXT="${TEXT//@USER@/$SOC_USER}"
    TEXT="${TEXT//@ENV_DIR@/$ENV_DIR}"
    TEXT="${TEXT//@COMMAND@/$COMMAND}"
    TEXT="${TEXT//@MEMORY_MAX@/$MEMORY}"
    printf '%s\n' "$TEXT" > "$OUT_SYSTEMD/$UNIT.service"

    {
        echo "# Written by install_services.sh"
        printf 'UNIT=%q\n' "$UNIT.service"
        printf 'WATCHDOG_FILE=%q\n' "$WATCHDOG_FILE"
        printf 'MAX_AGE=%q\n' "$MAX_AGE"
        printf 'GRACE=%q\n' "$GRACE"
    } > "$OUT_CONF/$NAME.conf"
)

# --- arguments --------------------------------------------------------------

MODE="install"
DRY_DIR=""
case "${1:-}" in
    --remove)  MODE="remove"; shift ;;
    --dry-run) MODE="dry-run"; DRY_DIR="${2:-}"; [ -n "$DRY_DIR" ] || usage; shift 2 ;;
    -*|"")     usage ;;
esac
[ $# -ge 1 ] || usage

for ARG in "$@"; do
    parse_service "$ARG"
done

if [ "$MODE" != "dry-run" ] && [ "$(id -u)" -ne 0 ]; then
    die "run with sudo"
fi

# --- remove -----------------------------------------------------------------

if [ "$MODE" = "remove" ]; then
    for ARG in "$@"; do
        parse_service "$ARG"
        systemctl disable --now "$UNIT.service" 2>/dev/null || true
        rm -f "$SYSTEMD_DIR/$UNIT.service" "$CONF_DIR/$NAME.conf"
        echo "removed $UNIT"
    done
    if ! compgen -G "$CONF_DIR/*.conf" >/dev/null; then
        systemctl disable --now soc-matlab-watchdog.timer 2>/dev/null || true
        rm -f "$SYSTEMD_DIR/soc-matlab-watchdog.service" "$SYSTEMD_DIR/soc-matlab-watchdog.timer" \
            "$LIB_DIR/check_matlab_watchdog.sh"
        echo "removed the watchdog (no workers left)"
    fi
    systemctl daemon-reload
    exit 0
fi

# --- generate (all workers are checked before anything is installed) --------

[ -f "$ENV_DIR/matlab.env" ] || die "$ENV_DIR/matlab.env not found, see matlab.env.example"

STAGE="$(mktemp -d)"
trap 'rm -rf "$STAGE"' EXIT
mkdir "$STAGE/systemd" "$STAGE/conf"

for ARG in "$@"; do
    generate "$ARG" "$STAGE/systemd" "$STAGE/conf"
done

if [ "$MODE" = "dry-run" ]; then
    mkdir -p "$DRY_DIR/systemd" "$DRY_DIR/matlab-services.d"
    cp "$STAGE/systemd/"* "$SCRIPT_DIR/soc-matlab-watchdog.service" \
        "$SCRIPT_DIR/soc-matlab-watchdog.timer" "$DRY_DIR/systemd/"
    cp "$STAGE/conf/"* "$DRY_DIR/matlab-services.d/"
    echo "dry run: files written to $DRY_DIR, nothing installed"
    exit 0
fi

# --- install ----------------------------------------------------------------

# Watchdogs of the older installations. Some of them restart the wrong service.
for OLD in slew-calc snr-calc too-planner alerts-filter; do
    if [ -e "$SYSTEMD_DIR/soc-$OLD-watchdog.timer" ] || [ -e "$SYSTEMD_DIR/soc-$OLD-watchdog.service" ]; then
        systemctl disable --now "soc-$OLD-watchdog.timer" 2>/dev/null || true
        rm -f "$SYSTEMD_DIR/soc-$OLD-watchdog.timer" "$SYSTEMD_DIR/soc-$OLD-watchdog.service"
        echo "removed old watchdog soc-$OLD-watchdog (if that worker stays, install it with this script)"
    fi
done

install -d "$CONF_DIR" "$LIB_DIR"
install -m 0644 "$STAGE/systemd/"* "$SYSTEMD_DIR/"
install -m 0644 "$SCRIPT_DIR/soc-matlab-watchdog.service" "$SCRIPT_DIR/soc-matlab-watchdog.timer" "$SYSTEMD_DIR/"
install -m 0644 "$STAGE/conf/"* "$CONF_DIR/"
install -m 0755 "$SCRIPT_DIR/check_matlab_watchdog.sh" "$LIB_DIR/"

systemctl daemon-reload
for ARG in "$@"; do
    parse_service "$ARG"
    systemctl enable "$UNIT.service"
    systemctl restart "$UNIT.service"
    echo "started $UNIT, follow with: journalctl -u $UNIT -f"
done
systemctl enable soc-matlab-watchdog.timer
systemctl restart soc-matlab-watchdog.timer

echo
bash "$SCRIPT_DIR/status_services.sh"
