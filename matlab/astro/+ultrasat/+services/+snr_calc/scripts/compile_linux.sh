#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/compile_linux.sh
# Author      : Chen Tishler
# Created     : 29/11/2026
# Modified    : 06/12/2026
# Description : Compile the SNR calculator worker on Linux and install it
# ***************************************************************************
#
# Usage (needs licensed MATLAB R2025b with MATLAB Compiler):
#   export SOC_PATH=/data/soc
#   export ASTROPACK_DATA_PATH=/data/astropack/data
#   ./compile_linux.sh
#
# Without unattended licensing, compile in two stages:
#   1. start MATLAB yourself:  matlab -licmode online -nodisplay   (enter the
#      credentials), then run   addpath('<this folder>'); build_app('<DIR>')
#      with ASTROPACK_PATH, ASTROPACK_CONFIG_PATH, ASTROPACK_DATA_PATH set
#      as in the environment of this script
#   2. ./compile_linux.sh --prebuilt <DIR>      (no MATLAB is started; installs
#      the build in DIR as below. DIR is not deleted.)
#
# Optional:
#   MATLAB_ROOT   default /usr/local/MATLAB/R2025b
#
# Result, in $SOC_PATH/snr/snr_matlab/ (the folder used by UltrasatPerf2GUI):
#   snr_calc_app, run_snr_calc_app.sh      compiled application
#   P90_UP_test_60_ZP_Var_Cern_21.mat      calculator data
#   snakeyaml-1.9.jar                      needed to read the configuration
#   config/                                copy of the AstroPack configuration
# The previous installation is kept in $SOC_PATH/snr/snr_matlab.previous/
# Restart the service afterwards: sudo systemctl restart soc-snr-calc-matlab
# ***************************************************************************

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$(readlink -f "$0")")" && pwd)"
ASTROPACK_ROOT="$(cd "$SCRIPT_DIR/../../../../../.." && pwd)"
MATLAB_ROOT="${MATLAB_ROOT:-/usr/local/MATLAB/R2025b}"

PREBUILT=""
if [ "${1:-}" = "--prebuilt" ]; then
    PREBUILT="${2:?usage: $0 --prebuilt <folder of a finished build_app>}"
fi

for VAR in SOC_PATH ASTROPACK_DATA_PATH; do
    if [ -z "${!VAR:-}" ]; then
        echo "ERROR: $VAR is not set" >&2
        exit 1
    fi
done

MAT_FILE="$ASTROPACK_ROOT/matlab/astro/@UltrasatPerf2GUI/P90_UP_test_60_ZP_Var_Cern_21.mat"
JAR_FILE="$ASTROPACK_ROOT/matlab/external/+yaml/external/snakeyaml-1.9.jar"
APP_DIR="$SOC_PATH/snr/snr_matlab"

require_file() {
    if [ ! -f "$1" ]; then
        echo "ERROR: missing file: $1" >&2
        echo "$2" >&2
        exit 1
    fi
}

if [ -z "$PREBUILT" ]; then
    require_file "$MATLAB_ROOT/bin/matlab" "Set MATLAB_ROOT to the MATLAB installation folder."
fi
require_file "$MAT_FILE" "This file is not in git. Copy it from the old server or the shared drive."
require_file "$JAR_FILE" "Part of AstroPack, check the checkout."
require_file "$ASTROPACK_DATA_PATH/+cats/+spec/+filter/AstFilterCat.mat" "Run setup_data_linux.sh first."
require_file "$ASTROPACK_DATA_PATH/spec/SpecGalQSO/Gal_Sc.txt" "Run setup_data_linux.sh first."

if [ -n "$PREBUILT" ]; then
    BUILD_DIR="$(cd "$PREBUILT" && pwd)"
else
    BUILD_DIR="$(mktemp -d)"
    trap 'rm -rf "$BUILD_DIR"' EXIT
fi

export ASTROPACK_PATH="$ASTROPACK_ROOT"
export ASTROPACK_CONFIG_PATH="$ASTROPACK_ROOT/config"

echo "AstroPack : $ASTROPACK_ROOT ($(git -C "$ASTROPACK_ROOT" rev-parse --short HEAD 2>/dev/null || echo 'no git'))"
echo "MATLAB    : $MATLAB_ROOT"
echo "Output    : $APP_DIR"

if [ -n "$PREBUILT" ]; then
    echo "Build     : $BUILD_DIR (prebuilt, MATLAB is not started)"
else
    "$MATLAB_ROOT/bin/matlab" -batch \
        "addpath('$SCRIPT_DIR'); build_app('$BUILD_DIR')"
fi

require_file "$BUILD_DIR/snr_calc_app" "Compilation failed, see the messages above."
require_file "$BUILD_DIR/run_snr_calc_app.sh" "Compilation failed, see the messages above."

cp "$MAT_FILE" "$JAR_FILE" "$BUILD_DIR/"
rm -rf "$BUILD_DIR/config"          # a --prebuilt folder may have been used before
cp -r "$ASTROPACK_ROOT/config" "$BUILD_DIR/config"

# The compiled application reads the data location from the configuration
INSTALLER_YML="$BUILD_DIR/config/Installer.yml"
sed -i -E "s|^([[:space:]]*InstallationLocation[[:space:]]*:).*|\1 '$ASTROPACK_DATA_PATH'|" "$INSTALLER_YML"
grep -qF "$ASTROPACK_DATA_PATH" "$INSTALLER_YML" || {
    echo "ERROR: could not set InstallationLocation in $INSTALLER_YML" >&2
    exit 1
}

chmod 0755 "$BUILD_DIR" "$BUILD_DIR/snr_calc_app" "$BUILD_DIR/run_snr_calc_app.sh"

mkdir -p "$(dirname "$APP_DIR")"
rm -rf "$APP_DIR.previous"
if [ -d "$APP_DIR" ]; then
    mv "$APP_DIR" "$APP_DIR.previous"
fi
cp -a "$BUILD_DIR" "$APP_DIR"

echo "Installed in $APP_DIR"
ls -l "$APP_DIR"
