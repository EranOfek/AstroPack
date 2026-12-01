#!/usr/bin/env bash
# ***************************************************************************
# Project     : ULTRASAT SOC
# Filename    : +ultrasat/+services/+snr_calc/scripts/run_web_linux.sh
# Author      : Chen Tishler
# Created     : 01/12/2026
# Modified    : 01/12/2026
# Description : Run the SNR calculator web application without Docker
#               (development; the server uses webapp/docker-compose.yaml)
# ***************************************************************************
#
#   ./run_web_linux.sh       then open http://localhost:8077
#
# SOC_PATH must be the same as for the MATLAB worker
# (see run_service_linux.sh). Default when not set: ~/soc
# Install once:  python3 -m pip install -r ../webapp/requirements-dev.txt
# ***************************************************************************

set -euo pipefail

cd "$(dirname "$(readlink -f "$0")")/../webapp"
exec python3 -m app.main
