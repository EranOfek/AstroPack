@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+snr_calc/scripts/run_web_windows.bat
rem Author      : Chen Tishler
rem Created     : 29/11/2026
rem Modified    : 01/12/2026
rem Description : Run the SNR calculator web application (development)
rem ***************************************************************************
rem
rem   run_web_windows.bat      then open http://localhost:8077
rem
rem SOC_PATH must be the same as for the MATLAB worker
rem (see run_service_windows.bat). Default when not set: c:\soc
rem Install once:  python -m pip install -r ..\webapp\requirements-dev.txt
rem ***************************************************************************
setlocal
cd /d "%~dp0..\webapp"
python -m app.main
