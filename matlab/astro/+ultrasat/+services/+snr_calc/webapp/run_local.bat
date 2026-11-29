@echo off
rem ***************************************************************************
rem ULTRASAT SNR Calculator - run the web application on Windows (development)
rem
rem   run_local.bat            then open http://localhost:8077
rem
rem SOC_PATH must be the same as for the MATLAB worker
rem (see ..\scripts\run_service_windows.bat). Default: c:\soc
rem Install once:  python -m pip install -r requirements-dev.txt
rem ***************************************************************************
setlocal
cd /d "%~dp0"
python -m app.main
