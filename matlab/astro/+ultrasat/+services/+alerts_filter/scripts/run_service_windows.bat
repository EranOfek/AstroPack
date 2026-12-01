@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+alerts_filter/scripts/run_service_windows.bat
rem Author      : Chen Tishler
rem Created     : 01/12/2026
rem Modified    : 01/12/2026
rem Description : Run the alerts_filter worker from source (licensed MATLAB)
rem ***************************************************************************
rem
rem Usage:     run_service_windows.bat
rem Requires:  SOC_PATH
rem Details:   ..\..\+common\scripts\run_matlab_service.bat
rem ***************************************************************************

setlocal

call "%~dp0..\..\+common\scripts\run_matlab_service.bat" "ultrasat.services.alerts_filter.alerts_filter_service()"
