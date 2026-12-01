@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+too_planner/scripts/run_service_windows.bat
rem Author      : Chen Tishler
rem Created     : 01/12/2026
rem Modified    : 01/12/2026
rem Description : Run the too_planner worker from source (licensed MATLAB)
rem ***************************************************************************
rem
rem Usage:     run_service_windows.bat
rem Requires:  SOC_PATH, ASTROPACK_DATA_PATH
rem Details:   ..\..\+common\scripts\run_matlab_service.bat
rem ***************************************************************************

setlocal

if "%ASTROPACK_DATA_PATH%"=="" (
    echo ERROR: ASTROPACK_DATA_PATH is not set
    exit /b 1
)

call "%~dp0..\..\+common\scripts\run_matlab_service.bat" "ultrasat.services.too_planner.too_planner_service()"
