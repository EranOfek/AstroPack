@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+on_demand/scripts/run_service_windows.bat
rem Author      : Chen Tishler
rem Created     : 01/12/2026
rem Modified    : 01/12/2026
rem Description : Run the on_demand worker from source (licensed MATLAB)
rem ***************************************************************************
rem
rem Usage:     run_service_windows.bat forced_photometry^|custom_coadd
rem Requires:  SOC_PATH, ON_DEMAND_PATH
rem Details:   ..\..\+common\scripts\run_matlab_service.bat
rem ***************************************************************************

setlocal

set "TYPE=%~1"
if not "%TYPE%"=="forced_photometry" if not "%TYPE%"=="custom_coadd" (
    echo Usage: run_service_windows.bat forced_photometry^|custom_coadd
    exit /b 2
)
if "%ON_DEMAND_PATH%"=="" (
    echo ERROR: ON_DEMAND_PATH is not set
    exit /b 1
)

call "%~dp0..\..\+common\scripts\run_matlab_service.bat" "ultrasat.services.on_demand.on_demand_service('Type','%TYPE%')"
