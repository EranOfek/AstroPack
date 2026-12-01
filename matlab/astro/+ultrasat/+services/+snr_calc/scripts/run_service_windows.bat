@echo off
rem ***************************************************************************
rem Project     : ULTRASAT SOC
rem Filename    : +ultrasat/+services/+snr_calc/scripts/run_service_windows.bat
rem Author      : Chen Tishler
rem Created     : 29/11/2026
rem Modified    : 01/12/2026
rem Description : Run the SNR calculator worker from source (licensed MATLAB)
rem ***************************************************************************
rem
rem Required environment:
rem   SOC_PATH             root of the exchange and log folders
rem   ASTROPACK_DATA_PATH  data root (+cats, spec)
rem Optional:
rem   MATLAB_EXE           default: matlab (from PATH)
rem
rem The worker is restarted if MATLAB exits. Stop with Ctrl+C.
rem ***************************************************************************

setlocal

if "%SOC_PATH%"=="" (
    echo ERROR: SOC_PATH is not set
    exit /b 1
)
if "%ASTROPACK_DATA_PATH%"=="" (
    echo ERROR: ASTROPACK_DATA_PATH is not set
    exit /b 1
)
if "%MATLAB_EXE%"=="" set "MATLAB_EXE=matlab"

set "SCRIPT_DIR=%~dp0"

:run
"%MATLAB_EXE%" -batch "addpath('%SCRIPT_DIR%'); snr_calc_setup_path(); ultrasat.services.snr_calc.snr_calc_service()"
echo MATLAB exited, restarting in 5 seconds...
rem ping is used as a delay: "timeout" fails when the input is redirected
ping -n 6 127.0.0.1 >nul
goto run
